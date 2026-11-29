{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE NumericUnderscores #-}

-- | A failure budget: how many failed requests to a dependency it may have
-- within a window of time before it is reported as unwell.
--
-- This only reports.
-- It never stops a request, and nothing that decides whether to send one
-- reads it: that is what a circuit breaker is for.
-- The two answer different questions with different memories.
-- A breaker that should stop calling a dependency that is down forgets a
-- failure as soon as a request succeeds, so a dependency that fails every
-- other request never trips it.
-- A person deciding whether to blame their own setup or the dependency wants
-- to hear about that dependency all the same, so a budget forgets a failure
-- only once it ages out of its window, whatever succeeded in between.
--
-- The budget is the pure 'FailureBudget' and the functions on it, which take
-- the time they are given; 'FailureBudgetEnv' is the thin shell that runs them
-- against a 'TVar' and a monotonic clock ('getMonotonicTimeNSec'), so that the
-- window is robust to wall-clock adjustments.
module Control.FailureBudget
  ( -- * Settings
    FailureBudgetSettings (..),
    defaultFailureBudgetSettings,

    -- * The budget (pure)
    FailureBudget (..),
    emptyFailureBudget,
    recordFailure,
    failuresWithin,
    FailureBudgetStatus (..),
    FailureBudgetReport (..),
    failureBudgetReport,

    -- * Running
    FailureBudgetEnv,
    newFailureBudget,
    recordFailureNow,
    peekFailureBudget,
  )
where

import Control.CircuitBreaker.Numeric (intToWord, nominalDiffTimeToDouble, wordToInt)
import Data.Sequence (Seq)
import qualified Data.Sequence as Seq
import Data.Time (NominalDiffTime)
import Data.Validity
import Data.Validity.Containers ()
import Data.Validity.Time ()
import Data.Word (Word64)
import GHC.Clock (getMonotonicTimeNSec)
import GHC.Generics (Generic)
import UnliftIO

-- | How many failures a budget allows, and over how long.
data FailureBudgetSettings = FailureBudgetSettings
  { -- | How many failed requests within the window exhaust the budget.
    -- At least 1.
    failureBudgetSettingsFailures :: !Word,
    -- | How long a failed request counts against the budget.
    -- Positive.
    failureBudgetSettingsWindow :: !NominalDiffTime
  }
  deriving (Show, Eq, Generic)

instance Validity FailureBudgetSettings where
  validate = validateFailureBudgetSettings

-- A top-level binding so the 'ListLit' mutation that drops 'genericValidate'
-- can be disabled precisely: a count and a duration are always valid, so
-- dropping it leaves an equivalent validator no test can distinguish.
--
-- Matched positionally on purpose: a record pattern would silently ignore a
-- field added later, where this fails to compile until the new field has been
-- considered here.
validateFailureBudgetSettings :: FailureBudgetSettings -> Validation
validateFailureBudgetSettings settings@(FailureBudgetSettings failures window) =
  mconcat
    [ genericValidate settings,
      declare "the budget allows at least one failure" $ failures >= 1,
      declare "the window is positive" $ window > 0
    ]
{-# ANN validateFailureBudgetSettings ("DisableMutation: ListLit" :: String) #-}

-- | A handful of failures an hour: more than a dependency that is fine has,
-- and fewer than one that is struggling.
defaultFailureBudgetSettings :: FailureBudgetSettings
defaultFailureBudgetSettings =
  FailureBudgetSettings
    { failureBudgetSettingsFailures = 5,
      failureBudgetSettingsWindow = 3_600
    }

-- | A budget: how many failures it allows and over how long, resolved from
-- its settings once, and the newest of the failures recorded so far.
--
-- It keeps no more failures than it allows, because whether it is exhausted
-- depends only on the newest of them: if those do not all fall within the
-- window, older ones cannot either.
-- That bounds it by its settings, however often the dependency fails.
data FailureBudget = FailureBudget
  { -- | How many failures within the window exhaust the budget.
    failureBudgetLimit :: !Word,
    -- | The window, as a monotonic-clock duration in nanoseconds.
    failureBudgetWindowNanos :: !Word64,
    -- | Monotonic-clock readings in nanoseconds, newest recorded first.
    --
    -- Not necessarily sorted: two recorders can read the clock in one order
    -- and record in the other, which moves a stamp by no more than the time
    -- between the two.
    failureBudgetFailures :: !(Seq Word64)
  }
  deriving (Show, Eq, Generic)

instance Validity FailureBudget where
  validate = validateFailureBudget

-- A top-level binding so the 'ListLit' mutation that drops 'genericValidate'
-- can be disabled precisely: every field is valid whatever it holds, so
-- dropping it is equivalent.
validateFailureBudget :: FailureBudget -> Validation
validateFailureBudget budget@(FailureBudget limit _ failures) =
  mconcat
    [ genericValidate budget,
      declare "the budget allows at least one failure" $ limit >= 1,
      declare "the budget allows no more failures than a sequence can count" $
        limit <= intToWord maxBound,
      declare "the budget keeps no more failures than it allows" $
        intToWord (Seq.length failures) <= limit
    ]
{-# ANN validateFailureBudget ("DisableMutation: ListLit" :: String) #-}

-- | A budget with no failure in it.
emptyFailureBudget :: FailureBudgetSettings -> FailureBudget
emptyFailureBudget settings =
  FailureBudget
    { failureBudgetLimit = failureBudgetSettingsFailures settings,
      failureBudgetWindowNanos =
        round (nominalDiffTimeToDouble (failureBudgetSettingsWindow settings) * 1_000_000_000),
      failureBudgetFailures = Seq.empty
    }

-- | Record a failure at the given time, forgetting the oldest one kept if the
-- budget already keeps as many as it allows.
recordFailure :: Word64 -> FailureBudget -> FailureBudget
recordFailure !now budget =
  budget
    { failureBudgetFailures =
        Seq.take (wordToInt (failureBudgetLimit budget)) (now Seq.<| failureBudgetFailures budget)
    }

-- | How many of the failures the budget keeps fall within the window at the
-- given time.
--
-- At most the budget's limit, because it keeps no more than that.
failuresWithin :: Word64 -> FailureBudget -> Word
failuresWithin now budget =
  intToWord (Seq.length (Seq.filter (isWithin budget now) (failureBudgetFailures budget)))

-- | Whether a failure at the given stamp is still within the window at the
-- given time.
--
-- A stamp later than the time is within it: a recorder can read the clock
-- after a reader did and record before the reader looks.
-- The window is added rather than the times subtracted, so that nothing
-- wraps.
isWithin :: FailureBudget -> Word64 -> Word64 -> Bool
isWithin budget now failedAt = now < failedAt + failureBudgetWindowNanos budget

-- | Whether a budget has room for more failures.
data FailureBudgetStatus
  = -- | Fewer failures fall within the window than the budget allows.
    FailureBudgetStatusWithin
  | -- | At least as many failures fall within the window as the budget
    -- allows.
    FailureBudgetStatusExhausted
  deriving (Show, Eq, Generic)

instance Validity FailureBudgetStatus

-- | What a budget has to say about its dependency.
data FailureBudgetReport = FailureBudgetReport
  { -- | How many failures fall within the window, up to the budget's limit.
    failureBudgetReportFailures :: !Word,
    failureBudgetReportStatus :: !FailureBudgetStatus
  }
  deriving (Show, Eq, Generic)

instance Validity FailureBudgetReport

-- | What to report about a budget at the given time.
failureBudgetReport :: Word64 -> FailureBudget -> FailureBudgetReport
failureBudgetReport now budget =
  let failures = failuresWithin now budget
   in FailureBudgetReport
        { failureBudgetReportFailures = failures,
          failureBudgetReportStatus =
            if failures >= failureBudgetLimit budget
              then FailureBudgetStatusExhausted
              else FailureBudgetStatusWithin
        }

-- | A live failure budget.
newtype FailureBudgetEnv = FailureBudgetEnv {unFailureBudgetEnv :: TVar FailureBudget}

-- | A budget with no failure recorded yet.
newFailureBudget :: (MonadIO m) => FailureBudgetSettings -> m FailureBudgetEnv
newFailureBudget settings = FailureBudgetEnv <$> newTVarIO (emptyFailureBudget settings)

-- | Record a failure now.
recordFailureNow :: (MonadIO m) => FailureBudgetEnv -> m ()
recordFailureNow env = do
  now <- liftIO getMonotonicTimeNSec
  atomically $ modifyTVar' (unFailureBudgetEnv env) (recordFailure now)

-- | What the budget has to say now.
peekFailureBudget :: (MonadIO m) => FailureBudgetEnv -> m FailureBudgetReport
peekFailureBudget env = do
  now <- liftIO getMonotonicTimeNSec
  failureBudgetReport now <$> readTVarIO (unFailureBudgetEnv env)
