{-# LANGUAGE LambdaCase #-}

-- | Reporting how the calls to a service's dependencies are going, to
-- Prometheus.
--
-- The question asked of each env worth reporting is how the calls to its
-- dependency are going. The answer is 'Network.HTTP.Client.Env.HttpEnvReport',
-- turned into a number a panel can colour.
--
-- Sampled where it is read rather than updated where the breaker or the budget
-- moves, so that an env gains a metric by being reported and nothing has to be
-- threaded into either.
module Network.HTTP.Client.Metrics
  ( httpEnvReportValue,
    httpEnvSamples,
  )
where

import Control.CircuitBreaker (CircuitReport (..))
import Control.FailureBudget (FailureBudgetReport (..), FailureBudgetStatus (..))
import Network.HTTP.Client.Env (HttpEnvReport (..))
import System.Metrics.Prometheus.Metric (MetricSample (..))
import System.Metrics.Prometheus.Metric.Gauge (GaugeSample (..))
import System.Metrics.Prometheus.MetricId (Labels, MetricId (MetricId), Name)

-- | How well the dependency behind an env is being served, as a number a
-- panel can colour.
--
-- One is the healthy end, like @up@ and like every other reading a dashboard
-- shows full and green. That is what makes the tiles readable without a
-- legend: a full tile is a dependency being called and answering.
--
-- The worse of what the breaker and the budget say, so that one number can
-- carry both. The two middle readings are the two ways of being part way
-- there, in the order a caller feels them. Probing is worse than an exhausted
-- budget: with only the budget exhausted every call still goes out and most
-- come back, where under probing everyone but the single probe is failing
-- fast.
httpEnvReportValue :: HttpEnvReport -> Double
httpEnvReportValue report =
  foldl'
    min
    1
    ( maybe [] (pure . circuitValue) (httpEnvReportCircuit report)
        ++ maybe [] (pure . budgetValue . failureBudgetReportStatus) (httpEnvReportFailureBudget report)
    )
  where
    circuitValue :: CircuitReport -> Double
    circuitValue = \case
      CircuitReportClosed -> 1
      CircuitReportProbing -> 0.5
      CircuitReportRejecting -> 0
    budgetValue :: FailureBudgetStatus -> Double
    budgetValue = \case
      FailureBudgetStatusWithin -> 1
      FailureBudgetStatusExhausted -> 0.75

-- | One gauge per report given, under the given metric name, with the labels
-- given beside it.
--
-- Which envs those are is the caller's to decide, and not every env a service
-- holds belongs here: one guarding a call that happens on a timer and that
-- nothing waits for is worth a log line when its breaker opens and not a
-- series in Prometheus. Each service keeps its own list.
--
-- The label sets must be distinct within a service, because a Prometheus
-- scrape has room for one value per label set and two envs sharing one would
-- be one series with one of their readings.
httpEnvSamples :: Name -> [(Labels, HttpEnvReport)] -> [(MetricId, MetricSample)]
httpEnvSamples metricName =
  map $ \(reportLabels, report) ->
    ( MetricId metricName reportLabels,
      GaugeMetricSample (GaugeSample (httpEnvReportValue report))
    )
