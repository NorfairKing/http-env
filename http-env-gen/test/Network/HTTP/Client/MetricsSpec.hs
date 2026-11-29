{-# LANGUAGE OverloadedStrings #-}

module Network.HTTP.Client.MetricsSpec (spec) where

import Control.CircuitBreaker (CircuitReport (..))
import Control.FailureBudget (FailureBudgetReport (..), FailureBudgetStatus (..))
import Data.List (sort)
import Network.HTTP.Client.Env (HttpEnvReport (..))
import Network.HTTP.Client.Metrics (httpEnvReportValue, httpEnvSamples)
import qualified System.Metrics.Prometheus.Metric as Prometheus (MetricSample (..))
import qualified System.Metrics.Prometheus.Metric.Gauge as Prometheus (GaugeSample (..))
import qualified System.Metrics.Prometheus.MetricId as Labels
import qualified System.Metrics.Prometheus.MetricId as Prometheus (MetricId (..), Name (..))
import Test.Syd

spec :: Spec
spec = do
  let within =
        FailureBudgetReport
          { failureBudgetReportFailures = 1,
            failureBudgetReportStatus = FailureBudgetStatusWithin
          }
  let exhausted =
        FailureBudgetReport
          { failureBudgetReportFailures = 5,
            failureBudgetReportStatus = FailureBudgetStatusExhausted
          }
  let report circuit budget =
        HttpEnvReport
          { httpEnvReportCircuit = circuit,
            httpEnvReportFailureBudget = budget
          }

  -- Asserted as the whole scale in one go rather than a reading at a time,
  -- because what the panel's thresholds are set against is the order and the
  -- gaps, not any one of these numbers.
  -- [check:tag CircuitBreakerGaugeScale] A dashboard colours these four
  -- readings with thresholds of its own. A reading that moves, or a fifth
  -- one, needs a threshold step to match.
  describe "httpEnvReportValue" $ do
    it "reads the whole scale from healthy down to rejecting" $
      map
        httpEnvReportValue
        [ report (Just CircuitReportClosed) (Just within),
          report (Just CircuitReportClosed) (Just exhausted),
          report (Just CircuitReportProbing) (Just within),
          report (Just CircuitReportRejecting) (Just within)
        ]
        `shouldBe` [1, 0.75, 0.5, 0]
    it "reads the worse of the breaker and the budget" $
      map
        httpEnvReportValue
        [ report (Just CircuitReportProbing) (Just exhausted),
          report (Just CircuitReportRejecting) (Just exhausted)
        ]
        `shouldBe` [0.5, 0]
    it "reads an env with neither a breaker nor a budget as healthy" $
      httpEnvReportValue (report Nothing Nothing) `shouldBe` 1
    it "reads either half alone" $
      map
        httpEnvReportValue
        [ report Nothing (Just exhausted),
          report (Just CircuitReportRejecting) Nothing
        ]
        `shouldBe` [0.75, 0]

  describe "httpEnvSamples" $ do
    -- No series rather than a one: a service with nothing to report on has no
    -- dependency to report, which is not the same as one that is fine.
    it "reports nothing for a service with no envs" $
      map fst (httpEnvSamples "some_metric" []) `shouldBe` []

    it "reports each env under the labels given beside it" $
      sort
        [ ( Prometheus.unName (Prometheus.name metricId),
            Labels.toList (Prometheus.labels metricId),
            value
          )
        | (metricId, Prometheus.GaugeMetricSample (Prometheus.GaugeSample value)) <-
            httpEnvSamples
              "some_metric"
              [ (Labels.fromList [("breaker", "closed-one")], report (Just CircuitReportClosed) (Just within)),
                (Labels.fromList [("breaker", "exhausted-one")], report (Just CircuitReportClosed) (Just exhausted)),
                (Labels.fromList [("breaker", "open-one")], report (Just CircuitReportRejecting) (Just within))
              ]
        ]
        `shouldBe` [ ("some_metric", [("breaker", "closed-one")], 1),
                     ("some_metric", [("breaker", "exhausted-one")], 0.75),
                     ("some_metric", [("breaker", "open-one")], 0)
                   ]
