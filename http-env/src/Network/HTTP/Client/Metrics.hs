{-# LANGUAGE LambdaCase #-}

-- | How the calls to a service's dependencies are going, for Prometheus.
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

-- | The worse of what the breaker and the budget say, from 0 to 1 (healthy).
-- Probing ranks below an exhausted budget, because under probing every call but
-- the probe fails fast.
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

-- | One gauge per report, under the given name and its labels.
-- The label sets must be distinct, or two envs collapse into one series.
httpEnvSamples :: Name -> [(Labels, HttpEnvReport)] -> [(MetricId, MetricSample)]
httpEnvSamples metricName =
  map $ \(reportLabels, report) ->
    ( MetricId metricName reportLabels,
      GaugeMetricSample (GaugeSample (httpEnvReportValue report))
    )
