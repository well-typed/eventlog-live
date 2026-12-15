{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}
{-# OPTIONS_GHC -Wno-orphans #-}

{- |
Module      : GHEventlog.Live.Otlp.Config
Description : The implementation of @eventlog-live@.
Stability   : experimental
Portability : portable
-}
module GHC.Eventlog.Live.Config (
  -- * Configuration type
  Config (..),
  readConfigFile,
  prettyConfig,

  -- ** Processor configuration types
  Processors (..),
  IsProcessorConfig,
  processorEnabled,
  processorDescription,
  processorName,

  -- *** Log processor configuration types
  Logs (..),
  IsLogProcessorConfig,
  shouldProcessLogs,
  ThreadLabelLog (..),
  UserMarkerLog (..),
  UserMessageLog (..),
  InternalLogMessageLog (..),

  -- *** Metric processor configuration types
  Metrics (..),
  IsMetricProcessorConfig,
  shouldProcessMetrics,
  HeapAllocatedMetric (..),
  BlocksSizeMetric (..),
  HeapSizeMetric (..),
  HeapLiveMetric (..),
  MemCurrentMetric (..),
  MemNeededMetric (..),
  MemReturnedMetric (..),
  GcCopiedMetric (..),
  GcSlopMetric (..),
  GcFragmentationMetric (..),
  HeapProfSampleMetric (..),
  CapabilityUsageMetric (..),
  ProductivityMetric (..),
  SparksCreatedMetric (..),
  SparksDudMetric (..),
  SparksOverflowedMetric (..),
  SparksConvertedMetric (..),
  SparksFizzledMetric (..),
  SparksGarbageCollectedMetric (..),
  SparksRemainingMetric (..),
  InternalEventCountMetric (..),
  InternalExportedLogsMetric (..),
  InternalRejectedLogsMetric (..),
  InternalExportedMetricsMetric (..),
  InternalRejectedMetricsMetric (..),
  InternalExportedSamplesMetric (..),
  InternalRejectedSamplesMetric (..),
  InternalExportedSpansMetric (..),
  InternalRejectedSpansMetric (..),

  -- *** Trace processor configuration types
  Traces (..),
  IsTraceProcessorConfig,
  shouldProcessTraces,
  CapabilityUsageSpan (..),
  ThreadStateSpan (..),

  -- *** Profiler processor configuration types
  Profiles (..),
  IsProfileProcessorConfig,
  shouldProcessProfiles,
  CallStackProfile (..),
  CostCentreStackProfile (..),

  -- ** Property types

  -- *** Aggregation strategy
  AggregationStrategy (..),
  toAggregationBatches,
  processorAggregationStrategy,
  processorAggregationBatches,
  maximumAggregationBatches,

  -- *** Tick interval
  toTickIntervalMicro,
  toTicks,

  -- * Default configuration file
  defaultConfigByteString,
  defaultConfigString,
  defaultConfigJSONSchemaByteString,
  defaultConfigJSONSchemaString,
) where

import Control.Exception (assert)
import Control.Monad ((<=<))
import Control.Monad.IO.Class (MonadIO (..))
import Data.ByteString qualified as BS
import Data.Default (Default (..))
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (catMaybes, fromMaybe, mapMaybe)
import Data.Monoid (Any (..))
import Data.Semigroup (Semigroup (..))
import Data.Text (Text)
import GHC.Eventlog.Live.Config.Default (defaultConfig, getDefault)
import GHC.Eventlog.Live.Config.Default.Raw
import GHC.Eventlog.Live.Config.Types
import GHC.Records (HasField (..))
import GHC.Stack.Types (HasCallStack)
import Yamlet qualified as Yaml

{- |
Read a `Config` from a configuration file.
-}
readConfigFile ::
  FilePath ->
  IO (Either String Config)
readConfigFile filePath =
  readConfig =<< liftIO (BS.readFile filePath)
 where
  readConfig ::
    BS.ByteString ->
    IO (Either String Config)
  readConfig fileContents = do
    case Yaml.decode fileContents of
      Left errors -> do
        pure . Left . unlines . fmap (Yaml.prettyError filePath) . NonEmpty.toList $ errors
      Right config ->
        pure $ Right config

{- |
Pretty-print a `Config` to YAML.
-}
prettyConfig :: Config -> Text
prettyConfig = Yaml.encodeText

-------------------------------------------------------------------------------
-- Default Instances
-------------------------------------------------------------------------------

instance Default Config where
  def :: Config
  def = defaultConfig

instance Default Processors where
  def :: Processors
  def = $(getDefault @'["processors"] defaultConfig)

instance Default Logs where
  def :: Logs
  def = $(getDefault @'["processors", "logs"] defaultConfig)

instance Default Metrics where
  def :: Metrics
  def = $(getDefault @'["processors", "metrics"] defaultConfig)

instance Default Traces where
  def :: Traces
  def = $(getDefault @'["processors", "traces"] defaultConfig)

instance Default Profiles where
  def :: Profiles
  def = $(getDefault @'["processors", "profiles"] defaultConfig)

-- NOTE: This should be kept in sync with the list of logs.
--       Specifically, there should be a `Default` instance for every log.

instance Default ThreadLabelLog where
  def :: ThreadLabelLog
  def = $(getDefault @'["processors", "logs", "threadLabel"] defaultConfig)

instance Default UserMarkerLog where
  def :: UserMarkerLog
  def = $(getDefault @'["processors", "logs", "userMarker"] defaultConfig)

instance Default UserMessageLog where
  def :: UserMessageLog
  def = $(getDefault @'["processors", "logs", "userMessage"] defaultConfig)

instance Default InternalLogMessageLog where
  def :: InternalLogMessageLog
  def = $(getDefault @'["processors", "logs", "internalLogMessage"] defaultConfig)

-- NOTE: This should be kept in sync with the list of metrics.
--       Specifically, there should be a `Default` instance for every metric.

instance Default HeapAllocatedMetric where
  def :: HeapAllocatedMetric
  def = $(getDefault @'["processors", "metrics", "heapAllocated"] defaultConfig)

instance Default BlocksSizeMetric where
  def :: BlocksSizeMetric
  def = $(getDefault @'["processors", "metrics", "blocksSize"] defaultConfig)

instance Default HeapSizeMetric where
  def :: HeapSizeMetric
  def = $(getDefault @'["processors", "metrics", "heapSize"] defaultConfig)

instance Default HeapLiveMetric where
  def :: HeapLiveMetric
  def = $(getDefault @'["processors", "metrics", "heapLive"] defaultConfig)

instance Default MemCurrentMetric where
  def :: MemCurrentMetric
  def = $(getDefault @'["processors", "metrics", "memCurrent"] defaultConfig)

instance Default MemNeededMetric where
  def :: MemNeededMetric
  def = $(getDefault @'["processors", "metrics", "memNeeded"] defaultConfig)

instance Default MemReturnedMetric where
  def :: MemReturnedMetric
  def = $(getDefault @'["processors", "metrics", "memReturned"] defaultConfig)

instance Default GcCopiedMetric where
  def :: GcCopiedMetric
  def = $(getDefault @'["processors", "metrics", "gcCopied"] defaultConfig)

instance Default GcSlopMetric where
  def :: GcSlopMetric
  def = $(getDefault @'["processors", "metrics", "gcSlop"] defaultConfig)

instance Default GcFragmentationMetric where
  def :: GcFragmentationMetric
  def = $(getDefault @'["processors", "metrics", "gcFragmentation"] defaultConfig)

instance Default HeapProfSampleMetric where
  def :: HeapProfSampleMetric
  def = $(getDefault @'["processors", "metrics", "heapProfSample"] defaultConfig)

instance Default CapabilityUsageMetric where
  def :: CapabilityUsageMetric
  def = $(getDefault @'["processors", "metrics", "capabilityUsage"] defaultConfig)

instance Default ProductivityMetric where
  def :: ProductivityMetric
  def = $(getDefault @'["processors", "metrics", "productivity"] defaultConfig)

instance Default SparksCreatedMetric where
  def :: SparksCreatedMetric
  def = $(getDefault @'["processors", "metrics", "sparksCreated"] defaultConfig)

instance Default SparksDudMetric where
  def :: SparksDudMetric
  def = $(getDefault @'["processors", "metrics", "sparksDud"] defaultConfig)

instance Default SparksOverflowedMetric where
  def :: SparksOverflowedMetric
  def = $(getDefault @'["processors", "metrics", "sparksOverflowed"] defaultConfig)

instance Default SparksConvertedMetric where
  def :: SparksConvertedMetric
  def = $(getDefault @'["processors", "metrics", "sparksConverted"] defaultConfig)

instance Default SparksFizzledMetric where
  def :: SparksFizzledMetric
  def = $(getDefault @'["processors", "metrics", "sparksFizzled"] defaultConfig)

instance Default SparksGarbageCollectedMetric where
  def :: SparksGarbageCollectedMetric
  def = $(getDefault @'["processors", "metrics", "sparksGarbageCollected"] defaultConfig)

instance Default SparksRemainingMetric where
  def :: SparksRemainingMetric
  def = $(getDefault @'["processors", "metrics", "sparksRemaining"] defaultConfig)

instance Default InternalEventCountMetric where
  def :: InternalEventCountMetric
  def = $(getDefault @'["processors", "metrics", "internalEventCount"] defaultConfig)

instance Default InternalExportedLogsMetric where
  def :: InternalExportedLogsMetric
  def = $(getDefault @'["processors", "metrics", "internalExportedLogs"] defaultConfig)

instance Default InternalRejectedLogsMetric where
  def :: InternalRejectedLogsMetric
  def = $(getDefault @'["processors", "metrics", "internalRejectedLogs"] defaultConfig)

instance Default InternalExportedMetricsMetric where
  def :: InternalExportedMetricsMetric
  def = $(getDefault @'["processors", "metrics", "internalExportedMetrics"] defaultConfig)

instance Default InternalRejectedMetricsMetric where
  def :: InternalRejectedMetricsMetric
  def = $(getDefault @'["processors", "metrics", "internalRejectedMetrics"] defaultConfig)

instance Default InternalExportedSamplesMetric where
  def :: InternalExportedSamplesMetric
  def = $(getDefault @'["processors", "metrics", "internalExportedSamples"] defaultConfig)

instance Default InternalRejectedSamplesMetric where
  def :: InternalRejectedSamplesMetric
  def = $(getDefault @'["processors", "metrics", "internalRejectedSamples"] defaultConfig)

instance Default InternalExportedSpansMetric where
  def :: InternalExportedSpansMetric
  def = $(getDefault @'["processors", "metrics", "internalExportedSpans"] defaultConfig)

instance Default InternalRejectedSpansMetric where
  def :: InternalRejectedSpansMetric
  def = $(getDefault @'["processors", "metrics", "internalRejectedSpans"] defaultConfig)

-- NOTE: This should be kept in sync with the list of traces.
--       Specifically, there should be a `Default` instance for every trace.

instance Default CapabilityUsageSpan where
  def :: CapabilityUsageSpan
  def = $(getDefault @'["processors", "traces", "capabilityUsage"] defaultConfig)

instance Default ThreadStateSpan where
  def :: ThreadStateSpan
  def = $(getDefault @'["processors", "traces", "threadState"] defaultConfig)

-- NOTE: This should be kept in sync with the list of profiles.
--       Specifically, there should be a `Default` instance for every profile.

instance Default CallStackProfile where
  def :: CallStackProfile
  def = $(getDefault @'["processors", "profiles", "callStackProfile"] defaultConfig)

instance Default CostCentreStackProfile where
  def :: CostCentreStackProfile
  def = $(getDefault @'["processors", "profiles", "costCentreStackProfile"] defaultConfig)

-------------------------------------------------------------------------------
-- Accessors
-------------------------------------------------------------------------------

{- |
Get the user-specified processor configuration.
-}
userProcessorConfig ::
  (Processors -> Maybe processorGroup) ->
  (processorGroup -> Maybe processorConfig) ->
  Config ->
  Maybe processorConfig
userProcessorConfig group processor config =
  processor =<< group =<< config.processors

{- |
Get whether or not a processor is enabled.
-}
processorEnabled ::
  (HasField "enabled" processorConfig (Maybe Bool)) =>
  (Processors -> Maybe processorGroup) ->
  (processorGroup -> Maybe processorConfig) ->
  Config ->
  Bool
processorEnabled group processor =
  isEnabled . userProcessorConfig group processor

{- |
Get the description corresponding to a processor.
-}
processorDescription ::
  forall a b.
  (Default b, HasField "description" b (Maybe Text)) =>
  (Processors -> Maybe a) ->
  (a -> Maybe b) ->
  Config ->
  Maybe Text
processorDescription group processor =
  (.description) . fromMaybe (def :: b) . userProcessorConfig group processor

{- |
Get the name corresponding to a processor.
-}
processorName ::
  forall a b.
  (HasCallStack, Show b, Default b, HasField "name" b (Maybe Text)) =>
  (Processors -> Maybe a) ->
  (a -> Maybe b) ->
  Config ->
  Text
processorName group processor =
  fromMaybe defaultName . ((.name) <=< userProcessorConfig group processor)
 where
  defaultName = fromMaybe (error errMsg) config.name
   where
    config = def :: b
    errMsg = "The default configuration has no name: " <> show config

--------------------------------------------------------------------------------
-- Aggregation Strategy

{- |
Get the aggregation strategy corresponding to a metric processor.
-}
processorAggregationStrategy ::
  (Default b, HasField "aggregate" b (Maybe AggregationStrategy)) =>
  (Processors -> Maybe a) ->
  (a -> Maybe b) ->
  Config ->
  Maybe AggregationStrategy
processorAggregationStrategy group field =
  (.aggregate) . fromMaybe def . userProcessorConfig group field

{- |
Convert an `AggregationStrategy` to a number of batches.

__Precondition:__
If the aggregation strategy is defined in seconds,
then the tick interval should divide this duration.
-}
toAggregationBatches ::
  -- | The tick interval in microseconds.
  Int ->
  -- | The number of /ticks/ per eventlog flush.
  Int ->
  -- | The aggregation strategy.
  Maybe AggregationStrategy ->
  Int
toAggregationBatches tickIntervalMicro ticksPerFlush = \case
  -- If the setting is '60s' this means 60 seconds.
  Just (AggregationStrategyDuration DurationBySeconds{..}) -> toMicro seconds `div` tickIntervalMicro
  -- If the setting is '60x' this means 60 times the /eventlog flush interval/, not the interal tick interval.
  Just (AggregationStrategyDuration DurationByBatches{..}) -> batches * ticksPerFlush
  -- If the setting is 'true' this means '1x', i.e., /eventlog flush interval/.
  Just AggregationStrategyBool{..} | isOn -> ticksPerFlush
  -- If the setting is absent or 'false' this means /do not aggregate/.
  Nothing -> 0
  Just AggregationStrategyBool{..} -> assert (not isOn) 0

{- |
Get the aggregation strategy corresponding to a metric processor.
-}
processorAggregationBatches ::
  (Default b, HasField "aggregate" b (Maybe AggregationStrategy)) =>
  -- | The tick interval in microseconds.
  Int ->
  -- | The number of /ticks/ per eventlog flush.
  Int ->
  -- | The accessor for the sub-group of processors.
  (Processors -> Maybe a) ->
  -- | The accessor for the individual processor.
  (a -> Maybe b) ->
  -- | The configuration.
  Config ->
  Int
processorAggregationBatches tickIntervalMicro ticksPerFlush group field config =
  toAggregationBatches tickIntervalMicro ticksPerFlush $
    processorAggregationStrategy group field config

{- |
Get all aggregation strategies.

TODO: Differentiate between internal and external metrics.
-}
allAggregationStrategies ::
  -- | The configuration.
  Config ->
  [AggregationStrategy]
allAggregationStrategies =
  catMaybes . with (.processors) (with (.metrics) (forEachMetricProcessor ((.aggregate) =<<)))

{- |
Get the largest aggregation strategy in batches.
-}
maximumAggregationBatches ::
  -- | The tick interval in microseconds.
  Int ->
  -- | The number of /ticks/ per eventlog flush.
  Int ->
  -- | The configuration.
  Config ->
  Int
maximumAggregationBatches tickIntervalMicro ticksPerFlush config =
  maximum . fmap (toAggregationBatches tickIntervalMicro ticksPerFlush . Just) $
    allAggregationStrategies config

-------------------------------------------------------------------------------
-- Batch Interval

{- |
Get the tick interval in microseconds such that all user-specified intervals can be respected.
-}
toTickIntervalMicro ::
  -- | The @--eventlog-flush-interval@.
  Double ->
  -- | The configuration.
  Config ->
  Int
toTickIntervalMicro eventlogFlushIntervalS config =
  (.getGCD) (sconcat (GCD <$> (eventlogFlushIntervalMicro :| aggregationIntervalsMicro)))
 where
  -- TODO: Check if any intervals round to 0ms.
  eventlogFlushIntervalMicro = toMicro eventlogFlushIntervalS
  aggregationIntervalsMicro = mapMaybe (fmap toMicro . toAggregationSeconds) (allAggregationStrategies config)

{- |
Get the number of /ticks/ per the given interval.

__Precondition:__ The tick interval divides the relevant interval.
-}
toTicks ::
  -- | The tick interval in microseconds.
  Int ->
  -- | The interval in seconds.
  Double ->
  Int
toTicks tickIntervalMicro intervalS =
  toMicro intervalS `div` tickIntervalMicro

-------------------------------------------------------------------------------
-- Exporters
-------------------------------------------------------------------------------

shouldProcessLogs :: Config -> Bool
shouldProcessLogs =
  getAny
    . with
      (.processors)
      ( with
          (.logs)
          (mconcat . forEachLogProcessor (Any . isEnabled))
      )

shouldProcessMetrics :: Config -> Bool
shouldProcessMetrics =
  getAny
    . with
      (.processors)
      ( with
          (.metrics)
          (mconcat . forEachMetricProcessor (Any . isEnabled))
      )

shouldProcessTraces :: Config -> Bool
shouldProcessTraces =
  getAny
    . with
      (.processors)
      ( with
          (.traces)
          (mconcat . forEachTraceProcessor (Any . isEnabled))
      )

shouldProcessProfiles :: Config -> Bool
shouldProcessProfiles =
  getAny
    . with
      (.processors)
      ( with
          (.profiles)
          (mconcat . forEachProfileProcessor (Any . isEnabled))
      )

-------------------------------------------------------------------------------
-- Functors for processor configurations
-------------------------------------------------------------------------------

{- |
Apply a function to each processor.
-}
forEachProcessor ::
  ( forall processorConfig.
    (IsProcessorConfig processorConfig) =>
    Maybe processorConfig -> a
  ) ->
  Processors ->
  [a]
forEachProcessor f processors =
  concatMap (fromMaybe []) $
    [ forEachLogProcessor f <$> processors.logs
    , forEachMetricProcessor f <$> processors.metrics
    , forEachTraceProcessor f <$> processors.traces
    , forEachProfileProcessor f <$> processors.profiles
    ]

{- |
Apply a function to each metric processor.
-}
forEachLogProcessor ::
  ( forall traceProcessorConfig.
    (IsLogProcessorConfig traceProcessorConfig) =>
    Maybe traceProcessorConfig -> a
  ) ->
  Logs ->
  [a]
forEachLogProcessor f logs =
  [ -- NOTE: This should be kept in sync with the list of logs.
    f logs.threadLabel
  , f logs.userMarker
  , f logs.userMessage
  , f logs.internalLogMessage
  ]

{- |
Apply a function to each metric processor.
-}
forEachMetricProcessor ::
  ( forall metricProcessorConfig.
    (IsMetricProcessorConfig metricProcessorConfig) =>
    Maybe metricProcessorConfig -> a
  ) ->
  Metrics ->
  [a]
forEachMetricProcessor f metrics =
  [ -- NOTE: This should be kept in sync with the list of metrics.
    f metrics.heapAllocated
  , f metrics.blocksSize
  , f metrics.heapSize
  , f metrics.heapLive
  , f metrics.memCurrent
  , f metrics.memNeeded
  , f metrics.memReturned
  , f metrics.gcCopied
  , f metrics.gcSlop
  , f metrics.gcFragmentation
  , f metrics.heapProfSample
  , f metrics.capabilityUsage
  , f metrics.productivity
  , f metrics.sparksCreated
  , f metrics.sparksDud
  , f metrics.sparksOverflowed
  , f metrics.sparksConverted
  , f metrics.sparksFizzled
  , f metrics.sparksGarbageCollected
  , f metrics.sparksRemaining
  , f metrics.internalEventCount
  , f metrics.internalExportedLogs
  , f metrics.internalRejectedLogs
  , f metrics.internalExportedMetrics
  , f metrics.internalRejectedMetrics
  , f metrics.internalExportedSamples
  , f metrics.internalRejectedSamples
  , f metrics.internalExportedSpans
  , f metrics.internalRejectedSpans
  ]

{- |
Apply a function to each metric processor.
-}
forEachTraceProcessor ::
  ( forall traceProcessorConfig.
    (IsTraceProcessorConfig traceProcessorConfig) =>
    Maybe traceProcessorConfig -> a
  ) ->
  Traces ->
  [a]
forEachTraceProcessor f traces =
  [ -- NOTE: This should be kept in sync with the list of traces.
    f traces.capabilityUsage
  , f traces.threadState
  ]

{- |
Apply a function to each metric processor.
-}
forEachProfileProcessor ::
  ( forall profileProcessorConfig.
    (IsProfileProcessorConfig profileProcessorConfig) =>
    Maybe profileProcessorConfig -> a
  ) ->
  Profiles ->
  [a]
forEachProfileProcessor f profiles =
  [ -- NOTE: This should be kept in sync with the list of profiles.
    f profiles.callStackProfile
  , f profiles.costCentreStackProfile
  ]

-------------------------------------------------------------------------------
-- Internal Helpers
-------------------------------------------------------------------------------

{- |
Internal helper.
-}
with :: (Foldable f, Monoid r) => (s -> f t) -> (t -> r) -> s -> r
with = flip ((.) . foldMap)

{- |
Internal helper.

Convert seconds to milliseconds.
-}
toMicro :: Double -> Int
toMicro seconds = round (seconds * 1_000_000)

{- |
Internal helper.
Wrapper that provides a `Semigroup` instance for `gcd`.
-}
newtype GCD a = GCD {getGCD :: a}

instance (Integral a) => Semigroup (GCD a) where
  (<>) :: GCD a -> GCD a -> GCD a
  x <> y = GCD{getGCD = x.getGCD `gcd` y.getGCD}
