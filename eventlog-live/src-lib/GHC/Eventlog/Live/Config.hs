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

  -- ** Receiver configuration types
  Receivers (..),
  getEventlogFlushIntervalLeniency,

  -- ** Processor configuration types
  Processors (..),
  IsProcessorConfig,
  getDescription,
  getName,
  getAggregationStrategy,
  getEnabled,

  -- *** Log processor configuration types
  Logs (..),
  IsLogProcessorConfig,
  ThreadLabelLog (..),
  UserMarkerLog (..),
  UserMessageLog (..),
  InternalLogMessageLog (..),

  -- *** Metric processor configuration types
  Metrics (..),
  IsMetricProcessorConfig,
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
  CapabilityUsageSpan (..),
  ThreadStateSpan (..),

  -- *** Profiler processor configuration types
  Profiles (..),
  IsProfileProcessorConfig,
  CallStackProfile (..),
  CostCentreStackProfile (..),

  -- * Configuration value types
  Duration (..),
  toDurationTicks,
  AggregationStrategy (..),
  toAggregationMicro,
  toAggregationTicks,

  -- * Raw configuration file and schema
  defaultConfigByteString,
  defaultConfigJSONSchemaByteString,
) where

import Control.Monad ((<=<))
import Control.Monad.IO.Class (MonadIO (..))
import Data.ByteString qualified as BS
import Data.Default (Default (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (fromMaybe)
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import GHC.Eventlog.Live.Config.Default (defaultConfig, getDefault)
import GHC.Eventlog.Live.Config.Default.Raw (defaultConfigByteString, defaultConfigJSONSchemaByteString)
import GHC.Eventlog.Live.Config.Types
import GHC.Records (HasField (..))
import GHC.Stack.Types (HasCallStack)
import GHC.TypeLits (KnownSymbol, symbolVal)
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

instance Default Receivers where
  def :: Receivers
  def = $(getDefault @'["receivers"] defaultConfig)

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
Get a processor's configuration.
-}
getConfig ::
  ( HasField group Processors (Maybe processorGroup)
  , HasField processor processorGroup (Maybe processorConfig)
  ) =>
  Proxy group ->
  Proxy processor ->
  Config ->
  Maybe processorConfig
getConfig (_group :: Proxy group) (_processor :: Proxy processor) config =
  getField @processor =<< getField @group =<< config.processors

{- |
Get the eventlog flush interval leniency multiplier.
-}
getEventlogFlushIntervalLeniency :: Config -> Double
getEventlogFlushIntervalLeniency config =
  fromMaybe defEventlogFlushIntervalLeniency $!
    (.eventlogFlushIntervalLeniency) =<< config.receivers
 where
  defEventlogFlushIntervalLeniency :: Double
  defEventlogFlushIntervalLeniency = $(getDefault @'["receivers", "eventlogFlushIntervalLeniency"] defaultConfig)

{- |
Get whether or not a processor is enabled.

If the "enabled" field is omitted, the processor is enabled.
If the processor configuration is omitted entirely, the processor is disabled.
-}
getEnabled ::
  ( HasField "enabled" processorConfig (Maybe Bool)
  , HasField group Processors (Maybe processorGroup)
  , HasField processor processorGroup (Maybe processorConfig)
  ) =>
  Proxy group ->
  Proxy processor ->
  Config ->
  Bool
getEnabled group processor =
  maybe False (fromMaybe True . (.enabled))
    . getConfig group processor

{- |
Get a processor's description.
-}
getDescription ::
  forall group processorGroup processor processorConfig.
  ( Default processorConfig
  , HasField "description" processorConfig (Maybe Text)
  , HasField group Processors (Maybe processorGroup)
  , HasField processor processorGroup (Maybe processorConfig)
  ) =>
  Proxy group ->
  Proxy processor ->
  Config ->
  Maybe Text
getDescription group processor =
  (.description) . fromMaybe (def :: processorConfig) . getConfig group processor

{- |
Get a processor's name.
-}
getName ::
  forall group processorGroup processor processorConfig.
  ( HasCallStack
  , Show processorConfig
  , Default processorConfig
  , HasField "name" processorConfig (Maybe Text)
  , HasField group Processors (Maybe processorGroup)
  , HasField processor processorGroup (Maybe processorConfig)
  ) =>
  Proxy group ->
  Proxy processor ->
  Config ->
  Text
getName group processor =
  fromMaybe (getDefaultField (Proxy @processorConfig) (Proxy @"name"))
    . ((.name) <=< getConfig group processor)

{- |
Get a processor's aggregation strategy.
-}
getAggregationStrategy ::
  ( Default processorConfig
  , HasField "aggregate" processorConfig (Maybe AggregationStrategy)
  , HasField group Processors (Maybe processorGroup)
  , HasField processor processorGroup (Maybe processorConfig)
  ) =>
  Proxy group ->
  Proxy processor ->
  Config ->
  Maybe AggregationStrategy
getAggregationStrategy group field =
  (.aggregate) . fromMaybe def . getConfig group field

{- |
Get the default value for a processor configuration option.
-}
getDefaultField ::
  forall processorConfig field r.
  ( HasCallStack
  , KnownSymbol field
  , Show processorConfig
  , Default processorConfig
  , HasField field processorConfig (Maybe r)
  ) =>
  Proxy processorConfig ->
  Proxy field ->
  r
getDefaultField (_processorConfig :: Proxy processorConfig) (field :: Proxy field) =
  fromMaybe (error noDefault) (getField @field defConfig)
 where
  defConfig = def :: processorConfig
  noDefault = "The default configuration has no " <> symbolVal field <> ": " <> show defConfig
{-# INLINE getDefaultField #-}
