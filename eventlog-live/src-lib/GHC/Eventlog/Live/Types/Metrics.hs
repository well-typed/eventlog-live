{-# LANGUAGE OverloadedStrings #-}

{- |
Module      : GHC.Eventlog.Live.Types.Metrics
Description : Representation of metrics.
Stability   : experimental
Portability : portable
-}
module GHC.Eventlog.Live.Types.Metrics (
  -- * Known Metrics
  SomeMetrics (..),
  KnownMetric (..),
  getMetrics,
  getMetricConf,
  isMetricInternal,
  forEachKnownMetric,

  -- ** Monotonicity
  Monotonicity (..),
  SMonotonicity (..),
  KnownMonotonicity (..),

  -- ** Aggregation Temporality
  AggregationTemporality (..),
  SAggregationTemporality (..),
  KnownAggregationTemporality (..),

  -- ** Metric Kind
  MetricKind (..),
  SMetricKind (..),
  KnownMetricKind (..),

  -- ** Metric Unit
  MetricUnit (..),
  SMetricUnit (..),
  KnownMetricUnit (..),
  toUCUM,

  -- ** Metric Type
  SMetricType (..),
  KnownMetricType (..),

  -- * Metric superclass
  IsMetric,
  toMetric,

  -- * Generic metric type
  Metric (..),
  (<+>),
) where

import Control.Exception (assert)
import Data.Aeson (KeyValue (..))
import Data.Aeson.Types (Encoding, KeyValueOmit (..), ToJSON (..), Value (..), pairs)
import Data.Coerce (coerce)
import Data.Default (Default)
import Data.Functor ((<&>))
import Data.Int (Int16, Int32, Int64, Int8)
import Data.Kind (Constraint, Type)
import Data.List (isPrefixOf)
import Data.Proxy (Proxy (..))
import Data.Semigroup qualified as Semigroup
import Data.Text (Text)
import Data.Text qualified as T
import Data.Type.Equality (type (:~:) (Refl))
import Data.Word (Word16, Word32, Word64, Word8)
import GHC.Eventlog.Live.Config
import GHC.Eventlog.Live.Types.Attribute (Attrs)
import GHC.Eventlog.Live.Types.Group (GroupBy (..))
import GHC.Eventlog.Live.Types.Time (TimeUnixNano)
import GHC.Records (HasField (..))
import GHC.TypeLits (KnownSymbol (..), Symbol, sameSymbol, symbolVal)

--------------------------------------------------------------------------------
-- SomeMetrics
--------------------------------------------------------------------------------

type SomeMetrics :: Type
data SomeMetrics
  = forall metric. (KnownMetric metric) => SomeMetrics !(Proxy metric) [Metric (GetMetricType metric)]

instance ToJSON SomeMetrics where
  toJSON :: SomeMetrics -> Value
  toJSON = Object . someMetricsToKV

  toEncoding :: SomeMetrics -> Encoding
  toEncoding = pairs . someMetricsToKV

  omitField :: SomeMetrics -> Bool
  omitField (SomeMetrics _metric metrics) = null metrics

someMetricsToKV :: (KeyValueOmit e kv, Monoid kv) => SomeMetrics -> kv
someMetricsToKV (SomeMetrics (metric :: Proxy metric) metrics) =
  mconcat $
    [ "name" .= symbolVal metric
    , "metrics" .?= coerce @_ @[Metric (KnownMetricTypeWrapper (GetMetricType metric))] metrics
    -- "metrics" is the unique property that identifies this type.
    ]
{-# INLINE someMetricsToKV #-}

--------------------------------------------------------------------------------
-- KnownMetric & Instances
--------------------------------------------------------------------------------

type KnownMetric :: Symbol -> Constraint
class
  ( HasField metric Metrics (Maybe (GetMetricConf metric))
  , IsMetricProcessorConfig (GetMetricConf metric)
  , Show (GetMetricConf metric)
  , Default (GetMetricConf metric)
  , KnownSymbol metric
  , KnownMetricType (GetMetricType metric)
  , KnownMetricKind (GetMetricKind metric)
  , KnownMetricUnit (GetMetricUnit metric)
  ) =>
  KnownMetric metric
  where
  type GetMetricConf metric :: Type
  type GetMetricType metric :: Type
  type GetMetricUnit metric :: MetricUnit
  type GetMetricKind metric :: MetricKind

getMetrics ::
  (KnownMetric metric) =>
  Proxy metric -> SomeMetrics -> Maybe [Metric (GetMetricType metric)]
getMetrics metric (SomeMetrics metric' metrics) =
  sameSymbol metric metric' <&> \Refl -> metrics

{- |
Get the configuration for some `KnownMetric` from the `Metrics` record.
-}
getMetricConf :: forall metric. (KnownMetric metric) => Proxy metric -> Metrics -> Maybe (GetMetricConf metric)
getMetricConf (_metric :: Proxy metric) = getField @metric
{-# INLINE getMetricConf #-}

{- |
Determine whether or not a `KnownMetric` is internal.
-}
isMetricInternal :: forall metric. (KnownMetric metric) => Proxy metric -> Bool
isMetricInternal metric = "internal" `isPrefixOf` symbolVal metric

{- |
Evaluate a function for each known metric.
-}
forEachKnownMetric :: (forall metric. (KnownMetric metric) => Proxy metric -> a) -> [a]
forEachKnownMetric f =
  [ -- NOTE: This should be kept in sync with the list of metrics.
    f (Proxy @"heapAllocated")
  , f (Proxy @"heapSize")
  , f (Proxy @"blocksSize")
  , f (Proxy @"heapLive")
  , f (Proxy @"memCurrent")
  , f (Proxy @"memNeeded")
  , f (Proxy @"memReturned")
  , f (Proxy @"gcCopied")
  , f (Proxy @"gcSlop")
  , f (Proxy @"gcFragmentation")
  , f (Proxy @"heapProfSample")
  , f (Proxy @"capabilityUsage")
  , f (Proxy @"productivity")
  , f (Proxy @"sparksCreated")
  , f (Proxy @"sparksDud")
  , f (Proxy @"sparksOverflowed")
  , f (Proxy @"sparksConverted")
  , f (Proxy @"sparksFizzled")
  , f (Proxy @"sparksGarbageCollected")
  , f (Proxy @"sparksRemaining")
  , f (Proxy @"internalEventCount")
  , f (Proxy @"internalExportedLogs")
  , f (Proxy @"internalRejectedLogs")
  , f (Proxy @"internalExportedMetrics")
  , f (Proxy @"internalRejectedMetrics")
  , f (Proxy @"internalExportedSamples")
  , f (Proxy @"internalRejectedSamples")
  , f (Proxy @"internalExportedSpans")
  , f (Proxy @"internalRejectedSpans")
  ]

-- NOTE: This should be kept in sync with the list of metrics.
--       Specifically, there should be a `KnownMetric` instance for every metric.

instance KnownMetric "heapAllocated" where
  type GetMetricConf "heapAllocated" = HeapAllocatedMetric
  type GetMetricType "heapAllocated" = Word64
  type GetMetricUnit "heapAllocated" = 'Byte
  type GetMetricKind "heapAllocated" = 'Sum 'Cumulative 'Monotonic

instance KnownMetric "heapSize" where
  type GetMetricConf "heapSize" = HeapSizeMetric
  type GetMetricType "heapSize" = Word64
  type GetMetricUnit "heapSize" = 'Byte
  type GetMetricKind "heapSize" = 'Gauge

instance KnownMetric "blocksSize" where
  type GetMetricConf "blocksSize" = BlocksSizeMetric
  type GetMetricType "blocksSize" = Word64
  type GetMetricUnit "blocksSize" = 'Byte
  type GetMetricKind "blocksSize" = 'Gauge

instance KnownMetric "heapLive" where
  type GetMetricConf "heapLive" = HeapLiveMetric
  type GetMetricType "heapLive" = Word64
  type GetMetricUnit "heapLive" = 'Byte
  type GetMetricKind "heapLive" = 'Gauge

instance KnownMetric "memCurrent" where
  type GetMetricConf "memCurrent" = MemCurrentMetric
  type GetMetricType "memCurrent" = Word32
  type GetMetricUnit "memCurrent" = 'MegaBlock
  type GetMetricKind "memCurrent" = 'Gauge

instance KnownMetric "memNeeded" where
  type GetMetricConf "memNeeded" = MemNeededMetric
  type GetMetricType "memNeeded" = Word32
  type GetMetricUnit "memNeeded" = 'MegaBlock
  type GetMetricKind "memNeeded" = 'Gauge

instance KnownMetric "memReturned" where
  type GetMetricConf "memReturned" = MemReturnedMetric
  type GetMetricType "memReturned" = Word32
  type GetMetricUnit "memReturned" = 'MegaBlock
  type GetMetricKind "memReturned" = 'Gauge

instance KnownMetric "gcCopied" where
  type GetMetricConf "gcCopied" = GcCopiedMetric
  type GetMetricType "gcCopied" = Word64
  type GetMetricUnit "gcCopied" = 'Byte
  type GetMetricKind "gcCopied" = 'Gauge

instance KnownMetric "gcSlop" where
  type GetMetricConf "gcSlop" = GcSlopMetric
  type GetMetricType "gcSlop" = Word64
  type GetMetricUnit "gcSlop" = 'Byte
  type GetMetricKind "gcSlop" = 'Gauge

instance KnownMetric "gcFragmentation" where
  type GetMetricConf "gcFragmentation" = GcFragmentationMetric
  type GetMetricType "gcFragmentation" = Word64
  type GetMetricUnit "gcFragmentation" = 'Byte
  type GetMetricKind "gcFragmentation" = 'Gauge

instance KnownMetric "heapProfSample" where
  type GetMetricConf "heapProfSample" = HeapProfSampleMetric
  type GetMetricType "heapProfSample" = Word64
  type GetMetricUnit "heapProfSample" = 'Byte
  type GetMetricKind "heapProfSample" = 'Gauge

instance KnownMetric "capabilityUsage" where
  type GetMetricConf "capabilityUsage" = CapabilityUsageMetric
  type GetMetricType "capabilityUsage" = TimeUnixNano
  type GetMetricUnit "capabilityUsage" = 'NanoSecond
  type GetMetricKind "capabilityUsage" = 'Sum 'Cumulative 'Monotonic

instance KnownMetric "productivity" where
  type GetMetricConf "productivity" = ProductivityMetric
  type GetMetricType "productivity" = Double
  type GetMetricUnit "productivity" = 'Percent
  type GetMetricKind "productivity" = 'Gauge

instance KnownMetric "sparksCreated" where
  type GetMetricConf "sparksCreated" = SparksCreatedMetric
  type GetMetricType "sparksCreated" = Word64
  type GetMetricUnit "sparksCreated" = 'Arbitrary "spark"
  type GetMetricKind "sparksCreated" = 'Sum 'Cumulative 'Monotonic

instance KnownMetric "sparksDud" where
  type GetMetricConf "sparksDud" = SparksDudMetric
  type GetMetricType "sparksDud" = Word64
  type GetMetricUnit "sparksDud" = 'Arbitrary "spark"
  type GetMetricKind "sparksDud" = 'Sum 'Cumulative 'Monotonic

instance KnownMetric "sparksOverflowed" where
  type GetMetricConf "sparksOverflowed" = SparksOverflowedMetric
  type GetMetricType "sparksOverflowed" = Word64
  type GetMetricUnit "sparksOverflowed" = 'Arbitrary "spark"
  type GetMetricKind "sparksOverflowed" = 'Sum 'Cumulative 'Monotonic

instance KnownMetric "sparksConverted" where
  type GetMetricConf "sparksConverted" = SparksConvertedMetric
  type GetMetricType "sparksConverted" = Word64
  type GetMetricUnit "sparksConverted" = 'Arbitrary "spark"
  type GetMetricKind "sparksConverted" = 'Sum 'Cumulative 'Monotonic

instance KnownMetric "sparksFizzled" where
  type GetMetricConf "sparksFizzled" = SparksFizzledMetric
  type GetMetricType "sparksFizzled" = Word64
  type GetMetricUnit "sparksFizzled" = 'Arbitrary "spark"
  type GetMetricKind "sparksFizzled" = 'Sum 'Cumulative 'Monotonic

instance KnownMetric "sparksGarbageCollected" where
  type GetMetricConf "sparksGarbageCollected" = SparksGarbageCollectedMetric
  type GetMetricType "sparksGarbageCollected" = Word64
  type GetMetricUnit "sparksGarbageCollected" = 'Arbitrary "spark"
  type GetMetricKind "sparksGarbageCollected" = 'Sum 'Cumulative 'Monotonic

instance KnownMetric "sparksRemaining" where
  type GetMetricConf "sparksRemaining" = SparksRemainingMetric
  type GetMetricType "sparksRemaining" = Word64
  type GetMetricUnit "sparksRemaining" = 'Arbitrary "spark"
  type GetMetricKind "sparksRemaining" = 'Gauge

instance KnownMetric "internalEventCount" where
  type GetMetricConf "internalEventCount" = InternalEventCountMetric
  type GetMetricType "internalEventCount" = Word
  type GetMetricUnit "internalEventCount" = 'Arbitrary "event"
  type GetMetricKind "internalEventCount" = 'Sum 'Cumulative 'Monotonic

instance KnownMetric "internalExportedLogs" where
  type GetMetricConf "internalExportedLogs" = InternalExportedLogsMetric
  type GetMetricType "internalExportedLogs" = Int64
  type GetMetricUnit "internalExportedLogs" = 'Arbitrary "log"
  type GetMetricKind "internalExportedLogs" = 'Sum 'Cumulative 'Monotonic

instance KnownMetric "internalRejectedLogs" where
  type GetMetricConf "internalRejectedLogs" = InternalRejectedLogsMetric
  type GetMetricType "internalRejectedLogs" = Int64
  type GetMetricUnit "internalRejectedLogs" = 'Arbitrary "log"
  type GetMetricKind "internalRejectedLogs" = 'Sum 'Cumulative 'Monotonic

instance KnownMetric "internalExportedMetrics" where
  type GetMetricConf "internalExportedMetrics" = InternalExportedMetricsMetric
  type GetMetricType "internalExportedMetrics" = Int64
  type GetMetricUnit "internalExportedMetrics" = 'Arbitrary "metric"
  type GetMetricKind "internalExportedMetrics" = 'Sum 'Cumulative 'Monotonic

instance KnownMetric "internalRejectedMetrics" where
  type GetMetricConf "internalRejectedMetrics" = InternalRejectedMetricsMetric
  type GetMetricType "internalRejectedMetrics" = Int64
  type GetMetricUnit "internalRejectedMetrics" = 'Arbitrary "metric"
  type GetMetricKind "internalRejectedMetrics" = 'Sum 'Cumulative 'Monotonic

instance KnownMetric "internalExportedSamples" where
  type GetMetricConf "internalExportedSamples" = InternalExportedSamplesMetric
  type GetMetricType "internalExportedSamples" = Int64
  type GetMetricUnit "internalExportedSamples" = 'Arbitrary "sample"
  type GetMetricKind "internalExportedSamples" = 'Sum 'Cumulative 'Monotonic

instance KnownMetric "internalRejectedSamples" where
  type GetMetricConf "internalRejectedSamples" = InternalRejectedSamplesMetric
  type GetMetricType "internalRejectedSamples" = Int64
  type GetMetricUnit "internalRejectedSamples" = 'Arbitrary "sample"
  type GetMetricKind "internalRejectedSamples" = 'Sum 'Cumulative 'Monotonic

instance KnownMetric "internalExportedSpans" where
  type GetMetricConf "internalExportedSpans" = InternalExportedSpansMetric
  type GetMetricType "internalExportedSpans" = Int64
  type GetMetricUnit "internalExportedSpans" = 'Arbitrary "span"
  type GetMetricKind "internalExportedSpans" = 'Sum 'Cumulative 'Monotonic

instance KnownMetric "internalRejectedSpans" where
  type GetMetricConf "internalRejectedSpans" = InternalRejectedSpansMetric
  type GetMetricType "internalRejectedSpans" = Int64
  type GetMetricUnit "internalRejectedSpans" = 'Arbitrary "span"
  type GetMetricKind "internalRejectedSpans" = 'Sum 'Cumulative 'Monotonic

--------------------------------------------------------------------------------
-- Superclass for metric types
--------------------------------------------------------------------------------

{- |
A metric is any type that has the fields of the generic metric type.
-}
type IsMetric ma a =
  ( HasField "value" ma a
  , HasField "timeUnixNano" ma TimeUnixNano
  , HasField "startTimeUnixNano" ma TimeUnixNano
  , HasField "attrs" ma Attrs
  )

toMetric :: (IsMetric ma a) => ma -> Metric a
toMetric ma =
  Metric
    { value = ma.value
    , timeUnixNano = ma.timeUnixNano
    , startTimeUnixNano = ma.startTimeUnixNano
    , attrs = ma.attrs
    }

--------------------------------------------------------------------------------
-- Generic metric type
--------------------------------------------------------------------------------

{- |
Metrics combine a measurement with a timestamp representing the time of the
measurement, a timestamp representing the earliest possible measurement, and
a list of attributes.
-}
data Metric a = Metric
  { value :: !a
  -- ^ The measurement.
  , timeUnixNano :: !TimeUnixNano
  -- ^ The time at which the measurement was taken.
  , startTimeUnixNano :: !TimeUnixNano
  {- ^ The earliest time at which any measurement could have been taken.
  Usually, this represents the start time of a process.
  -}
  , attrs :: Attrs
  -- ^ A set of attributes.
  }
  deriving (Functor, Foldable, Traversable, Show)

instance (ToJSON a) => ToJSON (Metric a) where
  toJSON :: Metric a -> Value
  toJSON = Object . metricToKV

  toEncoding :: Metric a -> Encoding
  toEncoding = pairs . metricToKV

metricToKV :: (KeyValueOmit e kv, Monoid kv, ToJSON a) => Metric a -> kv
metricToKV m =
  mconcat $
    [ "value" .= m.value
    , "timeUnixNano" .?= m.timeUnixNano
    , "startTimeUnixNano" .?= m.startTimeUnixNano
    , "attrs" .?= m.attrs
    ]
{-# INLINE metricToKV #-}

instance GroupBy (Metric a) where
  type Key (Metric a) = Attrs
  toKey :: Metric a -> Attrs
  toKey = (.attrs)

instance (Semigroup a) => Semigroup (Metric a) where
  (<>) :: Metric a -> Metric a -> Metric a
  x <> y =
    assert (x.attrs == y.attrs) $
      Metric
        { value = x.value <> y.value
        , timeUnixNano = x.timeUnixNano `max` y.timeUnixNano
        , startTimeUnixNano = x.startTimeUnixNano `min` y.startTimeUnixNano
        , attrs = x.attrs
        }

(<+>) :: forall a. (Semigroup (Semigroup.Sum a)) => Metric a -> Metric a -> Metric a
x <+> y = unSum (toSum x <> toSum y)
 where
  toSum = coerce @(Metric a) @(Metric (Semigroup.Sum a))
  unSum = coerce @(Metric (Semigroup.Sum a)) @(Metric a)
{-# INLINE (<+>) #-}

--------------------------------------------------------------------------------
-- Type-Level Information for Metrics
--------------------------------------------------------------------------------

--------------------------------------------------------------------------------
-- Monotonicity

data Monotonicity
  = Monotonic
  | NonMonotonic

data SMonotonicity monotonicity where
  SMonotonic :: SMonotonicity 'Monotonic
  SNonMonotonic :: SMonotonicity 'NonMonotonic

type KnownMonotonicity :: Monotonicity -> Constraint
class KnownMonotonicity monotonicity where
  monotonicitySing :: Proxy monotonicity -> SMonotonicity monotonicity

instance KnownMonotonicity 'Monotonic where
  monotonicitySing _proxy = SMonotonic
  {-# INLINE monotonicitySing #-}

instance KnownMonotonicity 'NonMonotonic where
  monotonicitySing _proxy = SNonMonotonic
  {-# INLINE monotonicitySing #-}

--------------------------------------------------------------------------------
-- AggregationTemporality

data AggregationTemporality
  = Cumulative
  | Delta

data SAggregationTemporality aggregationTemporality where
  SCumulative :: SAggregationTemporality 'Cumulative
  SDelta :: SAggregationTemporality 'Delta

type KnownAggregationTemporality :: AggregationTemporality -> Constraint
class KnownAggregationTemporality aggregationTemporality where
  aggregationTemporalitySing :: Proxy aggregationTemporality -> SAggregationTemporality aggregationTemporality

instance KnownAggregationTemporality 'Cumulative where
  aggregationTemporalitySing _proxy = SCumulative
  {-# INLINE aggregationTemporalitySing #-}

instance KnownAggregationTemporality 'Delta where
  aggregationTemporalitySing _proxy = SDelta
  {-# INLINE aggregationTemporalitySing #-}

--------------------------------------------------------------------------------
-- Metric Point Kinds

data MetricKind
  = Gauge
  | Sum AggregationTemporality Monotonicity

data SMetricKind metricKind where
  SGauge :: SMetricKind 'Gauge
  SSum :: SAggregationTemporality aggregationTemporality -> SMonotonicity monotonicity -> SMetricKind ('Sum aggregationTemporality monotonicity)

type KnownMetricKind :: MetricKind -> Constraint
class KnownMetricKind metricKind where
  metricKindSing :: Proxy metricKind -> SMetricKind metricKind

instance KnownMetricKind 'Gauge where
  metricKindSing _proxy = SGauge
  {-# INLINE metricKindSing #-}

instance (KnownAggregationTemporality aggregationTemporality, KnownMonotonicity monotonicity) => KnownMetricKind ('Sum aggregationTemporality monotonicity) where
  metricKindSing _proxy = SSum (aggregationTemporalitySing (Proxy @aggregationTemporality)) (monotonicitySing (Proxy @monotonicity))
  {-# INLINE metricKindSing #-}

--------------------------------------------------------------------------------
-- Metric Units

data MetricUnit
  = Byte
  | MegaBlock
  | NanoSecond
  | Percent
  | Arbitrary Symbol

data SMetricUnit metricUnit where
  SByte :: SMetricUnit 'Byte
  SMegaBlock :: SMetricUnit 'MegaBlock
  SNanoSecond :: SMetricUnit 'NanoSecond
  SPercent :: SMetricUnit 'Percent
  SArbitrary :: (KnownSymbol unit) => Proxy unit -> SMetricUnit ('Arbitrary unit)

toUCUM :: SMetricUnit metricUnit -> Text
toUCUM SByte = "By"
toUCUM SMegaBlock = "{mblock}"
toUCUM SNanoSecond = "ns"
toUCUM SPercent = "%"
toUCUM (SArbitrary unit) = "{" <> T.pack (symbolVal unit) <> "}"

type KnownMetricUnit :: MetricUnit -> Constraint
class KnownMetricUnit metricUnit where
  metricUnitSing :: Proxy metricUnit -> SMetricUnit metricUnit

instance KnownMetricUnit 'Byte where
  metricUnitSing _proxy = SByte
  {-# INLINE metricUnitSing #-}

instance KnownMetricUnit 'MegaBlock where
  metricUnitSing _proxy = SMegaBlock
  {-# INLINE metricUnitSing #-}

instance KnownMetricUnit 'NanoSecond where
  metricUnitSing _proxy = SNanoSecond
  {-# INLINE metricUnitSing #-}

instance KnownMetricUnit 'Percent where
  metricUnitSing _proxy = SPercent
  {-# INLINE metricUnitSing #-}

instance (KnownSymbol symbol) => KnownMetricUnit ('Arbitrary symbol) where
  metricUnitSing _proxy = SArbitrary Proxy
  {-# INLINE metricUnitSing #-}

--------------------------------------------------------------------------------
-- Metric Types

data SMetricType (a :: Type) where
  SMetricTypeFloat :: SMetricType Float
  SMetricTypeDouble :: SMetricType Double
  SMetricTypeWord :: SMetricType Word
  SMetricTypeWord8 :: SMetricType Word8
  SMetricTypeWord16 :: SMetricType Word16
  SMetricTypeWord32 :: SMetricType Word32
  SMetricTypeWord64 :: SMetricType Word64
  SMetricTypeInt :: SMetricType Int
  SMetricTypeInt8 :: SMetricType Int8
  SMetricTypeInt16 :: SMetricType Int16
  SMetricTypeInt32 :: SMetricType Int32
  SMetricTypeInt64 :: SMetricType Int64

class (Num a) => KnownMetricType a where
  metricTypeSing :: Proxy a -> SMetricType a

instance KnownMetricType Float where
  metricTypeSing :: Proxy Float -> SMetricType Float
  metricTypeSing _proxy = SMetricTypeFloat
  {-# INLINE metricTypeSing #-}

instance KnownMetricType Double where
  metricTypeSing :: Proxy Double -> SMetricType Double
  metricTypeSing _proxy = SMetricTypeDouble
  {-# INLINE metricTypeSing #-}

instance KnownMetricType Word where
  metricTypeSing :: Proxy Word -> SMetricType Word
  metricTypeSing _proxy = SMetricTypeWord
  {-# INLINE metricTypeSing #-}

instance KnownMetricType Word8 where
  metricTypeSing :: Proxy Word8 -> SMetricType Word8
  metricTypeSing _proxy = SMetricTypeWord8
  {-# INLINE metricTypeSing #-}

instance KnownMetricType Word16 where
  metricTypeSing :: Proxy Word16 -> SMetricType Word16
  metricTypeSing _proxy = SMetricTypeWord16
  {-# INLINE metricTypeSing #-}

instance KnownMetricType Word32 where
  metricTypeSing :: Proxy Word32 -> SMetricType Word32
  metricTypeSing _proxy = SMetricTypeWord32
  {-# INLINE metricTypeSing #-}

instance KnownMetricType Word64 where
  metricTypeSing :: Proxy Word64 -> SMetricType Word64
  metricTypeSing _proxy = SMetricTypeWord64
  {-# INLINE metricTypeSing #-}

instance KnownMetricType Int where
  metricTypeSing :: Proxy Int -> SMetricType Int
  metricTypeSing _proxy = SMetricTypeInt
  {-# INLINE metricTypeSing #-}

instance KnownMetricType Int8 where
  metricTypeSing :: Proxy Int8 -> SMetricType Int8
  metricTypeSing _proxy = SMetricTypeInt8
  {-# INLINE metricTypeSing #-}

instance KnownMetricType Int16 where
  metricTypeSing :: Proxy Int16 -> SMetricType Int16
  metricTypeSing _proxy = SMetricTypeInt16
  {-# INLINE metricTypeSing #-}

instance KnownMetricType Int32 where
  metricTypeSing :: Proxy Int32 -> SMetricType Int32
  metricTypeSing _proxy = SMetricTypeInt32
  {-# INLINE metricTypeSing #-}

instance KnownMetricType Int64 where
  metricTypeSing :: Proxy Int64 -> SMetricType Int64
  metricTypeSing _proxy = SMetricTypeInt64
  {-# INLINE metricTypeSing #-}

newtype KnownMetricTypeWrapper a = KnownMetricTypeWrapper {metricValue :: a}

instance (KnownMetricType a) => ToJSON (KnownMetricTypeWrapper a) where
  toJSON :: KnownMetricTypeWrapper a -> Value
  toJSON =
    case metricTypeSing (Proxy @a) of
      SMetricTypeFloat -> toJSON . (.metricValue)
      SMetricTypeDouble -> toJSON . (.metricValue)
      SMetricTypeWord -> toJSON . (.metricValue)
      SMetricTypeWord8 -> toJSON . (.metricValue)
      SMetricTypeWord16 -> toJSON . (.metricValue)
      SMetricTypeWord32 -> toJSON . (.metricValue)
      SMetricTypeWord64 -> toJSON . (.metricValue)
      SMetricTypeInt -> toJSON . (.metricValue)
      SMetricTypeInt8 -> toJSON . (.metricValue)
      SMetricTypeInt16 -> toJSON . (.metricValue)
      SMetricTypeInt32 -> toJSON . (.metricValue)
      SMetricTypeInt64 -> toJSON . (.metricValue)

  toEncoding :: KnownMetricTypeWrapper a -> Encoding
  toEncoding =
    case metricTypeSing (Proxy @a) of
      SMetricTypeFloat -> toEncoding . (.metricValue)
      SMetricTypeDouble -> toEncoding . (.metricValue)
      SMetricTypeWord -> toEncoding . (.metricValue)
      SMetricTypeWord8 -> toEncoding . (.metricValue)
      SMetricTypeWord16 -> toEncoding . (.metricValue)
      SMetricTypeWord32 -> toEncoding . (.metricValue)
      SMetricTypeWord64 -> toEncoding . (.metricValue)
      SMetricTypeInt -> toEncoding . (.metricValue)
      SMetricTypeInt8 -> toEncoding . (.metricValue)
      SMetricTypeInt16 -> toEncoding . (.metricValue)
      SMetricTypeInt32 -> toEncoding . (.metricValue)
      SMetricTypeInt64 -> toEncoding . (.metricValue)
