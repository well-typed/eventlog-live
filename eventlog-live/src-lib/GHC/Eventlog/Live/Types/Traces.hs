{-# LANGUAGE OverloadedStrings #-}

{- |
Module      : GHC.Eventlog.Live.Types.Traces
Description : Representation for traces.
Stability   : experimental
Portability : portable
-}
module GHC.Eventlog.Live.Types.Traces (
  -- * Known Spans
  SomeSpans (..),
  KnownTrace (..),
  getTraceConf,
  forEachKnownTrace,

  -- * Span superclass
  IsSpan,
  duration,

  -- * Generic span type
  Span (..),
  asSpan,
  toSpan,
  ToSpanState,
  initToSpanState,
) where

import Control.Monad.IO.Class (MonadIO (..))
import Control.Monad.Trans.State.Strict (State, runState, state)
import Data.Aeson.Types (Encoding, KeyValue (..), KeyValueOmit (..), ToJSON (..), Value (..), pairs)
import Data.Base64.Types qualified as B64
import Data.ByteString (ByteString)
import Data.ByteString.Base64 qualified as B64B
import Data.Default (Default)
import Data.HashMap.Strict (HashMap)
import Data.HashMap.Strict qualified as HM
import Data.Hashable (Hashable)
import Data.Kind (Constraint, Type)
import Data.Machine (ProcessT, await, construct, yield)
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import GHC.Eventlog.Live.Config (CapabilityUsageSpan (..), IsTraceProcessorConfig, ThreadStateSpan (..), Traces (..))
import GHC.Eventlog.Live.Types.Attribute (Attrs)
import GHC.Eventlog.Live.Types.Time (TimeUnixNano)
import GHC.Records (HasField (..))
import GHC.TypeLits (KnownSymbol, Symbol, symbolVal)
import System.Random (StdGen, initStdGen)
import System.Random.Compat (uniformByteString)

--------------------------------------------------------------------------------
-- SomeSpans
--------------------------------------------------------------------------------

type SomeSpans :: Type
data SomeSpans
  = forall trace. (KnownTrace trace) => SomeSpans !(Proxy trace) [Span]

instance ToJSON SomeSpans where
  toJSON :: SomeSpans -> Value
  toJSON = Object . someSpansToKV

  toEncoding :: SomeSpans -> Encoding
  toEncoding = pairs . someSpansToKV

  omitField :: SomeSpans -> Bool
  omitField (SomeSpans _trace spans) = null spans

someSpansToKV :: (KeyValueOmit e kv, Monoid kv) => SomeSpans -> kv
someSpansToKV (SomeSpans (trace :: Proxy trace) spans) =
  mconcat $
    [ "name" .= symbolVal trace
    , "spans" .?= spans
    -- "spans" is the unique property that identifies this type.
    ]
{-# INLINE someSpansToKV #-}

-------------------------------------------------------------------------------
-- KnownTrace & Instances
-------------------------------------------------------------------------------

type KnownTrace :: Symbol -> Constraint
class
  ( HasField trace Traces (Maybe (GetTraceConf trace))
  , IsTraceProcessorConfig (GetTraceConf trace)
  , Show (GetTraceConf trace)
  , Default (GetTraceConf trace)
  , KnownSymbol trace
  ) =>
  KnownTrace trace
  where
  type GetTraceConf trace :: Type

{- |
Get the configuration for some `KnownTrace` from the `Traces` record.
-}
getTraceConf :: forall trace. (KnownTrace trace) => Proxy trace -> Traces -> Maybe (GetTraceConf trace)
getTraceConf (_trace :: Proxy trace) = getField @trace
{-# INLINE getTraceConf #-}

{- |
Evaluate a function for each known trace.
-}
forEachKnownTrace :: (forall trace. (KnownTrace trace) => Proxy trace -> a) -> [a]
forEachKnownTrace f =
  [ -- NOTE: This should be kept in sync with the list of traces.
    f (Proxy @"capabilityUsage")
  , f (Proxy @"threadState")
  ]

-- NOTE: This should be kept in sync with the list of traces.
--       Specifically, there should be a `KnownTrace` instance for every trace.

instance KnownTrace "capabilityUsage" where
  type GetTraceConf "capabilityUsage" = CapabilityUsageSpan

instance KnownTrace "threadState" where
  type GetTraceConf "threadState" = ThreadStateSpan

--------------------------------------------------------------------------------
-- Superclass for span types
--------------------------------------------------------------------------------

{- |
A span is any type with a start and end time.
-}
type IsSpan s k =
  ( HasField "traceId" s k
  , HasField "startTimeUnixNano" s TimeUnixNano
  , HasField "endTimeUnixNano" s TimeUnixNano
  , HasField "attrs" s Attrs
  , Hashable k
  )

{- |
Determine the duration of a span.
-}
duration ::
  ( HasField "startTimeUnixNano" s TimeUnixNano
  , HasField "endTimeUnixNano" s TimeUnixNano
  ) =>
  s -> TimeUnixNano
duration s
  | s.startTimeUnixNano < s.endTimeUnixNano = s.endTimeUnixNano - s.startTimeUnixNano
  | otherwise = 0
{-# INLINEABLE duration #-}

--------------------------------------------------------------------------------
-- Generic span type
--------------------------------------------------------------------------------

-- TODO:
-- The current `Span` type only supports a small subset of OpenTelemetry's
-- specification for spans, e.g., it doesn't support parent spans, links,
-- or events, doesn't support span kinds, and doesn't support status codes.

data Span = Span
  { traceId :: !ByteString
  , spanId :: !ByteString
  , startTimeUnixNano :: !TimeUnixNano
  , endTimeUnixNano :: !TimeUnixNano
  , attrs :: Attrs
  }

instance HasField "traceIdBase64" Span Text where
  getField :: Span -> Text
  getField = B64.extractBase64 . B64B.encodeBase64 . (.traceId)

instance HasField "spanIdBase64" Span Text where
  getField :: Span -> Text
  getField = B64.extractBase64 . B64B.encodeBase64 . (.spanId)

instance ToJSON Span where
  toJSON :: Span -> Value
  toJSON = Object . spanToKV

  toEncoding :: Span -> Encoding
  toEncoding = pairs . spanToKV

spanToKV :: (KeyValueOmit e kv, Monoid kv) => Span -> kv
spanToKV s =
  mconcat $
    [ "traceId" .= s.traceIdBase64
    , "spanId" .= s.spanIdBase64
    , "startTimeUnixNano" .= s.startTimeUnixNano
    , "endTimeUnixNano" .= s.endTimeUnixNano
    , "attrs" .?= s.attrs
    ]
{-# INLINE spanToKV #-}

data ToSpanState k = ToSpanState
  { traceIdMap :: !(HashMap k ByteString)
  , stdGen :: !StdGen
  }

initToSpanState :: StdGen -> ToSpanState k
initToSpanState stdGen = ToSpanState{traceIdMap = HM.empty, ..}

asSpan :: (MonadIO m, IsSpan s k) => ProcessT m s Span
asSpan = construct $ go Nothing
 where
  -- go :: Maybe (ToSpanState k) -> PlanT (Is s) Span m Void
  go Nothing = do
    stdGen <- liftIO initStdGen
    go (Just $ initToSpanState stdGen)
  go (Just st) =
    await >>= \s -> do
      let (s', st') = runState (toSpan s) st
      yield s'
      go (Just st')

toSpan :: (IsSpan s k) => s -> State (ToSpanState k) Span
toSpan s = do
  traceId <- state (getTraceId s.traceId)
  spanId <- state getSpanId
  pure
    Span
      { startTimeUnixNano = s.startTimeUnixNano
      , endTimeUnixNano = s.endTimeUnixNano
      , attrs = s.attrs
      , ..
      }

getTraceId :: (Hashable k) => k -> ToSpanState k -> (ByteString, ToSpanState k)
getTraceId k st =
  let ((traceId, stdGen), traceIdMap) = HM.alterF ensureTraceId k st.traceIdMap
   in (traceId, st{traceIdMap = traceIdMap, stdGen = stdGen})
 where
  ensureTraceId :: Maybe ByteString -> ((ByteString, StdGen), Maybe ByteString)
  ensureTraceId = \case
    Nothing ->
      ((traceId, stdGen'), Just traceId)
     where
      (traceId, stdGen') = uniformByteString 16 st.stdGen
    Just traceId ->
      ((traceId, st.stdGen), Just traceId)

getSpanId :: ToSpanState k -> (ByteString, ToSpanState k)
getSpanId st =
  let (spanId, stdGen) = uniformByteString 8 st.stdGen
   in (spanId, st{stdGen = stdGen})
