{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE OverloadedStrings #-}
{-# OPTIONS_GHC -Wno-name-shadowing #-}

{- |
Module      : GHC.Eventlog.Live.Machine
Description : Machines for processing eventlog data.
Stability   : experimental
Portability : portable
-}
module GHC.Eventlog.Live.Machine.Analysis.Capability (
  -- * Capability Usage

  -- ** Productivity Metrics
  Productivity (..),
  processProductivity,

  -- ** Capability Usage Metrics
  processCapabilityUsageDuration,
  CapabilityUsageDuration (..),
  processCapabilityUsageDuration'Delta,
  processCapabilityUsageDuration'DeltaToCumulative,

  -- ** Capability Usage Spans
  CapabilityUsageSpan,
  CapabilityUser (..),
  capabilityUser,
  showCapabilityUser,
  processCapabilityUsageSpans,

  -- ** GC Spans
  GCSpan (..),
  processGCSpans,

  -- ** Mutator Spans
  MutatorSpan (..),
  asMutatorSpans,
  asMutatorSpans',
  processMutatorSpans,
) where

import Control.Exception (assert)
import Control.Monad (when)
import Control.Monad.Trans.Class (MonadTrans (..))
import Data.Char (isSpace)
import Data.Coerce (coerce)
import Data.Foldable (for_)
import Data.Hashable (Hashable)
import Data.Machine (Is (..), PlanT, ProcessT, await, construct, mapping, repeatedly, yield, (~>))
import Data.Machine.Fanout (fanout)
import Data.Semigroup (Sum (..))
import Data.Text (Text)
import Data.Text qualified as T
import Data.Void (Void)
import GHC.Eventlog.Live.Logger (Logger, logWarn)
import GHC.Eventlog.Live.Machine.Analysis.Thread (ThreadState (..), ThreadStateSpan (..), processThreadStateSpans)
import GHC.Eventlog.Live.Machine.Core (deltaToCumulative, liftRouter)
import GHC.Eventlog.Live.Machine.WithMetaData (WithMetaDataT, askTimeUnixNano)
import GHC.Eventlog.Live.Types.Attribute (AttrValue, Attrs, IsAttrValue (..), (~=))
import GHC.Eventlog.Live.Types.Capability (CapNo (..), evCapNo)
import GHC.Eventlog.Live.Types.Time (TimeUnixNano)
import GHC.Eventlog.Live.Types.Traces (duration)
import GHC.Generics (Generic)
import GHC.RTS.Events (Event (..), EventInfo, ThreadId)
import GHC.RTS.Events qualified as E
import GHC.Records (HasField (..))
import Text.Printf (printf)

-------------------------------------------------------------------------------
-- Productivity Metrics

{- |
The productivity measure.

This holds the cumulative elapsed time for both GC and mutator threads.
-}
data Productivity = Productivity
  { gc :: !TimeUnixNano
  , mutator :: !TimeUnixNano
  , timeUnixNano :: !TimeUnixNano
  , startTimeUnixNano :: !TimeUnixNano
  , capNo :: CapNo
  }

instance HasField "value" Productivity Double where
  getField :: Productivity -> Double
  getField Productivity{..} =
    realToFrac mutator / realToFrac (mutator + gc)

instance HasField "attrs" Productivity Attrs where
  getField :: Productivity -> Attrs
  getField Productivity{..} =
    ["capNo" ~= capNo]

instance Semigroup Productivity where
  (<>) :: Productivity -> Productivity -> Productivity
  x <> y =
    Productivity
      { gc = max x.gc y.gc
      , mutator = max x.mutator y.mutator
      , timeUnixNano = x.timeUnixNano `max` y.timeUnixNano
      , startTimeUnixNano = x.startTimeUnixNano `max` y.startTimeUnixNano
      , capNo = assert (x.capNo == y.capNo) x.capNo
      }

{- |
Convert a t`CapabilityUsageDuration` to a partial t`Productivity` that only
represents the category corresponding to this t`CapabilityUsageDuration`'s
usage category (GC or mutator).
-}
toProductivity :: CapabilityUsageDuration TimeUnixNano -> Maybe Productivity
toProductivity CapabilityUsageDuration{..} = do
  usage >>= \case
    GC -> pure Productivity{gc = value, mutator = 0, ..}
    Mutator{} -> pure Productivity{gc = 0, mutator = value, ..}

{- |
This machine processes t`CapabilityUsageDuration` with the cumulative elapsed
time for each category and produces metrics that contain productivity.
-}
processProductivity ::
  forall m.
  (Monad m) =>
  ProcessT m (CapabilityUsageDuration TimeUnixNano) Productivity
processProductivity =
  liftRouter measure spawn
 where
  -- This measure splits the input by capability.
  measure :: CapabilityUsageDuration TimeUnixNano -> Maybe CapNo
  measure cud = Just cud.capNo

  spawn :: CapNo -> ProcessT m (CapabilityUsageDuration TimeUnixNano) Productivity
  spawn _capNo = construct $ go Nothing
   where
    go ::
      Maybe Productivity ->
      PlanT (Is (CapabilityUsageDuration TimeUnixNano)) Productivity m Void
    go maybeProductivity =
      await >>= \case
        cud
          -- If this usage duration yields a productivity update,
          -- yield an updated productivity.
          | productivityUpdate@Just{} <- toProductivity cud -> do
              let maybeProductivity' = maybeProductivity <> productivityUpdate
              for_ maybeProductivity' yield
              go maybeProductivity'
          -- Otherwise, ignore it.
          | otherwise ->
              go maybeProductivity

-------------------------------------------------------------------------------
-- Capability Usage Duration - Cumulative

{- |
This machine processes t`CapabilityUsageSpan` data and produces metrics
that contain the cumulative elapsed time for each category (idle, GC, mutator).
-}
processCapabilityUsageDuration ::
  forall m.
  (Monad m) =>
  ProcessT (WithMetaDataT m) CapabilityUsageSpan (CapabilityUsageDuration TimeUnixNano)
processCapabilityUsageDuration =
  processCapabilityUsageDuration'Delta
    ~> processCapabilityUsageDuration'DeltaToCumulative

-------------------------------------------------------------------------------
-- Capability Usage Duration

{- |
The delta capability usage duration.
-}
data CapabilityUsageDuration a
  = CapabilityUsageDuration
  { value :: !a
  , timeUnixNano :: !TimeUnixNano
  , startTimeUnixNano :: !TimeUnixNano
  , capNo :: !CapNo
  , usage :: !(Maybe CapabilityUser)
  {- ^
  If the capability is actively used, this value is `Just` a `CapabilityUser`.
  If the capability is idle, this value is `Nothing`.
  -}
  }
  deriving (Functor, Foldable, Traversable)

instance HasField "attrs" (CapabilityUsageDuration a) Attrs where
  getField :: CapabilityUsageDuration a -> Attrs
  getField CapabilityUsageDuration{..} =
    [ "capNo" ~= capNo
    , "usage" ~= maybe "Idle" showCapabilityUser usage
    , "user" ~= usage
    ]

{- |
This machine processes t`CapabilityUsageDuration` with the delta of elapsed
time for each category and produces metrics that contain the cumulative elapsed
time for each category (idle, GC, mutator).
-}
processCapabilityUsageDuration'DeltaToCumulative ::
  forall m.
  (Monad m) =>
  ProcessT m (CapabilityUsageDuration TimeUnixNano) (CapabilityUsageDuration TimeUnixNano)
processCapabilityUsageDuration'DeltaToCumulative =
  liftRouter measure . const $
    mapping coerce
      ~> deltaToCumulative @m @CapabilityUsageDuration @(Sum TimeUnixNano)
      ~> mapping coerce
 where
  -- This measure splits the input by capability _and_ usage category:
  --
  -- 1. The `Int` represents the capability.
  -- 2. The `Maybe CapabilityUser` represents the usage category.
  --
  measure :: CapabilityUsageDuration TimeUnixNano -> Maybe (CapNo, Maybe CapabilityUser)
  measure cud = Just (cud.capNo, cud.usage)

{- |
This machine processes t`CapabilityUsageSpan` spans and produces metrics that
contain the duration and category of each such span and each idle period in
between.
-}
processCapabilityUsageDuration'Delta ::
  forall m.
  (Monad m) =>
  ProcessT (WithMetaDataT m) CapabilityUsageSpan (CapabilityUsageDuration TimeUnixNano)
processCapabilityUsageDuration'Delta =
  liftRouter measure spawn
 where
  measure :: CapabilityUsageSpan -> Maybe CapNo
  measure = Just . (.capNo)

  spawn :: CapNo -> ProcessT (WithMetaDataT m) CapabilityUsageSpan (CapabilityUsageDuration TimeUnixNano)
  spawn capNo = construct $ go Nothing
   where
    go ::
      Maybe CapabilityUsageSpan ->
      PlanT (Is CapabilityUsageSpan) (CapabilityUsageDuration TimeUnixNano) (WithMetaDataT m) Void
    go mcus =
      await >>= \cus' -> do
        -- If there is a previous span, and...
        for_ mcus $ \cus ->
          -- ...the end time of the previous span precedes the start time of the current span, then...
          when (cus.endTimeUnixNano < cus'.startTimeUnixNano) $
            -- ...yield an idle duration metric.
            yield
              CapabilityUsageDuration
                { value = cus'.startTimeUnixNano - cus.endTimeUnixNano
                , timeUnixNano = cus.endTimeUnixNano
                , startTimeUnixNano = cus'.startTimeUnixNano
                , capNo = capNo
                , usage = Nothing -- Idle
                }
        -- Yield a duration metric for the current span.
        yield
          CapabilityUsageDuration
            { value = duration cus'
            , timeUnixNano = cus'.startTimeUnixNano
            , startTimeUnixNano = cus'.startTimeUnixNano
            , capNo = capNo
            , usage = Just $! capabilityUser cus'
            }
        go (Just cus')

{- |
The type of process using a capability,
which is either a mutator thread or garbage collection.
-}
data CapabilityUser
  = GC
  | Mutator {thread :: !ThreadId}
  deriving stock (Eq, Generic)

instance Hashable CapabilityUser

instance Show CapabilityUser where
  show :: CapabilityUser -> String
  show = \case
    GC -> "GC"
    Mutator{thread} -> show thread

instance IsAttrValue CapabilityUser where
  toAttrValue :: CapabilityUser -> AttrValue
  toAttrValue = toAttrValue . show
  {-# INLINE toAttrValue #-}

{- |
Get the t`CapabilityUser` associated with a t`CapabilityUsageSpan`.
-}
capabilityUser :: CapabilityUsageSpan -> CapabilityUser
capabilityUser = either (const GC) (Mutator . (.thread))

{- |
Show the category of a `CapabilityUser` as either @"GC"@ or @"Mutator"@.
-}
showCapabilityUser :: CapabilityUser -> Text
showCapabilityUser = \case
  GC{} -> "GC"
  Mutator{} -> "Mutator"

-------------------------------------------------------------------------------
-- Capability Usage Spans

{- |
A t`CapabilityUsageSpan` is either a t`GCSpan` or a t`MutatorSpan`.
-}
type CapabilityUsageSpan = Either GCSpan MutatorSpan

instance HasField "startTimeUnixNano" CapabilityUsageSpan TimeUnixNano where
  getField :: CapabilityUsageSpan -> TimeUnixNano
  getField = either (.startTimeUnixNano) (.startTimeUnixNano)

instance HasField "endTimeUnixNano" CapabilityUsageSpan TimeUnixNano where
  getField :: CapabilityUsageSpan -> TimeUnixNano
  getField = either (.endTimeUnixNano) (.endTimeUnixNano)

instance HasField "capNo" CapabilityUsageSpan CapNo where
  getField :: CapabilityUsageSpan -> CapNo
  getField = either (.capNo) (.capNo)

instance HasField "traceId" CapabilityUsageSpan CapNo where
  getField :: CapabilityUsageSpan -> CapNo
  getField = either (.traceId) (.traceId)

instance HasField "attrs" CapabilityUsageSpan Attrs where
  getField :: CapabilityUsageSpan -> Attrs
  getField s =
    ["usage" ~= showCapabilityUser (capabilityUser s)]
      <> either (.attrs) (.attrs) s

{-# SPECIALIZE duration :: CapabilityUsageSpan -> TimeUnixNano #-}

{- |
This machine runs `processGCSpans` and `processMutatorSpans` in parallel and
combines their output.

This is effectively a fanout of `processGCSpans` and `processMutatorSpans`, the
latter of which runs `processThreadStateSpans` internally. If you are running
`processThreadStateSpans` as well, then using `asMutatorSpans` and constructing
the fanout yourself is more efficient.
-}
processCapabilityUsageSpans ::
  forall m.
  (Monad m) =>
  Logger m ->
  ProcessT (WithMetaDataT m) Event CapabilityUsageSpan
processCapabilityUsageSpans logger =
  -- NOTE:
  -- Combining this fanout with an `Either` is risky, because it
  -- has the potential to lose information if both `processGCSpans`
  -- and `processMutatorSpans` yield a value for the same input.
  -- However, this shouldn't ever happen, since the two processors
  -- process disjoint sets of events.
  fanout
    [ processGCSpans logger
        ~> mapping Left
    , processMutatorSpans logger
        ~> mapping Right
    ]

-------------------------------------------------------------------------------
-- GC spans

{- |
A t`GCSpan` represents a segment of time during which the specified capability
ran GC.
-}
data GCSpan = GCSpan
  { capNo :: !CapNo
  , startTimeUnixNano :: !TimeUnixNano
  , endTimeUnixNano :: !TimeUnixNano
  }
  deriving (Show)

instance HasField "traceId" GCSpan CapNo where
  getField :: GCSpan -> CapNo
  getField = (.capNo)

instance HasField "attrs" GCSpan Attrs where
  getField :: GCSpan -> Attrs
  getField s =
    [ "capNo" ~= s.capNo
    ]

{-# SPECIALIZE duration :: GCSpan -> TimeUnixNano #-}

{- |
This machine processes `E.StartGC` and `E.EndGC` events to produce t`GCSpan`
values that represent the segments of time a capability spent in GC.

This processor uses the following finite-state automaton:

@
      ┌─(EndGC)───┐
      │           ↓
    ┌→[   Idle    ]─┐
    │               │
(EndGC)         (StartGC)
    │               │
    └─[    GC     ]←┘
      ↑           │
      └─(StartGC)─┘
@

The transition from @GC@ to @Idle@ yields a GC span.
-}
processGCSpans ::
  forall m.
  (Monad m) =>
  Logger m ->
  ProcessT (WithMetaDataT m) Event GCSpan
processGCSpans logger =
  liftRouter measure spawn
 where
  measure :: Event -> Maybe CapNo
  measure ev
    | accept ev.evSpec = evCapNo ev
    | otherwise = Nothing
   where
    accept E.StartGC{} = True
    accept E.EndGC{} = True
    accept _ = False

  -- TODO: Rewrite using `MealyT`
  spawn :: CapNo -> ProcessT (WithMetaDataT m) Event GCSpan
  spawn capNo = construct $ go Nothing
   where
    -- The "mi" variable tracks the previous event for this capability, which
    -- is either `Nothing` or `Just` a `StartGC` or a `EndGC` event.
    go :: Maybe Event -> PlanT (Is Event) GCSpan (WithMetaDataT m) Void
    go mev =
      -- We start by awaiting the next event ev'...
      await >>= \ev' -> case ev'.evSpec of
        -- If the next event is a `RunThread` event, and...
        E.StartGC{} -> case mev of
          Just ev
            -- If the previous event was a `StartGC` event, then...
            | E.StartGC{} <- ev.evSpec ->
                -- ...continue with the oldest event.
                go (Just $ minBy (.evTime) ev ev')
            -- If the previous event was a `EndGC` event, then...
            | E.EndGC{} <- ev.evSpec ->
                -- ...continue with the current event.
                go (Just ev')
            -- If the previous event was any other event, then...
            | otherwise -> do
                -- ...emit a warning, and...
                let msg =
                      T.pack $
                        printf
                          "Capability %d: Unsupported trace %s --> %s"
                          capNo.value
                          (showEventInfo ev.evSpec)
                          (showEventInfo ev'.evSpec)
                lift . lift $ logWarn logger $ msg
                -- ...continue with the previous event.
                go (Just ev)
          -- If there was no previous event, then...
          Nothing ->
            -- ...continue with the current event.
            go (Just ev')
        -- If the next event is a `StopThread` event...
        E.EndGC{} -> case mev of
          Just ev
            -- If the previous event was a `StartGC` event, then...
            | E.StartGC{} <- ev.evSpec -> do
                startTimeUnixNano <- lift (askTimeUnixNano ev)
                endTimeUnixNano <- lift (askTimeUnixNano ev')
                -- ...yield a GC span, and...
                yield GCSpan{..}
                -- ...continue with the current event.
                go (Just ev')
            -- If the previous event was a `EndGC` event, then...
            | E.EndGC{} <- ev.evSpec ->
                -- ...continue with the oldest event.
                go (Just $ minBy (.evTime) ev ev')
          -- If there was no previous event or it was any other event, then...
          _otherwise -> do
            -- ...emit a warning, and...
            let msg =
                  T.pack $
                    printf
                      "Capability %d: Unsupported trace %s --> %s"
                      capNo.value
                      (maybe "?" (showEventInfo . (.evSpec)) mev)
                      (showEventInfo ev'.evSpec)
            lift . lift $ logWarn logger $ msg
            -- ...continue with the previous event.
            go mev
        -- If the next event is any other event, ignore it.
        _otherwise -> go mev

-- processGCSpans' (.timeUnixNano) (.value) setWithMetaData'value

-- {- |
-- Generalised version of `processGCSpans` that can be adapted to work on
-- arbitrary types using a getter and a lens.
-- -}
-- processGCSpans' ::
--   forall m s t.
--   (Monad m) =>
--   (s -> TimeUnixNano) ->
--   (s -> Event) ->
--   (s -> GCSpan -> t) ->
--   Logger m ->
--   ProcessT m s t
-- processGCSpans' timeUnixNano getEvent setGCSpan logger =
--   liftRouter measure spawn
--  where
--   getEventTime = (.evTime) . getEvent
--   getEventInfo = (.evSpec) . getEvent
--   getEventCapNo = evCapNo . getEvent

-------------------------------------------------------------------------------
-- Mutator spans

{- |
A t`MutatorSpan` represents a segment of time during which the specified
capability ran the specified mutator thread.
-}
data MutatorSpan = MutatorSpan
  { capNo :: !CapNo
  , thread :: !ThreadId
  , startTimeUnixNano :: !TimeUnixNano
  , endTimeUnixNano :: !TimeUnixNano
  }
  deriving (Show)

instance HasField "traceId" MutatorSpan CapNo where
  getField :: MutatorSpan -> CapNo
  getField = (.capNo)

instance HasField "attrs" MutatorSpan Attrs where
  getField :: MutatorSpan -> Attrs
  getField s =
    [ "capNo" ~= s.capNo
    , "thread" ~= s.thread
    ]

{-# SPECIALIZE duration :: MutatorSpan -> TimeUnixNano #-}

{- |
This machine processes `E.RunThread` and `E.StopThread` events to produce
t`MutatorSpan` values that represent the segments of time a capability spent
executating a mutator.

This processor uses the following finite-state automaton:

@
      ┌─(StopThread[X])─┐
      │                 ↓
    ┌→[      Idle       ]─┐
    │                     │
(StopThread[X])       (RunThread[X])
    │                     │
    └─[   Mutator[X]    ]←┘
      ↑                 │
      └─(RunThread[X])──┘
@

The transition from @Mutator[X]@ to @Idle@ yields a t`MutatorSpan`.
While in the @Mutator[X]@ state, any @RunThread[Y]@ or @StopThread[Y]@ events result in an error.
Furthermore, when a @StopThread[X]@ event with the @ThreadFinished@ status is processed,
the thread @X@ is added to a set of finished threads,
and any further @RunThread[X]@ events for that thread are ignored.
This is done because the GHC RTS frequently emits a @RunThread[X]@ event
immediately after a @StopThread[X]@ event with the @ThreadFinished@ status.

This runs `processThreadStateSpans` internally. If you are also running
`processThreadStateSpans`, then post-composing it with `asMutatorSpans`
is more efficient.
-}
processMutatorSpans ::
  forall m.
  (Monad m) =>
  Logger m ->
  ProcessT (WithMetaDataT m) Event MutatorSpan
processMutatorSpans logger = processThreadStateSpans logger ~> asMutatorSpans

{- |
This machine converts any `Running` t`ThreadStateSpan` to a t`MutatorSpan`.
-}
asMutatorSpans ::
  forall m.
  (Monad m) =>
  ProcessT m ThreadStateSpan MutatorSpan
asMutatorSpans = asMutatorSpans' id (const id)

{- |
Generalised version of `asMutatorSpans` that can be adapted to work on
arbitrary types using a getter and a lens.
-}
asMutatorSpans' ::
  forall m s t.
  (Monad m) =>
  (s -> ThreadStateSpan) ->
  (s -> MutatorSpan -> t) ->
  ProcessT m s t
asMutatorSpans' getThreadStateSpan setMutatorSpan = repeatedly go
 where
  go =
    await >>= \s -> do
      let threadStateSpan = getThreadStateSpan s
      let maybeMutatorSpan = threadStateSpanToMutatorSpan threadStateSpan
      for_ maybeMutatorSpan $ yield . setMutatorSpan s

{- |
Convert the `Running` t`ThreadStateSpan` to `Just` a t`MutatorSpan`.
-}
threadStateSpanToMutatorSpan :: ThreadStateSpan -> Maybe MutatorSpan
threadStateSpanToMutatorSpan ThreadStateSpan{..} =
  case threadState of
    Running{..} -> Just MutatorSpan{..}
    _otherwise -> Nothing

-------------------------------------------------------------------------------
-- Internal Helpers
-------------------------------------------------------------------------------

{- |
Internal helper.
Show `EventInfo` in a condensed format suitable for logging.
-}
showEventInfo :: EventInfo -> String
showEventInfo = \case
  E.RunThread{thread} -> printf "RunThread{%d}" thread
  E.StopThread{thread, status} -> printf "StopThread{%d,%s}" thread (E.showThreadStopStatus status)
  E.MigrateThread{thread} -> printf "MigrateThread{%d}" thread
  E.StartGC{} -> "StartGC"
  E.EndGC{} -> "EndGC"
  evSpec -> takeWhile (not . isSpace) . show $ evSpec

{- |
Internal helper. Return the minimal value by some projection.
-}
minBy :: (Ord b) => (a -> b) -> a -> a -> a
minBy f x y = if f x < f y then x else y
