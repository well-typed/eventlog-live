{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE OverloadedStrings #-}

{- |
Module      : GHC.Eventlog.Live.Machine.Analysis.Thread
Description : Machines for processing eventlog data.
Stability   : experimental
Portability : portable
-}
module GHC.Eventlog.Live.Machine.Analysis.Thread (
  -- * Thread Analysis

  -- ** Thread Labels
  ThreadLabel (..),
  processThreadLabel,

  -- ** Thread State Spans
  ThreadState (..),
  showThreadState,
  threadStopStatus,
  threadStateCapNo,
  ThreadStateSpan (..),
  processThreadStateSpans,
) where

import Control.Monad.Trans.Class (MonadTrans (..))
import Data.Char (isSpace)
import Data.Machine (Is (..), PlanT, ProcessT, await, construct, repeatedly, yield)
import Data.Maybe (isNothing)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Void (Void)
import GHC.Eventlog.Live.Logger (Logger, logWarn)
import GHC.Eventlog.Live.Machine.Core (liftRouter)
import GHC.Eventlog.Live.Machine.WithMetaData
import GHC.Eventlog.Live.Types.Attribute (Attrs, (~=))
import GHC.Eventlog.Live.Types.Capability (CapNo, evCapNo)
import GHC.Eventlog.Live.Types.Severity (Severity (..))
import GHC.Eventlog.Live.Types.Time (TimeUnixNano)
import GHC.Eventlog.Live.Types.Traces (duration)
import GHC.RTS.Events (Event (..), EventInfo, ThreadId, ThreadStopStatus (..), showThreadStopStatus)
import GHC.RTS.Events qualified as E
import GHC.Records (HasField (..))
import Text.Printf (printf)

-------------------------------------------------------------------------------
-- Thread Labels

{- |
The t`ThreadLabel` type represents the association of a label with a thread
starting at a given time.
-}
data ThreadLabel
  = ThreadLabel
  { thread :: !ThreadId
  , threadlabel :: !Text
  , startTimeUnixNano :: !TimeUnixNano
  }

instance HasField "value" ThreadLabel Text where
  getField = (.threadlabel)

instance HasField "timeUnixNano" ThreadLabel TimeUnixNano where
  getField = (.startTimeUnixNano)

instance HasField "maybeSeverity" ThreadLabel (Maybe Severity) where
  getField = const Nothing

instance HasField "attrs" ThreadLabel Attrs where
  getField i = ["thread" ~= i.thread]

{- |
This machine processes `E.ThreadLabel` events and yields t`ThreadLabel` values.
-}
processThreadLabel :: (Monad m) => ProcessT (WithMetaDataT m) Event ThreadLabel
processThreadLabel =
  repeatedly $
    await >>= \case
      ev
        | E.ThreadLabel{..} <- ev.evSpec ->
            lift (askTimeUnixNano ev) >>= \startTimeUnixNano ->
              yield ThreadLabel{..}
        | otherwise -> pure ()

-------------------------------------------------------------------------------
-- Thread State Spans

{- |
The execution states of a mutator thread.
-}
data ThreadState
  = Running {capNo :: !CapNo}
  | Blocked {status :: !ThreadStopStatus}
  | Finished
  deriving (Show)

{- |
Pretty-print a thread state as "Running", "Blocked", or "Finished".
-}
showThreadState :: ThreadState -> Text
showThreadState = \case
  Running{} -> "Running"
  Blocked{} -> "Blocked"
  Finished{} -> "Finished"

{- |
Get the t`ThreadState` status, if the t`ThreadState` is `Blocked`.
-}
threadStopStatus :: ThreadState -> Maybe ThreadStopStatus
threadStopStatus = \case
  Running{} -> Nothing
  Blocked{status} -> Just status
  Finished{} -> Nothing

{- |
Get the t`ThreadState` capability, if the `ThreadState` is `Running`.
-}
threadStateCapNo :: ThreadState -> Maybe CapNo
threadStateCapNo = \case
  Running{capNo} -> Just capNo
  Blocked{} -> Nothing
  Finished{} -> Nothing

{- |
A span representing the state of a mutator thread.
-}
data ThreadStateSpan
  = ThreadStateSpan
  { thread :: !ThreadId
  , threadState :: !ThreadState
  , startTimeUnixNano :: !TimeUnixNano
  , endTimeUnixNano :: !TimeUnixNano
  }
  deriving (Show)

instance HasField "traceId" ThreadStateSpan ThreadId where
  getField :: ThreadStateSpan -> ThreadId
  getField = (.thread)

instance HasField "attrs" ThreadStateSpan Attrs where
  getField :: ThreadStateSpan -> Attrs
  getField s =
    [ "capNo" ~= threadStateCapNo s.threadState
    , "thread" ~= s.thread
    , "threadState" ~= showThreadState s.threadState
    , "threadStopStatus" ~= (showThreadStopStatus <$> threadStopStatus s.threadState)
    ]

{-# SPECIALIZE duration :: ThreadStateSpan -> TimeUnixNano #-}

{- |
This machine processes `E.RunThread` and `E.StopThread` events to produce
t`ThreadStateSpan` values that represent segments of time where a thread is
running, blocked, or finished.

This processor uses the following finite-state automaton:

@
      ┌─(StopThread)─┐
      │              ↓
    ┌→[   Blocked    ]─┐
    │                  │
(StopThread)       (RunThread)
    │                  │
    └─[   Running    ]←┘
      ↑              │
      └─(RunThread)──┘
@

The transitions from @Blocked@ to @Blocked@, @Blocked@ to @Running@, and
@Running@ to @Running@ yield a t`ThreadStateSpan`. There are additional
transitions (not pictured) from either state to the final `Finished` state
with a `E.StopThread` event with the `ThreadFinished` status.
-}
processThreadStateSpans ::
  forall m.
  (Monad m) =>
  Logger m ->
  ProcessT (WithMetaDataT m) Event ThreadStateSpan
processThreadStateSpans logger =
  liftRouter measure spawn
 where
  measure :: Event -> Maybe ThreadId
  measure ev = case ev.evSpec of
    E.RunThread{thread} -> Just thread
    E.StopThread{thread} -> Just thread
    _otherwise -> Nothing

  spawn :: ThreadId -> ProcessT (WithMetaDataT m) Event ThreadStateSpan
  spawn thread = construct $ go Nothing
   where
    go :: Maybe Event -> PlanT (Is Event) ThreadStateSpan (WithMetaDataT m) Void
    go mev =
      await >>= \case
        ev'
          -- If the previous event was a `E.StopThread` event, and...
          | Just E.StopThread{status} <- (.evSpec) <$> mev
          , --- ...it has the `ThreadFinished` status, then...
            isThreadFinished status ->
              -- ...ignore the current event.
              go mev
          --
          -- If the current event is a `E.RunThread` event, and...
          | E.RunThread{} <- ev'.evSpec
          , -- ...there was a previous event, and...
            Just ev <- mev
          , -- ...it was a `E.StopThread` event, then...
            E.StopThread{status} <- ev.evSpec -> do
              -- ...gather the start time of the current event, and...
              startTimeUnixNano <- lift (askTimeUnixNano ev')
              -- ...gather the end time of the previous event, and...
              endTimeUnixNano <- lift (askTimeUnixNano ev)
              -- ...yield a thread state span, and...
              yield ThreadStateSpan{threadState = Blocked status, ..}
              -- ...continue.
              go (Just ev')
          --
          -- If the current event is a `E.RunThread` event, and...
          | E.RunThread{} <- ev'.evSpec
          , -- ...there was a previous event, and...
            Just ev <- mev
          , -- ...it was a `E.RunThread` event, then...
            E.RunThread{} <- ev.evSpec -> do
              -- ...keep the oldest event.
              go (Just $! minBy (.evTime) ev ev')
          --
          -- If the current event is a `E.RunThread` event, and...
          | E.RunThread{} <- ev'.evSpec
          , -- ...there is no previous event, then...
            isNothing mev ->
              -- ...keep the current event.
              --
              -- The reason for the additional `isNothing` test is because,
              -- otherwise, this case might silently swallow any `E.StopThread`
              -- events for which `timeUnixNano` gives `Nothing`.
              -- By excluding these, they are forwarded to the catch-all case.
              go (Just ev')
          --
          -- If the current event is a `E.StopThread` event, and...
          | E.StopThread{} <- ev'.evSpec
          , -- ...there was a previous event, and...
            Just ev <- mev
          , -- ...it was a `E.StopThread` event, then...
            E.StopThread{status} <- ev.evSpec -> do
              -- ...gather the end time of the previous event, and...
              startTimeUnixNano <- lift (askTimeUnixNano ev)
              -- ...gather the start time of the current event, and...
              endTimeUnixNano <- lift (askTimeUnixNano ev')
              -- ...yield a thread state span, and...
              yield ThreadStateSpan{threadState = Blocked status, ..}
              -- ...keep the current event.
              --
              -- This causes us to adopt every `E.StopThread` event, until
              -- we hit a `E.StopThread` event with the `ThreadFinished`, at
              -- which point the first clause will cause us to stick with it.
              go (Just ev')
          --
          -- If the current event is a `E.StopThread` event, and...
          | E.StopThread{} <- ev'.evSpec
          , -- ...there was a previous event, and...
            Just ev <- mev
          , -- ...it was a `E.RunThread` event, then...
            E.RunThread{} <- ev.evSpec
          , -- ...gather the capability of the `E.RunThread` event, and...
            Just capNo <- evCapNo ev -> do
              -- ...gather the end time of the previous event, and...
              startTimeUnixNano <- lift (askTimeUnixNano ev)
              -- ...gather the start time of the current event, and...
              endTimeUnixNano <- lift (askTimeUnixNano ev')
              -- ...yield a thread state span, and...
              yield ThreadStateSpan{threadState = Running capNo, ..}
              -- ...keep the current event.
              go (Just ev')
          --
          -- If the current event is any other event, then...
          | otherwise -> do
              -- ...emit a warning, and...
              let msg =
                    T.pack $
                      printf
                        "Thread %d: Unexpected event %s\n\
                        \This happens once per running thread when connecting to a running process,\n\
                        \but should not happen multiple times per thread."
                        thread
                        (showEventInfo (ev'.evSpec))
              lift . lift $ logWarn logger $ msg

              --
              -- This case may trigger for any event that isn't `E.RunThread`
              -- or `E.StopThread` and for any `E.StopThread` event that comes
              -- before the first `E.RunThread` event. It may also trigger for
              -- any event for which `timeUnixNano` returns `Nothing`.
              --
              -- ...ignore it.
              go mev

-------------------------------------------------------------------------------
-- Internal Helpers
-------------------------------------------------------------------------------

{- |
Internal helper.
Check whether a t`ThreadStopStatus` is equal to `ThreadFinished`.
This is needed because t`ThreadStopStatus` does not define an `Eq` instance.
-}
isThreadFinished :: ThreadStopStatus -> Bool
isThreadFinished = \case
  ThreadFinished -> True
  _otherwise -> False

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
