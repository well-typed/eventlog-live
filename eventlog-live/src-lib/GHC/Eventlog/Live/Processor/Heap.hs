{-# OPTIONS_GHC -Wno-orphans #-}

{- |
Module      : GHC.Eventlog.Live.Processor.Heap
Description : Heap Event Processors for OTLP.
Stability   : experimental
Portability : portable
-}
module GHC.Eventlog.Live.Processor.Heap (
  processHeapEvents,
)
where

import Control.Monad.IO.Class (MonadIO (..))
import Data.DList (DList)
import Data.DList qualified as D
import Data.Machine (ProcessT, mapping, (~>))
import Data.Proxy (Proxy (..))
import GHC.Eventlog.Live.Config (FullConfig (..))
import GHC.Eventlog.Live.Logger (Logger)
import GHC.Eventlog.Live.Machine.Analysis.Heap (GcStats (..), MemReturn (..))
import GHC.Eventlog.Live.Machine.Analysis.Heap qualified as M
import GHC.Eventlog.Live.Machine.Core (Tick)
import GHC.Eventlog.Live.Machine.Core qualified as M
import GHC.Eventlog.Live.Machine.WithMetaData
import GHC.Eventlog.Live.Processor.Core.Metrics
import GHC.Eventlog.Live.Types.Metrics (SomeMetrics (..))
import GHC.RTS.Events (Event (..), HeapProfBreakdown (..))
import IpeDB.Database qualified as DB
import IpeDB.Types.InfoProv qualified as IP

--------------------------------------------------------------------------------
-- processHeapEvents
--------------------------------------------------------------------------------

processHeapEvents ::
  (MonadIO m) =>
  Logger m ->
  Maybe (DB.Table IP.InfoProvId IP.InfoProv) ->
  Maybe HeapProfBreakdown ->
  FullConfig ->
  ProcessT (WithMetaDataT m) (Tick Event) (Tick (DList SomeMetrics))
processHeapEvents verbosity maybeInfoProvTable maybeHeapProfBreakdown fullConfig =
  M.fanoutTick
    [ processHeapAllocated fullConfig
        ~> M.liftTick (mapping D.singleton)
    , processHeapSize fullConfig
        ~> M.liftTick (mapping D.singleton)
    , processBlocksSize fullConfig
        ~> M.liftTick (mapping D.singleton)
    , processHeapLive fullConfig
        ~> M.liftTick (mapping D.singleton)
    , processMemReturn fullConfig
    , processGcStats fullConfig
    , processSparkCounters fullConfig
    , processHeapProfSample verbosity maybeInfoProvTable maybeHeapProfBreakdown fullConfig
        ~> M.liftTick (mapping D.singleton)
    ]

--------------------------------------------------------------------------------
-- HeapAllocated

processHeapAllocated :: (Monad m) => FullConfig -> ProcessT (WithMetaDataT m) (Tick Event) (Tick SomeMetrics)
processHeapAllocated =
  process (Proxy @"heapAllocated") M.processHeapAllocated

--------------------------------------------------------------------------------
-- HeapSize

processHeapSize :: (Monad m) => FullConfig -> ProcessT (WithMetaDataT m) (Tick Event) (Tick SomeMetrics)
processHeapSize =
  process (Proxy @"heapSize") M.processHeapSize

--------------------------------------------------------------------------------
-- BlocksSize

processBlocksSize :: (Monad m) => FullConfig -> ProcessT (WithMetaDataT m) (Tick Event) (Tick SomeMetrics)
processBlocksSize =
  process (Proxy @"blocksSize") M.processBlocksSize

--------------------------------------------------------------------------------
-- HeapLive

processHeapLive :: (Monad m) => FullConfig -> ProcessT (WithMetaDataT m) (Tick Event) (Tick SomeMetrics)
processHeapLive =
  process (Proxy @"heapLive") M.processHeapLive

--------------------------------------------------------------------------------
-- MemReturn

processMemReturn :: (Monad m) => FullConfig -> ProcessT (WithMetaDataT m) (Tick Event) (Tick (DList SomeMetrics))
processMemReturn fullConfig =
  processAllWith fullConfig M.processMemReturn $
    select (Proxy @"memCurrent") (.current)
      :&: select (Proxy @"memNeeded") (.needed)
      :&: select (Proxy @"memReturned") (.returned)
      :&: End

--------------------------------------------------------------------------------
-- GcStats

processGcStats :: (Monad m) => FullConfig -> ProcessT (WithMetaDataT m) (Tick Event) (Tick (DList SomeMetrics))
processGcStats fullConfig =
  processAllWith fullConfig M.processGcStats $
    select (Proxy @"gcCopied") (.copied)
      :&: select (Proxy @"gcSlop") (.slop)
      :&: select (Proxy @"gcFragmentation") (.fragmentation)
      :&: End

--------------------------------------------------------------------------------
-- SparkCounters

processSparkCounters :: (Monad m) => FullConfig -> ProcessT (WithMetaDataT m) (Tick Event) (Tick (DList SomeMetrics))
processSparkCounters fullConfig =
  processAllWith fullConfig M.processSparkCounters $
    select (Proxy @"sparksCreated") (.sparksCreated)
      :&: select (Proxy @"sparksDud") (.sparksDud)
      :&: select (Proxy @"sparksOverflowed") (.sparksOverflowed)
      :&: select (Proxy @"sparksConverted") (.sparksConverted)
      :&: select (Proxy @"sparksFizzled") (.sparksFizzled)
      :&: select (Proxy @"sparksGarbageCollected") (.sparksGarbageCollected)
      :&: select (Proxy @"sparksRemaining") (.sparksRemaining)
      :&: End

--------------------------------------------------------------------------------
-- HeapProfSample

processHeapProfSample ::
  (MonadIO m) =>
  Logger m ->
  Maybe (DB.Table IP.InfoProvId IP.InfoProv) ->
  Maybe HeapProfBreakdown ->
  FullConfig ->
  ProcessT (WithMetaDataT m) (Tick Event) (Tick SomeMetrics)
processHeapProfSample logger maybeInfoProvTable maybeHeapProfBreakdown =
  processWith @"heapProfSample"
    MetricProcessor
      { processor = M.processHeapProfSample logger maybeInfoProvTable maybeHeapProfBreakdown
      , aggregators = viaLast
      , ungroup = M.heapProfSamples
      }
