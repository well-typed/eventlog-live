{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE OverloadedStrings #-}

{- |
Module      : GHC.Eventlog.Live.Machine.Analysis.Heap
Description : Machines for processing eventlog data.
Stability   : experimental
Portability : portable
-}
module GHC.Eventlog.Live.Machine.Analysis.Heap (
  -- * Heap Usage
  processHeapAllocated,
  processHeapSize,
  processBlocksSize,
  processHeapLive,
  MemReturn (..),
  processMemReturn,
  GcStats (..),
  processGcStats,
  SparkCounters (..),
  processSparkCounters,
  HeapProfSample,
  heapProfSamples,
  processHeapProfSample,
) where

import Control.Applicative (Alternative (..))
import Control.Monad (unless, when)
import Control.Monad.IO.Class (MonadIO (..))
import Control.Monad.Trans.Class (MonadTrans (..))
import Data.Foldable (for_)
import Data.Functor ((<&>))
import Data.HashMap.Strict (HashMap)
import Data.HashMap.Strict qualified as M
import Data.List qualified as L
import Data.Machine (Is, PlanT, ProcessT, await, construct, repeatedly, yield)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Void (Void)
import Data.Word (Word32, Word64)
import GHC.Eventlog.Live.Logger (Logger, logTrace, logWarn)
import GHC.Eventlog.Live.Machine.WithMetaData (MetaData (..), WithMetaDataT, askMetaData, getTimeUnixNano)
import GHC.Eventlog.Live.Types.Attribute (Attrs, (~=))
import GHC.Eventlog.Live.Types.Capability (evCapNo)
import GHC.Eventlog.Live.Types.Group (GroupBy (..))
import GHC.Eventlog.Live.Types.HeapProfBreakdown (heapProfBreakdownShow)
import GHC.Eventlog.Live.Types.Metrics (Metric (..), (<+>))
import GHC.RTS.Events (Event (..), HeapProfBreakdown (..))
import GHC.RTS.Events qualified as E
import IpeDB.Database (Table)
import IpeDB.Database qualified as DB
import IpeDB.Types.InfoProv (InfoProv (..), InfoProvId (..))
import IpeDB.Types.SrcLoc (ppSrcLoc)
import Text.Printf (printf)
import Text.Read (readMaybe)

-------------------------------------------------------------------------------
-- Heap events
-------------------------------------------------------------------------------

--------------------------------------------------------------------------------
-- HeapAllocated

{- |
This machine processes `E.HeapAllocated` events into metrics.

This metric is the total bytes allocated over the whole run by the heap capability set.
-}
processHeapAllocated :: (Monad m) => ProcessT (WithMetaDataT m) Event (Metric Word64)
processHeapAllocated =
  repeatedly $
    await >>= \case
      ev
        | E.HeapAllocated{..} <- ev.evSpec ->
            yield =<< lift (metric ev allocBytes [])
        | otherwise -> pure ()

-------------------------------------------------------------------------------
-- HeapSize

{- |
This machine processes `E.HeapSize` events into metrics.

This metric is the current bytes allocated from the OS to use for the heap.
-}
processHeapSize :: (Monad m) => ProcessT (WithMetaDataT m) Event (Metric Word64)
processHeapSize =
  repeatedly $
    await >>= \case
      ev
        | E.HeapSize{..} <- ev.evSpec -> do
            yield =<< lift (metric ev sizeBytes [])
        | otherwise -> pure ()

-------------------------------------------------------------------------------
-- BlocksSize

{- |
This machine processes `E.BlocksSize` events into metrics.
-}
processBlocksSize :: (Monad m) => ProcessT (WithMetaDataT m) Event (Metric Word64)
processBlocksSize =
  repeatedly $
    await >>= \case
      ev
        | E.BlocksSize{..} <- ev.evSpec -> do
            yield =<< lift (metric ev blocksSize [])
        | otherwise -> pure ()

-------------------------------------------------------------------------------
-- HeapLive

{- |
This machine processes `E.HeapLive` events into metrics.

This metric is the current amount of live/reachable data in the heap.
-}
processHeapLive :: (Monad m) => ProcessT (WithMetaDataT m) Event (Metric Word64)
processHeapLive =
  repeatedly $
    await >>= \case
      ev
        | E.HeapLive{..} <- ev.evSpec -> do
            yield =<< lift (metric ev liveBytes [])
        | otherwise -> pure ()

-------------------------------------------------------------------------------
-- MemReturn

{- |
The type of data associated with a `E.MemReturn` event.
-}
data MemReturn = MemReturn
  { current :: !Word32
  -- ^ The number of megablocks currently allocated.
  , needed :: !Word32
  -- ^ The number of megablocks currently needed.
  , returned :: !Word32
  -- ^ The number of megablocks currently being returned to the OS.
  }

{- |
This machine processes `E.MemReturn` events into metrics.
-}
processMemReturn :: (Monad m) => ProcessT (WithMetaDataT m) Event (Metric MemReturn)
processMemReturn =
  repeatedly $
    await >>= \case
      ev
        | E.MemReturn{..} <- ev.evSpec -> do
            yield =<< lift (metric ev MemReturn{..} [])
        | otherwise -> pure ()

-------------------------------------------------------------------------------
-- GcStats

data GcStats = GcStats
  { copied :: !Word64
  -- ^ Number of bytes copied.
  , slop :: !Word64
  {- ^ Amount of slop in bytes.

  Slop is unused memory between objects in the heap.
  -}
  , fragmentation :: !Word64
  {- ^ Amount of fragmentation in bytes.

  The difference between total mblock size and total block size.
  If all mblocks are full of blocks, this number is 0.
  -}
  }

{- |
This machine processes `E.GCStatsGHC` events into metrics.
-}
processGcStats :: (Monad m) => ProcessT (WithMetaDataT m) Event (Metric GcStats)
processGcStats =
  repeatedly $
    await >>= \case
      ev
        | E.GCStatsGHC{..} <- ev.evSpec -> do
            yield =<< lift (metric ev GcStats{copied, slop, fragmentation = frag} ["gen" ~= gen])
        | otherwise -> pure ()

-------------------------------------------------------------------------------
-- SparkCounters

{- |
The type of data associated with a `E.SparkCounters` event.
-}
data SparkCounters = SparkCounters
  { sparksCreated :: !Word64
  , sparksDud :: !Word64
  , sparksOverflowed :: !Word64
  , sparksConverted :: !Word64
  , sparksFizzled :: !Word64
  , sparksGarbageCollected :: !Word64
  , sparksRemaining :: !Word64
  }

{- |
This machine processes `E.MemReturn` events into metrics.
-}
processSparkCounters :: (Monad m) => ProcessT (WithMetaDataT m) Event (Metric SparkCounters)
processSparkCounters =
  repeatedly $
    await >>= \case
      ev
        | E.SparkCounters{..} <- ev.evSpec -> do
            yield =<< lift (metric ev SparkCounters{sparksGarbageCollected = sparksGCd, ..} [])
        | otherwise -> pure ()

-------------------------------------------------------------------------------
-- HeapProfSample

{- |
The type of all heap profile samples from a single garbage collection pass.
-}
newtype HeapProfSample = HeapProfSample
  { heapProfSampleMap :: HashMap Text (Metric Word64)
  }
  deriving (Show)
  deriving newtype (Semigroup, Monoid)

instance GroupBy HeapProfSample where
  type Key HeapProfSample = ()

  toKey :: HeapProfSample -> ()
  toKey = const ()

{- |
Get the elements of a heap profile sample collection.
-}
heapProfSamples :: HeapProfSample -> [Metric Word64]
heapProfSamples = M.elems . (.heapProfSampleMap)

{- |
Internal helper.
Insert a heap profiling sample into the collection.
-}
insertHeapProfSampleString ::
  forall m.
  (Monad m) =>
  Logger m ->
  Text ->
  Metric Word64 ->
  HeapProfSample ->
  m HeapProfSample
insertHeapProfSampleString _logger heapProfLabel heapProfSample heapProfSampleData = do
  -- NOTE: When using -fdistinct-constructor-tables, GHC creates a distinct
  --       info table for each usage site. When using heap profiling by closure
  --       type, GHC uses the address of the StgInfoTable->con_desc as its
  --       identifier. When using both flags, this causes GHC to emit multiple
  --       samples with the same label.
  let insert :: Maybe (Metric Word64) -> Maybe (Metric Word64)
      insert = Just . maybe heapProfSample (<+> heapProfSample)

  let heapProfSampleMap' = M.alter insert heapProfLabel heapProfSampleData.heapProfSampleMap
  pure HeapProfSample{heapProfSampleMap = heapProfSampleMap'}

{- |
Internal helper.
The type of the state kept by `processHeapProfSample`.
-}
data HeapProfSampleState = HeapProfSampleState
  { shouldWarn :: !Bool
  , heapProfSampleEraStack :: ![Word64]
  , maybeHeapProfSample :: !(Maybe HeapProfSample)
  }
  deriving (Show)

{- |
This machine processes `E.HeapProfSampleString` events into metrics and
`E.HeapProfSampleBegin` and `E.HeapProfSampleEnd` events into an era stack.
-}
processHeapProfSample ::
  forall m.
  (MonadIO m) =>
  Logger m ->
  Maybe (Table InfoProvId InfoProv) ->
  Maybe HeapProfBreakdown ->
  ProcessT (WithMetaDataT m) Event HeapProfSample
processHeapProfSample logger maybeInfoProvTable maybeHeapProfBreakdown =
  construct $
    go
      HeapProfSampleState
        { shouldWarn = True
        , heapProfSampleEraStack = mempty
        , maybeHeapProfSample = mempty
        }
 where
  go :: HeapProfSampleState -> PlanT (Is Event) HeapProfSample (WithMetaDataT m) Void
  go st@HeapProfSampleState{..} = do
    (,) <$> lift askMetaData <*> await >>= \(metadata, ev) -> case E.evSpec ev of
      -- Announces the beginning of a heap profile sample.
      E.HeapProfSampleBegin{..} -> do
        -- Check that maybeHeapProfSample is Nothing.
        for_ st.maybeHeapProfSample $ \heapProfSampleData -> do
          let msg =
                "Unexpected event HeapProfSampleBegin while previous garbage collection pass was left open.\n\
                \This may indicate that the eventlog is not properly ordered or that its semantics have changed."
          lift . lift $ logWarn logger $ msg

          -- Yield the previous sample data anyway.
          yield heapProfSampleData
        -- Start a new garbage collection pass.
        go
          st
            { heapProfSampleEraStack = heapProfSampleEra : heapProfSampleEraStack
            , maybeHeapProfSample = Just mempty
            }
      -- Announces the end of a heap profile sample.
      E.HeapProfSampleEnd{..} -> do
        -- Yield the previous heap profile sample data
        for_ st.maybeHeapProfSample yield
        -- Pop the heapProfSampleEraStack
        heapProfSampleEraStack' <-
          case L.uncons heapProfSampleEraStack of
            Nothing -> do
              let msg =
                    T.pack $
                      printf
                        "Eventlog closed era %d, but there is no current era."
                        heapProfSampleEra
              lift . lift $ logWarn logger $ msg
              pure heapProfSampleEraStack
            Just (currentEra, heapProfSampleEraStack') -> do
              unless (currentEra == heapProfSampleEra) $ do
                let msg =
                      T.pack $
                        printf
                          "Eventlog closed era %d, but the current era is era %d."
                          heapProfSampleEra
                          currentEra
                lift . lift $ logWarn logger $ msg
              pure heapProfSampleEraStack'
        go
          st
            { heapProfSampleEraStack = heapProfSampleEraStack'
            , maybeHeapProfSample = Nothing
            }
      -- Announces a heap profile sample.
      E.HeapProfSampleString{..}
        -- If there is no heap profile breakdown, issue a warning, then disable warnings.
        | Nothing <- metadata.inferredHeapProfBreakdown <|> maybeHeapProfBreakdown
        , shouldWarn -> do
            let msg =
                  "Cannot infer heap profile breakdown.\n\
                  \         If your binary was compiled with a GHC version prior to 9.14,\n\
                  \         you must also pass the heap profile type to this executable.\n\
                  \         See: https://gitlab.haskell.org/ghc/ghc/-/commit/76d392a"
            lift . lift $ logWarn logger $ msg
            go st{shouldWarn = False}
        -- If the heap profile breakdown is by info table, but the shared info
        -- prov table was not provided, issue a warning, then disable warnings.
        | Just HeapProfBreakdownInfoTable <- metadata.inferredHeapProfBreakdown <|> maybeHeapProfBreakdown
        , Nothing <- maybeInfoProvTable -> do
            let msg =
                  "Heap profile breakdown is "
                    <> heapProfBreakdownShow HeapProfBreakdownInfoTable
                    <> ", but no shared InfoProv table was provided."
            lift . lift $ logWarn logger $ T.pack msg
            go st{shouldWarn = False}
        -- If the heap profile breakdown is biographical, issue a warning, then disable warnings.
        | Just HeapProfBreakdownBiography <- metadata.inferredHeapProfBreakdown <|> maybeHeapProfBreakdown -> do
            let msg =
                  "Unsupported heap profile breakdown "
                    <> heapProfBreakdownShow HeapProfBreakdownBiography
            lift . lift $ logWarn logger $ T.pack msg
            go st{shouldWarn = False}
        -- If there is a heap profile breakdown, handle it appropriately.
        | Just heapProfBreakdown <- metadata.inferredHeapProfBreakdown <|> maybeHeapProfBreakdown -> do
            -- If the heap profile breakdown is by info table, add the info table.
            maybeInfoProv <-
              case heapProfBreakdown of
                -- NOTE: The case where maybeInfoProvTable is Nothing is handled above.
                HeapProfBreakdownInfoTable | Just infoProvTable <- maybeInfoProvTable ->
                  case readMaybe (T.unpack heapProfLabel) of
                    Nothing -> do
                      lift . lift . logWarn logger $
                        "Expected InfoProv ID, found '" <> heapProfLabel <> "' for HeapProfSampleString."
                      pure Nothing
                    Just infoProvPtr -> do
                      maybeInfoProv <- liftIO $ DB.lookup infoProvTable infoProvPtr
                      case maybeInfoProv of
                        Nothing ->
                          when (infoProvPtr /= InfoProvId 0) . lift . lift . logWarn logger $
                            "Could not resolve IPE for " <> T.pack (show infoProvPtr) <> "."
                        Just infoProv ->
                          lift . lift . logTrace logger $
                            "Resolved IPE for " <> T.pack (show infoProvPtr) <> " to " <> infoProv.ipName <> "."
                      pure maybeInfoProv
                _otherwise -> pure Nothing
            -- Get the HeapProfSample
            heapProfSampleData <-
              case st.maybeHeapProfSample of
                Nothing -> do
                  let msg =
                        "Unexpected event HeapProfSampleString out of scope of HeapProfSampleBegin and HeapProfSampleEnd.\n\
                        \This may indicate that the eventlog is not properly ordered or that its semantics have changed."
                  lift . lift $ logWarn logger $ msg
                  pure mempty
                Just heapProfSampleData ->
                  pure heapProfSampleData
            -- Update the HeapProfSample
            heapProfSample <-
              lift . metric ev heapProfResidency $
                [ "heapProfBreakdown" ~= heapProfBreakdownShow heapProfBreakdown
                , "heapProfId" ~= heapProfId
                , "heapProfLabel" ~= heapProfLabel
                , "heapProfSampleEra" ~= (fst <$> L.uncons heapProfSampleEraStack)
                , "ipName" ~= fmap (.ipName) maybeInfoProv
                , "ipClosureDesc" ~= fmap (.ipClosureDesc) maybeInfoProv
                , "ipTyDesc" ~= fmap (.ipTyDesc) maybeInfoProv
                , "ipLabel" ~= fmap (.ipLabel) maybeInfoProv
                , "ipModule" ~= fmap (.ipModule) maybeInfoProv
                , "ipSrcLoc" ~= fmap (flip (ppSrcLoc . (.ipSrcLoc)) "") maybeInfoProv
                ]
            heapProfSampleData' <-
              lift . lift $ insertHeapProfSampleString logger heapProfLabel heapProfSample heapProfSampleData
            -- Continue with the updated HeapProfSampleState
            go
              st
                { -- Add the update HeapProfSample
                  maybeHeapProfSample = Just heapProfSampleData'
                }
      _otherwise -> go st

-------------------------------------------------------------------------------
-- Internal Helpers
-------------------------------------------------------------------------------

{- |
Internal helper. Construct a t`Metric` from an event with a start time
(t`WithMetaData` t`Event`), together with the measurement and any attributes.
This is a smart constructor that pulls the various timestamps out of the event.
-}
metric ::
  (Monad m) =>
  Event ->
  v ->
  Attrs ->
  WithMetaDataT m (Metric v)
metric ev v attrs =
  askMetaData <&> \meta ->
    Metric
      { value = v
      , timeUnixNano = getTimeUnixNano meta ev
      , startTimeUnixNano = meta.startTimeUnixNano
      , attrs = ["capNo" ~= evCapNo ev] <> attrs
      }
