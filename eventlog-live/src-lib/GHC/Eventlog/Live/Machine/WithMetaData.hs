{-# LANGUAGE OverloadedStrings #-}

{- |
Module      : GHC.Eventlog.Live.Machine.WithMetaData
Description : Machines for processing eventlog data.
Stability   : experimental
Portability : portable
-}
module GHC.Eventlog.Live.Machine.WithMetaData (
  WithMetaDataT,
  askMetaData,
  askTimeUnixNano,
  getTimeUnixNano,
  runWithMetaDataM,

  -- * MetaData
  MetaData (..),
  HeapInfo (..),
  HeapProfInfo (..),
) where

import Control.Applicative (Alternative (..), asum)
import Control.Monad.IO.Class (MonadIO)
import Control.Monad.Trans.Class (MonadTrans (..))
import Control.Monad.Trans.Reader (ReaderT (..), ask)
import Data.List qualified as L
import Data.List.NonEmpty qualified as NE
import Data.Machine (Is, ProcessT, await, fitM, prepended, preplan, (~>))
import Data.Machine.Plan (PlanT)
import Data.Maybe (catMaybes, fromMaybe, isNothing)
import Data.Proxy (Proxy (..))
import Data.Semigroup (Semigroup (..))
import Data.Text (Text)
import Data.Text qualified as T
import Data.Word (Word64)
import GHC.Eventlog.Live.Config (Config, getEventlogFlushIntervalLeniency)
import GHC.Eventlog.Live.Config qualified as C
import GHC.Eventlog.Live.Logger (Logger, logDebug, logWarn)
import GHC.Eventlog.Live.Options.RtsOpts (RtsOpts (..), parseRtsOpts)
import GHC.Eventlog.Live.Types.Attribute ((~=))
import GHC.Eventlog.Live.Types.HeapProfBreakdown (HeapProfBreakdown)
import GHC.Eventlog.Live.Types.Metrics (KnownMetric, forEachKnownMetric, isMetricInternal)
import GHC.Eventlog.Live.Types.Resource (Resource (..))
import GHC.Eventlog.Live.Types.Time (TimeUnixNano, toMicro)
import GHC.Eventlog.Live.Util.GCD (GCD (..))
import GHC.Exts (inline)
import GHC.IsList (IsList (..))
import GHC.RTS.Events (Event (..), EventInfo, PID)
import GHC.RTS.Events qualified as E
import System.FilePath (splitPath)

-------------------------------------------------------------------------------
-- Run machines with gathered metadata

{- |
@`runWithMetaDataM` logger getEvent callback process@ processes the events in
its input to gather metadata, and when it completes the metadata, it calls the
@callback@ hook with the completed metadata and continues as @process@ with
access to the completed metadata.
-}
runWithMetaDataM ::
  (Monad m) =>
  -- | The logger.
  Logger m ->
  -- | The configuration.
  Config ->
  -- | The function to get an `Event` from an input.
  (i -> Maybe Event) ->
  {- | The callback to run when the metadata is completed.
  This callback /may/ modify the metadata.
  -}
  (MetaData -> m ()) ->
  -- | The continuation of this process.
  ProcessT (WithMetaDataT m) i o ->
  ProcessT m i o
runWithMetaDataM logger config getEvent callback process =
  preplan $
    -- Gather metadata from the input events.
    getMetaData logger config getEvent >>= \(metadata, buffer) -> do
      -- Report that metadata collection has completed.
      lift . logDebug logger $
        "Collected program metadata " <> T.show metadata <> "; buffered " <> T.show (length buffer) <> " non-init events."
      -- Call the callback hook with the completed metadata.
      lift (callback metadata)
      -- Continue as the given process...
      pure $
        -- ...prepending the buffered inputs to its input...
        prepended buffer
          -- ...and run with access to the metadata.
          ~> fitM (`runWithMetaDataT` metadata) process

{- |
Program metadata.
-}
data MetaData = MetaData
  { startTimeUnixNano :: {-# UNPACK #-} !TimeUnixNano
  -- ^ The program start time in nanoseconds since the Unix epoch
  , processId :: {-# UNPACK #-} !PID
  -- ^ The program's process ID.
  , parentProcessId :: !(Maybe PID)
  {- ^ The program's parent process ID.

  This event is not emitted on Windows, which doesn't have process hierarchy.
  -}
  , programArgs :: ![Text]
  -- ^ The program's command-line arguments.
  , programEnv :: !(Maybe [Text])
  -- ^ The program's environment.
  , rtsIdentifier :: !Text
  -- ^ The identifier for the runtime system.
  , heapInfo :: !(Maybe HeapInfo)
  -- ^ The heap information.
  , heapProfInfo :: !(Maybe HeapProfInfo)
  -- ^ The heap profile information.
  , inferredHeapProfBreakdown :: Maybe HeapProfBreakdown
  -- ^ The inferred heap profile breakdown.
  , inferredResource :: Resource
  -- ^ The inferred program resource.
  , inferredRtsOpts :: RtsOpts
  -- ^ The inferred RTS options.
  , inferredTickIntervalMicro :: Int
  -- ^ The inferred tick interval in microseconds.
  , inferredEventlogSortingIntervalMicro :: Int
  -- ^ The inferred eventlog /sorting/ interval in microseconds.
  , inferredEventlogSortingIntervalX :: Int
  -- ^ The inferred eventlog /sorting/ interval in ticks.
  }
  deriving (Show)

{- |
Gathers `MetaData` and yields a `MetaData` record and a buffer of events, then stops.
-}
getMetaData ::
  forall m i x.
  (Monad m) =>
  Logger m ->
  -- | The configuration.
  Config ->
  (i -> Maybe Event) ->
  PlanT (Is i) x m (MetaData, [i])
getMetaData logger config getEvent = start mempty []
 where
  start :: PartialMetaData -> [i] -> PlanT (Is i) x m (MetaData, [i])
  start partial bufferRev =
    await >>= \i ->
      -- Get the event from the input.
      case inline getEvent i of
        -- If the input has no event...
        Nothing ->
          -- ...buffer the input and continue.
          -- TODO: Should we re-emit inputs without events immediately?
          start partial (i : bufferRev)
        -- If the input has an event...
        Just ev
          | -- ...and the event is an init event...
            let evSpec = E.evSpec ev
          , isInit evSpec -> case toPartialMetaData evSpec of
              -- ...and the event contains metadata...
              Just partial' ->
                -- ...swallow the event, update the metadata, and continue.
                start (partial <> partial') bufferRev
              -- ...but the event does not contain metadata...
              Nothing ->
                -- ...buffer the event and continue.
                start partial (i : bufferRev)
          | -- ...but the input is not an init event...
            otherwise -> case toMetaData config partial of
              -- ...and the metadata iconfig s complete...
              Just metadata ->
                -- ...return the metadata and the buffer.
                pure (metadata, reverse bufferRev)
              -- ...but the metadata is not complete...
              Nothing -> do
                -- ...worry a bit at the user...
                lift (logMissingMetaData logger partial (E.evSpec ev))
                -- ...buffer the input and continue.
                start partial (i : bufferRev)

{- |
Get `PartialMetaData` metadata from an `Event`.

If this function returns `PartialMetaData`, exactly one field holds a value.
This is intended to avoid endless pointwise merges of empty `PartialMetaData`,
since there are only a few init events with metadata, but there may be hundreds
or thousands of IPE or cost-centre declarations.
-}
toPartialMetaData :: EventInfo -> Maybe PartialMetaData
toPartialMetaData = \case
  E.HeapInfoGHC{..} ->
    Just mempty{maybeHeapInfo = Just HeapInfo{..}}
  E.HeapProfBegin{..} ->
    Just mempty{maybeHeapProfInfo = Just HeapProfInfo{..}}
  E.OsProcessPid{..} ->
    Just mempty{maybeProcessId = Just pid}
  E.OsProcessParentPid{..} ->
    Just mempty{maybeParentProcessId = Just ppid}
  E.ProgramArgs{..} ->
    Just mempty{maybeProgramArgs = Just args}
  E.ProgramEnv{..} ->
    Just mempty{maybeProgramEnv = Just env}
  E.RtsIdentifier{..} ->
    Just mempty{maybeRtsIdentifier = Just rtsident}
  E.WallClockTime{..} ->
    -- ...construct the singleton partial metadata for start time...
    --
    -- NOTE: This will start overflowing on Sunday, 21 July 2554
    --       23:34:33, UTC. Hey! What's your life like there?
    --
    let !startTimeUnixNano = sec * 1_000_000_000 + fromIntegral nsec
     in Just mempty{maybeStartTimeUnixNano = Just startTimeUnixNano}
  _otherwise -> Nothing

{- |
A monad transformer that carries a `MetaData` value.
-}
newtype WithMetaDataT m a = WithMetaDataT {unWithMetaDataT :: ReaderT MetaData m a}
  deriving newtype (Functor)
  deriving newtype (Applicative)
  deriving newtype (Monad)
  deriving newtype (MonadIO)
  deriving newtype (MonadTrans)

{- |
Provide `MetaData` to an action in `WithMetaDataT`.
-}
runWithMetaDataT :: WithMetaDataT m a -> MetaData -> m a
runWithMetaDataT wma = runReaderT wma.unWithMetaDataT
{-# INLINE runWithMetaDataT #-}

{- |
Get the `MetaData` value in a `WithMetaDataT` monad.
-}
askMetaData :: (Monad m) => WithMetaDataT m MetaData
askMetaData = WithMetaDataT ask

{- |
Get the wall-clock time for an event in nanoseconds.
-}
askTimeUnixNano :: (Monad m) => Event -> WithMetaDataT m TimeUnixNano
askTimeUnixNano ev = (`getTimeUnixNano` ev) <$> askMetaData

{- |
Compute the wall clock time for an event in nanoseconds.
-}
getTimeUnixNano :: MetaData -> Event -> TimeUnixNano
getTimeUnixNano meta ev = meta.startTimeUnixNano + ev.evTime

--------------------------------------------------------------------------------
-- Init Events
--------------------------------------------------------------------------------

{- |
Is this event an init event?

__Warning:__ This function returns @True@ for `E.UserBinaryMessage`, which is
not an init event, but may be used as such by @eventlog-socket@ plugins.
-}
isInit :: EventInfo -> Bool
isInit E.InfoTableProv{} = True
isInit E.HeapInfoGHC{} = True
isInit E.HeapProfCostCentre{} = True
isInit E.OsProcessPid{} = True
isInit E.OsProcessParentPid{} = True
isInit E.RtsIdentifier{} = True
isInit E.ProgramArgs{} = True
isInit E.ProgramEnv{} = True
isInit E.UserBinaryMessage{} = True
isInit E.WallClockTime{} = True
isInit _ = False

--------------------------------------------------------------------------------
-- Heap & Heap Profile Info
--------------------------------------------------------------------------------

data HeapInfo = HeapInfo
  { gens :: !Int
  , maxHeapSize :: !Word64
  , allocAreaSize :: !Word64
  , mblockSize :: !Word64
  , blockSize :: !Word64
  }
  deriving (Show)

data HeapProfInfo = HeapProfInfo
  { heapProfSamplingPeriod :: !Word64
  , heapProfBreakdown :: !HeapProfBreakdown
  , heapProfModuleFilter :: !Text
  , heapProfClosureDescrFilter :: !Text
  , heapProfTypeDescrFilter :: !Text
  , heapProfCostCentreFilter :: !Text
  , heapProfCostCentreStackFilter :: !Text
  , heapProfRetainerFilter :: !Text
  , heapProfBiographyFilter :: !Text
  }
  deriving (Show)

--------------------------------------------------------------------------------
-- Partial Program Metadata
--------------------------------------------------------------------------------

{- |
Partial program metadata.
-}
data PartialMetaData = PartialMetaData
  { maybeStartTimeUnixNano :: !(Maybe TimeUnixNano)
  -- ^ The program start time in nanoseconds since the Unix epoch
  , maybeProcessId :: !(Maybe PID)
  -- ^ The program's process ID.
  , maybeParentProcessId :: !(Maybe PID)
  -- ^ The program's parent process ID.
  , maybeProgramArgs :: !(Maybe [Text])
  -- ^ The program's command-line arguments.
  , maybeProgramEnv :: !(Maybe [Text])
  {- ^ The program's environment.

  This event is not emitted on any recent GHC build, but may be emitted by the user.
  -}
  , maybeRtsIdentifier :: !(Maybe Text)
  -- ^ The identifier for the runtime system.
  , maybeHeapInfo :: !(Maybe HeapInfo)
  -- ^ The heap information.
  , maybeHeapProfInfo :: !(Maybe HeapProfInfo)
  -- ^ The heap profile information.
  }

instance Semigroup PartialMetaData where
  p1 <> p2 =
    PartialMetaData
      { maybeStartTimeUnixNano =
          p1.maybeStartTimeUnixNano <|> p2.maybeStartTimeUnixNano
      , maybeProcessId =
          p1.maybeProcessId <|> p2.maybeProcessId
      , maybeParentProcessId =
          p1.maybeParentProcessId <|> p2.maybeParentProcessId
      , maybeProgramArgs =
          p1.maybeProgramArgs <|> p2.maybeProgramArgs
      , maybeProgramEnv =
          p1.maybeProgramEnv <|> p2.maybeProgramEnv
      , maybeRtsIdentifier =
          p1.maybeRtsIdentifier <|> p2.maybeRtsIdentifier
      , maybeHeapInfo =
          p1.maybeHeapInfo <|> p2.maybeHeapInfo
      , maybeHeapProfInfo =
          p1.maybeHeapProfInfo <|> p2.maybeHeapProfInfo
      }

instance Monoid PartialMetaData where
  mempty =
    PartialMetaData
      { maybeStartTimeUnixNano = Nothing
      , maybeProcessId = Nothing
      , maybeParentProcessId = Nothing
      , maybeProgramArgs = Nothing
      , maybeProgramEnv = Nothing
      , maybeRtsIdentifier = Nothing
      , maybeHeapInfo = Nothing
      , maybeHeapProfInfo = Nothing
      }

{- |
Convert `PartialMetaData` to `MetaData`.
-}
toMetaData ::
  -- | The configuration.
  Config ->
  PartialMetaData ->
  Maybe MetaData
toMetaData config PartialMetaData{..} = do
  startTimeUnixNano <- maybeStartTimeUnixNano
  processId <- maybeProcessId
  let parentProcessId = maybeParentProcessId
  programArgs <- maybeProgramArgs
  let programEnv = maybeProgramEnv
  rtsIdentifier <- maybeRtsIdentifier
  let heapInfo = maybeHeapInfo
  let heapProfInfo = maybeHeapProfInfo
  let inferredRtsOpts = parseRtsOpts programArgs
  -- NOTE: This picks a default value if the @--eventlog-flush-interval@ option
  --       was not passed to the GHC RTS. This should emit a warning.
  let inferredEventlogFlushIntervalS =
        fromMaybe 1 inferredRtsOpts.eventlogFlushIntervalS
  let inferredEventlogSortingIntervalMicro =
        inferEventlogSortingIntervalMicro config inferredEventlogFlushIntervalS
  let inferredTickIntervalMicro =
        inferTickIntervalMicro config inferredEventlogSortingIntervalMicro
  let inferredEventlogSortingIntervalX =
        inferEventlogSortingIntervalX inferredEventlogSortingIntervalMicro inferredTickIntervalMicro
  let baseMetaData =
        MetaData
          { inferredHeapProfBreakdown = undefined
          , inferredResource = undefined
          , ..
          }
  pure
    baseMetaData
      { inferredHeapProfBreakdown = inferHeapProfBreakdown baseMetaData
      , inferredResource = inferResource baseMetaData
      }

{- |
Infer the program heap profile breakdown from the collected metadata.
-}
inferHeapProfBreakdown :: MetaData -> Maybe HeapProfBreakdown
inferHeapProfBreakdown MetaData{..} =
  asum
    [ -- Use the HeapProfBreakdown provided by the HeapProfBegin event.
      -- This event was not emitted as an init event prior to GHC 9.14,
      -- so its unreliable, but it's the preferred source of truth.
      (.heapProfBreakdown) <$> heapProfInfo
    , -- Use the explict -h argument passed to the RTS. This won't work
      -- if the -h argument is compiled into the binary.
      inferredRtsOpts.heapProfBreakdown
    ]

{- |
Infer the program resource from the collected metadata.
-}
inferResource :: MetaData -> Resource
inferResource MetaData{..} =
  Resource . fromList $
    [ "service.name" ~= name
    ]
 where
  name = do
    (path, _args) <- L.uncons programArgs
    parts <- NE.nonEmpty . splitPath . T.unpack $ path
    pure $ NE.last parts

{- |
Infer the tick interval in microseconds.
-}
inferTickIntervalMicro ::
  -- | The configuration.
  Config ->
  -- | The eventlog /sorting/ interval in microseconds.
  Int ->
  Int
inferTickIntervalMicro config eventlogSortingIntervalMicro =
  (.getGCD) $ sconcat (GCD <$> eventlogSortingIntervalMicro NE.:| aggregationIntervalsMicro)
 where
  -- The aggregation intervals in microseconds for each eventlog metric. It's
  -- important to ignore internal metrics, which are aggregated independently
  -- from the eventlog ticks.
  aggregationIntervalsMicro :: [Int]
  aggregationIntervalsMicro = catMaybes (forEachKnownMetric getAggregationIntervalMicro)
   where
    getAggregationIntervalMicro :: forall metric. (KnownMetric metric) => Proxy metric -> Maybe Int
    getAggregationIntervalMicro (metric :: Proxy metric)
      | isMetricInternal metric = Nothing
      | otherwise = C.toAggregationMicro =<< C.getAggregationStrategy (Proxy @"metrics") metric config

{- |
Infer the eventlog /sorting/ interval in microseconds.
-}
inferEventlogSortingIntervalMicro ::
  -- | The configuration.
  Config ->
  -- | The @--eventlog-flush-interval@ in seconds.
  Double ->
  Int
inferEventlogSortingIntervalMicro config eventlogFlushIntervalS =
  round (toMicro (eventlogFlushIntervalS * getEventlogFlushIntervalLeniency config))

{- |
Infer the eventlog /sorting/ interval in ticks.
-}
inferEventlogSortingIntervalX ::
  -- | The eventlog /sorting/ interval in microseconds.
  Int ->
  -- | The tick interval in microseconds.
  Int ->
  Int
inferEventlogSortingIntervalX eventlogSortingIntervalMicro tickIntervalMicro =
  eventlogSortingIntervalMicro `div` tickIntervalMicro

{- |
Emit a warning that states that a non-init event was received before the
metadata was finished, which lists the missing required and optional fields.
-}
logMissingMetaData ::
  Logger m ->
  PartialMetaData ->
  EventInfo ->
  m ()
logMissingMetaData logger partial evSpec =
  logWarn logger $ do
    let required = "[" <> T.intercalate ", " missingRequired <> "]"
    let optional = "[" <> T.intercalate ", " missingOptional <> "]"
    mconcat
      [ "Received non-init event prior to required init event(s) " <> required
      , " and optional init events " <> optional <> ": " <> T.show evSpec
      ]
 where
  missingRequired :: [Text]
  missingRequired =
    concat
      [ ["WallClockTime" | isNothing partial.maybeStartTimeUnixNano]
      , ["OsProcessPid" | isNothing partial.maybeProcessId]
      , ["ProgramArgs" | isNothing partial.maybeProgramArgs]
      , ["RtsIdentifier" | isNothing partial.maybeRtsIdentifier]
      ]

  missingOptional :: [Text]
  missingOptional =
    concat
      [ ["OsProcessParentPid" | isNothing partial.maybeParentProcessId]
      , ["ProgramEnv" | isNothing partial.maybeProgramEnv]
      , ["HeapInfoGHC" | isNothing partial.maybeHeapInfo]
      , ["HeapProfBegin" | isNothing partial.maybeHeapProfInfo]
      ]
