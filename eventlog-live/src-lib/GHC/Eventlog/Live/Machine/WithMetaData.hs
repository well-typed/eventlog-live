{- |
Module      : GHC.Eventlog.Live.Machine.WithMetaData
Description : Machines for processing eventlog data.
Stability   : experimental
Portability : portable
-}
module GHC.Eventlog.Live.Machine.WithMetaData (
  WithMetaDataT,
  askMetaData,
  runWithMetaDataM,

  -- * MetaData
  MetaData (..),
  HeapInfo (..),
  HeapProfInfo (..),

  -- * Legacy
  WithMetaData (..),
  setWithMetaData'value,
  withMetaData,
  dropMetaData,
) where

import Control.Applicative (Alternative (..), asum)
import Control.Monad.Trans.Class (MonadTrans (..))
import Control.Monad.Trans.Reader (ReaderT (..), ask)
import Data.Functor ((<&>))
import Data.Machine (Is, Process, ProcessT, await, fitM, mapping, prepended, preplan, traversing, (~>))
import Data.Machine.Plan (PlanT)
import Data.Text (Text)
import Data.Word (Word64)
import GHC.Eventlog.Live.Types.HeapProfBreakdown (HeapProfBreakdown, findHeapProfBreakdown)
import GHC.Eventlog.Live.Types.Time (TimeUnixNano)
import GHC.RTS.Events (Event (..), EventInfo, PID)
import GHC.RTS.Events qualified as E
import GHC.Records (HasField (..))

-------------------------------------------------------------------------------
-- Start time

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
  , heapInfo :: !HeapInfo
  -- ^ The heap information.
  , heapProfInfo :: !(Maybe HeapProfInfo)
  -- ^ The heap profile information.
  , inferredHeapProfBreakdown :: !(Maybe HeapProfBreakdown)
  }
  deriving (Show)

{- |
Values decorated with program meta data.
-}
data WithMetaData a = WithMetaData
  { value :: !a
  , meta :: !MetaData
  }
  deriving (Functor, Show)

instance HasField "timeUnixNano" (WithMetaData Event) TimeUnixNano where
  getField i = i.value.evTime + i.meta.startTimeUnixNano

instance HasField "startTimeUnixNano" (WithMetaData a) TimeUnixNano where
  getField = (.startTimeUnixNano) . (.meta)

instance HasField "processId" (WithMetaData a) PID where
  getField = (.processId) . (.meta)

instance HasField "parentProcessId" (WithMetaData a) (Maybe PID) where
  getField = (.parentProcessId) . (.meta)

instance HasField "programArgs" (WithMetaData a) [Text] where
  getField = (.programArgs) . (.meta)

instance HasField "programEnv" (WithMetaData a) (Maybe [Text]) where
  getField = (.programEnv) . (.meta)

instance HasField "rtsIdentifier" (WithMetaData a) Text where
  getField = (.rtsIdentifier) . (.meta)

instance HasField "heapInfo" (WithMetaData a) HeapInfo where
  getField = (.heapInfo) . (.meta)

instance HasField "heapProfInfo" (WithMetaData a) (Maybe HeapProfInfo) where
  getField = (.heapProfInfo) . (.meta)

instance HasField "inferredHeapProfBreakdown" (WithMetaData a) (Maybe HeapProfBreakdown) where
  getField = (.inferredHeapProfBreakdown) . (.meta)

{- |
Setter for the value of a t`WithMetaData`
-}
setWithMetaData'value :: WithMetaData a -> b -> WithMetaData b
setWithMetaData'value (WithMetaData _a t) b = WithMetaData b t

{- |
Gathers `MetaData` and yields a `MetaData` record and a buffer of events, then stops.
-}
getMetaData :: PlanT (Is Event) x m (MetaData, [Event])
getMetaData = start mempty []
 where
  start partial buffer =
    await >>= \ev -> case E.evSpec ev of
      E.HeapInfoGHC{..} -> do
        let heapInfo = mempty{maybeHeapInfo = Just HeapInfo{..}}
        start (partial <> heapInfo) buffer
      E.HeapProfBegin{..} -> do
        let heapProfInfo = mempty{maybeHeapProfInfo = Just HeapProfInfo{..}}
        start (partial <> heapProfInfo) buffer
      E.OsProcessPid{..} -> do
        let processId = mempty{maybeProcessId = Just pid}
        start (partial <> processId) buffer
      E.OsProcessParentPid{..} -> do
        let parentProcessId = mempty{maybeParentProcessId = Just ppid}
        start (partial <> parentProcessId) buffer
      E.ProgramArgs{..} -> do
        let programArgs = mempty{maybeProgramArgs = Just args}
        start (partial <> programArgs) buffer
      E.ProgramEnv{..} -> do
        let programEnv = mempty{maybeProgramEnv = Just env}
        start (partial <> programEnv) buffer
      E.RtsIdentifier{..} -> do
        let rtsIdentifier = mempty{maybeRtsIdentifier = Just rtsident}
        start (partial <> rtsIdentifier) buffer
      E.WallClockTime{..} -> do
        -- ...construct the singleton partial metadata for start time...
        --
        -- NOTE: This will start overflowing on Sunday, 21 July 2554
        --       23:34:33, UTC. Hey! What's your life like there?
        --
        let !startTimeUnixNano = sec * 1_000_000_000 + fromIntegral nsec
        let !wallClockTime = mempty{maybeStartTimeUnixNano = Just startTimeUnixNano}
        -- ...and combine it with the buffered partial metadata...
        start (partial <> wallClockTime) buffer
      _evSpec
        | -- If the event is any other init event...
          isInitEvent ev -> do
            -- ...buffer it and continue...
            start partial (ev : buffer)
        | -- If the event is some non-init event and the metadata is complete...
          Just metadata <- toMetaData partial -> do
            -- ...yield all the buffered events...[
            pure (metadata, reverse buffer)
        | -- If the event is some non-init event, but the metadata is incomplete...
          otherwise ->
            -- ...wait for the missing init event...
            start partial (ev : buffer)

{- |
A monad transformer that carries a `MetaData` value.
-}
newtype WithMetaDataT m a = WithMetaDataT {runWithMetaDataT :: ReaderT MetaData m a}
  deriving newtype (Functor)
  deriving newtype (Applicative)
  deriving newtype (Monad)
  deriving newtype (MonadTrans)

{- |
Get the `MetaData` value in a `WithMetaDataT` monad.
-}
askMetaData :: (Monad m) => WithMetaDataT m MetaData
askMetaData = WithMetaDataT ask

{- |
@`runWithMetaDataM` logger proc@ gathers `MetaData`
-}
runWithMetaDataM :: (Monad m) => ProcessT (WithMetaDataT m) Event r -> ProcessT m Event r
runWithMetaDataM proc =
  preplan $
    getMetaData <&> \(metadata, buffer) ->
      prepended buffer ~> fitM (\action -> runReaderT action.runWithMetaDataT metadata) proc

{- |
Wrap every event in t`WithMetaData`. Every event after `E.WallClockTime` will
have its start time field set to `Just` the process start time.

This machine swallows the first and only `E.WallClockTime` event.
-}
withMetaData :: forall m. (Monad m) => ProcessT m Event (WithMetaData Event)
withMetaData = runWithMetaDataM (traversing ((<$> askMetaData) . WithMetaData))

{- |
Drop the t`WithMetaData` wrapper.
-}
dropMetaData :: Process (WithMetaData a) a
dropMetaData = mapping (.value)

--------------------------------------------------------------------------------
-- Init Events
--------------------------------------------------------------------------------

{- |
Is this event an init event?

__Warning:__ This function returns @True@ for `E.UserBinaryMessage`, which is
not an init event, but may be used as such by @eventlog-socket@ plugins.
-}
isInitEvent :: Event -> Bool
isInitEvent = isInitEventInfo . E.evSpec
 where
  isInitEventInfo :: EventInfo -> Bool
  isInitEventInfo E.InfoTableProv{} = True
  isInitEventInfo E.HeapInfoGHC{} = True
  isInitEventInfo E.HeapProfCostCentre{} = True
  isInitEventInfo E.OsProcessPid{} = True
  isInitEventInfo E.OsProcessParentPid{} = True
  isInitEventInfo E.RtsIdentifier{} = True
  isInitEventInfo E.ProgramArgs{} = True
  isInitEventInfo E.ProgramEnv{} = True
  isInitEventInfo E.UserBinaryMessage{} = True
  isInitEventInfo E.WallClockTime{} = True
  isInitEventInfo _ = False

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
toMetaData :: PartialMetaData -> Maybe MetaData
toMetaData PartialMetaData{..} = do
  startTimeUnixNano <- maybeStartTimeUnixNano
  processId <- maybeProcessId
  let parentProcessId = maybeParentProcessId
  programArgs <- maybeProgramArgs
  let programEnv = maybeProgramEnv
  rtsIdentifier <- maybeRtsIdentifier
  heapInfo <- maybeHeapInfo
  let heapProfInfo = maybeHeapProfInfo
  let inferredHeapProfBreakdown =
        asum
          [ -- Use the HeapProfBreakdown provided by the HeapProfBegin event.
            -- This event was not emitted as an init event prior to GHC 9.14,
            -- so its unreliable, but it's the preferred source of truth.
            (.heapProfBreakdown) <$> maybeHeapProfInfo
          , -- Use the explict -h argument passed to the RTS. This won't work
            -- if the -h argument is compiled into the binary.
            findHeapProfBreakdown programArgs
          ]
  pure MetaData{..}
