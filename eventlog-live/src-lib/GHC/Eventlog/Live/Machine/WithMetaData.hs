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
import Control.Monad (unless)
import Control.Monad.IO.Class (MonadIO)
import Control.Monad.Trans.Class (MonadTrans (..))
import Control.Monad.Trans.Reader (ReaderT (..), ask)
import Data.Foldable (for_)
import Data.List qualified as L
import Data.List.NonEmpty qualified as NE
import Data.Machine (Is, ProcessT, await, fitM, prepended, preplan, (~>))
import Data.Machine.Plan (PlanT)
import Data.Maybe (isNothing)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Word (Word64)
import GHC.Eventlog.Live.Logger (Logger, logDebug, logWarn)
import GHC.Eventlog.Live.Options.RtsOpts (RtsOpts (..), parseRtsOpts)
import GHC.Eventlog.Live.Types.Attribute ((~=))
import GHC.Eventlog.Live.Types.HeapProfBreakdown (HeapProfBreakdown)
import GHC.Eventlog.Live.Types.Resource (Resource (..))
import GHC.Eventlog.Live.Types.Time (TimeUnixNano)
import GHC.IsList (IsList (..))
import GHC.RTS.Events (Event (..), EventInfo, PID)
import GHC.RTS.Events qualified as E
import System.FilePath (splitPath)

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
  }
  deriving (Show)

{- |
Gathers `MetaData` and yields a `MetaData` record and a buffer of events, then stops.
-}
getMetaData ::
  (Monad m) =>
  Logger m ->
  (i -> Maybe Event) ->
  PlanT (Is i) x m (MetaData, [i])
getMetaData logger getEvent = start mempty []
 where
  start partial buffer =
    await >>= \i -> case E.evSpec <$> getEvent i of
      Just E.HeapInfoGHC{..} -> do
        let heapInfo = mempty{maybeHeapInfo = Just HeapInfo{..}}
        start (partial <> heapInfo) buffer
      Just E.HeapProfBegin{..} -> do
        let heapProfInfo = mempty{maybeHeapProfInfo = Just HeapProfInfo{..}}
        start (partial <> heapProfInfo) buffer
      Just E.OsProcessPid{..} -> do
        let processId = mempty{maybeProcessId = Just pid}
        start (partial <> processId) buffer
      Just E.OsProcessParentPid{..} -> do
        let parentProcessId = mempty{maybeParentProcessId = Just ppid}
        start (partial <> parentProcessId) buffer
      Just E.ProgramArgs{..} -> do
        let programArgs = mempty{maybeProgramArgs = Just args}
        start (partial <> programArgs) buffer
      Just E.ProgramEnv{..} -> do
        let programEnv = mempty{maybeProgramEnv = Just env}
        start (partial <> programEnv) buffer
      Just E.RtsIdentifier{..} -> do
        let rtsIdentifier = mempty{maybeRtsIdentifier = Just rtsident}
        start (partial <> rtsIdentifier) buffer
      Just E.WallClockTime{..} -> do
        -- ...construct the singleton partial metadata for start time...
        --
        -- NOTE: This will start overflowing on Sunday, 21 July 2554
        --       23:34:33, UTC. Hey! What's your life like there?
        --
        let !startTimeUnixNano = sec * 1_000_000_000 + fromIntegral nsec
        let !wallClockTime = mempty{maybeStartTimeUnixNano = Just startTimeUnixNano}
        -- ...and combine it with the buffered partial metadata...
        start (partial <> wallClockTime) buffer
      maybeEventInfo
        | -- If the input is some non-init event and the metadata is complete...
          maybe False (not . isInit) maybeEventInfo
        , Just metadata <- toMetaData partial ->
            -- ...yield all the buffered events...[
            pure (metadata, reverse buffer)
        | -- Otherwise, the metadata is incomplete, so...
          otherwise -> do
            -- ...if the input is some non-init event, worry about it...
            for_ maybeEventInfo $ \ev ->
              unless (isInit ev) . lift . logWarn logger $ do
                let required = "[" <> T.intercalate ", " (missingRequired partial) <> "]"
                let optional = "[" <> T.intercalate ", " (missingOptional partial) <> "]"
                mconcat
                  [ "Received non-init event prior to required init event(s) " <> required
                  , " and optional init events " <> optional <> ": " <> T.show ev
                  ]
            -- ...buffer the input and wait for the missing init event...
            start partial (i : buffer)

{- |
A monad transformer that carries a `MetaData` value.
-}
newtype WithMetaDataT m a = WithMetaDataT {runWithMetaDataT :: ReaderT MetaData m a}
  deriving newtype (Functor)
  deriving newtype (Applicative)
  deriving newtype (Monad)
  deriving newtype (MonadIO)
  deriving newtype (MonadTrans)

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

{- |
@`runWithMetaDataM` logger proc@ gathers `MetaData`
-}
runWithMetaDataM ::
  (Monad m) =>
  Logger m ->
  (i -> Maybe Event) ->
  ProcessT (WithMetaDataT m) i o ->
  ProcessT m i o
runWithMetaDataM logger getEvent processor =
  preplan $
    getMetaData logger getEvent >>= \(metadata, buffer) -> do
      lift . logDebug logger $
        "Collected program metadata " <> T.show metadata <> "; buffered " <> T.show (length buffer) <> " non-init events."
      pure $
        prepended buffer
          ~> fitM (\action -> runReaderT action.runWithMetaDataT metadata) processor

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
toMetaData :: PartialMetaData -> Maybe MetaData
toMetaData PartialMetaData{..} = do
  startTimeUnixNano <- maybeStartTimeUnixNano
  processId <- maybeProcessId
  let parentProcessId = maybeParentProcessId
  programArgs <- maybeProgramArgs
  let programEnv = maybeProgramEnv
  rtsIdentifier <- maybeRtsIdentifier
  let heapInfo = maybeHeapInfo
  let heapProfInfo = maybeHeapProfInfo
  let baseMetaData =
        MetaData
          { inferredHeapProfBreakdown = undefined
          , inferredResource = undefined
          , inferredRtsOpts = parseRtsOpts programArgs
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

missingRequired :: PartialMetaData -> [Text]
missingRequired PartialMetaData{..} =
  concat
    [ ["WallClockTime" | isNothing maybeStartTimeUnixNano]
    , ["OsProcessPid" | isNothing maybeProcessId]
    , ["ProgramArgs" | isNothing maybeProgramArgs]
    , ["RtsIdentifier" | isNothing maybeRtsIdentifier]
    ]

missingOptional :: PartialMetaData -> [Text]
missingOptional PartialMetaData{..} =
  concat
    [ ["OsProcessParentPid" | isNothing maybeParentProcessId]
    , ["ProgramEnv" | isNothing maybeProgramEnv]
    , ["HeapInfoGHC" | isNothing maybeHeapInfo]
    , ["HeapProfBegin" | isNothing maybeHeapProfInfo]
    ]
