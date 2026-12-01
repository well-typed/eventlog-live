{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE OverloadedStrings #-}

module GHC.Eventlog.Live.Machine.Analysis.Profile (
  -- * Call-stack profiling
  CallStack (..),
  CallStackFrame (..),
  processGhcStackProfilerData,

  -- * Cost-centre profiling
  CostCentreStack (..),
  CostCentreStackFrame (..),
  processProfSampleCostCentreData,
)
where

import Control.Exception (Exception (..))
import Control.Monad (unless, when)
import Control.Monad.IO.Class (MonadIO (..))
import Control.Monad.Trans.Class (MonadTrans (..))
import Data.ByteString.Lazy qualified as BSL
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.List.NonEmpty qualified as NE
import Data.Machine (Is, PlanT, ProcessT, await, construct, repeatedly, yield)
import Data.Map.Strict qualified as M
import Data.Maybe (catMaybes, isNothing, mapMaybe)
import Data.Set qualified as S
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text qualified as Text
import Data.Traversable.Compat (mapAccumM)
import Data.Vector (Vector)
import Data.Vector qualified as V
import Data.Word (Word16, Word32, Word8)
import GHC.Eventlog.Live.Logger (Logger, logError, logWarn)
import GHC.Eventlog.Live.Machine.WithMetaData (WithMetaDataT, askTimeUnixNano)
import GHC.Eventlog.Live.Types.Attribute (Attrs, (~=))
import GHC.Eventlog.Live.Types.Capability (CapNo (..), fromCapabilityId)
import GHC.Eventlog.Live.Types.Profiles (Location (..))
import GHC.Eventlog.Live.Types.Thread (ThreadId (..), fromThreadId)
import GHC.Eventlog.Live.Types.Time (TimeUnixNano)
import GHC.RTS.Events (Event (..))
import GHC.RTS.Events qualified as E
import GHC.Records (HasField (..))
import GHC.Stack.Profiler.Core qualified as GSP
import IpeDB.Database qualified as DB
import IpeDB.Types.CostCentre (CostCentre (..), CostCentreId (..))
import IpeDB.Types.InfoProv (InfoProv (..), InfoProvId (..))
import IpeDB.Types.SrcLoc (Range (..), SrcLoc (..))

--------------------------------------------------------------------------------
-- Processor for `ghc-stack-profiler` call-stack samples
--------------------------------------------------------------------------------

{- |
A GHC call-stack as produced by @ghc-stack-profiler@.
-}
data CallStack = CallStack
  { capNo :: !CapNo
  , threadId :: !ThreadId
  , callStack :: !(Vector CallStackFrame)
  , timeUnixNano :: !TimeUnixNano
  }
  deriving stock (Show)

instance HasField "value" CallStack Word8 where
  getField :: CallStack -> Word8
  getField _s = 1

instance HasField "stack" CallStack (Vector Location) where
  getField :: CallStack -> Vector Location
  getField = fmap toLocation . (.callStack)
   where
    toLocation :: CallStackFrame -> Location
    toLocation = \case
      CallStackFrame _ipId (Just InfoProv{..})
        -- If there's a non-empty ipLabel, use it.
        | not (T.null ipLabel) ->
            Location{name = ipModule <> ":" <> ipLabel, srcLoc = ipSrcLoc}
        -- If there's a non-empty ipName, use it.
        | not (T.null ipName) ->
            Location{name = ipModule <> ":" <> ipName, srcLoc = ipSrcLoc}
      -- Otherwise, there's no helpful location information.
      CallStackFrame ipId maybeInfoProv ->
        Location{name = T.show ipId, srcLoc = maybe UnhelpfulSrcLoc (.ipSrcLoc) maybeInfoProv}
      CallStackMessage name srcLoc ->
        Location{..}

instance HasField "attrs" CallStack Attrs where
  getField :: CallStack -> Attrs
  getField s =
    [ "capNo" ~= s.capNo
    , "thread" ~= s.threadId
    ]

{- |
A GHC call-stack frame as produced by @ghc-stack-profiler@.
-}
data CallStackFrame
  = CallStackFrame !InfoProvId !(Maybe InfoProv)
  | CallStackMessage !Text !SrcLoc
  deriving stock (Show)

{- |
Internal helper.

The internal state for `processGhcStackProfilerData`.
-}
data GhcStackProfilerState = GhcStackProfilerState
  { warnOnDeserializeError :: !Bool
  , callStackChunksRev :: ![GSP.CallStackChunk]
  , timeUnixNanos :: ![TimeUnixNano]
  , symbolTable :: !GSP.IntMapTable
  }

{- |
Internal helper.

The initial state for `processGhcStackProfilerData`.
-}
emptyGhcStackProfilerState :: GhcStackProfilerState
emptyGhcStackProfilerState =
  GhcStackProfilerState
    { warnOnDeserializeError = True
    , callStackChunksRev = []
    , timeUnixNanos = []
    , symbolTable = GSP.emptyIntMapTable
    }

{- |
This machine processes the `E.UserBinaryMessage` events produced by
@ghc-stack-profiler@ into `CallStack` samples.
-}
processGhcStackProfilerData ::
  forall m.
  (MonadIO m) =>
  Logger m ->
  DB.Table InfoProvId InfoProv ->
  ProcessT (WithMetaDataT m) Event CallStack
processGhcStackProfilerData logger infoProvTable =
  construct $ go emptyGhcStackProfilerState
 where
  go :: GhcStackProfilerState -> PlanT (Is Event) CallStack (WithMetaDataT m) ()
  go st =
    await >>= \ev -> do
      case ev.evSpec of
        E.UserBinaryMessage{..} -> do
          case GSP.deserializeEventlogMessage (BSL.fromStrict payload) of
            Left errMsg
              | st.warnOnDeserializeError -> do
                  lift . lift . logWarn logger . T.unlines $
                    [ "Could not parse UserBinaryMessage as ghc-stack-profiler message:"
                    , T.pack errMsg
                    , "If other plugins are communicating via binary eventlog messages, this is expected."
                    ]
                  go st{warnOnDeserializeError = False}
              | otherwise -> go st
            -- If we receive a protocol version, do nothing.
            Right (GSP.ProtocolVersion _protocolVersion) -> do
              go st
            -- If we receive the final call-stack chunk, decode and yield the call-stack, the restart...
            Right (GSP.CallStackFinal callStackChunk) -> do
              let symbolTableReader = GSP.mkIntMapSymbolTableReader st.symbolTable
              let callStackChunks = NE.reverse (callStackChunk :| st.callStackChunksRev)
              timeUnixNano <- lift (askTimeUnixNano ev)
              let !timeUnixNanos = timeUnixNano : st.timeUnixNanos
              callStack <- lift . lift $ decodeCallStack timeUnixNanos symbolTableReader callStackChunks
              unless (V.null callStack.callStack) $ yield callStack
              go
                st
                  { callStackChunksRev = []
                  , timeUnixNanos = []
                  }
            -- If we receive a call-stack chunk, add it to the list of chunks and continue...
            Right (GSP.CallStackChunk callStackChunk) -> do
              lift (askTimeUnixNano ev) >>= \timeUnixNano ->
                go
                  st
                    { callStackChunksRev = callStackChunk : st.callStackChunksRev
                    , timeUnixNanos = timeUnixNano : st.timeUnixNanos
                    }
            -- If we receive a string definition, update the symbol table and continue...
            Right (GSP.StringDef string) -> do
              let !symbolTable' = GSP.insertTextMessage string st.symbolTable
              go st{symbolTable = symbolTable'}
            -- If we receive a source location definition, update the symbol table and continue...
            Right (GSP.SourceLocationDef sourceLocation) ->
              case GSP.insertSourceLocationMessage sourceLocation st.symbolTable of
                Left errMsg -> do
                  lift . lift . logWarn logger . T.unlines $
                    [ "Could not decode source location from ghc-stack-profiler message:"
                    , T.pack (displayException errMsg)
                    ]
                  go st
                Right symbolTable' ->
                  go st{symbolTable = symbolTable'}
        _otherwise -> go st

  decodeCallStack ::
    [TimeUnixNano] ->
    GSP.SymbolTableReader ->
    NonEmpty GSP.CallStackChunk ->
    m CallStack
  decodeCallStack timeUnixNanos symbolTableReader callStackChunks = do
    -- Concatenate the chunks into a full binary call-stack message.
    let !gspBinaryCallStack = GSP.joinCallStackChunks callStackChunks

    -- Decode the binary call-stack and log any decoding errors.
    let !(gspCallStackMessage, decodeErrors) =
          GSP.hydrateEventlogCallStackMessage symbolTableReader gspBinaryCallStack
    let !gspCallStack = GSP.callStack gspCallStackMessage
    unless (null decodeErrors) $
      logWarn logger . T.unlines $
        ["Encountered errors while decoding binary call-stack from ghc-stack-profiler message:"]
          <> [T.pack (displayException decodeError) | decodeError <- decodeErrors]

    -- Extract the IPE IDs and look them up in a single batched database query.
    let getMaybeInfoProvId :: GSP.StackItem -> Maybe InfoProvId
        getMaybeInfoProvId = \case GSP.IpeId iid -> Just (toInfoProvId iid); _otherwise -> Nothing
    let infoProvIds = V.fromList . mapMaybe getMaybeInfoProvId $ gspCallStack
    maybeInfoProvs <- liftIO $ lookups infoProvTable infoProvIds

    -- Convert each `GSP.StackItem` to a `CallStackFrame`.
    let toCallStackFrame :: [Maybe InfoProv] -> GSP.StackItem -> m ([Maybe InfoProv], Maybe CallStackFrame)
        toCallStackFrame (maybeInfoProv : acc) (GSP.IpeId iid) = do
          when (isNothing maybeInfoProv) $
            logWarn logger $
              "Could not resolve IPE ID " <> T.pack (show (toInfoProvId iid))
          pure (acc, Just $! CallStackFrame (toInfoProvId iid) maybeInfoProv)
        toCallStackFrame acc (GSP.UserAnnotation msg maybeSourceLocation) =
          pure (acc, Just $! CallStackMessage (T.pack msg) (toSrcLoc maybeSourceLocation))
        toCallStackFrame [] (GSP.IpeId _iid) = do
          logError logger $
            "Did not receive enough IPEs to annotate each call-stack item. Please report this as a bug."
          pure ([], Nothing)
    callStack <-
      V.fromList . catMaybes . snd
        <$> mapAccumM toCallStackFrame (V.toList maybeInfoProvs) gspCallStack

    let !capNo = fromCapabilityId . GSP.callCapabilityId $ gspCallStackMessage
    let !threadId = fromThreadId . GSP.callThreadId $ gspCallStackMessage
    let !timeUnixNano = minimum timeUnixNanos
    pure CallStack{..}

{- |
Internal helper.

Convert a @ghc-stack-profiler@ `GSP.IpeID` to an `InfoProvId`.
-}
toInfoProvId :: GSP.IpeId -> InfoProvId
toInfoProvId (GSP.MkIpeId x) = InfoProvId x

{- |
Internal helper.

Convert a `GSP.SourceLocation` to a `SrcLoc`.
-}
toSrcLoc :: Maybe GSP.SourceLocation -> SrcLoc
toSrcLoc = \case
  Nothing ->
    UnhelpfulSrcLoc
  Just GSP.MkSourceLocation{fileName, column, line} ->
    SrcLoc (Text.unpack fileName) (Just $! Range'Point column line)

--------------------------------------------------------------------------------
-- Processor for cost-centre stack samples
--------------------------------------------------------------------------------

{- |
A GHC cost-centre stack.
-}
data CostCentreStack = CostCentreStack
  { capNo :: !CapNo
  , costCentreStack :: !(Vector CostCentreStackFrame)
  , timeUnixNano :: !TimeUnixNano
  }
  deriving stock (Show)

instance HasField "value" CostCentreStack Word8 where
  getField :: CostCentreStack -> Word8
  getField _s = 1

instance HasField "stack" CostCentreStack (Vector Location) where
  getField :: CostCentreStack -> Vector Location
  getField = fmap toLocation . (.costCentreStack)
   where
    toLocation :: CostCentreStackFrame -> Location
    toLocation = \case
      CostCentreStackFrame _ccId (Just CostCentre{..})
        -- If there's a non-empty ccLabel, use it.
        | not (T.null ccLabel) ->
            Location{name = ccModule <> ":" <> ccLabel, srcLoc = ccSrcLoc}
      CostCentreStackFrame ccId maybeCostCentre ->
        Location{name = T.show ccId, srcLoc = maybe UnhelpfulSrcLoc (.ccSrcLoc) maybeCostCentre}

instance HasField "attrs" CostCentreStack Attrs where
  getField :: CostCentreStack -> Attrs
  getField s = ["capNo" ~= s.capNo]

{- |
A GHC cost-centre stack frame.
-}
data CostCentreStackFrame
  = CostCentreStackFrame !CostCentreId !(Maybe CostCentre)
  deriving stock (Show)

{- |
This machine processes `E.ProfSampleCostCentre` events into `CostCentreStack` samples.
-}
processProfSampleCostCentreData ::
  forall m.
  (MonadIO m) =>
  Logger m ->
  DB.Table CostCentreId CostCentre ->
  ProcessT (WithMetaDataT m) Event CostCentreStack
processProfSampleCostCentreData logger costCentreTable =
  repeatedly $
    await >>= \ev ->
      case ev.evSpec of
        E.ProfSampleCostCentre{..} -> do
          -- Look up all cost centre IDs in the cost centre stack.
          let !costCentreIds = CostCentreId <$> V.convert profCcsStack
          !maybeCostCentres <- liftIO $ lookups costCentreTable costCentreIds
          -- NOTE: The following is equivalent to `CostCentreStackFrame`, but
          --       logs a warning if the cost centre was not resolved.
          let warnIfNotFound costCentreId maybeCostCentre = do
                lift . when (isNothing maybeCostCentre) $ do
                  logWarn logger . T.pack $
                    "Could not resolve cost centre ID " <> show costCentreId <> " (" <> show costCentreId.value <> ")"
                pure $ CostCentreStackFrame costCentreId maybeCostCentre
          costCentreStack <- lift $ V.zipWithM warnIfNotFound costCentreIds maybeCostCentres

          -- Get the timestamp
          timeUnixNano <- lift (askTimeUnixNano ev)

          -- Yield the cost centre stack.
          let !capNo = CapNo $ fromIntegral @Word16 @Word32 profCap
          yield CostCentreStack{..}
        _otherwise -> pure ()

--------------------------------------------------------------------------------
-- Internal helpers
--------------------------------------------------------------------------------

{- |
Variant of `DB.lookups` that deduplicates keys before performing the database lookup.
-}
lookups :: (Ord k, DB.Key k, DB.Value v) => DB.Table k v -> Vector k -> IO (Vector (Maybe v))
lookups table keys = do
  -- Build a set of keys:
  let !keysSet = S.fromList (V.toList keys)
  if S.size keysSet == V.length keys
    then do
      -- If all keys are unique, we can just perform the database lookup...
      DB.lookups table keys
    else do
      -- Otherwise, we perform the database lookup with the unique keys and resolve them via a map...
      let !keysUniq = V.fromList (S.toAscList keysSet)
      maybeValues <- DB.lookups table keysUniq
      let !keyValueMap = M.fromAscList . V.toList . V.mapMaybe sequence $ V.zip keysUniq maybeValues
      pure $ V.map (`M.lookup` keyValueMap) keys
