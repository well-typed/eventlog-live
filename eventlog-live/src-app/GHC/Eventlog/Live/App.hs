{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE OverloadedStrings #-}

{- |
Module      : GHC.Eventlog.Live.App
Description : The implementation of @eventlog-live@.
Stability   : experimental
Portability : portable
-}
module GHC.Eventlog.Live.App (
  main,
) where

import Control.Concurrent (ThreadId, forkIO)
import Control.Concurrent.Chan (Chan, newChan)
import Control.Concurrent.LossyChan (InChan)
import Control.Concurrent.LossyChan qualified as LC
import Control.Concurrent.MVar (MVar, newEmptyMVar, putMVar, readMVar)
import Control.Exception (SomeException, bracket_, catch, finally, mask_)
import Control.Monad.IO.Class (MonadIO (..))
import Control.Monad.Trans.Class (MonadTrans (..))
import Control.Monad.Trans.Except (runExceptT)
import Data.DList qualified as D
import Data.Default (Default (..))
import Data.Foldable (for_)
import Data.Functor (void)
import Data.IORef (atomicModifyIORef', atomicWriteIORef, newIORef)
import Data.Machine (MachineT, ProcessT, asParts, await, filtered, mapping, repeatedly, runT_, stopped, (~>))
import Data.Maybe (fromJust, fromMaybe, isNothing)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Void (Void, absurd)
import GHC.Debug.Stub.Compat (withMyGhcDebug)
import GHC.Eventlog.Live.App.Environment (OpenTelemetrySdkOptions (..), ResourceAttributes, ServiceName (..), lookupLogLevel, lookupOpenTelemetrySdkOptions, toResource)
import GHC.Eventlog.Live.App.Exporter.Otlp (exportToOtlp)
import GHC.Eventlog.Live.App.Exporter.Otlp.Core (withExporters)
import GHC.Eventlog.Live.App.Options (MyDebugOptions (..), OpenTelemetryOptions (openTelemetryExporter), Options (..), options)
import GHC.Eventlog.Live.App.Server (ControlHooks (..), ServerHandle (..), startServer)
import GHC.Eventlog.Live.Config (FullConfig (..), toBatchIntervalMs, toBatches)
import GHC.Eventlog.Live.Config qualified as C
import GHC.Eventlog.Live.Logger (InternalMetric (..), InternalTelemetry, LogChan, Logger, Scoped, chanLogger, chanSource, filterBySeverity, logDebug, logException, logFatal, logInfo, logMetric, logTick, lossyChanSource, mkStderrLogger, withScope)
import GHC.Eventlog.Live.Machine.Core (Tick (..), dropTick, onlyTick, toMaybe)
import GHC.Eventlog.Live.Machine.Core qualified as M
import GHC.Eventlog.Live.Machine.Source (VarState (..))
import GHC.Eventlog.Live.Machine.Validate (validateInput)
import GHC.Eventlog.Live.Machine.WithMetaData (MetaData (..), runWithMetaDataM)
import GHC.Eventlog.Live.Processor (ExportRequest, processEventlogTelemetry, processInternalTelemetry)
import GHC.Eventlog.Live.Source (runWithEventlogSourceHandle, withEventlogSourceHandle)
import GHC.Eventlog.Live.Source.Core (EventlogSourceHandle)
import GHC.Eventlog.Live.Types.Attribute (AttrValue (..), (~=))
import GHC.Eventlog.Live.Types.InstrumentationScope (InstrumentationScope (..))
import GHC.Eventlog.Live.Types.Resource (Resource (..), ServiceInstanceId, getInstanceId, getName, withInstanceId)
import GHC.Eventlog.Socket.Compat (startMyEventlogSocket)
import GHC.IsList (IsList (..))
import GHC.RTS.Events (Event (..))
import GHC.RTS.Events qualified as E
import GHC.Stack.Profiler.Compat (withGhcStackProfiler)
import IpeDB.Database qualified as DB
import IpeDB.Types.CostCentre qualified as CC
import IpeDB.Types.InfoProv qualified as IP
import Options.Applicative qualified as O
import Paths_eventlog_live qualified as App
import System.Exit (die)

{-

TODO:

- Start the internal telemetry processor thread from within the metadata callback,
  so that it can be started with access to the flush interval.
- Refactor the OTLP exporter into two processes:

  1. The first process transforms export requests into OTLP export requests and
     writes them to a new queue. This process should be started from within the
     metadata callback, so that it has access to the flush interval.
  2. The second process exports any OTLP export requests that it finds in the
     queue. In the future, this should be refactored to do something more clever.
     Specifically, it should merge OTLP export requests for different resources.
     Moreover, we should remove the export option from the configuration file,
     ...

  Restart: We should remove the export option from the configuration file, since
  it's no longer useful when we merge multiple sources, since setting everything
  to 5s means that each process exports every 5s and these exports may be inter-
  leaved in non-trivial ways resulting in exports happening more frequently.
  Instead, exports to the viewer server should happen eagerly, whenever a request
  is ready to go, and exports to the OTLP server should happen at a global clock.

-}

-- 2025-09-22:
-- Once `cabal2nix` supports Cabal 3.12, this can once again use the value from:
-- `PackageInfo_eventlog_live.name`.
appName :: Text
appName = "eventlog-live"

appScope :: InstrumentationScope
appScope = InstrumentationScope{name = appName, version = App.version}

appResource :: Resource
appResource =
  Resource
    { attrs =
        [ "service.name" ~= appName
        , "service.version" ~= App.version
        ]
    }

{- |
The main function for @eventlog-live@.
-}
main :: IO ()
main =
  withGhcStackProfiler $ do
    -- Parse the command-line options
    Options{..} <- O.execParser options

    -- Create a queue for internal telemetry
    internalTelemetryQueue <- newChan

    -- Create a queue for export requests
    (exportRequestInChan, exportRequestOutChan) <- LC.new 8

    -- Construct a logger
    -- NOTE: Reading the OTEL log level here means that it cannot later be
    --       set from the environment variables passed in via the eventlog.
    logLevel <- either die pure =<< runExceptT lookupLogLevel
    stderrLogger <- mkStderrLogger
    let logger = filterBySeverity logLevel (stderrLogger <> chanLogger internalTelemetryQueue)

    -- Lookup the OpenTelemetry exporter options and the service resource attributes
    -- NOTE: Reading the OTEL SDK options here means that it cannot later be
    --       set from the environment variables passed in via the eventlog.
    OpenTelemetrySdkOptions{..} <-
      either die pure =<< runExceptT (lookupOpenTelemetrySdkOptions logger)

    -- Instument THIS PROGRAM with eventlog-socket and/or ghc-debug.
    let MyDebugOptions{..} = myDebugOptions
    startMyEventlogSocket logger maybeMyEventlogSocket
    withMyGhcDebug logger maybeMyGhcDebugSocket $ do
      --
      -- Start the server.
      server <- startServer logger serverOptions exportRequestInChan

      -- Read the configuration file.
      -- NOTE: Reading the configuration file here means it'll be shared by
      --       all services, rather than being configurable per service.
      let readConfigFile configFile = do
            logDebug logger $ "Reading configuration file from " <> T.pack configFile
            config <- either (logFatal logger . T.pack) pure =<< C.readConfigFile configFile
            logDebug logger $ "Configuration file:\n" <> C.prettyConfig config
            pure config

      -- Read the configuration file and add derived settings.
      -- TODO: The notion of a full config must be localised to each service.
      fullConfig <-
        C.toFullConfig eventlogFlushIntervalS eventlogFlushIntervalLeniency
          <$> maybe (pure def) readConfigFile maybeConfigFile
      logDebug logger $
        "Batch interval is " <> T.pack (show fullConfig.batchIntervalMs) <> "ms"
      logDebug logger $
        "Eventlog flush interval is " <> T.pack (show fullConfig.eventlogFlushIntervalX) <> "x"

      -- Find the service name, if any:
      -- TODO: This must be localised to each service.
      let !serviceName =
            fromMaybe (ServiceName "undefined") $
              (.serviceName) =<< maybeResourceAttributes

      -- Create a resource to represent the monitored process.
      -- TODO: This must be localised to each service.
      eventlogResource <-
        withInstanceId
          Resource
            { attrs =
                fromList $
                  uncurry (~=) <$> maybe [] (.attributes) maybeResourceAttributes
            }

      -- Create machine to process eventlog into export requests.
      let eventlogProcessor ccdb ipedb =
            M.fanoutTick
              [ -- Log a warning if no input has been received after 10 ticks.
                validateInput logger 10
              , -- Log event counts.
                countEvents logger
              , -- Log ticks.
                logTicks logger
              , -- If no cost-centre database was provided, index the cost-centre events.
                dropTick
                  ~> filtered isInfoTableProv
                  ~> indexCostCentreEvents (ccdb `onlyIf` isNothing maybeCCDBPath)
              , -- If no info-prov database was provided, index the info-prov events.
                dropTick
                  ~> filtered isCostCentre
                  ~> indexInfoProvEvents (ipedb `onlyIf` isNothing maybeIpeDBPath)
              , -- Process the eventlog events.
                M.liftTick (filtered (\ev -> not (isCostCentre ev || isInfoTableProv ev)))
                  ~> runWithMetaDataM
                    logger
                    toMaybe
                    _
                    ( processEventlogTelemetry logger fullConfig eventlogResource appScope maybeHeapProfBreakdown ccdb ipedb
                        ~> M.liftTick (mapping D.singleton)
                    )
              ]
              ~> M.liftTick asParts
              ~> sending exportRequestInChan

      -- Create thread to process eventlog into export requests.
      eventlogProcessorHandle <-
        withScope "eventlogProcessor" logger $ \logger' ->
          fork logger' $ do
            DB.withNewSession def $ \session -> do
              withCostCentreTable maybeCCDBPath session $ \ccdb ->
                withInfoProvTable maybeIpeDBPath session $ \ipedb ->
                  withEventlogSourceHandle
                    logger'
                    eventlogSocketTimeoutS
                    eventlogSocketTimeoutExponent
                    eventlogSourceOptions
                    $ \eventlogSourceHandle -> do
                      -- Notify the control server of the connection status.
                      let newConnection = server.controlHooks.notifyNewConnection serviceName eventlogSourceHandle
                      let endConnection = server.controlHooks.notifyEndConnection serviceName
                      bracket_ newConnection endConnection $
                        -- Run the eventlog processor.
                        runWithEventlogSourceHandle
                          logger'
                          eventlogSourceHandle
                          fullConfig.batchIntervalMs
                          Nothing
                          maybeEventlogLogFile
                          (eventlogProcessor ccdb ipedb)

      -- Create a resource to represent the eventlog-live process.
      let internalResource :: Resource
          internalResource =
            Resource
              { attrs =
                  [ "service.name" ~= AttrText (appName <> "-for-" <> serviceName.serviceName)
                  , "service.version" ~= App.version
                  ]
              }

      -- Create thread to process internal telemetry into export requests.
      let internalTelemetryProcessor =
            runT_ $
              chanSource internalTelemetryQueue
                ~> processInternalTelemetry fullConfig internalResource appScope
                -- NOTE: eventlogProcessor writes ticks to the exportRequestInChan,
                --       and we don't want to duplicate those.
                ~> dropTick
                ~> mapping Item
                ~> sending exportRequestInChan
      internalTelemetryProcessorHandle <-
        withScope "internalTelemetryProcessor" logger $ \logger' ->
          fork logger' internalTelemetryProcessor

      -- Create machine to process export requests.
      let otelExporter =
            withExporters logger exporterOptions $ \exporters ->
              runT_ $
                lossyChanSource exportRequestOutChan
                  ~> exportToOtlp logger fullConfig exporters
      maybeExportRequestProcessorHandle <-
        withScope "otelExporter" logger $ \logger' ->
          if openTelemetryOptions.openTelemetryExporter
            then Just <$> fork logger' otelExporter
            else pure Nothing

      -- Wait for these threads to finish, then exit.
      join eventlogProcessorHandle
      join internalTelemetryProcessorHandle
      for_ maybeExportRequestProcessorHandle join
      server.stop

{- |
Start a telemetry processor for one application.
-}
startProcessor ::
  -- | The shared @stderr@ logger.
  Logger IO ->
  -- | The shared configuration.
  C.Config ->
  -- | The eventlog flush interval leniency.
  Double ->
  -- | The shared cost-centre table.
  CCTable ->
  -- | Whether the cost-centre table is final or should be updated.
  Bool ->
  -- | The shared IPE table.
  IPTable ->
  -- | Whether the IPE table is final or should be updated.
  Bool ->
  -- | The hooks for the shared control server.
  ControlHooks ->
  -- | Any shared resource attributes.
  Maybe ResourceAttributes ->
  -- | The source handle for the monitored application.
  EventlogSourceHandle ->
  -- | The channel for output export requests.
  InChan ExportRequest ->
  IO ()
startProcessor
  sharedLogger
  config
  eventlogFlushIntervalLeniency
  ccdb
  ccdbIsFinal
  ipedb
  ipedbIsFinal
  controlHooks
  maybeResourceAttributes
  eventlogSourceHandle
  exportRequestInChan = do
    --
    -- Create the resource that represents the monitored application.
    -- If none was given, withInstanceId generates an instance ID.
    resource <- withInstanceId (maybe mempty toResource maybeResourceAttributes)

    -- Get the instance ID from the resource.
    -- Using fromJust is safe as withInstanceId guarantees an instance ID.
    let instanceId = fromJust (getInstanceId resource)

    -- Create a channel for internal telemetry as well as a logger that uses
    -- this channel, scoped to the current application's instance ID.
    withScopedChanLogger instanceId sharedLogger $ \logChan logger -> do
      --
      -- Create a reference for the tick interval.
      tickIntervalMicroRef <- newIORef (Recheck (toMicro 1))

      -- Create a list of finalisers to run when the pipeline finishes.
      finalisersRef <- newIORef @[IO ()] []
      let addFinaliser finaliser =
            atomicModifyIORef' finalisersRef (\finalisers -> (finaliser : finalisers, ()))

      -- Create the hook that fires when the metadata is completed.
      let onMetaDataCompleted :: MetaData -> IO ()
          onMetaDataCompleted metadata = do
            --
            -- Get the service name.
            -- Using fromJust is safe as the inferredResource is guaranteed to have a name.
            let name = fromJust (getName (resource <> metadata.inferredResource))

            -- Notify the control server.
            void . mask_ $ do
              controlHooks.notifyNewConnection name instanceId eventlogSourceHandle
              addFinaliser (controlHooks.notifyEndConnection name instanceId)

            -- Determine the tick interval and the eventlog flush interval in ticks.
            let !eventlogFlushIntervalWithLeniencyS =
                  metadata.eventlogFlushIntervalS * eventlogFlushIntervalLeniency
            let !tickIntervalMilli =
                  toBatchIntervalMs eventlogFlushIntervalWithLeniencyS config
            let !tickIntervalMicro =
                  tickIntervalMilli * 1_000
            let !eventlogFlushIntervalX =
                  toBatches tickIntervalMilli eventlogFlushIntervalWithLeniencyS

            -- Set the tick interval.
            -- This sends the updated tick interval to eventlogSourceTickWith,
            -- and ensures that it won't continue to check for future updates.
            atomicWriteIORef tickIntervalMicroRef (Forever tickIntervalMicro)

      -- Create the machine that processes eventlog data into export requests.
      let eventlogProcessor :: ProcessT IO (Tick Event) Void
          eventlogProcessor =
            M.fanoutTick
              [ -- Log a warning if no input has been received after 10 ticks.
                validateInput logger 10
              , -- Log event counts.
                countEvents logger
              , -- Log ticks.
                logTicks logger
              , -- Index cost-centre events.
                if ccdbIsFinal
                  then stopped
                  else dropTick ~> DB.indexer CC.toCostCentre def ccdb ~> mapping absurd
              , -- Index info-prov events.
                if ipedbIsFinal
                  then stopped
                  else dropTick ~> DB.indexer IP.toInfoProv def ipedb ~> mapping absurd
              , -- Process the eventlog events.
                runWithMetaDataM logger toMaybe onMetaDataCompleted $
                  _
              ]
              ~> dropTick
              ~> asParts
              ~> sending exportRequestInChan

      -- Create the machine that processes internal telemetry into export requests.
      let logProcessor =
            chanSource logChan
              ~> processInternalTelemetry _ appResource appScope
              ~> dropTick
              ~> sending exportRequestInChan
      _

withScopedChanLogger :: ServiceInstanceId -> Logger IO -> (LogChan -> Logger IO -> IO r) -> IO r
withScopedChanLogger instanceId shared action =
  newChan >>= \logChan ->
    withScope instanceId.text (shared <> chanLogger logChan) $
      action logChan

-- Log all ticks.
logTicks :: (Monad m) => Logger m -> ProcessT m (Tick x) y
logTicks logger = onlyTick ~> logTicks'
 where
  logTicks' = repeatedly $ await >>= lift . logTick logger

-- Count all input events.
countEvents :: (Monad m) => Logger m -> ProcessT m (Tick x) y
countEvents logger =
  M.batchByTickList ~> countEvents'
 where
  countEvents' = repeatedly $ await >>= lift . logMetric logger EventCount . fromIntegral . length

-- Run an action with access to a cost-centre table.
withCostCentreTable :: Maybe FilePath -> DB.Session -> (DB.Table CC.CostCentreId CC.CostCentre -> IO ()) -> IO ()
withCostCentreTable maybeCCDBPath session =
  maybe
    (DB.withNewTable session def)
    (\ccDBPath -> DB.withTableFrom session ccDBPath def)
    maybeCCDBPath

-- Is this event a cost-centre event?
isCostCentre :: Event -> Bool
isCostCentre ev
  | E.HeapProfCostCentre{} <- ev.evSpec = True
  | otherwise = False

-- Run an action with access to an info-prov table.
withInfoProvTable :: Maybe FilePath -> DB.Session -> (DB.Table IP.InfoProvId IP.InfoProv -> IO ()) -> IO ()
withInfoProvTable maybeIpeDBPath session =
  maybe
    (DB.withNewTable session def)
    (\ipeDBPath -> DB.withTableFrom session ipeDBPath def)
    maybeIpeDBPath

--------------------------------------------------------------------------------
-- Internal helpers
--------------------------------------------------------------------------------

-- A machine that sends values to a `Chan`.
sending :: LC.InChan a -> ProcessT IO a Void
sending chan = repeatedly $ await >>= liftIO . LC.send chan

data ThreadHandle = ThreadHandle {threadId :: ThreadId, finished :: MVar ()}

fork :: Logger IO -> IO () -> IO ThreadHandle
fork logger action = do
  finished <- newEmptyMVar
  threadId <- forkIO $ do
    let finish :: IO ()
        finish = logInfo logger "thread finished" >> putMVar finished ()
        handler :: SomeException -> IO ()
        handler = logException logger
    (action `catch` handler) `finally` finish
  pure ThreadHandle{..}

join :: ThreadHandle -> IO ()
join ThreadHandle{..} =
  readMVar finished

onlyIf :: a -> Bool -> Maybe a
onlyIf a b =
  if b then Just a else Nothing

-- | The type of the IPE table.
type IPTable = DB.Table IP.InfoProvId IP.InfoProv

-- | The type of the cost-centre table.
type CCTable = DB.Table CC.CostCentreId CC.CostCentre
