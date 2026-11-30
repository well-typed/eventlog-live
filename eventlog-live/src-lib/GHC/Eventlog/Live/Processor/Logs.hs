{- |
Module      : GHC.Eventlog.Live.Processor.Logs
Description : Log Processors for OTLP.
Stability   : experimental
Portability : portable
-}
module GHC.Eventlog.Live.Processor.Logs (
  processLogEvents,
)
where

import Control.Monad.IO.Class (MonadIO (..))
import Data.DList (DList)
import Data.DList qualified as D
import Data.Data (Proxy (..))
import Data.Machine (ProcessT, mapping, (~>))
import GHC.Eventlog.Live.Config (FullConfig (..))
import GHC.Eventlog.Live.Machine.Analysis.Log qualified as M
import GHC.Eventlog.Live.Machine.Analysis.Thread qualified as M
import GHC.Eventlog.Live.Machine.Core (Tick)
import GHC.Eventlog.Live.Machine.Core qualified as M
import GHC.Eventlog.Live.Machine.WithMetaData (WithMetaDataT)
import GHC.Eventlog.Live.Processor.Core.Logs (process)
import GHC.Eventlog.Live.Types.Logs (SomeLogs (..))
import GHC.RTS.Events (Event (..))

--------------------------------------------------------------------------------
-- processLogEvents
--------------------------------------------------------------------------------

processLogEvents ::
  (MonadIO m) =>
  FullConfig ->
  ProcessT (WithMetaDataT m) (Tick Event) (Tick (DList SomeLogs))
processLogEvents fullConfig =
  M.fanoutTick
    [ processThreadLabel fullConfig
        ~> M.liftTick (mapping D.singleton)
    , processUserMarker fullConfig
        ~> M.liftTick (mapping D.singleton)
    , processUserMessage fullConfig
        ~> M.liftTick (mapping D.singleton)
    ]

--------------------------------------------------------------------------------
-- UserMessage

processUserMessage ::
  (Monad m) =>
  FullConfig ->
  ProcessT (WithMetaDataT m) (Tick Event) (Tick SomeLogs)
processUserMessage =
  process (Proxy @"userMessage") M.processUserMessage

--------------------------------------------------------------------------------
-- UserMarker

processUserMarker ::
  (Monad m) =>
  FullConfig ->
  ProcessT (WithMetaDataT m) (Tick Event) (Tick SomeLogs)
processUserMarker =
  process (Proxy @"userMarker") M.processUserMarker

--------------------------------------------------------------------------------
-- ThreadLabel

processThreadLabel ::
  (Monad m) =>
  FullConfig ->
  ProcessT (WithMetaDataT m) (Tick Event) (Tick SomeLogs)
processThreadLabel =
  process (Proxy @"threadLabel") M.processThreadLabel
