{- |
Module      : GHC.Eventlog.Live.Processor.Core.Logs
Description : Profile Processors for OTLP.
Stability   : experimental
Portability : portable
-}
module GHC.Eventlog.Live.Processor.Core.Logs (
  process,
)
where

import Data.DList qualified as D
import Data.Machine (ProcessT, mapping, (~>))
import Data.Proxy (Proxy (..))
import GHC.Eventlog.Live.Config (Config)
import GHC.Eventlog.Live.Config qualified as C
import GHC.Eventlog.Live.Machine.Core (Tick)
import GHC.Eventlog.Live.Machine.Core qualified as M
import GHC.Eventlog.Live.Processor.Core (runIf)
import GHC.Eventlog.Live.Types.Logs (IsLogRecord, KnownLog, SomeLogs (..), toLogRecord)

--------------------------------------------------------------------------------
-- Generic processor for logs
--------------------------------------------------------------------------------

process ::
  (Monad m, IsLogRecord l) =>
  (KnownLog log) =>
  Proxy log ->
  ProcessT m i l ->
  Config ->
  ProcessT m (Tick i) (Tick SomeLogs)
process (log_ :: Proxy log) processor config =
  runIf (C.getEnabled (Proxy @"logs") (Proxy @log) config) $
    M.liftTick (processor ~> mapping (D.singleton . toLogRecord))
      ~> M.liftTick (mapping $ SomeLogs log_ . D.toList)
