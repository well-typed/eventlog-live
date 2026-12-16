{-# OPTIONS_GHC -ddump-simpl -dppr-cols=1000 -dsuppress-all -dsuppress-uniques -ddump-to-file #-}

{- |
Module      : GHC.Eventlog.Live.Machine.Source
Description : Machines for processing eventlog data.
Stability   : experimental
Portability : portable
-}
module GHC.Eventlog.Live.Machine.Source (
  -- * Eventlog source
  eventlogSourceTick,
  eventlogSourceTickWith,
  defaultChunkSizeBytes,
) where

import Control.Monad.IO.Class (MonadIO (..))
import Data.ByteString qualified as BS
import Data.IORef (IORef, newIORef, readIORef)
import Data.Machine (MachineT (..), PlanT, construct, yield)
import Data.Word (Word64)
import GHC.Clock (getMonotonicTimeNSec)
import GHC.Eventlog.Live.Machine.Core (Tick (..), TickInfo (..))
import GHC.Eventlog.Live.Source.Core (EventlogSourceData (..), EventlogSourceHandle, recv)

{- |
A source which reads chunks from a `Handle`.
When input is available, it yields an v`Item`.
It yields a v`Tick` at each increment of the tick interval.
-}
eventlogSourceTick ::
  forall m k.
  (MonadIO m) =>
  -- | The number of bytes to read.
  Int ->
  -- | The eventlog source handle.
  EventlogSourceHandle ->
  -- | The tick interval in microseconds.
  Int ->
  MachineT m k (Tick BS.ByteString)
eventlogSourceTick chunkSizeBytes h tickIntervalMicro =
  MachineT $ do
    tickIntervalMicroRef <- liftIO (newIORef tickIntervalMicro)
    runMachineT $ eventlogSourceTickWith chunkSizeBytes h tickIntervalMicroRef

{- |
A variant of `eventlogSourceTick` that permits changes to the batch interval.
-}
eventlogSourceTickWith ::
  forall m k.
  (MonadIO m) =>
  -- | The number of bytes to read.
  Int ->
  -- | The eventlog source handle.
  EventlogSourceHandle ->
  -- | The tick interval in microseconds.
  IORef Int ->
  MachineT m k (Tick BS.ByteString)
eventlogSourceTickWith chunkSizeBytes h tickIntervalMicroRef =
  construct (loop =<< liftIO newTicker)
 where
  loop :: Ticker -> PlanT k (Tick BS.ByteString) m ()
  loop ticker = do
    -- Check the time until the next tick...
    remainingTimeMicro <- liftIO (getRemainingTimeMicro ticker)
    if remainingTimeMicro <= 0
      -- If it's time to tick, recheck the tick interval, tick,
      -- and continue accordingly as either loop or onForever.
      then do
        tickIntervalMicro <- liftIO (readIORef tickIntervalMicroRef)
        ticker' <- tick tickIntervalMicro ticker
        loop ticker'
      else
        -- If it's not yet time to tick, wait for some data.
        liftIO (recv h remainingTimeMicro chunkSizeBytes) >>= \case
          EventlogSourceData chunk -> yield (Item chunk) >> loop ticker
          EventlogSourceTimeout -> loop ticker
          EventlogSourceClosed -> pure ()

{- |
A ticker that tracks the current t`TickInfo` and the time of the next v`Tick`.
-}
data Ticker = Ticker
  { tickInfo :: !TickInfo
  , tickTimeMicro :: !Int
  }

{- |
Internal helper.

Construct a t`Ticker` that ticks immediately.
-}
newTicker :: IO Ticker
newTicker = do
  tickTimeMicro <- getMonotonicTimeMicro
  pure
    Ticker
      { tickInfo = TickInfo{tick = 0}
      , tickTimeMicro = tickTimeMicro
      }

{- |
Get the time remaining until the next v`Tick`.
-}
getRemainingTimeMicro :: Ticker -> IO Int
getRemainingTimeMicro ticker =
  (ticker.tickTimeMicro -) <$> getMonotonicTimeMicro

{- |
Yield a v`Tick` from a t`Ticker` and return the next t`Ticker`.
-}
tick :: Int -> Ticker -> PlanT k (Tick x) m Ticker
tick tickIntervalMicro Ticker{..} = do
  yield TickWithInfo{..}
  pure
    Ticker
      { tickInfo = TickInfo{tick = tickInfo.tick + 1}
      , tickTimeMicro = tickTimeMicro + tickIntervalMicro
      }

{- |
Eventlog chunk size in bytes.
This should be equal to the page size.
-}
defaultChunkSizeBytes :: Int
defaultChunkSizeBytes = 4096

{- |
Internal helper.
Return monotonic time in microseconds, since some unspecified starting point
-}
getMonotonicTimeMicro :: IO Int
getMonotonicTimeMicro = nanoToMicro <$> getMonotonicTimeNSec

{- |
Internal helper.
Convert nanoseconds to microseconds.
If the size of @Int@ is at least as big as that of @Word64@, then
the conversion from 'Word64' to 'Int' is safe, due to the division by 1000.
-}
nanoToMicro :: Word64 -> Int
nanoToMicro = fromIntegral . (`div` 1_000)
