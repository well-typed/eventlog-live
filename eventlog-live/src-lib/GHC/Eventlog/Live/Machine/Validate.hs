{-# LANGUAGE OverloadedStrings #-}

{- |
Module      : GHC.Eventlog.Live.Machine.Validate
Description : Core machines for processing data in batches.
Stability   : experimental
Portability : portable
-}
module GHC.Eventlog.Live.Machine.Validate (
  -- * Validation
  validateInput,
  validateOrder,
  validateTicks,
) where

import Control.Monad.Trans.Class (MonadTrans (..))
import Data.Foldable (for_)
import Data.Machine (ProcessT, await, construct)
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Eventlog.Live.Config (FullConfig (..))
import GHC.Eventlog.Live.Logger (Logger, logDebug, logError, logTrace, logWarn)
import GHC.Eventlog.Live.Machine.Core (Tick (..), TickInfo (..))
import GHC.Eventlog.Live.Machine.WithMetaData (MetaData (..), WithMetaDataT, askMetaData)
import GHC.Eventlog.Live.Options.RtsOpts (RtsOpts (..))
import Text.Printf (printf)

-------------------------------------------------------------------------------
-- Validation
--
-- TODO: These machines, or at least the error messages that they print, are
--       specific to eventlog processing. Hence, they should be moved.
-------------------------------------------------------------------------------

{- |
This machine validates that there is some input.

If no input is encountered after the given number of ticks, the machine prints
a warning that directs the user to check that the @-l@ flag was set correctly.
-}
validateInput ::
  (Monad m) =>
  Logger m ->
  Int ->
  ProcessT m (Tick a) x
validateInput logger ticks = construct $ start ticks
 where
  start remaining
    | remaining <= 0 = do
        let msg = printf "No input after %d ticks. Did you pass -l to the GHC RTS?" ticks
        lift $ logWarn logger $ T.pack msg
        pure ()
    | otherwise = do
        let msg = "Waiting for " <> T.pack (show remaining) <> " more ticks before showing input warning."
        lift $ logDebug logger $ msg
        await >>= \case
          Item{} ->
            lift $ logDebug logger $ "Received item. Cancelled input warning."
          Tick ->
            start (pred remaining)

{- |
This machine validates that the inputs are received in order.

If an out-of-order input is encountered, the machine prints an error message
that directs the user to check that the @--eventlog-flush-interval@ flag is
set correctly.
-}
validateOrder ::
  (Monad m, Ord k, Show a) =>
  Logger m ->
  (a -> k) ->
  FullConfig ->
  ProcessT (WithMetaDataT m) a x
validateOrder logger timestamp fullConfig = construct $ go True Nothing
 where
  go warnLong maybeOld =
    await >>= \new ->
      case maybeOld of
        Just old
          | timestamp new < timestamp old -> do
              if warnLong
                then lift $ warnOutOfOrder'Long logger fullConfig
                else lift . lift $ warnOutOfOrder'Short logger
              lift . lift $ debugOutOfOrder logger old new
              go False (Just new)
        _otherwise -> do
          go warnLong (Just new)

debugOutOfOrder :: (Show a) => Logger m -> a -> a -> m ()
debugOutOfOrder logger old new =
  logDebug logger . T.pack $
    printf
      "Out-of-order inputs:\n\
      \- %s\n\
      \- %s"
      (show old)
      (show new)

warnOutOfOrder'Short :: Logger m -> m ()
warnOutOfOrder'Short logger =
  logWarn logger "Encountered two out-of-order events."

warnOutOfOrder'Long :: (Monad m) => Logger m -> FullConfig -> WithMetaDataT m ()
warnOutOfOrder'Long logger fullConfig = do
  -- Get the RTS value for --eventlog-flush-interval.
  maybeEventlogFlushIntervalS <- (.inferredRtsOpts.eventlogFlushIntervalS) <$> askMetaData

  -- Get the derived eventlog sorting interval.
  let eventlogSortingIntervalS = fromMilli (fullConfig.batchIntervalMs * fullConfig.eventlogFlushIntervalX)

  -- An epsilon for comparing floating-point values.
  let epsilon = 0.000_000_000_001 :: Double

  -- Build an error message for these out-of-order events.
  let msg1 :: Text
      msg1 =
        "Encountered two out-of-order events.\n\
        \This may reduce the accuracy of analyses of parallel resource usage, such as productivity."
          <> case maybeEventlogFlushIntervalS of
            -- The user forgot to pass --eventlog-flush-interval to the RTS.
            Nothing ->
              "Could not find --eventlog-flush-interval in the program's RTS options.\n\
              \Did you pass --eventlog-flush-interval=SECONDS to the program's RTS?"
            Just rtsEventlogFlushIntervalS
              | -- The user passed a smaller value for --eventlog-flush-interval to this program.
                --
                -- NOTE: It's possible to compensate for this with a larger leniency multiplier.
                fullConfig.eventlogFlushIntervalS < rtsEventlogFlushIntervalS - epsilon ->
                  "The value for --eventlog-flush-interval used by this program is smaller\n\
                  \than the value found in the program's RTS options.\n"
                    <> T.pack (printf "Did you pass --eventlog-flush-interval=%0.2f to this program?" rtsEventlogFlushIntervalS)
              | -- The user passed a value smaller than 1.0 to --eventlog-flush-interval-leniency.
                fullConfig.eventlogFlushIntervalLeniency < 1.0 - epsilon ->
                  "The value for --eventlog-flush-interval-leniency is too small.\n\
                  \Only pass values that are larger than 1.0 as the leniency multiplier."
              | otherwise ->
                  "This does not appear to be due to misconfiguration.\n"
                    <> T.pack (printf "The eventlog sorting interval (%0.2f) is larger than the flush interval (%0.2f)." eventlogSortingIntervalS rtsEventlogFlushIntervalS)
                    <> "This is likely caused by a thread that does not promptly yield, e.g., due to long FFI calls.\n\
                       \You may consider increasing the leniency multiplier passed to --eventlog-flush-interval-leniency."
  lift $ logWarn logger msg1

{- |
Internal helper.
Convert milliseconds to seconds.
-}
fromMilli :: Int -> Double
fromMilli milliseconds = realToFrac milliseconds / (1_000 :: Double)

{- |
This machine validates that ticks are unique and increasing.
-}
validateTicks ::
  (Monad m) =>
  Logger m ->
  ProcessT m (Tick a) (Tick a)
validateTicks logger = construct $ go Nothing
 where
  go maybeTick =
    await >>= \case
      Item _ ->
        go maybeTick
      TickWithInfo{tickInfo = TickInfo{tick = tick'}} -> do
        for_ maybeTick $ \case
          tick
            | tick' == tick + 1 -> do
                let msg = "Saw tick " <> T.pack (show tick) <> "."
                lift $ logTrace logger $ msg
            | otherwise -> do
                let msg = "Encountered non-increasing ticks " <> T.pack (show tick) <> " and " <> T.pack (show tick') <> "."
                lift $ logError logger $ msg
        go (Just tick')
