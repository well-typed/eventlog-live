{- |
Module      : GHC.Eventlog.Live.Types.Time
Description : Representation for timestamps.
Stability   : experimental
Portability : portable
-}
module GHC.Eventlog.Live.Types.Time (
  TimeUnixNano,
  toMicro,
) where

import Data.Word (Word64)

{- |
Time in nanoseconds since the Unix epoch.
-}
type TimeUnixNano = Word64

{- |
Convert seconds to microseconds.
-}
toMicro :: (Num a) => a -> a
toMicro = (* 1_000_000)
{-# INLINE toMicro #-}
