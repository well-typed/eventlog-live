-----------------------------------------------------------------------------
-- -*- haskell -*-
-- Ever popular nfib, now in parallel.
-----------------------------------------------------------------------------

module Main (main) where

import Control.Concurrent (threadDelay)
import Control.Monad (forever)
import Control.Parallel (par, pseq)
import Data.Foldable (for_, traverse_)
import Debug.Trace (traceMarkerIO)
import GHC.Eventlog.Socket (startFromEnv)
import System.Random (Random, randomRIO)

main :: IO ()
main = do
  startFromEnv
  forever $ do
    n <- randomRIO (25, 45)
    putStr ("fib " <> show n <> " = ")
    let m = parfib n 10
    print m
    threadDelay 1000

-- parallel version of the code with thresholding
parfib :: Int -> Int -> Int
parfib n t
  | n <= t = nfib n
  | otherwise = n1 `par` (n2 `pseq` n1 + n2 + 1)
 where
  n1 = parfib (n - 1) t
  n2 = parfib (n - 2) t

-- sequential version of the code
nfib :: Int -> Int
nfib 0 = 1
nfib 1 = 1
nfib x = nfib (x - 2) + nfib (x - 1) + 1
