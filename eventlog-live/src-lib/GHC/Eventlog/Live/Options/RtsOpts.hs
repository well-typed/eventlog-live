{-# LANGUAGE OverloadedStrings #-}

module GHC.Eventlog.Live.Options.RtsOpts (
  RtsOpts (..),
  parseRtsOpts,
) where

import Control.Applicative (Alternative (..), asum)
import Data.Functor (($>))
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Eventlog.Live.Types.HeapProfBreakdown (HeapProfBreakdown (..))
import Text.ParserCombinators.ReadP qualified as P
import Text.ParserCombinators.ReadPrec (ReadPrec)
import Text.ParserCombinators.ReadPrec qualified as P (lift, minPrec, readPrec_to_S)
import Text.Read (Read (..))

data RtsOpts = RtsOpts
  { heapProfBreakdown :: Maybe HeapProfBreakdown
  , eventlogFlushIntervalS :: Maybe Double
  }
  deriving (Show)

instance Semigroup RtsOpts where
  o1 <> o2 =
    RtsOpts
      { heapProfBreakdown = o1.heapProfBreakdown <|> o2.heapProfBreakdown
      , eventlogFlushIntervalS = o1.eventlogFlushIntervalS <|> o2.eventlogFlushIntervalS
      }

instance Monoid RtsOpts where
  mempty =
    RtsOpts
      { heapProfBreakdown = Nothing
      , eventlogFlushIntervalS = Nothing
      }

{- |
Internal helper.
The state tag used by `parseRtsOpts`.
-}
data OptState = RTS | Prog

{- |
Parse the RTS options interleaved with program arguments.
-}
parseRtsOpts :: [Text] -> RtsOpts
parseRtsOpts = go Prog mempty
 where
  go :: OptState -> RtsOpts -> [Text] -> RtsOpts
  -- If there are no more arguments, return the accumulator.
  go _ acc [] = acc
  -- If we're parsing program arguments...
  -- ...and we encounter +RTS, change to the RTS state.
  go Prog acc ("+RTS" : args) = go RTS acc args
  -- ...and we encounter any other argument, skip it.
  go Prog acc (_arg : args) = go Prog acc args
  -- If we're parsing RTS arguments...
  -- ...and we encounter -RTS, change to the Prog state.
  go RTS acc ("-RTS" : args) = go Prog acc args
  -- ...and we encounter --RTS, return the accumulator.
  -- NOTE: --RTS indicates that ALL subsequent arguments are program arguments.
  go RTS acc ("--RTS" : _args) = acc
  -- ...and we encounter any other argument, parse it.
  go RTS acc (arg : args) =
    let !acc' = maybe acc (acc <>) (parseRtsOpt arg)
     in go RTS acc' args

{- |
Parse a single RTS option.
-}
parseRtsOpt :: Text -> Maybe RtsOpts
parseRtsOpt arg
  | [(rtsOpt, "")] <- P.readPrec_to_S pRtsOpt P.minPrec (T.unpack arg) = Just rtsOpt
  | otherwise = Nothing

{- |
Parser for RTS options.
-}
pRtsOpt :: ReadPrec RtsOpts
pRtsOpt =
  asum
    [ eventlogFlushIntervalSOpt <$ literal "--eventlog-flush-interval=" <*> readPrec
    , heapProfBreakdownOpt <$ literal "-h" <*> pHeapProfBreakdown
    ]
 where
  literal :: String -> ReadPrec String
  literal = P.lift . P.string

  pHeapProfBreakdown :: ReadPrec HeapProfBreakdown
  pHeapProfBreakdown =
    P.lift . P.choice $
      [ P.char 'T' $> HeapProfBreakdownClosureType
      , P.char 'c' $> HeapProfBreakdownCostCentre
      , P.char 'm' $> HeapProfBreakdownModule
      , P.char 'd' $> HeapProfBreakdownClosureDescr
      , P.char 'y' $> HeapProfBreakdownTypeDescr
      , P.char 'e' $> HeapProfBreakdownEra
      , P.char 'r' $> HeapProfBreakdownRetainer
      , P.char 'b' $> HeapProfBreakdownBiography
      , P.char 'i' $> HeapProfBreakdownInfoTable
      ]

  heapProfBreakdownOpt :: HeapProfBreakdown -> RtsOpts
  heapProfBreakdownOpt heapProfBreakdown =
    mempty{heapProfBreakdown = Just heapProfBreakdown}

  eventlogFlushIntervalSOpt :: Double -> RtsOpts
  eventlogFlushIntervalSOpt eventlogFlushIntervalS =
    mempty{eventlogFlushIntervalS = Just eventlogFlushIntervalS}
