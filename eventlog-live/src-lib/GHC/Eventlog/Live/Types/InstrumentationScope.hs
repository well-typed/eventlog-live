{-# LANGUAGE OverloadedStrings #-}

{- |
Module      : GHC.Eventlog.Live.Types.InstrumentationScope
Description : Representation for OTLP instrumentation scopes.
Stability   : experimental
Portability : portable
-}
module GHC.Eventlog.Live.Types.InstrumentationScope where

import Data.Aeson.Types (Encoding, KeyValue (..), ToJSON (..), Value (..), pairs)
import Data.Text (Text)
import Data.Version (Version)
import GHC.Eventlog.Live.Types.Attribute (IsAttrValue (..))

{- |
An `InstrumentationScope` describes the program that processes the eventlog, i.e., this program.
-}
data InstrumentationScope
  = InstrumentationScope {name :: Text, version :: Version}

instance ToJSON InstrumentationScope where
  toJSON :: InstrumentationScope -> Value
  toJSON = Object . instrumentationScopeToKV

  toEncoding :: InstrumentationScope -> Encoding
  toEncoding = pairs . instrumentationScopeToKV

instrumentationScopeToKV :: (KeyValue e kv, Monoid kv) => InstrumentationScope -> kv
instrumentationScopeToKV s =
  mconcat
    [ "name" .= s.name
    , "version" .= toAttrValue s.version
    ]
{-# INLINE instrumentationScopeToKV #-}
