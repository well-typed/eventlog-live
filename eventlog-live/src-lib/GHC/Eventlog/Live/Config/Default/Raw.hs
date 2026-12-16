{-# LANGUAGE TemplateHaskell #-}

{- |
Module      : GHC.Eventlog.Live.Config.Default.Raw
Description : The default configuration and JSON schema.
Stability   : experimental
Portability : portable

This module reads the default configuration file and its corresponding JSON
schema from the @data@ directory. Moreover, it exports the helper function
`decodeDefaultConfigOrThrow` used by "GHC.Eventlog.Live.Config.Default".
It is defined here due to Template Haskell's staging restriction.
-}
module GHC.Eventlog.Live.Config.Default.Raw (
  defaultConfigByteString,
  defaultConfigJSONSchemaByteString,

  -- * Compile-time only helper functions
  decodeDefaultConfigOrThrow,
) where

import Data.ByteString (ByteString)
import Data.FileEmbed (embedFileRelative)
import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Yamlet (FromYaml)
import Yamlet qualified as Yaml

{- |
Internal helper.
The relative path to the default configuration file.
-}
defaultConfigFilePath :: FilePath
defaultConfigFilePath = "data/default.yaml"

{- |
Internal helper.
The default configuration as a `ByteString`.
-}
defaultConfigByteString :: ByteString
defaultConfigByteString = $(embedFileRelative "data/default.yaml")

{- |
Internal helper.
The default configuration as a `ByteString`.
-}
defaultConfigJSONSchemaByteString :: ByteString
defaultConfigJSONSchemaByteString = $(embedFileRelative "data/config.schema.json")

{- |
__Warning:__ Compile-time only.

Internal helper.
Decode a `ByteString` or throw an exception.
-}
decodeDefaultConfigOrThrow :: (MonadFail m, FromYaml a) => ByteString -> m a
decodeDefaultConfigOrThrow byteString =
  either (fail . prettyErrorMessage) pure $ Yaml.decode byteString
 where
  prettyErrorMessage :: NonEmpty Yaml.Error -> String
  prettyErrorMessage = unlines . fmap (Yaml.prettyError defaultConfigFilePath) . NonEmpty.toList
