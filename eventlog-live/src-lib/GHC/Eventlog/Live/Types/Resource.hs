{-# LANGUAGE OverloadedStrings #-}

module GHC.Eventlog.Live.Types.Resource (
  Resource (..),
  withInstanceId,
) where

import Data.Aeson.Types (ToJSON)
import Data.Maybe (isJust)
import Data.UUID qualified as UUID (toText)
import Data.UUID.V4 qualified as UUID (nextRandom)
import GHC.Eventlog.Live.Types.Attribute (Attrs, (~=))
import GHC.Eventlog.Live.Types.Attribute qualified as Attrs
import GHC.IsList (IsList (..))

{- |
A `Resource` describes the program that produces the eventlog.
-}
newtype Resource
  = Resource {attrs :: Attrs}
  deriving newtype (Show)
  deriving newtype (ToJSON)
  deriving newtype (Semigroup)
  deriving newtype (Monoid)

{- |
Ensure the the resource provides the @service.instance.id@ attribute.
-}
withInstanceId :: Resource -> IO Resource
withInstanceId resource@Resource{..}
  | isJust (Attrs.lookup "service.instance.id" attrs) = pure resource
  | otherwise = do
      uuid <- UUID.nextRandom
      pure Resource{attrs = attrs <> fromList ["service.instance.id" ~= UUID.toText uuid]}
