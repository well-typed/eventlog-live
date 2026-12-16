{-# LANGUAGE OverloadedStrings #-}

{- |
Module      : GHC.Eventlog.Live.Types.Resource
Description : Representation for OTLP resources.
Stability   : experimental
Portability : portable
-}
module GHC.Eventlog.Live.Types.Resource (
  ServiceName (..),
  ServiceInstanceId (..),
  Resource (..),
  getName,
  withInstanceId,
  getInstanceId,
) where

import Data.Aeson.Types (ToJSON)
import Data.Hashable (Hashable)
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.UUID qualified as UUID (toText)
import Data.UUID.V4 qualified as UUID (nextRandom)
import GHC.Eventlog.Live.Types.Attribute (Attrs, (~=))
import GHC.Eventlog.Live.Types.Attribute qualified as Attrs
import GHC.IsList (IsList (..))

{- |
OpenTelemetry Service Name.
-}
newtype ServiceName = ServiceName {text :: Text}
  deriving newtype (Eq, Hashable, Show)

{- |
OpenTelemetry Service Instance ID.
-}
newtype ServiceInstanceId = ServiceInstanceId {text :: Text}
  deriving newtype (Eq, Hashable, Show)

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
Look up the value of the @service.name@ attribute.
-}
getName :: Resource -> Maybe ServiceName
getName Resource{..}
  | Just (Attrs.AttrText instanceId) <- Attrs.lookup "service.name" attrs =
      Just (ServiceName instanceId)
  | otherwise = Nothing

{- |
Ensure the the resource provides the @service.instance.id@ attribute.
-}
withInstanceId :: Resource -> IO Resource
withInstanceId resource@Resource{..}
  | isJust (Attrs.lookup "service.instance.id" attrs) = pure resource
  | otherwise = do
      uuid <- UUID.nextRandom
      pure Resource{attrs = attrs <> fromList ["service.instance.id" ~= UUID.toText uuid]}

{- |
Look up the value of the @service.instance.id@ attribute.
-}
getInstanceId :: Resource -> Maybe ServiceInstanceId
getInstanceId Resource{..}
  | Just (Attrs.AttrText instanceId) <- Attrs.lookup "service.instance.id" attrs =
      Just (ServiceInstanceId instanceId)
  | otherwise = Nothing
