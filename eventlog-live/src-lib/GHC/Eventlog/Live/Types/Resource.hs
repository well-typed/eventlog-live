module GHC.Eventlog.Live.Types.Resource (
  Resource (..),
) where

import Data.Aeson.Types (ToJSON)
import GHC.Eventlog.Live.Types.Attribute (Attrs)

{- |
A `Resource` describes the program that produces the eventlog.
-}
newtype Resource
  = Resource {attrs :: Attrs}
  deriving newtype (Show)
  deriving newtype (ToJSON)
  deriving newtype (Semigroup)
  deriving newtype (Monoid)
