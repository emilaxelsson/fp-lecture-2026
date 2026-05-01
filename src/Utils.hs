module Utils
  ( AsText (..)
  ) where

import Data.Text (Text)

class AsText a where
  asText :: a -> Text

instance AsText Text where
  asText = id
