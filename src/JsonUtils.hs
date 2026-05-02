{-# LANGUAGE UndecidableInstances #-}

module JsonUtils (
  PrefixedFields (..),
  PrefixedConstructorsKebab (..),
  encodeAsText,
) where

import Data.Aeson (
  FromJSON (parseJSON),
  Options (constructorTagModifier, fieldLabelModifier),
  ToJSON (toJSON),
  Value,
  camelTo2,
  defaultOptions,
  encode,
  genericParseJSON,
  genericToJSON,
 )
import Data.Aeson.Types (GFromJSON, GToJSON', Zero)
import Data.Char (toLower)
import Data.List (stripPrefix)
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import Data.Text.Lazy qualified as LazyText
import Data.Text.Lazy.Encoding qualified as LazyText
import GHC.Generics (Generic, Rep)
import GHC.TypeLits (KnownSymbol, Symbol, symbolVal)

newtype PrefixedFields (prefix :: Symbol) a = PrefixedFields a

instance (KnownSymbol prefix, Generic a, GFromJSON Zero (Rep a)) => FromJSON (PrefixedFields prefix a) where
  parseJSON = fmap PrefixedFields . genericParseJSON (prefixedFieldOptions (Proxy @prefix))

instance
  (KnownSymbol prefix, Generic a, GToJSON' Value Zero (Rep a))
  => ToJSON (PrefixedFields prefix a)
  where
  toJSON (PrefixedFields value) = genericToJSON (prefixedFieldOptions (Proxy @prefix)) value

newtype PrefixedConstructorsKebab (prefix :: Symbol) a = PrefixedConstructorsKebab a

instance
  (KnownSymbol prefix, Generic a, GFromJSON Zero (Rep a))
  => FromJSON (PrefixedConstructorsKebab prefix a)
  where
  parseJSON =
    fmap PrefixedConstructorsKebab . genericParseJSON (prefixedConstructorOptions (Proxy @prefix))

instance
  (KnownSymbol prefix, Generic a, GToJSON' Value Zero (Rep a))
  => ToJSON (PrefixedConstructorsKebab prefix a)
  where
  toJSON (PrefixedConstructorsKebab value) = genericToJSON (prefixedConstructorOptions (Proxy @prefix)) value

prefixedFieldOptions :: forall prefix. (KnownSymbol prefix) => Proxy prefix -> Options
prefixedFieldOptions _ =
  defaultOptions
    { fieldLabelModifier = stripPrefixAndLowerFirst (symbolVal (Proxy @prefix))
    }

prefixedConstructorOptions :: forall prefix. (KnownSymbol prefix) => Proxy prefix -> Options
prefixedConstructorOptions _ =
  defaultOptions
    { constructorTagModifier = camelTo2 '-' . stripPrefixOrKeep (symbolVal (Proxy @prefix))
    }

stripPrefixAndLowerFirst :: String -> String -> String
stripPrefixAndLowerFirst prefix input =
  case stripPrefix prefix input of
    Just (firstCharacter : rest) -> toLower firstCharacter : rest
    Just [] -> []
    Nothing -> input

stripPrefixOrKeep :: String -> String -> String
stripPrefixOrKeep prefix input =
  case stripPrefix prefix input of
    Just stripped -> stripped
    Nothing -> input

encodeAsText :: (ToJSON a) => a -> Text
encodeAsText =
  LazyText.toStrict
    . LazyText.decodeUtf8
    . encode
