{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE UndecidableInstances #-}

-- | How the v3 HTTP API converts Haskell types to JSON.
--
-- Names become snake case: the record field @outBasename@ becomes the JSON field @out_basename@.
-- The encoders, the decoders and the Elm code generator must all use the options
-- in this module, so that they agree on the names.
module Cachix.API.V3.Json
  ( jsonOptions,
    codeOptions,
    openOptions,
    Wire (..),
    Open (..),
  )
where

import Data.Aeson
  ( Encoding,
    FromJSON (..),
    GFromJSON,
    GToJSON',
    Options (..),
    SumEncoding (..),
    ToJSON (..),
    Value (..),
    Zero,
    camelTo2,
    defaultOptions,
    genericParseJSON,
    genericToEncoding,
    genericToJSON,
    withText,
  )
import Data.Aeson.Types (parseMaybe)
import Protolude

-- | The options for most types.
--
-- * A record becomes an object with field names in snake case.
-- * A field with the value 'Nothing' is omitted.
-- * An enumeration becomes a string in snake case, such as @"stored"@.
jsonOptions :: Options
jsonOptions =
  defaultOptions
    { fieldLabelModifier = camelTo2 '_',
      constructorTagModifier = camelTo2 '_',
      omitNothingFields = True,
      allNullaryToStringTag = True
    }

-- | The options for errors and warnings, which 'Cachix.API.V3.Codes.Code' uses.
--
-- Each value becomes an object. The @code@ field has the constructor name, and
-- the other JSON fields are the record fields:
-- @{"code": "payload_too_large", "limit_bytes": 1024}@.
codeOptions :: Options
codeOptions =
  jsonOptions
    { sumEncoding = TaggedObject "code" "contents",
      allNullaryToStringTag = False,
      tagSingleConstructors = True
    }

-- | The options for 'Open'. The JSON does not contain the constructor name. The
-- decoder tries the constructors in order.
openOptions :: Options
openOptions = jsonOptions {sumEncoding = UntaggedValue}

-- | Gives a type JSON instances that use 'jsonOptions'. Use it with
-- @DerivingVia@:
--
-- > deriving (ToJSON, FromJSON) via Wire Trace
newtype Wire a = Wire a

instance (Generic a, GToJSON' Value Zero (Rep a), GToJSON' Encoding Zero (Rep a)) => ToJSON (Wire a) where
  toJSON (Wire found) = genericToJSON jsonOptions found
  toEncoding (Wire found) = genericToEncoding jsonOptions found

instance (Generic a, GFromJSON Zero (Rep a)) => FromJSON (Wire a) where
  parseJSON = fmap Wire . genericParseJSON jsonOptions

-- | A value of an enumeration that can get more values later. 'Unrecognized' keeps
-- a string that this version does not have, so that an older client can still
-- decode the response of a newer server.
data Open a = Recognized a | Unrecognized Text
  deriving stock (Eq, Show, Generic)
  deriving anyclass (NFData)

instance (ToJSON a) => ToJSON (Open a) where
  toJSON (Recognized found) = toJSON found
  toJSON (Unrecognized name) = String name
  toEncoding (Recognized found) = toEncoding found
  toEncoding (Unrecognized name) = toEncoding name

instance (FromJSON a) => FromJSON (Open a) where
  parseJSON = withText "Open" $ \text ->
    pure $ maybe (Unrecognized text) Recognized (parseMaybe parseJSON (String text))
