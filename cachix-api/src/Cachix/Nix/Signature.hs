{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE TypeApplications #-}

-- | Nix signatures, such as the @Sig@ line of a narinfo:
--
-- > mycache.cachix.org-1:TsTTb3WGTZKphvYdBHXwo6weVILmTytUjLB+vcX89fOjjRicCHmKA4RCPMVLkj6TMJ4GMX3HPVWRdD1hkeKZBQ==
--
-- A signature is the name of a signing key and the bytes that the key made. It does
-- not state its algorithm. To verify a signature, first find the public key by its
-- name. The public key determines the algorithm, and thus the correct length of the
-- signature.
--
-- The parsers in this module therefore accept signatures of any length, and do not
-- verify them.
module Cachix.Nix.Signature
  ( -- * Signatures
    Signature (..),
    parseSignature,
    renderSignature,

    -- * Key names
    KeyName,
    parseKeyName,
    renderKeyName,

    -- * Signature bytes
    SignatureBytes,
    makeSignatureBytes,
    parseSignatureBytes,
    renderSignatureBytes,
    rawSignatureBytes,
  )
where

import Data.Aeson
  ( FromJSON (..),
    ToJSON (..),
    Value (..),
    defaultOptions,
    genericParseJSON,
    withText,
  )
import Data.ByteArray.Encoding (Base (..), convertFromBase, convertToBase)
import qualified Data.ByteString as BS
import qualified Data.OpenApi as OpenApi
import qualified Data.Swagger as Swagger
import qualified Data.Text as Text
import Protolude
import qualified Prelude

-- | A signature, and the name of the key that made it.
--
-- The JSON is an object: @{"keyName": "mycache.cachix.org-1", "sig": "\<base64\>"}@.
data Signature = Signature
  { keyName :: KeyName,
    sig :: SignatureBytes
  }
  deriving stock (Eq, Ord, Show, Generic)
  deriving anyclass (NFData, ToJSON, Swagger.ToSchema, OpenApi.ToSchema)

-- | Accepts the object, and also the text form that 'parseSignature' reads. Nix
-- accepts both too.
instance FromJSON Signature where
  parseJSON (String text) =
    maybe (Prelude.fail "Expected a signature in keyName:base64 format") pure (parseSignature text)
  parseJSON value = genericParseJSON defaultOptions value

-- | Parse the text form of a signature: @\<key name\>:\<base64\>@.
parseSignature :: Text -> Maybe Signature
parseSignature text =
  Signature
    <$> parseKeyName name
    <*> (parseSignatureBytes =<< Text.stripPrefix ":" rest)
  where
    (name, rest) = Text.breakOn ":" text

-- | The text form of a signature: @\<key name\>:\<base64\>@.
renderSignature :: Signature -> Text
renderSignature (Signature name bytes) = renderKeyName name <> ":" <> renderSignatureBytes bytes

-- | The name of a signing key, such as @mycache.cachix.org-1@.
-- A name is not empty and has no colon, because Nix separates the name from
-- the key or the signature with a colon.
newtype KeyName = KeyName Text
  deriving stock (Eq, Ord, Show)
  deriving newtype (NFData)
  deriving (FromJSON, ToJSON, Swagger.ToSchema, OpenApi.ToSchema) via AsTypedText KeyName

parseKeyName :: Text -> Maybe KeyName
parseKeyName name =
  KeyName name <$ guard (not (Text.null name) && Text.all (/= ':') name)

renderKeyName :: KeyName -> Text
renderKeyName (KeyName name) = name

-- | The bytes of a signature, without the key name. There is at least one byte,
-- because Nix does not accept an empty signature. The text form is base64.
newtype SignatureBytes = SignatureBytes ByteString
  deriving stock (Eq, Ord, Show)
  deriving newtype (NFData)
  deriving (FromJSON, ToJSON, Swagger.ToSchema, OpenApi.ToSchema) via AsTypedText SignatureBytes

-- | 'Nothing' if there are no bytes.
makeSignatureBytes :: ByteString -> Maybe SignatureBytes
makeSignatureBytes bytes = SignatureBytes bytes <$ guard (not (BS.null bytes))

-- | Parse base64 with padding.
parseSignatureBytes :: Text -> Maybe SignatureBytes
parseSignatureBytes encoded = do
  bytes <- either (const Nothing) Just (convertFromBase Base64 (encodeUtf8 encoded) :: Either Prelude.String ByteString)
  makeSignatureBytes bytes

-- | The bytes in base64 with padding.
renderSignatureBytes :: SignatureBytes -> Text
renderSignatureBytes (SignatureBytes bytes) = decodeUtf8 (convertToBase Base64 bytes)

rawSignatureBytes :: SignatureBytes -> ByteString
rawSignatureBytes (SignatureBytes bytes) = bytes

-- Instances

-- | Schema metadata shared by Swagger and OpenAPI.
data TextSchema = TextSchema
  { textSchemaDescription :: Text,
    textSchemaPattern :: Maybe Text,
    textSchemaMinLength :: Maybe Integer,
    textSchemaMaxLength :: Maybe Integer
  }

-- | A validated text type with a parser, renderer and schema metadata.
class (Typeable a) => TypedText a where
  typedTextName :: Text
  typedTextError :: Text
  parseTypedText :: Text -> Maybe a
  renderTypedText :: a -> Text
  typedTextSchema :: TextSchema

instance TypedText KeyName where
  typedTextName = "KeyName"
  typedTextError = "Expected a key name that is not empty and has no colon"
  parseTypedText = parseKeyName
  renderTypedText = renderKeyName
  typedTextSchema =
    TextSchema
      { textSchemaDescription = "A Nix signing key name; non-empty and without a colon",
        textSchemaPattern = Just "^[^:]+$",
        textSchemaMinLength = Just 1,
        textSchemaMaxLength = Nothing
      }

instance TypedText SignatureBytes where
  typedTextName = "SignatureBytes"
  typedTextError = "Expected one or more bytes in base64"
  parseTypedText = parseSignatureBytes
  renderTypedText = renderSignatureBytes
  typedTextSchema =
    TextSchema
      { textSchemaDescription = "Base64-encoded signature bytes with padding (at least one byte)",
        textSchemaPattern = Just "^(?:[A-Za-z0-9+/]{4})*(?:[A-Za-z0-9+/]{2}==|[A-Za-z0-9+/]{3}=)?$",
        textSchemaMinLength = Just 4,
        textSchemaMaxLength = Nothing
      }

-- | Newtype whose instances derive the standard text codecs and schemas from
-- 'TypedText'.
newtype AsTypedText a = AsTypedText a

instance (TypedText a) => FromJSON (AsTypedText a) where
  parseJSON =
    withText (toS (typedTextName @a)) $
      maybe (Prelude.fail (toS (typedTextError @a))) (pure . AsTypedText) . parseTypedText @a

instance (TypedText a) => ToJSON (AsTypedText a) where
  toJSON (AsTypedText value) = toJSON (renderTypedText value)
  toEncoding (AsTypedText value) = toEncoding (renderTypedText value)

swaggerSchema :: forall a. (TypedText a) => Swagger.Schema
swaggerSchema =
  let schema = typedTextSchema @a
   in mempty
        { Swagger._schemaDescription = Just (textSchemaDescription schema),
          Swagger._schemaParamSchema =
            mempty
              { Swagger._paramSchemaType = Just Swagger.SwaggerString,
                Swagger._paramSchemaPattern = textSchemaPattern schema,
                Swagger._paramSchemaMinLength = textSchemaMinLength schema,
                Swagger._paramSchemaMaxLength = textSchemaMaxLength schema
              }
        }

openApiSchema :: forall a. (TypedText a) => OpenApi.Schema
openApiSchema =
  let schema = typedTextSchema @a
   in mempty
        { OpenApi._schemaDescription = Just (textSchemaDescription schema),
          OpenApi._schemaType = Just OpenApi.OpenApiString,
          OpenApi._schemaPattern = textSchemaPattern schema,
          OpenApi._schemaMinLength = textSchemaMinLength schema,
          OpenApi._schemaMaxLength = textSchemaMaxLength schema
        }

instance (TypedText a) => Swagger.ToSchema (AsTypedText a) where
  declareNamedSchema _ =
    pure (Swagger.NamedSchema (Just (typedTextName @a)) (swaggerSchema @a))

instance (TypedText a) => OpenApi.ToSchema (AsTypedText a) where
  declareNamedSchema _ =
    pure (OpenApi.NamedSchema (Just (typedTextName @a)) (openApiSchema @a))
