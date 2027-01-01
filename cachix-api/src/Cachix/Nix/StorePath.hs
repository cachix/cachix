{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE TypeApplications #-}

-- | Validated parts of Nix store paths, as they appear on the wire.
--
-- The constructors are hidden: the parsers and functions here are the only
-- way to make a value, so a value always renders to text that Nix accepts.
-- The characters are a subset of ASCII that JSON never escapes, so a value has
-- the same JSON encoding in Aeson and in the JSON library of Nix.
--
-- The design follows @System.Nix.StorePath@ in hnix-store-core, with two
-- differences: a hash part must decode to exactly 20 bytes, and names follow
-- @checkName@ in Nix, which permits a leading dot.
module Cachix.Nix.StorePath
  ( -- * Names
    StorePathName,
    parseStorePathName,
    renderStorePathName,

    -- * Hash parts
    StorePathHashPart,
    parseStorePathHashPart,
    renderStorePathHashPart,
    storePathHashPartOf,
    compressHash,

    -- * Basenames
    Basename,
    parseBasename,
    makeBasename,
    renderBasename,
    basenameHash,
    basenameName,

    -- * Derivation basenames
    DerivationBasename,
    parseDerivationBasename,
    renderDerivationBasename,
    derivationBasename,
    derivationBasenameHash,

    -- * Output names
    OutputName,
    parseOutputName,
    renderOutputName,
  )
where

import qualified Cachix.Nix.Nix32 as Nix32
import qualified Crypto.Hash as Crypto
import Data.Aeson (FromJSON (..), ToJSON (..), withText)
import qualified Data.ByteArray as BA
import qualified Data.ByteString as BS
import Data.Char (isAsciiLower, isAsciiUpper)
import qualified Data.OpenApi as OpenApi
import qualified Data.Swagger as Swagger
import qualified Data.Text as Text
import Numeric.Natural (Natural)
import Protolude hiding (hash)
import Servant.API (FromHttpApiData (..), ToHttpApiData (..))
import qualified Prelude

-- | The name part of a store path: the text after the hash part, such as
-- @hello-2.12@.
newtype StorePathName = StorePathName Text
  deriving stock (Eq, Ord, Show)
  deriving newtype (NFData)
  deriving
    (FromJSON, ToJSON, FromHttpApiData, ToHttpApiData, Swagger.ToSchema, OpenApi.ToSchema, Swagger.ToParamSchema, OpenApi.ToParamSchema)
    via AsTypedText StorePathName

-- | Port of @checkName@ in Nix @src/libstore/path.cc@.
parseStorePathName :: Text -> Maybe StorePathName
parseStorePathName name = StorePathName name <$ guard (isValidName name)

renderStorePathName :: StorePathName -> Text
renderStorePathName (StorePathName name) = name

isValidName :: Text -> Bool
isValidName name =
  not (Text.null name)
    && Text.length name <= 211
    && Text.takeWhile (/= '-') name `notElem` [".", ".."]
    && Text.all isValidCharacter name
  where
    isValidCharacter c =
      isAsciiLower c || isAsciiUpper c || isDigit c || c `Text.elem` "+-._?="

-- | The hash part of a store path: 20 bytes, written as 32 characters of Nix
-- base-32.
newtype StorePathHashPart = StorePathHashPart ByteString
  deriving stock (Eq, Ord, Show)
  deriving newtype (NFData)
  deriving
    (FromJSON, ToJSON, FromHttpApiData, ToHttpApiData, Swagger.ToSchema, OpenApi.ToSchema, Swagger.ToParamSchema, OpenApi.ToParamSchema)
    via AsTypedText StorePathHashPart

hashPartBytes :: Int
hashPartBytes = 20

hashPartByteCount :: Nix32.ByteCount
hashPartByteCount = Nix32.ByteCount (fromIntegral hashPartBytes)

hashPartLength :: Int
hashPartLength = fromIntegral (Nix32.encodedLength hashPartByteCount)

-- | Parse the 32 Nix base-32 characters of a hash part.
parseStorePathHashPart :: Text -> Maybe StorePathHashPart
parseStorePathHashPart =
  fmap StorePathHashPart . either (const Nothing) Just . Nix32.decode hashPartByteCount

renderStorePathHashPart :: StorePathHashPart -> Text
renderStorePathHashPart (StorePathHashPart bytes) = Nix32.encode bytes

-- | The hash part of the store path whose fingerprint is the given text,
-- such as @text:sha256:<digest>:/nix/store:hello@.
-- Takes the SHA-256 of the fingerprint and compresses it to 20 bytes.
-- Port of @StoreDirConfig::makeStorePath@ in Nix
-- @src/libstore/store-dir-config.cc@.
storePathHashPartOf :: ByteString -> StorePathHashPart
storePathHashPartOf fingerprint =
  StorePathHashPart $
    foldDigest
      (fromIntegral hashPartBytes)
      (BA.convert (Crypto.hash fingerprint :: Crypto.Digest Crypto.SHA256))

-- | Fold a digest into @size@ bytes: byte @i@ of the digest is XORed into
-- byte @i mod size@ of the result. Returns an error for a non-positive size.
-- Port of @compressHash@ in Nix @src/libutil/hash.cc@.
compressHash :: Int -> ByteString -> Either Text ByteString
compressHash size digest
  | size <= 0 = Left ("Expected a positive size for compressHash, got " <> show size)
  | otherwise = Right (foldDigest (fromIntegral size) digest)

foldDigest :: Natural -> ByteString -> ByteString
foldDigest size digest
  | size == 0 = BS.empty
  | otherwise =
      BS.pack
        [ foldl'
            xor
            0
            [ BS.index digest (fromIntegral j)
            | j <- takeWhile (< digestLength) [i, i + size ..]
            ]
        | i <- [0 .. size - 1]
        ]
  where
    digestLength = fromIntegral (BS.length digest) :: Natural

-- | A store path without its store directory: a hash part, a dash and a name.
-- For example, @g1w7hy3qg1w7hy3qg1w7hy3qg1w7hy3q-hello-2.12@.
data Basename = Basename StorePathHashPart StorePathName
  deriving stock (Eq, Ord, Show, Generic)
  deriving anyclass (NFData)
  deriving
    (FromJSON, ToJSON, FromHttpApiData, ToHttpApiData, Swagger.ToSchema, OpenApi.ToSchema, Swagger.ToParamSchema, OpenApi.ToParamSchema)
    via AsTypedText Basename

-- | Parse a basename, for example @<hash>-hello-2.12@.
parseBasename :: Text -> Maybe Basename
parseBasename basename = do
  let (hash, rest) = Text.splitAt hashPartLength basename
  Basename
    <$> parseStorePathHashPart hash
    <*> (parseStorePathName =<< Text.stripPrefix "-" rest)

makeBasename :: StorePathHashPart -> StorePathName -> Basename
makeBasename = Basename

renderBasename :: Basename -> Text
renderBasename (Basename hash name) = renderStorePathHashPart hash <> "-" <> renderStorePathName name

basenameHash :: Basename -> StorePathHashPart
basenameHash (Basename hash _) = hash

basenameName :: Basename -> StorePathName
basenameName (Basename _ name) = name

-- | The basename of a store derivation: a basename whose name ends in @.drv@.
newtype DerivationBasename = DerivationBasename Basename
  deriving stock (Eq, Ord, Show)
  deriving newtype (NFData)
  deriving
    (FromJSON, ToJSON, FromHttpApiData, ToHttpApiData, Swagger.ToSchema, OpenApi.ToSchema, Swagger.ToParamSchema, OpenApi.ToParamSchema)
    via AsTypedText DerivationBasename

parseDerivationBasename :: Text -> Maybe DerivationBasename
parseDerivationBasename text = do
  basename <- parseBasename text
  guard $ ".drv" `Text.isSuffixOf` renderStorePathName (basenameName basename)
  pure (DerivationBasename basename)

renderDerivationBasename :: DerivationBasename -> Text
renderDerivationBasename = renderBasename . derivationBasename

derivationBasename :: DerivationBasename -> Basename
derivationBasename (DerivationBasename basename) = basename

derivationBasenameHash :: DerivationBasename -> StorePathHashPart
derivationBasenameHash = basenameHash . derivationBasename

-- | The name of a derivation output, such as @out@ or @dev@.
-- Nix requires the same characters as in a store path name.
newtype OutputName = OutputName Text
  deriving stock (Eq, Ord, Show)
  deriving newtype (NFData)
  deriving
    (FromJSON, ToJSON, FromHttpApiData, ToHttpApiData, Swagger.ToSchema, OpenApi.ToSchema, Swagger.ToParamSchema, OpenApi.ToParamSchema)
    via AsTypedText OutputName

parseOutputName :: Text -> Maybe OutputName
parseOutputName name = OutputName name <$ guard (isValidName name)

renderOutputName :: OutputName -> Text
renderOutputName (OutputName name) = name

-- Wire codecs and schemas

-- | Parse text from the wire, with an error message that names what was expected.
parseWith :: Text -> (Text -> Maybe a) -> Text -> Either Text a
parseWith expected parser text =
  maybeToRight ("Expected " <> expected <> ", got " <> show text) (parser text)

storePathNameExpected, storePathHashPartExpected, basenameExpected, derivationBasenameExpected, outputNameExpected :: Text
storePathNameExpected = "a valid store path name"
storePathHashPartExpected = "a 32-character Nix base-32 store path hash"
basenameExpected = "a store path basename"
derivationBasenameExpected = "a store path basename that ends in .drv"
outputNameExpected = "a valid output name"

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
  parseTypedText :: Text -> Either Text a
  renderTypedText :: a -> Text
  typedTextSchema :: TextSchema

instance TypedText StorePathName where
  typedTextName = "StorePathName"
  parseTypedText = parseWith storePathNameExpected parseStorePathName
  renderTypedText = renderStorePathName
  typedTextSchema =
    storePathNameSchema
      { textSchemaDescription = "A Nix store path name"
      }

instance TypedText StorePathHashPart where
  typedTextName = "StorePathHashPart"
  parseTypedText = parseWith storePathHashPartExpected parseStorePathHashPart
  renderTypedText = renderStorePathHashPart
  typedTextSchema =
    TextSchema
      { textSchemaDescription = "A 32-character Nix base-32 store path hash",
        textSchemaPattern = Just "^[0-9abcdfghijklmnpqrsvwxyz]{32}$",
        textSchemaMinLength = Just 32,
        textSchemaMaxLength = Just 32
      }

instance TypedText Basename where
  typedTextName = "Basename"
  parseTypedText = parseWith basenameExpected parseBasename
  renderTypedText = renderBasename
  typedTextSchema =
    TextSchema
      { textSchemaDescription = "A Nix store path basename: a 32-character hash, a dash and a store path name",
        textSchemaPattern = Just "^[0-9abcdfghijklmnpqrsvwxyz]{32}-[0-9A-Za-z+._?=-]{1,211}$",
        textSchemaMinLength = Just 34,
        textSchemaMaxLength = Just 244
      }

instance TypedText DerivationBasename where
  typedTextName = "DerivationBasename"
  parseTypedText = parseWith derivationBasenameExpected parseDerivationBasename
  renderTypedText = renderDerivationBasename
  typedTextSchema =
    TextSchema
      { textSchemaDescription = "A Nix store derivation basename: a store path basename ending in .drv",
        textSchemaPattern = Just "^[0-9abcdfghijklmnpqrsvwxyz]{32}-[0-9A-Za-z+._?=-]{0,207}\\.drv$",
        textSchemaMinLength = Just 37,
        textSchemaMaxLength = Just 244
      }

instance TypedText OutputName where
  typedTextName = "OutputName"
  parseTypedText = parseWith outputNameExpected parseOutputName
  renderTypedText = renderOutputName
  typedTextSchema =
    storePathNameSchema
      { textSchemaDescription = "A Nix derivation output name"
      }

storePathNameSchema :: TextSchema
storePathNameSchema =
  TextSchema
    { textSchemaDescription = "A Nix store path name",
      textSchemaPattern = Just "^[0-9A-Za-z+._?=-]{1,211}$",
      textSchemaMinLength = Just 1,
      textSchemaMaxLength = Just 211
    }

-- | Newtype whose instances derive the standard text codecs and schemas from
-- 'TypedText', so each wire type only needs its own instances once.
newtype AsTypedText a = AsTypedText a

instance (TypedText a) => FromJSON (AsTypedText a) where
  parseJSON = withText (toS (typedTextName @a)) $ \text ->
    case parseTypedText @a text of
      Left message -> Prelude.fail (toS message)
      Right value -> pure (AsTypedText value)

instance (TypedText a) => ToJSON (AsTypedText a) where
  toJSON (AsTypedText value) = toJSON (renderTypedText value)
  toEncoding (AsTypedText value) = toEncoding (renderTypedText value)

instance (TypedText a) => FromHttpApiData (AsTypedText a) where
  parseUrlPiece = fmap AsTypedText . parseTypedText @a

instance (TypedText a) => ToHttpApiData (AsTypedText a) where
  toUrlPiece (AsTypedText value) = renderTypedText value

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

instance (TypedText a) => Swagger.ToParamSchema (AsTypedText a) where
  toParamSchema _ =
    let schema = typedTextSchema @a
     in mempty
          { Swagger._paramSchemaType = Just Swagger.SwaggerString,
            Swagger._paramSchemaPattern = textSchemaPattern schema,
            Swagger._paramSchemaMinLength = textSchemaMinLength schema,
            Swagger._paramSchemaMaxLength = textSchemaMaxLength schema
          }

instance (TypedText a) => OpenApi.ToParamSchema (AsTypedText a) where
  toParamSchema _ = openApiSchema @a
