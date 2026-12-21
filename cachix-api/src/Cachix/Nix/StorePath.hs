{-# LANGUAGE GeneralizedNewtypeDeriving #-}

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
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Types as Aeson
import qualified Data.ByteArray as BA
import qualified Data.ByteString as BS
import Data.Char (isAsciiLower, isAsciiUpper)
import qualified Data.OpenApi as OpenApi
import qualified Data.Swagger as Swagger
import qualified Data.Text as Text
import Protolude hiding (hash)
import Servant.API (FromHttpApiData (..), ToHttpApiData (..))
import qualified Prelude

-- | The name part of a store path: the text after the hash part, such as
-- @hello-2.12@.
newtype StorePathName = StorePathName Text
  deriving stock (Eq, Ord, Show)
  deriving newtype (NFData)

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

hashPartBytes :: Int
hashPartBytes = 20

-- | Parse the 32 Nix base-32 characters of a hash part.
parseStorePathHashPart :: Text -> Maybe StorePathHashPart
parseStorePathHashPart = fmap StorePathHashPart . Nix32.decode hashPartBytes

renderStorePathHashPart :: StorePathHashPart -> Text
renderStorePathHashPart (StorePathHashPart bytes) = Nix32.encode bytes

-- | The hash part of the store path whose fingerprint is the given text,
-- such as @text:sha256:<digest>:/nix/store:hello@.
-- Takes the SHA-256 of the fingerprint and compresses it to 20 bytes.
-- Port of @StoreDirConfig::makeStorePath@ in Nix
-- @src/libstore/store-dir-config.cc@.
storePathHashPartOf :: ByteString -> StorePathHashPart
storePathHashPartOf fingerprint =
  StorePathHashPart $ compressHash hashPartBytes (BA.convert (Crypto.hash fingerprint :: Crypto.Digest Crypto.SHA256))

-- | Fold a digest into @size@ bytes: byte @i@ of the digest is XORed into
-- byte @i mod size@ of the result.
-- Port of @compressHash@ in Nix @src/libutil/hash.cc@.
compressHash :: Int -> ByteString -> ByteString
compressHash size digest =
  BS.pack [foldl' xor 0 [BS.index digest j | j <- [i, i + size .. BS.length digest - 1]] | i <- [0 .. size - 1]]

-- | A store path without its store directory: a hash part, a dash and a name.
-- For example, @g1w7hy3qg1w7hy3qg1w7hy3qg1w7hy3q-hello-2.12@.
data Basename = Basename StorePathHashPart StorePathName
  deriving stock (Eq, Ord, Show, Generic)
  deriving anyclass (NFData)

-- | Parse a basename, for example @<hash>-hello-2.12@.
parseBasename :: Text -> Maybe Basename
parseBasename basename = do
  let (hash, rest) = Text.splitAt (Nix32.encodedLength hashPartBytes) basename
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

parseOutputName :: Text -> Maybe OutputName
parseOutputName name = OutputName name <$ guard (isValidName name)

renderOutputName :: OutputName -> Text
renderOutputName (OutputName name) = name

-- Instances

-- | Parse text from the wire, with an error message that names what was expected.
parseWith :: Text -> (Text -> Maybe a) -> Text -> Either Text a
parseWith expected parser text =
  maybeToRight ("Expected " <> expected <> ", got " <> show text) (parser text)

parseJSONWith :: Prelude.String -> Text -> (Text -> Maybe a) -> Aeson.Value -> Aeson.Parser a
parseJSONWith typeName expected parser =
  withText typeName $ either (Prelude.fail . toS) pure . parseWith expected parser

storePathNameExpected, storePathHashPartExpected, basenameExpected, derivationBasenameExpected, outputNameExpected :: Text
storePathNameExpected = "a valid store path name"
storePathHashPartExpected = "a 32-character Nix base-32 store path hash"
basenameExpected = "a store path basename"
derivationBasenameExpected = "a store path basename that ends in .drv"
outputNameExpected = "a valid output name"

instance FromJSON StorePathHashPart where
  parseJSON = parseJSONWith "StorePathHashPart" storePathHashPartExpected parseStorePathHashPart

instance ToJSON StorePathHashPart where
  toJSON = toJSON . renderStorePathHashPart
  toEncoding = toEncoding . renderStorePathHashPart

instance FromJSON StorePathName where
  parseJSON = parseJSONWith "StorePathName" storePathNameExpected parseStorePathName

instance ToJSON StorePathName where
  toJSON = toJSON . renderStorePathName
  toEncoding = toEncoding . renderStorePathName

instance FromJSON Basename where
  parseJSON = parseJSONWith "Basename" basenameExpected parseBasename

instance ToJSON Basename where
  toJSON = toJSON . renderBasename
  toEncoding = toEncoding . renderBasename

instance FromJSON DerivationBasename where
  parseJSON = parseJSONWith "DerivationBasename" derivationBasenameExpected parseDerivationBasename

instance ToJSON DerivationBasename where
  toJSON = toJSON . renderDerivationBasename
  toEncoding = toEncoding . renderDerivationBasename

instance FromJSON OutputName where
  parseJSON = parseJSONWith "OutputName" outputNameExpected parseOutputName

instance ToJSON OutputName where
  toJSON = toJSON . renderOutputName
  toEncoding = toEncoding . renderOutputName

instance FromHttpApiData Basename where
  parseUrlPiece = parseWith basenameExpected parseBasename

instance ToHttpApiData Basename where
  toUrlPiece = renderBasename

instance FromHttpApiData DerivationBasename where
  parseUrlPiece = parseWith derivationBasenameExpected parseDerivationBasename

instance ToHttpApiData DerivationBasename where
  toUrlPiece = renderDerivationBasename

instance FromHttpApiData OutputName where
  parseUrlPiece = parseWith outputNameExpected parseOutputName

instance ToHttpApiData OutputName where
  toUrlPiece = renderOutputName

-- Swagger and OpenAPI schemas. These types are strings in JSON, so each one uses
-- the schema of 'Text'.

instance Swagger.ToSchema StorePathHashPart where
  declareNamedSchema _ = Swagger.declareNamedSchema (Proxy :: Proxy Text)

instance Swagger.ToSchema StorePathName where
  declareNamedSchema _ = Swagger.declareNamedSchema (Proxy :: Proxy Text)

instance Swagger.ToSchema Basename where
  declareNamedSchema _ = Swagger.declareNamedSchema (Proxy :: Proxy Text)

instance Swagger.ToSchema DerivationBasename where
  declareNamedSchema _ = Swagger.declareNamedSchema (Proxy :: Proxy Text)

instance Swagger.ToSchema OutputName where
  declareNamedSchema _ = Swagger.declareNamedSchema (Proxy :: Proxy Text)

instance OpenApi.ToSchema StorePathHashPart where
  declareNamedSchema _ = OpenApi.declareNamedSchema (Proxy :: Proxy Text)

instance OpenApi.ToSchema StorePathName where
  declareNamedSchema _ = OpenApi.declareNamedSchema (Proxy :: Proxy Text)

instance OpenApi.ToSchema Basename where
  declareNamedSchema _ = OpenApi.declareNamedSchema (Proxy :: Proxy Text)

instance OpenApi.ToSchema DerivationBasename where
  declareNamedSchema _ = OpenApi.declareNamedSchema (Proxy :: Proxy Text)

instance OpenApi.ToSchema OutputName where
  declareNamedSchema _ = OpenApi.declareNamedSchema (Proxy :: Proxy Text)

instance Swagger.ToParamSchema Basename where
  toParamSchema _ = Swagger.toParamSchema (Proxy :: Proxy Text)

instance Swagger.ToParamSchema DerivationBasename where
  toParamSchema _ = Swagger.toParamSchema (Proxy :: Proxy Text)

instance Swagger.ToParamSchema OutputName where
  toParamSchema _ = Swagger.toParamSchema (Proxy :: Proxy Text)

instance OpenApi.ToParamSchema Basename where
  toParamSchema _ = OpenApi.toParamSchema (Proxy :: Proxy Text)

instance OpenApi.ToParamSchema DerivationBasename where
  toParamSchema _ = OpenApi.toParamSchema (Proxy :: Proxy Text)

instance OpenApi.ToParamSchema OutputName where
  toParamSchema _ = OpenApi.toParamSchema (Proxy :: Proxy Text)
