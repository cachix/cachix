-- | Build traces in the @build-trace-v2@ format of Nix 2.36 and later.
--
-- A build trace maps an output of a derivation to the store path that a build
-- of that output produced.
module Cachix.Types.BuildTrace
  ( BuildTrace (..),
    BuildTraceKey (..),
    BuildTraceValue (..),
    BuildTraceSignature (..),
    parseLegacySignature,
    BuildTraceFile (..),
    buildTraceFingerprint,
  )
where

import Cachix.Types.StorePath
import Data.Aeson
  ( FromJSON (..),
    ToJSON (..),
    Value (..),
    defaultOptions,
    genericParseJSON,
    withObject,
    (.!=),
    (.:),
    (.:!),
  )
import qualified Data.Aeson.Encoding as Encoding
import qualified Data.ByteString.Lazy as BSL
import qualified Data.OpenApi as OpenApi
import qualified Data.Swagger as Swagger
import qualified Data.Text as Text
import Protolude
import Servant.API (FromHttpApiData (..), ToHttpApiData (..))
import qualified Prelude

-- | A derivation and one of its outputs.
data BuildTraceKey = BuildTraceKey
  { drvPath :: DerivationBasename,
    outputName :: OutputName
  }
  deriving stock (Eq, Ord, Show, Generic)
  deriving anyclass (NFData, FromJSON, ToJSON, Swagger.ToSchema, OpenApi.ToSchema)

-- | A signature over 'buildTraceFingerprint'.
data BuildTraceSignature = BuildTraceSignature
  { -- | The name of the signing key, such as @mycache.cachix.org-1@.
    keyName :: Text,
    -- | The base64 Ed25519 signature.
    sig :: Text
  }
  deriving stock (Eq, Ord, Show, Generic)
  deriving anyclass (NFData, ToJSON, Swagger.ToSchema, OpenApi.ToSchema)

-- | Accepts the structured form of Nix 2.36 and the legacy @keyName:base64@ string.
instance FromJSON BuildTraceSignature where
  parseJSON (String signature) = either (Prelude.fail . toS) pure (parseLegacySignature signature)
  parseJSON value = genericParseJSON defaultOptions value

-- | Parse a signature in the legacy @keyName:base64@ form.
parseLegacySignature :: Text -> Either Text BuildTraceSignature
parseLegacySignature signature =
  case Text.breakOn ":" signature of
    (name, rest)
      | not (Text.null name),
        Just encoded <- Text.stripPrefix ":" rest,
        not (Text.null encoded) ->
          Right (BuildTraceSignature name encoded)
    _ -> Left "Expected a signature in keyName:base64 format"

-- | The output path of a build trace and its signatures.
-- The @build-trace-v2/<drv>/<output>.doi@ file has this form.
data BuildTraceValue = BuildTraceValue
  { outPath :: Basename,
    signatures :: [BuildTraceSignature]
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (NFData, ToJSON, Swagger.ToSchema, OpenApi.ToSchema)

-- | The @signatures@ member is optional and defaults to no signatures.
instance FromJSON BuildTraceValue where
  parseJSON = withObject "BuildTraceValue" $ \obj ->
    BuildTraceValue <$> obj .: "outPath" <*> obj .:! "signatures" .!= []

data BuildTrace = BuildTrace
  { key :: BuildTraceKey,
    value :: BuildTraceValue
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (NFData, FromJSON, ToJSON, Swagger.ToSchema, OpenApi.ToSchema)

-- | The @<output>.doi@ file name in a @build-trace-v2/<drv>/<output>.doi@ URL.
newtype BuildTraceFile = BuildTraceFile {buildTraceFileOutput :: OutputName}
  deriving stock (Eq, Ord, Show)

instance FromHttpApiData BuildTraceFile where
  parseUrlPiece file = do
    output <- maybeToRight "Expected a file name that ends in .doi" (Text.stripSuffix ".doi" file)
    BuildTraceFile <$> parseUrlPiece output

instance ToHttpApiData BuildTraceFile where
  toUrlPiece (BuildTraceFile output) = renderOutputName output <> ".doi"

instance Swagger.ToParamSchema BuildTraceFile where
  toParamSchema _ = Swagger.toParamSchema (Proxy :: Proxy Text)

instance OpenApi.ToParamSchema BuildTraceFile where
  toParamSchema _ = OpenApi.toParamSchema (Proxy :: Proxy Text)

-- | The payload that Nix signs: compact JSON in lexicographic member order,
-- without signatures and without a final newline.
-- The validated types keep each string within ASCII characters that need no
-- escapes, so the encoding matches Nix byte for byte.
buildTraceFingerprint :: BuildTraceKey -> Basename -> ByteString
buildTraceFingerprint (BuildTraceKey derivation output) out =
  BSL.toStrict . Encoding.encodingToLazyByteString $
    Encoding.pairs $
      Encoding.pair "key" keyEncoding
        <> Encoding.pair "value" valueEncoding
  where
    keyEncoding =
      Encoding.pairs $
        Encoding.pair "drvPath" (Encoding.text (renderDerivationBasename derivation))
          <> Encoding.pair "outputName" (Encoding.text (renderOutputName output))
    valueEncoding =
      Encoding.pairs $
        Encoding.pair "outPath" (Encoding.text (renderBasename out))
