{-# LANGUAGE DuplicateRecordFields #-}

-- | Build traces in the format of Nix 2.35 and later.
--
-- A build trace records the result of a build: it maps an output of a derivation to
-- the store path that the build made. Nix uses build traces to find the outputs of
-- content-addressed derivations. Older versions of Nix call them realisations.
module Cachix.Nix.BuildTrace
  ( BuildTrace (..),
    BuildTraceKey (..),
    BuildTraceValue (..),
    BuildTraceFile (..),
    buildTraceFingerprint,
  )
where

import Cachix.Nix.Signature (Signature)
import Cachix.Nix.StorePath
import Data.Aeson
  ( FromJSON (..),
    Options (..),
    ToJSON (..),
    defaultOptions,
    genericParseJSON,
    genericToJSON,
  )
import qualified Data.Aeson.Encoding as Encoding
import qualified Data.ByteString.Lazy as BSL
import qualified Data.OpenApi as OpenApi
import qualified Data.Swagger as Swagger
import qualified Data.Text as Text
import Protolude
import Servant.API (FromHttpApiData (..), ToHttpApiData (..))

-- | The output of a derivation that a build trace is about.
data BuildTraceKey = BuildTraceKey
  { -- | The derivation basename, without the store directory.
    drvBasename :: DerivationBasename,
    outputName :: OutputName
  }
  deriving stock (Eq, Ord, Show, Generic)
  deriving anyclass (NFData)

-- | The store path of the output, with signatures. This is the content of a
-- @build-trace-v2\/<drv>\/<output>.doi@ file.
data BuildTraceValue = BuildTraceValue
  { -- | The output basename, without the store directory.
    outBasename :: Basename,
    -- | Signatures of the 'buildTraceFingerprint'.
    signatures :: [Signature]
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (NFData)

-- | A build trace: the output of a derivation, and the store path of that output.
data BuildTrace = BuildTrace
  { key :: BuildTraceKey,
    value :: BuildTraceValue
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (NFData)

buildTraceFieldLabel :: [Char] -> [Char]
buildTraceFieldLabel field = case field of
  "drvBasename" -> "drvPath"
  "outBasename" -> "outPath"
  _ -> field

buildTraceJsonOptions :: Options
buildTraceJsonOptions =
  defaultOptions
    { fieldLabelModifier = buildTraceFieldLabel
    }

buildTraceSwaggerSchemaOptions :: Swagger.SchemaOptions
buildTraceSwaggerSchemaOptions =
  Swagger.defaultSchemaOptions
    { Swagger.fieldLabelModifier = buildTraceFieldLabel
    }

buildTraceOpenApiSchemaOptions :: OpenApi.SchemaOptions
buildTraceOpenApiSchemaOptions =
  OpenApi.defaultSchemaOptions
    { OpenApi.fieldLabelModifier = buildTraceFieldLabel
    }

instance FromJSON BuildTraceKey where
  parseJSON = genericParseJSON buildTraceJsonOptions

instance ToJSON BuildTraceKey where
  toJSON = genericToJSON buildTraceJsonOptions

instance Swagger.ToSchema BuildTraceKey where
  declareNamedSchema = Swagger.genericDeclareNamedSchema buildTraceSwaggerSchemaOptions

instance OpenApi.ToSchema BuildTraceKey where
  declareNamedSchema = OpenApi.genericDeclareNamedSchema buildTraceOpenApiSchemaOptions

instance FromJSON BuildTraceValue where
  parseJSON = genericParseJSON buildTraceJsonOptions

instance ToJSON BuildTraceValue where
  toJSON = genericToJSON buildTraceJsonOptions

instance Swagger.ToSchema BuildTraceValue where
  declareNamedSchema = Swagger.genericDeclareNamedSchema buildTraceSwaggerSchemaOptions

instance OpenApi.ToSchema BuildTraceValue where
  declareNamedSchema = OpenApi.genericDeclareNamedSchema buildTraceOpenApiSchemaOptions

instance FromJSON BuildTrace where
  parseJSON = genericParseJSON buildTraceJsonOptions

instance ToJSON BuildTrace where
  toJSON = genericToJSON buildTraceJsonOptions

instance Swagger.ToSchema BuildTrace where
  declareNamedSchema = Swagger.genericDeclareNamedSchema buildTraceSwaggerSchemaOptions

instance OpenApi.ToSchema BuildTrace where
  declareNamedSchema = OpenApi.genericDeclareNamedSchema buildTraceOpenApiSchemaOptions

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

-- | The payload that Nix signs: compact JSON in lexicographic field order,
-- without signatures and without a final newline.
-- The validated types keep each string within ASCII characters that need no
-- escapes, so the encoding matches Nix byte for byte.
buildTraceFingerprint :: BuildTrace -> ByteString
buildTraceFingerprint buildTrace = buildTraceFingerprintParts (key buildTrace) (value buildTrace)

buildTraceFingerprintParts :: BuildTraceKey -> BuildTraceValue -> ByteString
buildTraceFingerprintParts (BuildTraceKey derivation output) (BuildTraceValue out _) =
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
