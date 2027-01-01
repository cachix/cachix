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
    buildTraceKeyDerivationBasename,
    buildTraceValueOutputBasename,
    BuildTraceFile (..),
    buildTraceFingerprint,
  )
where

import Cachix.Nix.Signature (Signature)
import Cachix.Nix.StorePath
import Data.Aeson
  ( FromJSON (..),
    ToJSON (..),
    withObject,
    (.:),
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
  { -- | Legacy field name for compatibility with the JSON schema of Nix. This is a
    -- derivation basename, not a full store path. Prefer
    -- 'buildTraceKeyDerivationBasename' in new code.
    drvPath :: DerivationBasename,
    outputName :: OutputName
  }
  deriving stock (Eq, Ord, Show, Generic)
  deriving anyclass (NFData, FromJSON, ToJSON, Swagger.ToSchema, OpenApi.ToSchema)

-- | The derivation basename of a build trace key, without the store directory.
buildTraceKeyDerivationBasename :: BuildTraceKey -> DerivationBasename
buildTraceKeyDerivationBasename = drvPath

-- | The store path of the output, with signatures. This is the content of a
-- @build-trace-v2\/\<drv\>\/\<output\>.doi@ file.
data BuildTraceValue = BuildTraceValue
  { -- | Legacy field name for compatibility with the JSON schema of Nix. This is
    -- the output basename, not a full store path. Prefer
    -- 'buildTraceValueOutputBasename' in new code.
    outPath :: Basename,
    -- | Signatures of the 'buildTraceFingerprint'.
    signatures :: [Signature]
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (NFData, ToJSON, Swagger.ToSchema, OpenApi.ToSchema)

-- | The output basename of a build trace value, without the store directory.
buildTraceValueOutputBasename :: BuildTraceValue -> Basename
buildTraceValueOutputBasename = outPath

-- | Both fields are required, as in the @build-trace-entry-v3@ JSON schema of Nix.
instance FromJSON BuildTraceValue where
  parseJSON = withObject "BuildTraceValue" $ \obj ->
    BuildTraceValue <$> obj .: "outPath" <*> obj .: "signatures"

-- | A build trace: the output of a derivation, and the store path of that output.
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
