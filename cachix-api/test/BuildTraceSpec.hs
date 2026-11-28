module BuildTraceSpec where

import Cachix.Types.BuildTrace
import qualified Cachix.Types.StorePath as StorePath
import Data.Aeson (eitherDecode, encode)
import qualified Data.ByteString.Lazy as BSL
import Protolude
import Servant.API (parseUrlPiece, toUrlPiece)
import Test.Hspec

-- Samples from src/libstore-tests/data/realisation in Nix 2.36.
nixTrace :: BSL.ByteString
nixTrace = "{\"key\":{\"drvPath\":\"g1w7hy3qg1w7hy3qg1w7hy3qg1w7hy3q-bar.drv\",\"outputName\":\"foo\"},\"value\":{\"outPath\":\"g1w7hy3qg1w7hy3qg1w7hy3qg1w7hy3q-foo.drv\",\"signatures\":[{\"keyName\":\"asdf\",\"sig\":\"AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA==\"}]}}"

nixFingerprint :: ByteString
nixFingerprint = "{\"key\":{\"drvPath\":\"g1w7hy3qg1w7hy3qg1w7hy3qg1w7hy3q-bar.drv\",\"outputName\":\"foo\"},\"value\":{\"outPath\":\"g1w7hy3qg1w7hy3qg1w7hy3qg1w7hy3q-foo.drv\"}}"

decodeTrace :: BSL.ByteString -> Either [Char] BuildTrace
decodeTrace = eitherDecode

decodeValue :: BSL.ByteString -> Either [Char] BuildTraceValue
decodeValue = eitherDecode

parseFile :: Text -> Either Text BuildTraceFile
parseFile = parseUrlPiece

spec :: Spec
spec = describe "BuildTrace" $ do
  it "decodes and encodes the Nix JSON format" $
    (encode <$> decodeTrace nixTrace) `shouldBe` Right nixTrace

  it "computes the fingerprint that Nix signs" $
    (fingerprint <$> decodeTrace nixTrace) `shouldBe` Right nixFingerprint

  describe "keys" $ do
    let traceJson drv output = "{\"key\":{\"drvPath\":\"" <> drv <> "\",\"outputName\":\"" <> output <> "\"},\"value\":{\"outPath\":\"g1w7hy3qg1w7hy3qg1w7hy3qg1w7hy3q-foo\"}}"

    it "rejects a derivation that does not end in .drv" $
      decodeTrace (traceJson "g1w7hy3qg1w7hy3qg1w7hy3qg1w7hy3q-bar" "out") `shouldSatisfy` isLeft

    it "rejects a full store path as the derivation" $
      decodeTrace (traceJson "/nix/store/g1w7hy3qg1w7hy3qg1w7hy3qg1w7hy3q-bar.drv" "out") `shouldSatisfy` isLeft

    it "rejects a hash outside the Nix base-32 alphabet" $
      decodeTrace (traceJson "e1w7hy3qg1w7hy3qg1w7hy3qg1w7hy3q-bar.drv" "out") `shouldSatisfy` isLeft

    it "rejects an empty output name" $
      decodeTrace (traceJson "g1w7hy3qg1w7hy3qg1w7hy3qg1w7hy3q-bar.drv" "") `shouldSatisfy` isLeft

    it "rejects an output name with characters that Nix forbids" $
      decodeTrace (traceJson "g1w7hy3qg1w7hy3qg1w7hy3qg1w7hy3q-bar.drv" "a\\\"b") `shouldSatisfy` isLeft

  describe "values" $ do
    it "defaults to no signatures" $
      (signatures <$> decodeValue "{\"outPath\":\"g1w7hy3qg1w7hy3qg1w7hy3qg1w7hy3q-foo\"}") `shouldBe` Right []

    it "accepts a legacy keyName:base64 signature" $
      (signatures <$> decodeValue "{\"outPath\":\"g1w7hy3qg1w7hy3qg1w7hy3qg1w7hy3q-foo\",\"signatures\":[\"cache-1:AAAA\"]}")
        `shouldBe` Right [BuildTraceSignature "cache-1" "AAAA"]

    it "rejects a legacy signature without a key name" $
      decodeValue "{\"outPath\":\"g1w7hy3qg1w7hy3qg1w7hy3qg1w7hy3q-foo\",\"signatures\":[\":AAAA\"]}" `shouldSatisfy` isLeft

    it "encodes legacy signatures in the structured form" $
      (encode <$> decodeValue "{\"outPath\":\"g1w7hy3qg1w7hy3qg1w7hy3qg1w7hy3q-foo\",\"signatures\":[\"cache-1:AAAA\"]}")
        `shouldBe` Right "{\"outPath\":\"g1w7hy3qg1w7hy3qg1w7hy3qg1w7hy3q-foo\",\"signatures\":[{\"keyName\":\"cache-1\",\"sig\":\"AAAA\"}]}"

  describe "BuildTraceFile" $ do
    it "parses <output>.doi" $
      (StorePath.renderOutputName . buildTraceFileOutput <$> parseFile "out.doi") `shouldBe` Right "out"

    it "renders <output>.doi" $
      (toUrlPiece <$> parseFile "dev.doi") `shouldBe` Right "dev.doi"

    it "rejects a file without the .doi suffix" $
      parseFile "out" `shouldSatisfy` isLeft

    it "rejects an empty output name" $
      parseFile ".doi" `shouldSatisfy` isLeft

    it "strips only one .doi suffix" $
      (StorePath.renderOutputName . buildTraceFileOutput <$> parseFile "out.doi.doi") `shouldBe` Right "out.doi"
  where
    fingerprint buildTrace = buildTraceFingerprint (key buildTrace) (outPath (value buildTrace))
