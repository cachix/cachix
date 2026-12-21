module Cachix.Nix.SignatureSpec where

import Cachix.Nix.Signature
import Data.Aeson (eitherDecode, eitherDecodeFileStrict, encode)
import qualified Data.ByteString as BS
import Protolude
import Test.Hspec

-- | The signature in @realisation/simple-sig.json@ of the store tests of Nix, in
-- the text form.
nixSignature :: Text
nixSignature = "test-key:WsjxK4/EI74COtzMDI+VCjQU9O4FydK0+YeY1CE5hUevogd+T+CPvNXza7oog3GTMS+ZlBwsC2S3ppwusKnJDg=="

spec :: Spec
spec = do
  describe "parseSignature" $ do
    it "renders the signature that it parses" $
      (renderSignature <$> parseSignature nixSignature) `shouldBe` Just nixSignature

    it "splits at the first colon" $
      (renderKeyName . keyName <$> parseSignature nixSignature) `shouldBe` Just "test-key"

    -- Signature::parse in Nix rejects an empty key name and empty signature
    -- bytes. A second colon makes the base64 text invalid.
    it "rejects what Signature::parse of Nix rejects" $
      for_ ["", ":", "test-key", "test-key:", ":AAAA", "test-key:a:AAAA", "test-key:!!!!"] $ \text ->
        parseSignature text `shouldBe` Nothing

  describe "parseKeyName" $ do
    it "accepts a key name of Nix" $
      (renderKeyName <$> parseKeyName "mycache.cachix.org-1") `shouldBe` Just "mycache.cachix.org-1"

    it "rejects an empty key name and a key name with a colon" $ do
      parseKeyName "" `shouldBe` Nothing
      parseKeyName "cache:1" `shouldBe` Nothing

  describe "SignatureBytes" $ do
    it "accepts the signature lengths of Ed25519 and ML-DSA" $
      for_ [64, 2420, 3309, 4627] $ \size -> do
        let bytes = BS.replicate size 1
        (rawSignatureBytes <$> makeSignatureBytes bytes) `shouldBe` Just bytes
        (parseSignatureBytes . renderSignatureBytes =<< makeSignatureBytes bytes) `shouldBe` makeSignatureBytes bytes

    it "rejects empty bytes, as Nix does" $ do
      makeSignatureBytes "" `shouldBe` Nothing
      parseSignatureBytes "" `shouldBe` Nothing

    it "rejects text that is not base64" $
      for_ ["AAA", "not base64", "AAAA_AAA"] $ \text ->
        parseSignatureBytes text `shouldBe` Nothing

    it "requires the padding" $ do
      let unpadded = "7g91TBvYoYQorRTqo+rYD/i5YnWvUBLnqDhPHxBJDaBW7smuPMeRp6E6JOFuVN9bzN0QnH1ToUU0u9c2CjALEQ"
      (renderSignatureBytes <$> parseSignatureBytes (unpadded <> "==")) `shouldBe` Just (unpadded <> "==")
      for_ [unpadded, unpadded <> "=", unpadded <> "===", unpadded <> "== cheesecake"] $ \text ->
        parseSignatureBytes text `shouldBe` Nothing

  -- The JSON format is signature-v2 in the JSON schemas of Nix. The JSON parser of
  -- Nix also accepts the text form (signature-v1).
  describe "JSON" $ do
    it "decodes the signature-v2 example of Nix" $ do
      decoded <- eitherDecodeFileStrict "test/data/nix/signature-v2/simple.json"
      (renderKeyName . keyName <$> decoded) `shouldBe` Right "cache.nixos.org-1"
      (BS.length . rawSignatureBytes . sig <$> decoded) `shouldBe` Right 66

    it "decodes and encodes a signature from the realisation tests of Nix" $ do
      decoded <- eitherDecodeFileStrict "test/data/nix/realisation/simple-sig.json"
      (renderSignature <$> decoded) `shouldBe` Right nixSignature
      (encode <$> decoded) `shouldBe` Right "{\"keyName\":\"test-key\",\"sig\":\"WsjxK4/EI74COtzMDI+VCjQU9O4FydK0+YeY1CE5hUevogd+T+CPvNXza7oog3GTMS+ZlBwsC2S3ppwusKnJDg==\"}"

    it "decodes the text form of signature-v1" $
      (renderSignature <$> eitherDecode (encode nixSignature)) `shouldBe` Right nixSignature

    it "rejects a malformed signature" $
      for_ ["\"test-key:AAA\"", "\"test-key:\"", "{\"keyName\":\"test-key\",\"sig\":\"\"}", "{\"keyName\":\"\",\"sig\":\"AAAA\"}", "{\"sig\":\"AAAA\"}", "{\"keyName\":\"test-key\"}"] $ \json ->
        (eitherDecode json :: Either [Char] Signature) `shouldSatisfy` isLeft
