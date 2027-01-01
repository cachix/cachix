{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE TypeApplications #-}

-- | Tests against the build trace data of Nix.
--
-- The files in @test/data/nix/realisation@ are copies of
-- @src/libstore-tests/data/realisation@ in Nix. They are also the examples of
-- the @build-trace-entry-v3@ JSON schema of Nix. See @test/data/nix/README.md@.
module Cachix.Nix.BuildTraceSpec where

import Cachix.API.V3.CacheName (CacheName, CacheNameError (..), mkCacheName, renderCacheName)
import qualified Cachix.Nix.API as Nix
import Cachix.Nix.BuildTrace
import qualified Cachix.Nix.Signature as Signature
import qualified Cachix.Nix.StorePath as StorePath
import Crypto.Error (CryptoFailable (..))
import qualified Crypto.PubKey.Ed25519 as Ed25519
import Data.Aeson (FromJSON, Value, eitherDecode, eitherDecodeFileStrict, encode, toJSON)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BSL
import Protolude hiding (trace)
import Servant.API (parseUrlPiece, toUrlPiece)
import Servant.Links (fieldLink)
import Test.Hspec

dataFile :: FilePath -> FilePath
dataFile name = "test/data/nix/realisation/" <> name

-- | Decode a file of the test data of Nix. Fails the test if it does not decode.
decodeFile :: (FromJSON a) => FilePath -> IO a
decodeFile name = eitherDecodeFileStrict (dataFile name) >>= either (\e -> expectationFailure e >> panic "unreachable") pure

-- | The file as a JSON value, to compare it without its whitespace.
valueOfFile :: FilePath -> IO Value
valueOfFile = decodeFile

-- | The Ed25519 seed of @testSecretKey@ in @src/libstore-tests/realisation.cc@ in Nix:
-- @test-key:tU7tTvLcScf8pmz/eTV0BEtLmRsPpZfKaRcd0nCN+pysBZPHSeg61/u2oc7mIOewfuAY1V1BiX32homTaDJ2Jw==@.
-- A secret key of libsodium is the seed (32 bytes) and then the public key
-- (32 bytes). These are the first 32 bytes, in hexadecimal.
testSeed :: ByteString
testSeed = BS.pack (map (fromIntegral . hexByte) (chunks "b54eed4ef2dc49c7fca66cff793574044b4b991b0fa597ca69171dd2708dfa9c"))
  where
    chunks :: [Char] -> [[Char]]
    chunks (a : b : rest) = [a, b] : chunks rest
    chunks _ = []
    hexByte = foldl' (\acc c -> acc * 16 + digitToInt c) 0

verifies :: ByteString -> Signature.Signature -> Bool
verifies message signature =
  case (Ed25519.secretKey testSeed, Ed25519.signature (Signature.rawSignatureBytes (Signature.sig signature))) of
    (CryptoPassed secret, CryptoPassed edSignature) -> Ed25519.verify (Ed25519.toPublic secret) message edSignature
    _ -> False

fingerprintOf :: BuildTrace -> ByteString
fingerprintOf = buildTraceFingerprint

spec :: Spec
spec = do
  describe "BuildTrace" $ do
    for_ ["simple.json", "with-signature.json"] $ \name ->
      it ("decodes and encodes " <> name <> " of Nix") $ do
        trace <- decodeFile @BuildTrace name
        expected <- valueOfFile name
        toJSON trace `shouldBe` expected

    it "decodes the text form of signatures, as Nix does" $ do
      structured <- decodeFile @BuildTrace "with-signature.json"
      unstructured <- decodeFile @BuildTrace "with-signature-unstructured.json"
      unstructured `shouldBe` structured

    it "has the derivation output of the build trace in the key" $ do
      trace <- decodeFile @BuildTrace "simple.json"
      StorePath.renderDerivationBasename (drvPath (key trace)) `shouldBe` "g1w7hy3qg1w7hy3qg1w7hy3qg1w7hy3q-bar.drv"
      StorePath.renderDerivationBasename (buildTraceKeyDerivationBasename (key trace)) `shouldBe` "g1w7hy3qg1w7hy3qg1w7hy3qg1w7hy3q-bar.drv"
      StorePath.renderOutputName (outputName (key trace)) `shouldBe` "foo"
      StorePath.renderBasename (buildTraceValueOutputBasename (value trace)) `shouldBe` "g1w7hy3qg1w7hy3qg1w7hy3qg1w7hy3q-foo"

  describe "BuildTraceValue" $ do
    for_ ["unkeyed-simple.json", "unkeyed-with-signature.json"] $ \name ->
      it ("decodes and encodes " <> name <> " of Nix") $ do
        traceValue <- decodeFile @BuildTraceValue name
        expected <- valueOfFile name
        toJSON traceValue `shouldBe` expected

    it "rejects a value without signatures, as the schema of Nix requires" $
      eitherDecode @BuildTraceValue "{\"outPath\":\"g1w7hy3qg1w7hy3qg1w7hy3qg1w7hy3q-foo\"}" `shouldSatisfy` isLeft

    it "accepts an empty list of signatures" $
      (signatures <$> eitherDecode @BuildTraceValue "{\"outPath\":\"g1w7hy3qg1w7hy3qg1w7hy3qg1w7hy3q-foo\",\"signatures\":[]}") `shouldBe` Right []

    it "encodes legacy signatures in the structured form" $ do
      unstructured <- decodeFile @BuildTrace "with-signature-unstructured.json"
      expected <- valueOfFile "with-signature.json"
      toJSON unstructured `shouldBe` expected

    it "keeps a signature of any length" $
      for_ [64, 2420, 3309, 4627] $ \size -> do
        let signature = Signature.Signature <$> Signature.parseKeyName "cache-1" <*> Signature.makeSignatureBytes (BS.replicate size 1)
        signature `shouldSatisfy` isJust
        for_ signature $ \found -> do
          let traceValue = BuildTraceValue {outPath = outPathOf "foo", signatures = [found]}
          eitherDecode (encode traceValue) `shouldBe` Right traceValue

    it "rejects a malformed signature" $
      for_ ["\"cache-1:AAA\"", "\"cache-1:\"", "\":AAAA\"", "{\"keyName\":\"cache-1\",\"sig\":\"\"}", "{\"keyName\":\"\",\"sig\":\"AAAA\"}"] $ \signature ->
        eitherDecode @BuildTraceValue ("{\"outPath\":\"g1w7hy3qg1w7hy3qg1w7hy3qg1w7hy3q-foo\",\"signatures\":[" <> signature <> "]}") `shouldSatisfy` isLeft

  describe "BuildTraceKey" $ do
    let keyJson :: BSL.ByteString -> BSL.ByteString -> BSL.ByteString
        keyJson drv output = "{\"drvPath\":\"" <> drv <> "\",\"outputName\":\"" <> output <> "\"}"
        decodeKey = eitherDecode @BuildTraceKey

    -- The JSON parser of Nix accepts any store path as drvPath. But Nix looks
    -- up build traces only by derivation, so it never reads a trace for
    -- another store path.
    it "rejects a derivation that does not end in .drv" $
      decodeKey (keyJson "g1w7hy3qg1w7hy3qg1w7hy3qg1w7hy3q-bar" "out") `shouldSatisfy` isLeft

    -- store-path-v1 in the JSON schemas of Nix has no store directory.
    it "rejects a full store path as the derivation" $
      decodeKey (keyJson "/nix/store/g1w7hy3qg1w7hy3qg1w7hy3qg1w7hy3q-bar.drv" "out") `shouldSatisfy` isLeft

    it "rejects a hash part with a letter that Nix32 omits" $
      decodeKey (keyJson "e1w7hy3qg1w7hy3qg1w7hy3qg1w7hy3q-bar.drv" "out") `shouldSatisfy` isLeft

    -- The JSON parser of Nix accepts any output name. But Nix puts the name in
    -- build-trace-v2/<drv>/<output>.doi without escaping, so a name such as
    -- "a/b" refers to a different file. Real output names pass checkName.
    it "rejects an output name that checkName of Nix rejects" $
      for_ ["", ".", "..", ".-a", "a/b", "a\\\"b"] $ \output ->
        decodeKey (keyJson "g1w7hy3qg1w7hy3qg1w7hy3qg1w7hy3q-bar.drv" output) `shouldSatisfy` isLeft

  -- The payload that Nix signs. See UnkeyedRealisation::fingerprint in Nix.
  describe "buildTraceFingerprint" $ do
    for_ ["simple", "with-signature"] $ \name ->
      it ("is " <> name <> "-fingerprint.txt of Nix") $ do
        trace <- decodeFile @BuildTrace (name <> ".json")
        expected <- BS.readFile (dataFile (name <> "-fingerprint.txt"))
        fingerprintOf trace `shouldBe` expected

    for_ ["simple", "with-signature"] $ \name ->
      it ("is the message of the signature in " <> name <> "-sig.json of Nix") $ do
        trace <- decodeFile @BuildTrace (name <> ".json")
        signature <- decodeFile @Signature.Signature (name <> "-sig.json")
        verifies (fingerprintOf trace) signature `shouldBe` True

    it "does not verify with a changed output path" $ do
      trace <- decodeFile @BuildTrace "simple.json"
      signature <- decodeFile @Signature.Signature "simple-sig.json"
      let changed = trace {value = (value trace) {outPath = outPathOf "bar"}}
      verifies (buildTraceFingerprint changed) signature `shouldBe` False

  -- From doc/manual/source/protocols/binary-cache in Nix: a binary cache has the
  -- value of each build trace at build-trace-v2/<drvBaseName>/<outputName>.doi.
  describe "binary cache layout" $ do
    let parseFile = parseUrlPiece @BuildTraceFile

    it "has the route build-trace-v2/<drvBaseName>/<outputName>.doi" $ do
      let drv = StorePath.parseDerivationBasename "g1w7hy3qg1w7hy3qg1w7hy3qg1w7hy3q-bar.drv"
          file = BuildTraceFile <$> StorePath.parseOutputName "out"
          cache = either (panic . show) identity (mkCacheName "mycache")
          getLink = fieldLink Nix.getBuildTrace cache <$> drv <*> file
          headLink = fieldLink Nix.headBuildTrace cache <$> drv <*> file
      (toUrlPiece <$> getLink) `shouldBe` Just "cache/mycache/build-trace-v2/g1w7hy3qg1w7hy3qg1w7hy3qg1w7hy3q-bar.drv/out.doi"
      (toUrlPiece <$> headLink) `shouldBe` Just "cache/mycache/build-trace-v2/g1w7hy3qg1w7hy3qg1w7hy3qg1w7hy3q-bar.drv/out.doi"

    it "parses and renders <output>.doi" $ do
      (StorePath.renderOutputName . buildTraceFileOutput <$> parseFile "out.doi") `shouldBe` Right "out"
      (toUrlPiece <$> parseFile "dev.doi") `shouldBe` Right "dev.doi"

    it "rejects a file without the .doi suffix" $
      parseFile "out" `shouldSatisfy` isLeft

    it "rejects an empty output name" $
      parseFile ".doi" `shouldSatisfy` isLeft

    it "strips only one .doi suffix" $
      (StorePath.renderOutputName . buildTraceFileOutput <$> parseFile "out.doi.doi") `shouldBe` Right "out.doi"
  describe "CacheName" $ do
    it "accepts non-empty names without whitespace or path separators" $
      fmap renderCacheName (mkCacheName "my-cache_1.example") `shouldBe` Right "my-cache_1.example"

    it "rejects empty names and invalid characters" $ do
      mkCacheName "" `shouldBe` Left CacheNameEmpty
      mkCacheName "a/b" `shouldBe` Left (CacheNameContainsPathSeparator '/')
      mkCacheName "a\\b" `shouldBe` Left (CacheNameContainsPathSeparator '\\')
      mkCacheName "a b" `shouldBe` Left (CacheNameContainsWhitespace ' ')
      mkCacheName "a\tb" `shouldBe` Left (CacheNameContainsWhitespace '\t')

    it "validates JSON and URL wire values" $ do
      fmap renderCacheName (eitherDecode "\"mycache\"" :: Either [Char] CacheName) `shouldBe` Right "mycache"
      (eitherDecode "\"bad/name\"" :: Either [Char] CacheName) `shouldSatisfy` isLeft
      fmap renderCacheName (parseUrlPiece @CacheName "mycache") `shouldBe` Right "mycache"
      parseUrlPiece @CacheName "bad/name" `shouldSatisfy` isLeft
  where
    outPathOf name =
      fromMaybe (panic "bad test path") (StorePath.parseBasename ("g1w7hy3qg1w7hy3qg1w7hy3qg1w7hy3q-" <> name))
