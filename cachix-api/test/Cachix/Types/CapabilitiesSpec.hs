module Cachix.Types.CapabilitiesSpec where

import Cachix.Types.BinaryCache (BinaryCache)
import qualified Cachix.Types.BinaryCache as BinaryCache
import Cachix.Types.Capabilities
import Data.Aeson (FromJSON (..), Object, Value (..), eitherDecode, encode, withObject, (.:))
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString.Lazy as BSL
import Protolude hiding (toList)
import Test.Hspec

decodeCapabilities :: BSL.ByteString -> Either [Char] Capabilities
decodeCapabilities = eitherDecode

newtype Limit = Limit Int
  deriving stock (Eq, Show)

instance FromJSON Limit where
  parseJSON = withObject "Limit" $ \obj -> Limit <$> obj .: "limit"

batchV1 :: CapabilityName
batchV1 = CapabilityName "batch-v1"

-- | A binary cache from a server that predates capabilities.
legacyCache :: BSL.ByteString
legacyCache = "{\"name\":\"mycache\",\"uri\":\"https://mycache.cachix.org\",\"isPublic\":true,\"publicSigningKeys\":[],\"githubUsername\":\"\",\"permission\":\"Read\",\"preferredCompressionMethod\":\"ZSTD\"}"

spec :: Spec
spec = do
  describe "JSON" $ do
    it "decodes a capability without parameters" $
      (hasCapability publishBuildTraces <$> decodeCapabilities "{\"publish-build-traces-alpha\":{}}") `shouldBe` Right True

    it "treats a missing name as not offered" $
      (hasCapability publishBuildTraces <$> decodeCapabilities "{}") `shouldBe` Right False

    it "keeps names that it does not know" $
      (encode <$> decodeCapabilities "{\"future-v1\":{\"mode\":\"fast\"}}") `shouldBe` Right "{\"future-v1\":{\"mode\":\"fast\"}}"

    it "ignores a capability whose parameters are not an object, and keeps the others" $
      for_ ["true", "null", "[]"] $ \parameters ->
        (capabilityNames <$> decodeCapabilities ("{\"future-v1\":" <> parameters <> ",\"publish-build-traces-alpha\":{}}"))
          `shouldBe` Right [publishBuildTraces]

    it "offers nothing when the capabilities are not an object" $
      for_ ["[\"publish-build-traces-alpha\"]", "null", "true"] $ \capabilities ->
        decodeCapabilities capabilities `shouldBe` Right mempty

    it "encodes a flag as an empty object" $
      encode (flag publishBuildTraces) `shouldBe` "{\"publish-build-traces-alpha\":{}}"

  describe "capabilityParams" $ do
    let decoded = either (const mempty) identity (decodeCapabilities "{\"batch-v1\":{\"limit\":256},\"publish-build-traces-alpha\":{}}")

    it "decodes the parameters" $
      capabilityParams batchV1 decoded `shouldBe` Just (Right (Limit 256))

    it "is Nothing when the capability is not offered" $
      (capabilityParams (CapabilityName "other-v1") decoded :: Maybe (Either Text Limit)) `shouldBe` Nothing

    it "is Left when the parameters do not parse" $
      (capabilityParams publishBuildTraces decoded :: Maybe (Either Text Limit)) `shouldSatisfy` maybe False isLeft

  describe "capabilityDeprecation" $ do
    it "extracts deprecation metadata when deprecated is true" $ do
      let caps = either (const mempty) identity (decodeCapabilities "{\"publish-build-traces-alpha\":{\"deprecated\":true,\"sunset\":\"2026-09-01T00:00:00Z\",\"message\":\"Upgrade cachix.\"}}")
      capabilityDeprecation publishBuildTraces caps `shouldSatisfy` isJust
      fmap message (capabilityDeprecation publishBuildTraces caps) `shouldBe` Just (Just "Upgrade cachix.")

    it "returns Nothing when deprecated is false or absent" $ do
      let caps = either (const mempty) identity (decodeCapabilities "{\"publish-build-traces-alpha\":{}}")
      capabilityDeprecation publishBuildTraces caps `shouldBe` Nothing

  describe "BinaryCache" $ do
    it "decodes a cache without capabilities as offering nothing" $
      (capabilityNames . BinaryCache.capabilities <$> (eitherDecode legacyCache :: Either [Char] BinaryCache))
        `shouldBe` Right []

    it "always encodes the capabilities" $ do
      let reencoded :: Either [Char] Object
          reencoded = eitherDecode . encode =<< (eitherDecode legacyCache :: Either [Char] BinaryCache)
      (KeyMap.lookup "capabilities" <$> reencoded) `shouldBe` Right (Just (Object mempty))
