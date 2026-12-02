module CapabilitiesSpec where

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
spec = describe "Capabilities" $ do
  it "decodes a capability without parameters" $
    (hasCapability buildTraceV2 <$> decodeCapabilities "{\"build-trace-v2\":{}}") `shouldBe` Right True

  it "treats a missing name as not offered" $
    (hasCapability buildTraceV2 <$> decodeCapabilities "{}") `shouldBe` Right False

  it "keeps names that it does not know" $
    (encode <$> decodeCapabilities "{\"future-v1\":{\"mode\":\"fast\"}}") `shouldBe` Right "{\"future-v1\":{\"mode\":\"fast\"}}"

  it "rejects parameters that are not an object" $ do
    decodeCapabilities "{\"build-trace-v2\":true}" `shouldSatisfy` isLeft
    decodeCapabilities "{\"build-trace-v2\":null}" `shouldSatisfy` isLeft

  it "rejects a list of names" $
    decodeCapabilities "[\"build-trace-v2\"]" `shouldSatisfy` isLeft

  it "encodes a flag as an empty object" $
    encode (flag buildTraceV2) `shouldBe` "{\"build-trace-v2\":{}}"

  describe "capabilityParams" $ do
    let decoded = either (const mempty) identity (decodeCapabilities "{\"batch-v1\":{\"limit\":256},\"build-trace-v2\":{}}")

    it "decodes the parameters" $
      capabilityParams batchV1 decoded `shouldBe` Just (Right (Limit 256))

    it "is Nothing when the capability is not offered" $
      (capabilityParams (CapabilityName "other-v1") decoded :: Maybe (Either Text Limit)) `shouldBe` Nothing

    it "is Left when the parameters do not parse" $
      (capabilityParams buildTraceV2 decoded :: Maybe (Either Text Limit)) `shouldSatisfy` maybe False isLeft

  describe "BinaryCache" $ do
    it "decodes a cache without capabilities as offering nothing" $
      (capabilityNames . BinaryCache.capabilities <$> (eitherDecode legacyCache :: Either [Char] BinaryCache))
        `shouldBe` Right []

    it "always encodes the capabilities" $ do
      let reencoded :: Either [Char] Object
          reencoded = eitherDecode . encode =<< (eitherDecode legacyCache :: Either [Char] BinaryCache)
      (KeyMap.lookup "capabilities" <$> reencoded) `shouldBe` Right (Just (Object mempty))
