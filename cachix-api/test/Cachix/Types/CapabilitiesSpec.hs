module Cachix.Types.CapabilitiesSpec where

import Cachix.Types.BinaryCache (BinaryCache)
import qualified Cachix.Types.BinaryCache as BinaryCache
import Cachix.Types.Capabilities
import Data.Aeson (FromJSON (..), Object, Value (..), eitherDecode, encode, object, withObject, (.:), (.=))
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

futureV1 :: CapabilityName
futureV1 = CapabilityName "future-v1"

isInvalid :: CapabilityLookup a -> Bool
isInvalid (InvalidParams _) = True
isInvalid _ = False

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

    it "retains malformed entries and reports them rather than dropping them" $
      for_ ["true", "null", "[]"] $ \parameters -> do
        let decoded = decodeCapabilities ("{\"future-v1\":" <> parameters <> ",\"publish-build-traces-alpha\":{}}")
        capabilityNames <$> decoded `shouldBe` Right [futureV1, publishBuildTraces]
        malformedCapabilities <$> decoded
          `shouldSatisfy` either (const False) ((== [futureV1]) . map fst)
        ((\caps -> capabilityParams futureV1 caps :: CapabilityLookup Limit) <$> decoded)
          `shouldSatisfy` either (const False) isInvalid
        (hasCapability futureV1 <$> decoded) `shouldBe` Right False
        partitionCapabilities <$> decoded
          `shouldSatisfy` either (const False) (\(wellFormed, malformed) -> map fst wellFormed == [publishBuildTraces] && map fst malformed == [futureV1])

    it "offers nothing when the capabilities are not an object" $
      for_ ["[\"publish-build-traces-alpha\"]", "null", "true"] $ \capabilities ->
        decodeCapabilities capabilities `shouldBe` Right mempty

    it "encodes a flag as an empty object" $
      encode (flag publishBuildTraces) `shouldBe` "{\"publish-build-traces-alpha\":{}}"

    it "renders capability names consistently" $
      renderCapabilityName publishBuildTraces `shouldBe` "publish-build-traces-alpha"

  describe "capabilityParams" $ do
    let decoded = either (const mempty) identity (decodeCapabilities "{\"batch-v1\":{\"limit\":256},\"publish-build-traces-alpha\":{}}")

    it "decodes the parameters" $
      capabilityParams batchV1 decoded `shouldBe` Offered (Limit 256)

    it "is NotOffered when the capability is not advertised" $
      (capabilityParams (CapabilityName "other-v1") decoded :: CapabilityLookup Limit) `shouldBe` NotOffered

    it "is InvalidParams when the parameters do not parse" $
      (capabilityParams publishBuildTraces decoded :: CapabilityLookup Limit) `shouldSatisfy` isInvalid

    it "reports InvalidParams when a malformed capability value is looked up" $ do
      let caps = either (const mempty) identity (decodeCapabilities "{\"future-v1\":true}")
      (capabilityParams futureV1 caps :: CapabilityLookup Limit) `shouldSatisfy` isInvalid

  describe "fold helpers" $ do
    let caps = either (const mempty) identity (decodeCapabilities "{\"batch-v1\":{\"limit\":256},\"publish-build-traces-alpha\":{}}")

    it "folds over raw capability entries including malformed ones" $ do
      let withMalformed = either (const mempty) identity (decodeCapabilities "{\"future-v1\":null}")
      foldCapabilities (\name _ acc -> renderCapabilityName name : acc) [] withMalformed
        `shouldBe` ["future-v1"]

    it "folds typed lookup results for each capability" $ do
      let results :: [(Text, Text)]
          results =
            foldCapabilityParams
              ( \name lookupResult acc ->
                  ( renderCapabilityName name,
                    case lookupResult of
                      Offered (Limit n) -> "offered:" <> show n
                      InvalidParams _ -> "invalid"
                      NotOffered -> "not-offered"
                  )
                    : acc
              )
              []
              caps
      results
        `shouldBe` [ ("batch-v1", "offered:256"),
                     ("publish-build-traces-alpha", "invalid")
                   ]

  describe "capabilityDeprecation" $ do
    it "extracts deprecation metadata when deprecated is true" $ do
      let caps = either (const mempty) identity (decodeCapabilities "{\"publish-build-traces-alpha\":{\"deprecated\":true,\"sunset\":\"2026-09-01T00:00:00Z\",\"message\":\"Upgrade cachix.\"}}")
      capabilityDeprecation publishBuildTraces caps `shouldSatisfy` isJust
      fmap message (capabilityDeprecation publishBuildTraces caps) `shouldBe` Just (Just "Upgrade cachix.")

    it "returns Nothing when deprecated is false or absent" $ do
      let caps = either (const mempty) identity (decodeCapabilities "{\"publish-build-traces-alpha\":{}}")
      capabilityDeprecation publishBuildTraces caps `shouldBe` Nothing
      let falseCaps = either (const mempty) identity (decodeCapabilities "{\"publish-build-traces-alpha\":{\"deprecated\":false}}")
      capabilityDeprecation publishBuildTraces falseCaps `shouldBe` Nothing

    it "round-trips deprecation metadata with the required deprecated flag" $ do
      let caps = either (const mempty) identity (decodeCapabilities "{\"publish-build-traces-alpha\":{\"deprecated\":true,\"message\":\"Upgrade cachix.\"}}")
          dep = CapabilityDeprecation {sunset = Nothing, message = Just "Upgrade cachix.", docsUrl = Nothing}
      capabilityDeprecationLookup publishBuildTraces caps `shouldBe` Offered dep
      (eitherDecode (encode dep) :: Either [Char] Value)
        `shouldBe` Right (object ["deprecated" .= True, "message" .= ("Upgrade cachix." :: Text)])

    it "reports malformed deprecation metadata as InvalidParams" $ do
      let caps = either (const mempty) identity (decodeCapabilities "{\"publish-build-traces-alpha\":{\"deprecated\":true,\"sunset\":\"not-a-time\"}}")
      capabilityDeprecationLookup publishBuildTraces caps `shouldSatisfy` isInvalid
      capabilityDeprecation publishBuildTraces caps `shouldBe` Nothing

    it "treats an active capability as NotOffered deprecation metadata" $ do
      let caps = either (const mempty) identity (decodeCapabilities "{\"batch-v1\":{\"limit\":256}}")
      capabilityDeprecationLookup batchV1 caps `shouldBe` NotOffered

  describe "BinaryCache" $ do
    it "decodes a cache without capabilities as offering nothing" $
      (capabilityNames . BinaryCache.capabilities <$> (eitherDecode legacyCache :: Either [Char] BinaryCache))
        `shouldBe` Right []

    it "always encodes the capabilities" $ do
      let reencoded :: Either [Char] Object
          reencoded = eitherDecode . encode =<< (eitherDecode legacyCache :: Either [Char] BinaryCache)
      (KeyMap.lookup "capabilities" <$> reencoded) `shouldBe` Right (Just (Object mempty))
