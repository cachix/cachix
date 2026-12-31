module Cachix.API.DeprecationSpec where

import Cachix.API.Deprecation
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..))
import Protolude
import Test.Hspec

spec :: Spec
spec = describe "Cachix.API.Deprecation" $ do
  let depTime = UTCTime (fromGregorian 2026 6 1) 0
      sunTime = UTCTime (fromGregorian 2026 9 1) 0

  it "parses RFC 9745 Deprecation header (@unix-timestamp)" $ do
    parseDeprecationHeader "@1780272000" `shouldBe` Just (Just depTime)
    parseDeprecationHeader "true" `shouldBe` Just Nothing
    parseDeprecationHeader "True" `shouldBe` Just Nothing
    parseDeprecationHeader "Mon, 01 Jun 2026 00:00:00 GMT" `shouldBe` Just (Just depTime)
    parseDeprecationHeader "not-a-date" `shouldBe` Nothing

  it "parses RFC 8594 Sunset header (IMF-fixdate)" $ do
    parseSunsetHeader "Tue, 01 Sep 2026 00:00:00 GMT" `shouldBe` Just sunTime

  it "round-trips Deprecation, Sunset, and Link headers together" $ do
    let headers =
          [ ("Deprecation", "@1780272000"),
            ("Sunset", "Tue, 01 Sep 2026 00:00:00 GMT"),
            ("Link", "<https://docs.cachix.org/api/v3>; rel=\"deprecation\""),
            ("Link", "</api/v3/cache/mycache/build-traces>; rel=\"successor-version\"")
          ]
        info =
          DeprecationInfo
            { deprecatedAt = Just depTime,
              sunsetAt = Just sunTime,
              deprecationUrl = Just "https://docs.cachix.org/api/v3",
              successorUrl = Just "/api/v3/cache/mycache/build-traces"
            }
    parseDeprecationHeaders headers `shouldBe` Just info

  it "parses comma-separated Link headers case-insensitively" $ do
    let headers =
          [ ("deprecation", "@1780272000"),
            ("sunset", "Tue, 01 Sep 2026 00:00:00 GMT"),
            ("link", "<https://docs.cachix.org/api/v3>; rel=\"deprecation\", </api/v3/build-traces>; rel=successor-version")
          ]
    parseDeprecationHeaders headers
      `shouldBe` Just
        DeprecationInfo
          { deprecatedAt = Just depTime,
            sunsetAt = Just sunTime,
            deprecationUrl = Just "https://docs.cachix.org/api/v3",
            successorUrl = Just "/api/v3/build-traces"
          }

  it "returns Nothing when neither Deprecation nor Sunset header is present" $
    parseDeprecationHeaders [("Link", "<https://example.com>; rel=\"deprecation\"")] `shouldBe` Nothing

  it "preserves a valid Sunset header when Deprecation has an unrecognized value" $ do
    let headers =
          [ ("Deprecation", "false"),
            ("Sunset", "Tue, 01 Sep 2026 00:00:00 GMT")
          ]
    parseDeprecationHeaders headers
      `shouldBe` Just
        DeprecationInfo
          { deprecatedAt = Nothing,
            sunsetAt = Just sunTime,
            deprecationUrl = Nothing,
            successorUrl = Nothing
          }
