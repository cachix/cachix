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

  it "formats and parses RFC 9745 Deprecation header (@unix-timestamp)" $ do
    let formatted = formatDeprecationHeader depTime
    formatted `shouldBe` "@1780272000"
    parseDeprecationHeader formatted `shouldBe` Just (Just depTime)
    parseDeprecationHeader "true" `shouldBe` Just Nothing
    parseDeprecationHeader "True" `shouldBe` Just Nothing
    parseDeprecationHeader "Mon, 01 Jun 2026 00:00:00 GMT" `shouldBe` Just (Just depTime)
    parseDeprecationHeader "not-a-date" `shouldBe` Nothing

  it "formats and parses RFC 8594 Sunset header (IMF-fixdate)" $ do
    let formatted = formatSunsetHeader sunTime
    formatted `shouldBe` "Tue, 01 Sep 2026 00:00:00 GMT"
    parseSunsetHeader formatted `shouldBe` Just sunTime

  it "round-trips Deprecation, Sunset, and Link headers together" $ do
    let info =
          DeprecationInfo
            { deprecatedAt = Just depTime,
              sunsetAt = Just sunTime,
              deprecationUrl = Just "https://docs.cachix.org/api/v3",
              successorUrl = Just "/api/v3/cache/mycache/build-traces"
            }
        headers = deprecationHeaders info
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

  it "renders a concise human-readable notice" $ do
    let info =
          DeprecationInfo
            { deprecatedAt = Just depTime,
              sunsetAt = Just sunTime,
              deprecationUrl = Just "https://docs.cachix.org/api/v3",
              successorUrl = Just "/api/v3/"
            }
    renderDeprecationNotice (Just "The /api/v3-alpha/ API") info
      `shouldBe` "The /api/v3-alpha/ API is deprecated and will be removed on 2026-09-01. Upgrade cachix to use /api/v3/. See https://docs.cachix.org/api/v3."
