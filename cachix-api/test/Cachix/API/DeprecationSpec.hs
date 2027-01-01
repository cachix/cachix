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

  describe "parseDeprecationHeader" $ do
    it "parses RFC 9745 Deprecation header (@unix-timestamp)" $ do
      parseDeprecationHeader "@1780272000" `shouldBe` DeprecationDated depTime
      parseDeprecationHeader "  @1780272000  " `shouldBe` DeprecationDated depTime

    it "distinguishes true as present without a date" $ do
      parseDeprecationHeader "true" `shouldBe` DeprecationUndated
      parseDeprecationHeader "True" `shouldBe` DeprecationUndated

    it "parses legacy HTTP-date values" $
      parseDeprecationHeader "Mon, 01 Jun 2026 00:00:00 GMT" `shouldBe` DeprecationDated depTime

    it "reports malformed values distinctly from valid states" $ do
      parseDeprecationHeader "not-a-date" `shouldBe` DeprecationMalformed "not-a-date"
      parseDeprecationHeader "   " `shouldBe` DeprecationMalformed ""
      parseDeprecationHeader "@nope" `shouldBe` DeprecationMalformed "@nope"

  describe "renderDeprecationHeader" $ do
    it "round-trips dated and undated headers" $ do
      renderDeprecationHeader (DeprecationDated depTime) `shouldBe` Just "@1780272000"
      renderDeprecationHeader DeprecationUndated `shouldBe` Just "true"
      fmap parseDeprecationHeader (renderDeprecationHeader (DeprecationDated depTime))
        `shouldBe` Just (DeprecationDated depTime)
      fmap parseDeprecationHeader (renderDeprecationHeader DeprecationUndated)
        `shouldBe` Just DeprecationUndated

    it "does not invent a wire value for absent or malformed states" $ do
      renderDeprecationHeader DeprecationAbsent `shouldBe` Nothing
      renderDeprecationHeader (DeprecationMalformed "bad") `shouldBe` Nothing

  describe "Sunset header" $ do
    it "parses RFC 8594 Sunset header (IMF-fixdate)" $
      parseSunsetHeader "Tue, 01 Sep 2026 00:00:00 GMT" `shouldBe` Just sunTime

    it "round-trips through renderSunsetHeader" $
      parseSunsetHeader (renderSunsetHeader sunTime) `shouldBe` Just sunTime

  describe "parseLinkHeader" $ do
    it "extracts typed rel values from comma-separated links" $ do
      parseLinkHeader "<https://docs.cachix.org/api/v3>; rel=\"deprecation\", </api/v3/build-traces>; rel=successor-version"
        `shouldBe` [ Link
                       { linkUri = "https://docs.cachix.org/api/v3",
                         linkRelations = [RelDeprecation]
                       },
                     Link
                       { linkUri = "/api/v3/build-traces",
                         linkRelations = [RelSuccessorVersion]
                       }
                   ]

    it "is total for unknown relations and malformed entries" $ do
      parseLinkHeader "<https://example.com>; rel=\"alternate\""
        `shouldBe` [Link {linkUri = "https://example.com", linkRelations = [RelOther "alternate"]}]
      parseLinkHeader "not a link, <>; rel=deprecation" `shouldBe` []

    it "renders relations canonically" $ do
      renderLinkRelation RelDeprecation `shouldBe` "deprecation"
      renderLinkRelation RelSuccessorVersion `shouldBe` "successor-version"
      renderLinkRelation (RelOther "alternate") `shouldBe` "alternate"

  describe "parseDeprecationHeadersDetailed" $ do
    it "distinguishes absent, malformed, undated, and dated Deprecation states" $ do
      parseDeprecationHeadersDetailed [] `shouldBe` Nothing
      parseDeprecationHeadersDetailed
        [("Deprecation", "not-a-date")]
        `shouldBe` Just
          DeprecationHeaders
            { headersDeprecation = DeprecationMalformed "not-a-date",
              headersSunsetAt = Nothing,
              headersDeprecationUrl = Nothing,
              headersSuccessorUrl = Nothing
            }
      parseDeprecationHeadersDetailed [("Deprecation", "true")]
        `shouldBe` Just
          DeprecationHeaders
            { headersDeprecation = DeprecationUndated,
              headersSunsetAt = Nothing,
              headersDeprecationUrl = Nothing,
              headersSuccessorUrl = Nothing
            }
      parseDeprecationHeadersDetailed [("Deprecation", "@1780272000")]
        `shouldBe` Just
          DeprecationHeaders
            { headersDeprecation = DeprecationDated depTime,
              headersSunsetAt = Nothing,
              headersDeprecationUrl = Nothing,
              headersSuccessorUrl = Nothing
            }

  describe "parseDeprecationHeaders" $ do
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
      parseDeprecationHeadersDetailed headers
        `shouldBe` Just
          DeprecationHeaders
            { headersDeprecation = DeprecationDated depTime,
              headersSunsetAt = Just sunTime,
              headersDeprecationUrl = Just "https://docs.cachix.org/api/v3",
              headersSuccessorUrl = Just "/api/v3/cache/mycache/build-traces"
            }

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

    it "includes Link rel=deprecation metadata without Deprecation or Sunset headers" $
      parseDeprecationHeaders [("Link", "<https://example.com>; rel=\"deprecation\"")]
        `shouldBe` Just
          DeprecationInfo
            { deprecatedAt = Nothing,
              sunsetAt = Nothing,
              deprecationUrl = Just "https://example.com",
              successorUrl = Nothing
            }

    it "ignores unrelated Link relations" $
      parseDeprecationHeaders [("Link", "<https://example.com>; rel=\"alternate\"")] `shouldBe` Nothing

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
      parseDeprecationHeadersDetailed headers
        `shouldBe` Just
          DeprecationHeaders
            { headersDeprecation = DeprecationMalformed "false",
              headersSunsetAt = Just sunTime,
              headersDeprecationUrl = Nothing,
              headersSuccessorUrl = Nothing
            }
