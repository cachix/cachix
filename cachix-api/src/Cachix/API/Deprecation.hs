{-# LANGUAGE DuplicateRecordFields #-}

-- | HTTP deprecation and sunset header parsing.
--
-- Implements parsing and rendering for:
--
-- * RFC 9745: @Deprecation@ header using HTTP Structured Field Date
--   (@\@<unix-timestamp>@), with fallback parsing for legacy @true@ and
--   HTTP-date values.
-- * RFC 8594: @Sunset@ header using IMF-fixdate HTTP-date.
-- * RFC 8288: @Link@ header relations @rel="deprecation"@ and
--   @rel="successor-version"@.
module Cachix.API.Deprecation
  ( DeprecationInfo (..),
    Deprecation (..),
    DeprecationHeaders (..),
    Link (..),
    LinkRelation (..),
    deprecationDate,
    parseDeprecationHeader,
    renderDeprecationHeader,
    parseSunsetHeader,
    renderSunsetHeader,
    parseLinkHeader,
    parseLinkRelation,
    renderLinkRelation,
    parseDeprecationHeaders,
    parseDeprecationHeadersDetailed,
  )
where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.Text as Text
import Data.Time.Clock (UTCTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime, utcTimeToPOSIXSeconds)
import Data.Time.Format (defaultTimeLocale, formatTime, parseTimeM)
import Protolude

-- | Lifecycle metadata describing a deprecated HTTP endpoint.
--
-- This legacy shape is kept for compatibility with existing callers. New code
-- should use 'DeprecationHeaders' so that an absent, malformed, undated, and
-- dated @Deprecation@ header remain distinguishable.
data DeprecationInfo = DeprecationInfo
  { -- | When the endpoint became (or becomes) deprecated (RFC 9745).
    deprecatedAt :: Maybe UTCTime,
    -- | When the endpoint is scheduled to be removed (RFC 8594).
    sunsetAt :: Maybe UTCTime,
    -- | Documentation URL explaining the deprecation (@Link: rel="deprecation"@).
    deprecationUrl :: Maybe Text,
    -- | Replacement endpoint or version (@Link: rel="successor-version"@).
    successorUrl :: Maybe Text
  }
  deriving stock (Eq, Ord, Show, Generic)
  deriving anyclass (NFData)

-- | Explicit state of the RFC 9745 @Deprecation@ header.
data Deprecation
  = -- | No @Deprecation@ header was present.
    DeprecationAbsent
  | -- | A @Deprecation@ header was present but its value could not be parsed.
    DeprecationMalformed ByteString
  | -- | The endpoint is deprecated without a date (@Deprecation: true@).
    DeprecationUndated
  | -- | The endpoint is deprecated at the given time.
    DeprecationDated UTCTime
  deriving stock (Eq, Ord, Show, Generic)
  deriving anyclass (NFData)

-- | Parsed deprecation metadata, preserving the state of the @Deprecation@ header.
data DeprecationHeaders = DeprecationHeaders
  { headersDeprecation :: Deprecation,
    headersSunsetAt :: Maybe UTCTime,
    headersDeprecationUrl :: Maybe Text,
    headersSuccessorUrl :: Maybe Text
  }
  deriving stock (Eq, Ord, Show, Generic)
  deriving anyclass (NFData)

-- | The typed @rel@ value of a parsed @Link@ header.
data LinkRelation
  = RelDeprecation
  | RelSuccessorVersion
  | RelOther Text
  deriving stock (Eq, Ord, Show, Generic)
  deriving anyclass (NFData)

-- | A parsed RFC 8288 link.
data Link = Link
  { linkUri :: Text,
    linkRelations :: [LinkRelation]
  }
  deriving stock (Eq, Ord, Show, Generic)
  deriving anyclass (NFData)

-- | Extract the date from a 'Deprecation' state, if it has one.
deprecationDate :: Deprecation -> Maybe UTCTime
deprecationDate = \case
  DeprecationDated utc -> Just utc
  DeprecationAbsent -> Nothing
  DeprecationMalformed _ -> Nothing
  DeprecationUndated -> Nothing

-- | Parse an RFC 9745 @Deprecation@ header value.
--
-- Accepts:
--
-- * @\@<unix-seconds>@ (RFC 9745 Structured Field Date) -> 'DeprecationDated'
-- * @true@ (case-insensitive legacy draft boolean) -> 'DeprecationUndated'
-- * IMF-fixdate HTTP-date (legacy draft date) -> 'DeprecationDated'
--
-- Any other value is reported as 'DeprecationMalformed' with the trimmed value.
parseDeprecationHeader :: ByteString -> Deprecation
parseDeprecationHeader raw
  | lower == "true" = DeprecationUndated
  | Just utc <- parseUnixDate = DeprecationDated utc
  | Just utc <- parseHttpDate stripped = DeprecationDated utc
  | otherwise = DeprecationMalformed trimmed
  where
    trimmed = trimBS raw
    stripped = BS8.unpack trimmed
    lower = BS8.map toLower trimmed

    parseUnixDate :: Maybe UTCTime
    parseUnixDate = do
      digits <- BS8.stripPrefix "@" trimmed
      secs <- parseSignedInt (BS8.unpack digits)
      pure (posixSecondsToUTCTime (fromIntegral secs))

    parseSignedInt :: [Char] -> Maybe Integer
    parseSignedInt ('-' : ds) | not (null ds) && all isDigit ds = negate <$> readMaybe ds
    parseSignedInt ds | not (null ds) && all isDigit ds = readMaybe ds
    parseSignedInt _ = Nothing

-- | Render an RFC 9745 @Deprecation@ header value for the well-formed states.
--
-- 'Nothing' is returned for 'DeprecationAbsent' and 'DeprecationMalformed',
-- which have no canonical wire representation.
renderDeprecationHeader :: Deprecation -> Maybe ByteString
renderDeprecationHeader = \case
  DeprecationAbsent -> Nothing
  DeprecationMalformed _ -> Nothing
  DeprecationUndated -> Just "true"
  DeprecationDated utc ->
    Just ("@" <> BS8.pack (show (floor (utcTimeToPOSIXSeconds utc) :: Integer)))

-- | Parse an RFC 8594 @Sunset@ header value (IMF-fixdate or ISO-8601 fallback).
parseSunsetHeader :: ByteString -> Maybe UTCTime
parseSunsetHeader raw =
  parseHttpDate str <|> parseIso8601 str
  where
    str = BS8.unpack (trimBS raw)

-- | Render an RFC 8594 @Sunset@ header value as an IMF-fixdate.
renderSunsetHeader :: UTCTime -> ByteString
renderSunsetHeader utc =
  BS8.pack (formatTime defaultTimeLocale "%a, %d %b %Y %H:%M:%S GMT" utc)

-- | Parse a typed RFC 8288 relation value.
parseLinkRelation :: Text -> LinkRelation
parseLinkRelation raw =
  case Text.toLower (Text.strip raw) of
    "deprecation" -> RelDeprecation
    "successor-version" -> RelSuccessorVersion
    other -> RelOther other

-- | Render a relation value in its canonical wire spelling.
renderLinkRelation :: LinkRelation -> Text
renderLinkRelation = \case
  RelDeprecation -> "deprecation"
  RelSuccessorVersion -> "successor-version"
  RelOther other -> other

-- | Extract links from an RFC 8288 @Link@ header value.
--
-- Entries without a target or without a @rel@ parameter are ignored; parsing
-- never throws on malformed input.
parseLinkHeader :: ByteString -> [Link]
parseLinkHeader raw = mapMaybe parseOne (splitLinks (decodeUtf8With lenientDecode raw))
  where
    parseOne entry = do
      let stripped = Text.strip entry
      rest <- Text.stripPrefix "<" stripped
      let (uri, afterUri) = Text.breakOn ">" rest
      afterAngle <- Text.stripPrefix ">" afterUri
      let params = map Text.strip (Text.splitOn ";" afterAngle)
          relations = concatMap parseRelParam params
      guard (not (Text.null uri) && not (null relations))
      pure (Link {linkUri = uri, linkRelations = relations})

    parseRelParam :: Text -> [LinkRelation]
    parseRelParam param =
      let (rawName, rawValue) = Text.breakOn "=" param
       in if Text.toLower (Text.strip rawName) /= "rel"
            then []
            else case Text.stripPrefix "=" rawValue of
              Nothing -> []
              Just value ->
                let strippedValue = Text.strip value
                    unquoted =
                      fromMaybe strippedValue $
                        Text.stripPrefix "\"" strippedValue >>= Text.stripSuffix "\""
                 in map parseLinkRelation (Text.words unquoted)

    -- Split on commas outside angle brackets and quotes.
    splitLinks :: Text -> [Text]
    splitLinks = go False False "" []
      where
        go _ _ cur acc t
          | Text.null t = reverse (cur : acc)
        go inAngle inQuote cur acc t =
          case Text.uncons t of
            Nothing -> reverse (cur : acc)
            Just (c, rest)
              | c == '<' && not inQuote -> go True inQuote (Text.snoc cur c) acc rest
              | c == '>' && not inQuote -> go False inQuote (Text.snoc cur c) acc rest
              | c == '"' && not inAngle -> go inAngle (not inQuote) (Text.snoc cur c) acc rest
              | c == ',' && not inAngle && not inQuote -> go False False "" (cur : acc) rest
              | otherwise -> go inAngle inQuote (Text.snoc cur c) acc rest

-- | Parse deprecation metadata from raw HTTP response headers, keeping the
-- explicit 'Deprecation' state.
--
-- Returns 'Nothing' when no deprecation-related metadata is present. A
-- malformed @Deprecation@ value is still metadata and yields a 'Just' result
-- whose 'headersDeprecation' is 'DeprecationMalformed'.
parseDeprecationHeadersDetailed :: [(ByteString, ByteString)] -> Maybe DeprecationHeaders
parseDeprecationHeadersDetailed headers = do
  let lowerHeaders = [(BS8.map toLower k, v) | (k, v) <- headers]
      depHeader = listToMaybe [v | (k, v) <- lowerHeaders, k == "deprecation"]
      sunsetHeader = listToMaybe [v | (k, v) <- lowerHeaders, k == "sunset"]
      linkValues = [v | (k, v) <- lowerHeaders, k == "link"]
      links = concatMap parseLinkHeader linkValues
      depState = maybe DeprecationAbsent parseDeprecationHeader depHeader
      sunset = sunsetHeader >>= parseSunsetHeader
      depUrl = firstLinkTarget RelDeprecation links
      successorUrl = firstLinkTarget RelSuccessorVersion links
      hasMetadata =
        case depState of
          DeprecationAbsent -> False
          _ -> True
  guard (hasMetadata || isJust sunset || isJust depUrl || isJust successorUrl)
  pure
    DeprecationHeaders
      { headersDeprecation = depState,
        headersSunsetAt = sunset,
        headersDeprecationUrl = depUrl,
        headersSuccessorUrl = successorUrl
      }

firstLinkTarget :: LinkRelation -> [Link] -> Maybe Text
firstLinkTarget relation =
  listToMaybe . mapMaybe (\link -> if relation `elem` linkRelations link then Just (linkUri link) else Nothing)

-- | Parse deprecation metadata from raw HTTP response headers into the legacy
-- 'DeprecationInfo' shape.
--
-- Returns 'Nothing' when there is no valid deprecation, sunset, or link
-- metadata. Use 'parseDeprecationHeadersDetailed' to distinguish a malformed
-- @Deprecation@ header from an absent one.
parseDeprecationHeaders :: [(ByteString, ByteString)] -> Maybe DeprecationInfo
parseDeprecationHeaders headers = do
  detailed <- parseDeprecationHeadersDetailed headers
  let depState = headersDeprecation detailed
      hasValidDeprecation =
        case depState of
          DeprecationDated _ -> True
          DeprecationUndated -> True
          DeprecationAbsent -> False
          DeprecationMalformed _ -> False
  guard $
    hasValidDeprecation
      || isJust (headersSunsetAt detailed)
      || isJust (headersDeprecationUrl detailed)
      || isJust (headersSuccessorUrl detailed)
  pure
    DeprecationInfo
      { deprecatedAt = deprecationDate depState,
        sunsetAt = headersSunsetAt detailed,
        deprecationUrl = headersDeprecationUrl detailed,
        successorUrl = headersSuccessorUrl detailed
      }

parseHttpDate :: [Char] -> Maybe UTCTime
parseHttpDate s =
  parseTimeM True defaultTimeLocale "%a, %d %b %Y %H:%M:%S GMT" s
    <|> parseTimeM True defaultTimeLocale "%a, %d %b %Y %H:%M:%S %Z" s

parseIso8601 :: [Char] -> Maybe UTCTime
parseIso8601 s =
  parseTimeM True defaultTimeLocale "%Y-%m-%dT%H:%M:%S%QZ" s
    <|> parseTimeM True defaultTimeLocale "%Y-%m-%dT%H:%M:%S%Q%Ez" s

trimBS :: ByteString -> ByteString
trimBS = BS8.dropWhile isAsciiSpace . BS.reverse . BS8.dropWhile isAsciiSpace . BS.reverse
  where
    isAsciiSpace c = c == ' ' || c == '\t' || c == '\r' || c == '\n'
