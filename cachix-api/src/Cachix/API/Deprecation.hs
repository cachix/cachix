{-# LANGUAGE DuplicateRecordFields #-}

-- | HTTP deprecation and sunset header formatting and parsing.
--
-- Implements:
--
-- * RFC 9745: @Deprecation@ header using HTTP Structured Field Date
--   (@\@<unix-timestamp>@), with fallback parsing for legacy @true@ and
--   HTTP-date values.
-- * RFC 8594: @Sunset@ header using IMF-fixdate HTTP-date.
-- * RFC 8288: @Link@ header relations @rel="deprecation"@ and
--   @rel="successor-version"@.
module Cachix.API.Deprecation
  ( DeprecationInfo (..),
    deprecationHeaderName,
    sunsetHeaderName,
    linkHeaderName,
    formatDeprecationHeader,
    parseDeprecationHeader,
    formatSunsetHeader,
    parseSunsetHeader,
    formatLinkHeader,
    deprecationHeaders,
    parseDeprecationHeaders,
    renderDeprecationNotice,
  )
where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.List (lookup)
import qualified Data.Text as Text
import Data.Time.Clock (UTCTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime, utcTimeToPOSIXSeconds)
import Data.Time.Format (defaultTimeLocale, formatTime, parseTimeM)
import Protolude

-- | Lifecycle metadata describing a deprecated HTTP endpoint.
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

deprecationHeaderName, sunsetHeaderName, linkHeaderName :: ByteString
deprecationHeaderName = "Deprecation"
sunsetHeaderName = "Sunset"
linkHeaderName = "Link"

-- | Format a UTC timestamp as an RFC 9745 HTTP Structured Field Date:
-- @\@<unix-seconds>@.
formatDeprecationHeader :: UTCTime -> ByteString
formatDeprecationHeader t =
  "@" <> BS8.pack (show (floor (utcTimeToPOSIXSeconds t) :: Integer))

-- | Parse an RFC 9745 @Deprecation@ header value.
--
-- Accepts:
--
-- * @\@<unix-seconds>@ (RFC 9745 Structured Field Date) -> @Just (Just utc)@
-- * @true@ (case-insensitive legacy draft boolean) -> @Just Nothing@
-- * IMF-fixdate HTTP-date (legacy draft date) -> @Just (Just utc)@
parseDeprecationHeader :: ByteString -> Maybe (Maybe UTCTime)
parseDeprecationHeader raw =
  case BS8.uncons trimmed of
    Just ('@', digits)
      | not (BS.null digits),
        Just secs <- parseSignedInt (BS8.unpack digits) ->
          Just (Just (posixSecondsToUTCTime (fromIntegral secs)))
    _
      | lower == "true" -> Just Nothing
      | Just utc <- parseHttpDate (BS8.unpack trimmed) -> Just (Just utc)
      | otherwise -> Nothing
  where
    trimmed = trimBS raw
    lower = BS8.map toLower trimmed

    parseSignedInt :: [Char] -> Maybe Integer
    parseSignedInt ('-' : ds) | not (null ds) && all isDigit ds = negate <$> readMaybe ds
    parseSignedInt ds | not (null ds) && all isDigit ds = readMaybe ds
    parseSignedInt _ = Nothing

-- | Format a UTC timestamp as an RFC 8594 @Sunset@ IMF-fixdate header value.
formatSunsetHeader :: UTCTime -> ByteString
formatSunsetHeader = BS8.pack . formatTime defaultTimeLocale "%a, %d %b %Y %H:%M:%S GMT"

-- | Parse an RFC 8594 @Sunset@ header value (IMF-fixdate or ISO-8601 fallback).
parseSunsetHeader :: ByteString -> Maybe UTCTime
parseSunsetHeader raw =
  parseHttpDate str <|> parseIso8601 str
  where
    str = BS8.unpack (trimBS raw)

-- | Format a single RFC 8288 @Link@ header value.
formatLinkHeader :: Text -> Text -> ByteString
formatLinkHeader url rel = encodeUtf8 ("<" <> url <> ">; rel=\"" <> rel <> "\"")

-- | Render RFC 9745 / RFC 8594 / RFC 8288 response headers for a deprecated route.
deprecationHeaders :: DeprecationInfo -> [(ByteString, ByteString)]
deprecationHeaders DeprecationInfo {deprecatedAt, sunsetAt, deprecationUrl, successorUrl} =
  catMaybes
    [ Just (deprecationHeaderName, maybe "true" formatDeprecationHeader deprecatedAt),
      (\t -> (sunsetHeaderName, formatSunsetHeader t)) <$> sunsetAt,
      (\u -> (linkHeaderName, formatLinkHeader u "deprecation")) <$> deprecationUrl,
      (\u -> (linkHeaderName, formatLinkHeader u "successor-version")) <$> successorUrl
    ]

-- | Parse deprecation metadata from raw HTTP response headers.
-- Returns 'Nothing' when neither @Deprecation@ nor @Sunset@ is present.
parseDeprecationHeaders :: [(ByteString, ByteString)] -> Maybe DeprecationInfo
parseDeprecationHeaders headers = do
  let lowerHeaders = [(BS8.map toLower k, v) | (k, v) <- headers]
      mDepHeader = listToMaybe [v | (k, v) <- lowerHeaders, k == "deprecation"]
      mSunsetHeader = listToMaybe [v | (k, v) <- lowerHeaders, k == "sunset"]
      linkValues = [v | (k, v) <- lowerHeaders, k == "link"]
      links = concatMap parseLinks linkValues
  mDep <- case mDepHeader of
    Just raw -> Just <$> parseDeprecationHeader raw
    Nothing -> Just Nothing
  let mSunset = mSunsetHeader >>= parseSunsetHeader
  guard (isJust mDepHeader || isJust mSunset)
  pure
    DeprecationInfo
      { deprecatedAt = join mDep,
        sunsetAt = mSunset,
        deprecationUrl = lookup "deprecation" links,
        successorUrl = lookup "successor-version" links
      }

-- | Render a concise human-readable warning message for CLI display.
renderDeprecationNotice :: Maybe Text -> DeprecationInfo -> Text
renderDeprecationNotice mTarget DeprecationInfo {sunsetAt, deprecationUrl, successorUrl} =
  subject
    <> sunsetPart
    <> "."
    <> successorPart
    <> docsPart
  where
    subject = case mTarget of
      Just target -> target <> " is deprecated"
      Nothing -> "This Cachix API endpoint is deprecated"
    sunsetPart = case sunsetAt of
      Just t -> " and will be removed on " <> Text.pack (formatTime defaultTimeLocale "%Y-%m-%d" t)
      Nothing -> ""
    successorPart = case successorUrl of
      Just next -> " Upgrade cachix to use " <> next <> "."
      Nothing -> " Upgrade cachix to the latest version."
    docsPart = case deprecationUrl of
      Just url -> " See " <> url <> "."
      Nothing -> ""

parseHttpDate :: [Char] -> Maybe UTCTime
parseHttpDate s =
  parseTimeM True defaultTimeLocale "%a, %d %b %Y %H:%M:%S GMT" s
    <|> parseTimeM True defaultTimeLocale "%a, %d %b %Y %H:%M:%S %Z" s

parseIso8601 :: [Char] -> Maybe UTCTime
parseIso8601 s =
  parseTimeM True defaultTimeLocale "%Y-%m-%dT%H:%M:%S%QZ" s
    <|> parseTimeM True defaultTimeLocale "%Y-%m-%dT%H:%M:%S%Q%Ez" s

-- | Extract @(rel, url)@ pairs from an RFC 8288 @Link@ header value.
parseLinks :: ByteString -> [(Text, Text)]
parseLinks raw = mapMaybe parseOne (splitLinks (decodeUtf8With lenientDecode raw))
  where
    parseOne entry = do
      let stripped = Text.strip entry
      rest <- Text.stripPrefix "<" stripped
      let (url, afterUrl) = Text.breakOn ">" rest
      afterAngle <- Text.stripPrefix ">" afterUrl
      let params = map Text.strip (Text.splitOn ";" afterAngle)
      rel <- listToMaybe (mapMaybe extractRel params)
      guard (not (Text.null url))
      pure (Text.toLower rel, url)

    extractRel param = do
      val <- Text.stripPrefix "rel=" (Text.toLower (Text.take 4 param)) *> Just (Text.drop 4 param)
      let unquoted = fromMaybe val (Text.stripPrefix "\"" val >>= Text.stripSuffix "\"")
      guard (not (Text.null unquoted))
      pure unquoted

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

trimBS :: ByteString -> ByteString
trimBS = BS8.dropWhile isAsciiSpace . BS.reverse . BS8.dropWhile isAsciiSpace . BS.reverse
  where
    isAsciiSpace c = c == ' ' || c == '\t' || c == '\r' || c == '\n'
