{-# LANGUAGE DuplicateRecordFields #-}

-- | Deduplicated client-side deprecation and API lifecycle warning tracker.
--
-- Intercepts RFC 9745 @Deprecation@, RFC 8594 @Sunset@, and RFC 8288 @Link@
-- HTTP response headers as well as V3 JSON @warnings@ and capability
-- deprecation metadata, ensuring repeated batch requests never spam @stderr@.
module Cachix.Client.Deprecation
  ( NoticeTracker,
    defaultNoticeCooldown,
    newNoticeTracker,
    newNoticeTrackerWith,
    emitNotice,
    inspectResponseHeaders,
    emitV3Warnings,
    emitCapabilityDeprecations,
    renderDeprecationNotice,
  )
where

import Cachix.API.Deprecation
  ( DeprecationInfo (..),
    parseDeprecationHeaders,
  )
import Cachix.API.V3.Codes
  ( Code (..),
    CommonWarning (..),
    OrUnknown (..),
    RawError (..),
    Warning (..),
  )
import Cachix.Client.V3 (renderWarning)
import Cachix.Types.Capabilities
  ( Capabilities,
    CapabilityDeprecation (..),
    CapabilityName (..),
    capabilityDeprecation,
  )
import Control.Concurrent.STM (TVar, newTVarIO, readTVar, writeTVar)
import Data.CaseInsensitive qualified as CI
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.Time.Clock (NominalDiffTime, UTCTime, diffUTCTime, getCurrentTime)
import Data.Time.Format (defaultTimeLocale, formatTime)
import Network.HTTP.Types (ResponseHeaders)
import Protolude
import System.Console.Pretty (Color (..), color)

-- | Minimum time before the same notice key is shown again in a long-running
-- process (such as @cachix watch-store@). Short-lived commands naturally print
-- each unique notice at most once.
defaultNoticeCooldown :: NominalDiffTime
defaultNoticeCooldown = 24 * 60 * 60

-- | In-process deduplication state for deprecation and API warnings.
data NoticeTracker = NoticeTracker
  { ntSeen :: TVar (Map Text UTCTime),
    ntCooldown :: NominalDiffTime,
    ntNow :: IO UTCTime,
    ntEmit :: Text -> IO ()
  }

-- | Create a tracker that prints yellow warnings to @stderr@ with the default
-- 24-hour cooldown.
newNoticeTracker :: IO NoticeTracker
newNoticeTracker =
  newNoticeTrackerWith defaultNoticeCooldown getCurrentTime $ \msg ->
    putErrText $ color Yellow $ "Warning: " <> msg

-- | Create a tracker with a custom cooldown, clock, and sink (for testing).
newNoticeTrackerWith :: NominalDiffTime -> IO UTCTime -> (Text -> IO ()) -> IO NoticeTracker
newNoticeTrackerWith cooldown clock sink = do
  seen <- newTVarIO Map.empty
  pure
    NoticeTracker
      { ntSeen = seen,
        ntCooldown = cooldown,
        ntNow = clock,
        ntEmit = sink
      }

-- | Emit a notice if its deduplication key has not been shown within the
-- tracker's cooldown window.
emitNotice :: NoticeTracker -> Text -> Text -> IO ()
emitNotice NoticeTracker {ntSeen, ntCooldown, ntNow, ntEmit} key msg = do
  now <- ntNow
  shouldEmit <- atomically $ do
    seen <- readTVar ntSeen
    case Map.lookup key seen of
      Just lastShown | diffUTCTime now lastShown < ntCooldown -> pure False
      _ -> do
        writeTVar ntSeen (Map.insert key now seen)
        pure True
  when shouldEmit (ntEmit msg)

-- | Canonical deduplication key shared between HTTP @Deprecation@/@Sunset@
-- headers and V3 JSON @endpoint_deprecated@ warnings so an endpoint
-- deprecation is shown at most once per CLI run.
endpointDeprecationKey :: Maybe UTCTime -> Maybe Text -> Text
endpointDeprecationKey mSunset mDocs =
  "endpoint-deprecated:"
    <> T.intercalate "|" [fromMaybe "" mDocs, maybe "" show mSunset]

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
      Just t -> " and will be removed on " <> T.pack (formatTime defaultTimeLocale "%Y-%m-%d" t)
      Nothing -> ""
    successorPart = case successorUrl of
      Just next -> " Upgrade cachix to use " <> next <> "."
      Nothing -> " Upgrade cachix to the latest version."
    docsPart = case deprecationUrl of
      Just url -> " See " <> url <> "."
      Nothing -> ""

-- | Inspect HTTP response headers for RFC 9745 @Deprecation@ and RFC 8594
-- @Sunset@ signals and emit at most one deduplicated notice per deprecation
-- lifecycle identity.
inspectResponseHeaders :: NoticeTracker -> ResponseHeaders -> IO ()
inspectResponseHeaders tracker headers =
  case parseDeprecationHeaders [(CI.original name, val) | (name, val) <- headers] of
    Nothing -> pass
    Just info@DeprecationInfo {sunsetAt, deprecationUrl} ->
      emitNotice tracker (endpointDeprecationKey sunsetAt deprecationUrl) (renderDeprecationNotice Nothing info)

-- | Emit V3 JSON warnings through the tracker, deduplicating lifecycle
-- warnings (@endpoint_deprecated@ and unknown codes) and avoiding repetition
-- across batches.
emitV3Warnings :: (Code w) => NoticeTracker -> [OrUnknown (Warning w)] -> IO ()
emitV3Warnings tracker = traverse_ $ \w ->
  let msg = renderWarning w
      key = case w of
        Known (Common EndpointDeprecated {sunset, docsUrl}) ->
          endpointDeprecationKey sunset docsUrl
        Known (Common (UnknownField _)) -> "v3-warning:unknown_field:" <> msg
        Known (Common (UnknownParameter _)) -> "v3-warning:unknown_parameter:" <> msg
        Known (Specific _) -> "v3-warning:specific:" <> msg
        Unknown RawError {code} -> "v3-warning:" <> code <> ":" <> msg
   in emitNotice tracker key msg

-- | Check advertised capabilities for deprecation metadata and emit at most
-- one notice per deprecated capability.
emitCapabilityDeprecations :: NoticeTracker -> [CapabilityName] -> Capabilities -> IO ()
emitCapabilityDeprecations tracker names caps =
  for_ names $ \capName ->
    for_ (capabilityDeprecation capName caps) $ \CapabilityDeprecation {sunset, message, docsUrl} ->
      let key = "capability-deprecated:" <> renderCapabilityName capName
          body = case message of
            Just custom -> custom
            Nothing ->
              "Capability '"
                <> renderCapabilityName capName
                <> "' is deprecated"
                <> maybe "" (\t -> " and will be removed on " <> T.pack (formatTime defaultTimeLocale "%Y-%m-%d" t)) sunset
                <> ". Upgrade cachix to the latest version."
                <> maybe "" (\u -> " See " <> u <> ".") docsUrl
       in emitNotice tracker key body
