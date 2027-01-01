{-# LANGUAGE DuplicateRecordFields #-}

-- | Deduplicated client-side deprecation and API lifecycle warning tracker.
--
-- Intercepts RFC 9745 @Deprecation@, RFC 8594 @Sunset@, and RFC 8288 @Link@
-- HTTP response headers as well as V3 JSON @warnings@ and capability
-- deprecation metadata, ensuring repeated batch requests never spam @stderr@.
module Cachix.Client.Deprecation
  ( NoticeTracker,
    NoticeKey (..),
    defaultNoticeCooldown,
    maxNoticeEntries,
    newNoticeTracker,
    newNoticeTrackerWith,
    emitNoticeKey,
    emitNotice,
    pruneSeenNotices,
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
import Control.Concurrent.STM (TVar, modifyTVar', newTVarIO, readTVarIO)
import Data.CaseInsensitive qualified as CI
import Data.List qualified as List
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

-- | Maximum number of notice keys retained in the seen map.
maxNoticeEntries :: Int
maxNoticeEntries = 256

-- | Closed set of notice identities, avoiding collisions between unrelated
-- notices that happen to share textual prefixes.
data NoticeKey
  = EndpointDeprecatedNotice (Maybe Text) (Maybe UTCTime)
  | V3UnknownFieldNotice Text
  | V3UnknownParameterNotice Text
  | V3SpecificWarningNotice Text
  | V3RawWarningNotice Text Text
  | CapabilityDeprecatedNotice CapabilityName
  | BuildTraceWarningNotice Text
  | LegacyNotice Text
  deriving stock (Eq, Ord, Show)

-- | In-process deduplication state for deprecation and API warnings.
data NoticeTracker = NoticeTracker
  { ntSeen :: TVar (Map NoticeKey UTCTime),
    ntCooldown :: NominalDiffTime,
    ntNow :: IO UTCTime,
    ntEmit :: Text -> IO (),
    ntLock :: MVar ()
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
  lock <- newMVar ()
  pure
    NoticeTracker
      { ntSeen = seen,
        ntCooldown = cooldown,
        ntNow = clock,
        ntEmit = sink,
        ntLock = lock
      }

-- | Prune expired notices and bound the retained seen map to the newest
-- 'maxNoticeEntries' entries.
pruneSeenNotices :: NominalDiffTime -> Int -> UTCTime -> Map NoticeKey UTCTime -> Map NoticeKey UTCTime
pruneSeenNotices cooldown maxEntries now seen =
  let active = Map.filter (\lastShown -> diffUTCTime now lastShown < cooldown) seen
   in if Map.size active <= maxEntries
        then active
        else
          Map.fromList $
            take maxEntries $
              List.sortOn (Down . snd) (Map.toList active)

-- | Emit a notice if its key has not been shown within the tracker's cooldown
-- window. The key is recorded only after @ntEmit@ completes successfully.
emitNoticeKey :: NoticeTracker -> NoticeKey -> Text -> IO ()
emitNoticeKey NoticeTracker {ntSeen, ntCooldown, ntNow, ntEmit, ntLock} key msg =
  withMVar ntLock $ \_ -> do
    now <- ntNow
    seen <- readTVarIO ntSeen
    case Map.lookup key seen of
      Just lastShown | diffUTCTime now lastShown < ntCooldown -> pass
      _ -> do
        ntEmit msg
        atomically $
          modifyTVar' ntSeen $
            pruneSeenNotices ntCooldown maxNoticeEntries now . Map.insert key now

-- | Emit a textual notice. Prefer 'emitNoticeKey' with a typed 'NoticeKey'.
emitNotice :: NoticeTracker -> Text -> Text -> IO ()
emitNotice tracker key = emitNoticeKey tracker (LegacyNotice key)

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
      emitNoticeKey tracker (EndpointDeprecatedNotice deprecationUrl sunsetAt) (renderDeprecationNotice Nothing info)

-- | Emit V3 JSON warnings through the tracker, deduplicating lifecycle
-- warnings (@endpoint_deprecated@ and unknown codes) and avoiding repetition
-- across batches.
emitV3Warnings :: (Code w) => NoticeTracker -> [OrUnknown (Warning w)] -> IO ()
emitV3Warnings tracker = traverse_ $ \w ->
  let msg = renderWarning w
      key = case w of
        Known (Common EndpointDeprecated {sunset, docsUrl}) ->
          EndpointDeprecatedNotice docsUrl sunset
        Known (Common (UnknownField _)) -> V3UnknownFieldNotice msg
        Known (Common (UnknownParameter _)) -> V3UnknownParameterNotice msg
        Known (Specific _) -> V3SpecificWarningNotice msg
        Unknown RawError {code} -> V3RawWarningNotice code msg
        DecodeFailed RawError {code} _ -> V3RawWarningNotice code msg
   in emitNoticeKey tracker key msg

-- | Check advertised capabilities for deprecation metadata and emit at most
-- one notice per deprecated capability.
emitCapabilityDeprecations :: NoticeTracker -> [CapabilityName] -> Capabilities -> IO ()
emitCapabilityDeprecations tracker names caps =
  for_ names $ \capName ->
    for_ (capabilityDeprecation capName caps) $ \CapabilityDeprecation {sunset, message, docsUrl} ->
      let key = CapabilityDeprecatedNotice capName
          body = case message of
            Just custom -> custom
            Nothing ->
              "Capability '"
                <> renderCapabilityName capName
                <> "' is deprecated"
                <> maybe "" (\t -> " and will be removed on " <> T.pack (formatTime defaultTimeLocale "%Y-%m-%d" t)) sunset
                <> ". Upgrade cachix to the latest version."
                <> maybe "" (\u -> " See " <> u <> ".") docsUrl
       in emitNoticeKey tracker key body
