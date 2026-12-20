{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DuplicateRecordFields #-}

-- | Typed V3 HTTP client and batch publisher for build traces and dependency edges.
module Cachix.Client.BuildTrace.Client
  ( PublishOutcomeReport (..),
    emptyPublishOutcomeReport,
    resolveSigningKeyName,
    signBuildTrace,
    queryMissingBuildTraces,
    publishBuildTraceBatch,
    publishResolvedChain,

    -- * Pure batch chunking (exported for testing)
    splitDependencies,
    planPublishBatches,
  )
where

import Cachix.API.V3 qualified as V3
import Cachix.API.V3.BuildTraces
  ( BuildTraceBatch,
    BuildTraceOutcome (..),
    DependencyEntry (..),
    DependencyTarget (..),
    MissingTracesResponse (..),
    PublishWarning,
    Trace (..),
    TraceKey (..),
    TraceSignature (..),
    TraceValue (..),
    makeBuildTraceBatchWithDeps,
    makeMissingTracesBatch,
    matchBuildTraceResults,
    maxBuildTracesPerBatch,
    maxDependencyEdgesPerBatch,
    maxMissingKeysPerBatch,
    renderBatchError,
    renderResultsMismatch,
  )
import Cachix.API.V3.CacheName (CacheName (..))
import Cachix.API.V3.Codes (Code (..), OrUnknown (..), RawError (..), Warning, warningList)
import Cachix.API.V3.Response (FailureResponse, Success (..), unchecked)
import Cachix.Client.BuildTrace.Graph (ResolvedChain (..))
import Cachix.Client.Retry (retryHttp)
import Cachix.Client.Secrets (SigningKey (..))
import Cachix.Nix.BuildTrace (BuildTrace (..), BuildTraceKey (..), BuildTraceValue (..), buildTraceFingerprint)
import Cachix.Nix.Signature (KeyName, Signature (..), makeSignatureBytes, parseKeyName)
import Cachix.Nix.StorePath (renderDerivationBasename, renderOutputName)
import Cachix.Types.Capabilities (Capabilities)
import Cachix.Types.Capabilities qualified as Capabilities
import Crypto.Sign.Ed25519 (PublicKey (..), dsign, toPublicKey, unSignature)
import Data.ByteString.Base64 qualified as B64
import Data.List.Extra (chunksOf)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Protolude hiding (from)
import Servant.API ((:>))
import Servant.API.Generic (ToServantApi, fromServant)
import Servant.Auth.Client (Token)
import Servant.Client.Streaming (AsClientT, ClientEnv, ClientM, client, withClientM)

type PublicAPIV3 = "api" :> "v1" :> ToServantApi V3.API

v3Client :: V3.API (AsClientT ClientM)
v3Client = fromServant $ client (Proxy @PublicAPIV3)

data PublishOutcomeReport = PublishOutcomeReport
  { porErrors :: [Text],
    porWarnings :: [Text]
  }
  deriving stock (Eq, Show)

emptyPublishOutcomeReport :: PublishOutcomeReport
emptyPublishOutcomeReport = PublishOutcomeReport [] []

instance Semigroup PublishOutcomeReport where
  a <> b = PublishOutcomeReport (porErrors a <> porErrors b) (porWarnings a <> porWarnings b)

instance Monoid PublishOutcomeReport where
  mempty = emptyPublishOutcomeReport

-- | Resolve the authoritative signing 'KeyName' for a cache's 'SigningKey'.
--
-- Matches the Ed25519 public key derived from 'SigningKey' against the cache's
-- advertised @publicSigningKeys@ (@"<key-name>:<base64-pubkey>"@). Falls back
-- to @cacheName.domain-1@ only when no matching public key is listed.
resolveSigningKeyName :: Text -> Text -> [Text] -> SigningKey -> Maybe KeyName
resolveSigningKeyName cacheName domain publicKeys (SigningKey sk) =
  let expectedPubB64 = decodeUtf8With lenientDecode (B64.encode (unPublicKey (toPublicKey sk)))
      matchingName =
        head
          [ name
          | entry <- publicKeys,
            let (name, rest) = T.breakOn ":" entry,
            T.stripPrefix ":" rest == Just expectedPubB64
          ]
   in parseKeyName (fromMaybe (cacheName <> "." <> domain <> "-1") matchingName)

-- | Sign a build trace with the cache's secret Ed25519 key (for self-signed caches).
signBuildTrace :: KeyName -> SigningKey -> BuildTrace -> Maybe TraceSignature
signBuildTrace kn (SigningKey sk) (BuildTrace k (BuildTraceValue out _)) =
  let fp = buildTraceFingerprint k out
      sigBytes = unSignature (dsign sk fp)
   in TraceSignature kn <$> makeSignatureBytes sigBytes

-- | Query @POST \/api\/v1\/cache\/{cache}\/build-traces\/missing@ in chunks.
-- Returns the missing key set along with any transport/API warnings (falling
-- back to treating a failed chunk as missing so publishing still proceeds).
queryMissingBuildTraces ::
  ClientEnv ->
  Token ->
  Text ->
  [TraceKey] ->
  IO (Set TraceKey, [Text])
queryMissingBuildTraces _ _ _ [] = pure (Set.empty, [])
queryMissingBuildTraces clientEnv token cacheName keysList = do
  let cn = CacheName cacheName
      batches = chunksOf (fromIntegral maxMissingKeysPerBatch) (ordNub keysList)
  results <- for batches $ \chunk ->
    case makeMissingTracesBatch chunk of
      Left errs ->
        pure (chunk, ["Invalid missing-traces request batch: " <> show errs])
      Right batch -> do
        res <- retryHttp $ withClientM (V3.missingBuildTraces v3Client token cn (unchecked batch)) clientEnv pure
        pure $ case res of
          Right (Right (Success (MissingTracesResponse absent) _ _)) -> (absent, [])
          Right (Left failureResp) ->
            (chunk, ["Failed to query missing build traces (will upload chunk): " <> renderFailureResp failureResp])
          Left err ->
            (chunk, ["HTTP error querying missing build traces (will upload chunk): " <> show err])
  pure (Set.fromList (concatMap fst results), concatMap snd results)

-- | Publish a single validated 'BuildTraceBatch' and inspect per-trace outcomes
-- via 'matchBuildTraceResults' as well as server warnings.
publishBuildTraceBatch ::
  ClientEnv ->
  Token ->
  Text ->
  BuildTraceBatch ->
  IO PublishOutcomeReport
publishBuildTraceBatch clientEnv token cacheName batch = do
  let cn = CacheName cacheName
  res <- retryHttp $ withClientM (V3.publishBuildTraces v3Client token cn (unchecked batch)) clientEnv pure
  pure $ case res of
    Left err ->
      PublishOutcomeReport [show err] []
    Right (Left failureResp) ->
      PublishOutcomeReport [renderFailureResp failureResp] []
    Right (Right (Success results _ warnings)) ->
      let warningMsgs = map renderPublishWarning (warningList warnings)
          outcomeErrors = case matchBuildTraceResults batch results of
            Left mismatches ->
              map renderResultsMismatch (toList mismatches)
            Right outcomes ->
              concatMap renderOutcomeError (Map.toAscList outcomes)
       in PublishOutcomeReport outcomeErrors warningMsgs
  where
    renderOutcomeError (tk, outcome) = case outcome of
      OutcomeStored -> []
      OutcomeRejected errs ->
        [ renderTraceKey tk <> " rejected: " <> T.intercalate "; " (map renderBuildTraceErr (toList errs))
        ]
      OutcomeUnknown raw ->
        [ renderTraceKey tk <> " returned unknown outcome: " <> raw
        ]

    renderBuildTraceErr = \case
      Known err -> codeMessage err
      Unknown RawError {message} -> message

    renderPublishWarning :: OrUnknown (Warning PublishWarning) -> Text
    renderPublishWarning = \case
      Known w -> codeMessage w
      Unknown RawError {message} -> message

    renderTraceKey TraceKey {drvPath, outputName} =
      renderDerivationBasename drvPath <> "^" <> renderOutputName outputName

renderFailureResp :: (Show w, Show nf, Show (V3.Preconditions e)) => FailureResponse w nf e -> Text
renderFailureResp = show

-- | Split any oversized single-source 'DependencyEntry' entries and group into
-- batches each within 'maxDependencyEdgesPerBatch'.
splitDependencies :: Int -> [DependencyEntry] -> [[DependencyEntry]]
splitDependencies maxEdges deps =
  packByWeight entryWeight maxEdges expanded
  where
    entryWeight DependencyEntry {traces = mTs, derivations = mDs} =
      length (fromMaybe [] mTs) + length (fromMaybe [] mDs)
    expanded =
      concatMap
        ( \DependencyEntry {from, traces = mTs, derivations = mDs} ->
            let targets =
                  map TargetTrace (fromMaybe [] mTs)
                    <> map TargetDerivation (fromMaybe [] mDs)
             in [ mkDependencyEntry from chunk
                | chunk <- chunksOf maxEdges targets
                ]
        )
        deps

mkDependencyEntry :: V3.DependencySource -> [DependencyTarget] -> DependencyEntry
mkDependencyEntry from targets =
  DependencyEntry
    { from,
      traces = nonEmptyList [k | TargetTrace k <- targets],
      derivations = nonEmptyList [d | TargetDerivation d <- targets]
    }
  where
    nonEmptyList [] = Nothing
    nonEmptyList xs = Just xs

packByWeight :: (a -> Int) -> Int -> [a] -> [[a]]
packByWeight _ _ [] = []
packByWeight weight maxWeight items = go [] 0 items
  where
    go acc _ [] = [reverse acc | not (null acc)]
    go acc current (x : xs)
      | current + w > maxWeight && not (null acc) = reverse acc : go [x] w xs
      | otherwise = go (x : acc) (current + w) xs
      where
        w = weight x

-- | Plan publish batches in safe topological order: trace batches are always
-- sent before dependency batches so edges never arrive before their traces.
planPublishBatches ::
  [Trace] ->
  [DependencyEntry] ->
  [([Trace], [DependencyEntry])]
planPublishBatches traces deps =
  case (traceChunks, depChunks) of
    -- Common fast path: everything fits in a single request.
    ([t], [d]) -> [(t, d)]
    ([t], []) -> [(t, [])]
    ([], [d]) -> [([], d)]
    ([], []) -> []
    -- Multi-batch path: send all traces first, then dependency batches.
    _ ->
      [(t, []) | t <- traceChunks]
        <> [([], d) | d <- depChunks]
  where
    traceChunks = chunksOf (fromIntegral maxBuildTracesPerBatch) traces
    depChunks = splitDependencies (fromIntegral maxDependencyEdgesPerBatch) deps

-- | Publish missing build traces and dependency edges for a 'ResolvedChain'.
-- Respects server capabilities:
--
-- * If @publish-build-traces@ is absent, does nothing.
-- * If @build-trace-dependencies@ is present, queries @\/build-traces\/missing@
--   first and sends @dependencies@ after publishing missing traces.
publishResolvedChain ::
  ClientEnv ->
  Token ->
  Text ->
  -- | Domain (fallback for key name construction, e.g. @"cachix.org"@).
  Text ->
  -- | Advertised public signing keys of the cache (@"<key-name>:<base64>"@).
  [Text] ->
  Maybe SigningKey ->
  Capabilities ->
  ResolvedChain ->
  IO PublishOutcomeReport
publishResolvedChain clientEnv token cacheName domain publicKeys mSigningKey caps chain
  | not (Capabilities.hasCapability Capabilities.publishBuildTraces caps) = pure emptyPublishOutcomeReport
  | Map.null (rcTraces chain) && Map.null (rcDependencies chain) = pure emptyPublishOutcomeReport
  | otherwise = do
      let supportsDeps = Capabilities.hasCapability Capabilities.buildTraceDependencies caps
          allKeys = Map.keys (rcTraces chain)
      (missingKeys, missingWarnings) <-
        if supportsDeps
          then queryMissingBuildTraces clientEnv token cacheName allKeys
          else pure (Set.fromList allKeys, [])
      let signerKeyName = mSigningKey >>= resolveSigningKeyName cacheName domain publicKeys
          wireTrace bt@(BuildTrace (BuildTraceKey d o) (BuildTraceValue out sigs)) =
            let existing = [TraceSignature kn sb | Signature kn sb <- sigs]
                extra = maybeToList (join (signBuildTrace <$> signerKeyName <*> mSigningKey <*> pure bt))
             in Trace (TraceKey d o) (TraceValue out (ordNub (extra <> existing)))
          missingTraces =
            [ wireTrace bt
            | (tk, bt) <- Map.toAscList (rcTraces chain),
              Set.member tk missingKeys
            ]
          allDeps =
            if supportsDeps
              then
                [ mkDependencyEntry src (Set.toAscList ds)
                | (src, ds) <- Map.toAscList (rcDependencies chain)
                ]
              else []
          batches = planPublishBatches missingTraces allDeps
      reports <- for batches $ \(ts, ds) ->
        case makeBuildTraceBatchWithDeps ts ds of
          Left errs ->
            pure (PublishOutcomeReport ["Invalid build trace batch: " <> T.intercalate "; " (map renderBatchError (toList errs))] [])
          Right batch ->
            publishBuildTraceBatch clientEnv token cacheName batch
      pure (PublishOutcomeReport [] missingWarnings <> mconcat reports)
