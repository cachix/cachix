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

    -- * Pure helpers (exported for testing)
    classifyBuildTraceOutcome,
    splitDependencies,
    planPublishBatches,
  )
where

import Cachix.API.V3 qualified as V3
import Cachix.API.V3.BuildTraces
  ( BuildTraceBatch,
    BuildTraceOutcome (..),
    DependencyEntry (..),
    DependencyTargets (..),
    MissingTracesResponse (..),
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
import Cachix.API.V3.BuildTraces.Codes (BuildTraceError (..))
import Cachix.API.V3.CacheName (CacheName (..))
import Cachix.API.V3.Codes (OrUnknown (..), warningList)
import Cachix.API.V3.Response (Failure (..), FailureResponse (..), Success (..), unchecked)
import Cachix.Client.BuildTrace.Graph (ResolvedChain (..))
import Cachix.Client.Secrets (SigningKey (..))
import Cachix.Client.V3 (renderCode, renderFailure, renderWarning, runV3, v3Client)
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
import Servant.Auth.Client (Token (..))
import Servant.Client.Streaming (ClientEnv)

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

-- | Query @POST \/api\/v3-alpha\/cache\/{cache}\/build-traces\/missing@ in chunks.
-- Returns @Left fatalErrors@ on authentication, permission, billing, or
-- not-found failures, and @Right (missingKeys, warnings)@ otherwise (falling
-- back to treating a transiently failed chunk as missing so publishing can
-- proceed).
queryMissingBuildTraces ::
  ClientEnv ->
  Token ->
  Text ->
  [TraceKey] ->
  IO (Either [Text] (Set TraceKey, [Text]))
queryMissingBuildTraces _ _ _ [] = pure (Right (Set.empty, []))
queryMissingBuildTraces clientEnv token cacheName keysList = do
  let cn = CacheName cacheName
      batches = chunksOf (fromIntegral maxMissingKeysPerBatch) (ordNub keysList)
  go cn batches Set.empty []
  where
    go _ [] accKeys accWarns = pure (Right (accKeys, ordNub accWarns))
    go cn (chunk : rest) accKeys accWarns =
      case makeMissingTracesBatch chunk of
        Left errs ->
          go cn rest (accKeys <> Set.fromList chunk) (accWarns <> ["Invalid missing-traces request batch: " <> show errs])
        Right batch -> do
          res <- runV3 clientEnv (V3.missingBuildTraces v3Client token cn (unchecked batch))
          case res of
            Right (Right (Success (MissingTracesResponse absent) _ warnings)) ->
              go cn rest (accKeys <> Set.fromList absent) (accWarns <> map renderWarning (warningList warnings))
            Right (Left failureResp)
              | isFatalMissingFailure (failureReason failureResp) ->
                  pure (Left [renderFailure failureResp])
              | otherwise ->
                  go cn rest (accKeys <> Set.fromList chunk) (accWarns <> ["Failed to query missing build traces (will upload chunk): " <> renderFailure failureResp])
            Left err ->
              go cn rest (accKeys <> Set.fromList chunk) (accWarns <> ["HTTP error querying missing build traces (will upload chunk): " <> show err])

    isFatalMissingFailure = \case
      Unauthenticated _ -> True
      PaymentRequired _ -> True
      PermissionDenied _ -> True
      NotFound _ -> True
      _ -> False

-- | Publish a single validated 'BuildTraceBatch' and inspect per-trace outcomes
-- via 'matchBuildTraceResults' as well as server warnings.
--
-- Per-trace outcome handling follows the v3 build-trace contract:
--
-- * 'OutcomeStored' succeeds quietly.
-- * 'OutcomeRejected' containing 'KeyConflict' or 'DerivationConflict' is
--   expected for non-deterministic builds (first-write-wins) and succeeds
--   quietly without retrying.
-- * 'OutcomeRejected' containing 'InvalidSignature' is a hard error.
-- * Unknown rejection codes and 'OutcomeUnknown' emit warnings without failing
--   the push (forward compatibility).
publishBuildTraceBatch ::
  ClientEnv ->
  Token ->
  Text ->
  BuildTraceBatch ->
  IO PublishOutcomeReport
publishBuildTraceBatch clientEnv token cacheName batch = do
  let cn = CacheName cacheName
  res <- runV3 clientEnv (V3.publishBuildTraces v3Client token cn (unchecked batch))
  pure $ case res of
    Left err ->
      PublishOutcomeReport [show err] []
    Right (Left failureResp) ->
      PublishOutcomeReport [renderFailure failureResp] []
    Right (Right (Success results _ warnings)) ->
      let serverWarnings = map renderWarning (warningList warnings)
          (outcomeErrors, outcomeWarnings) = case matchBuildTraceResults batch results of
            Left mismatches ->
              (map renderResultsMismatch (toList mismatches), [])
            Right outcomes ->
              foldMap (uncurry classifyBuildTraceOutcome) (Map.toAscList outcomes)
       in PublishOutcomeReport outcomeErrors (serverWarnings <> outcomeWarnings)

-- | Classify a single per-trace publish outcome into @(errors, warnings)@.
classifyBuildTraceOutcome :: TraceKey -> BuildTraceOutcome -> ([Text], [Text])
classifyBuildTraceOutcome tk outcome = case outcome of
  OutcomeStored -> ([], [])
  OutcomeRejected errs
    | any isConflict errs -> ([], [])
    | any isInvalidSig errs ->
        ( [renderTraceKey tk <> " rejected: " <> T.intercalate "; " (map renderCode (toList errs))],
          []
        )
    | otherwise ->
        ( [],
          [renderTraceKey tk <> " rejected with unknown error: " <> T.intercalate "; " (map renderCode (toList errs))]
        )
  OutcomeUnknown raw ->
    ([], [renderTraceKey tk <> " returned unknown outcome: " <> raw])
  where
    isConflict = \case
      Known KeyConflict {} -> True
      Known DerivationConflict {} -> True
      _ -> False

    isInvalidSig = \case
      Known InvalidSignature -> True
      _ -> False

    renderTraceKey TraceKey {drvPath, outputName} =
      renderDerivationBasename drvPath <> "^" <> renderOutputName outputName

-- | Split any oversized single-source 'DependencyEntry' entries and group into
-- batches each within 'maxDependencyEdgesPerBatch'.
splitDependencies :: Int -> [DependencyEntry] -> [[DependencyEntry]]
splitDependencies maxEdges deps =
  packByWeight entryWeight maxEdges expanded
  where
    entryWeight DependencyEntry {dependsOn = DependencyTargets {traces = mTs}} =
      length (fromMaybe [] mTs)
    expanded =
      concatMap
        ( \DependencyEntry {from, dependsOn = DependencyTargets {traces = mTs}} ->
            [ mkDependencyEntry from chunk
            | chunk <- chunksOf maxEdges (fromMaybe [] mTs)
            ]
        )
        deps

mkDependencyEntry :: V3.DependencySource -> [TraceKey] -> DependencyEntry
mkDependencyEntry from targets =
  DependencyEntry
    { from,
      dependsOn =
        DependencyTargets
          { traces = nonEmptyList targets
          }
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
  | token == Token "" =
      pure $
        PublishOutcomeReport
          ["Publishing build traces requires an auth token (CACHIX_AUTH_TOKEN or 'cachix authtoken'), even for self-signed caches."]
          []
  | otherwise = do
      let supportsDeps = Capabilities.hasCapability Capabilities.buildTraceDependencies caps
          allKeys = Map.keys (rcTraces chain)
      eMissing <-
        if supportsDeps
          then queryMissingBuildTraces clientEnv token cacheName allKeys
          else pure (Right (Set.fromList allKeys, []))
      case eMissing of
        Left fatalErrors ->
          pure $ PublishOutcomeReport (ordNub fatalErrors) []
        Right (missingKeys, missingWarnings) -> do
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
          combined <- publishSequentially (PublishOutcomeReport [] missingWarnings) batches
          pure
            PublishOutcomeReport
              { porErrors = ordNub (porErrors combined),
                porWarnings = ordNub (porWarnings combined)
              }
  where
    publishSequentially acc [] = pure acc
    publishSequentially acc ((ts, ds) : rest) = do
      report <- case makeBuildTraceBatchWithDeps ts ds of
        Left errs ->
          pure (PublishOutcomeReport ["Invalid build trace batch: " <> T.intercalate "; " (map renderBatchError (toList errs))] [])
        Right batch ->
          publishBuildTraceBatch clientEnv token cacheName batch
      let acc' = acc <> report
      -- Stop before sending dependent edge batches if an earlier batch failed.
      if null (porErrors report)
        then publishSequentially acc' rest
        else pure acc'
