{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DuplicateRecordFields #-}

-- | Typed V3 HTTP client and batch publisher for build traces and dependency edges.
module Cachix.Client.BuildTrace.Client
  ( PublishOutcomeReport (..),
    emptyPublishOutcomeReport,
    emitPublishReportWarnings,
    resolveSigningKeyName,
    signBuildTrace,
    queryMissingBuildTraces,
    publishBuildTraceBatch,
    publishResolvedChain,

    -- * Pure helpers (exported for testing)
    classifyBuildTraceOutcome,
    selectTraceSignatures,
    pruneDependenciesForUnstoredTraces,
    splitDependencies,
    planPublishBatches,
  )
where

import Cachix.API.V3 qualified as V3
import Cachix.API.V3.BuildTraces
  ( BuildTraceBatch,
    BuildTraceOutcome (..),
    DependencyEntry (..),
    DependencySource (..),
    DependencyTargets (..),
    MissingTracesResponse (..),
    Trace (..),
    TraceKey (..),
    TraceSignature (..),
    TraceValue (..),
    isStored,
    makeBuildTraceBatchWithDeps,
    makeMissingTracesBatch,
    matchBuildTraceResults,
    maxBuildTracesPerBatch,
    maxDependencyEdgesPerBatch,
    maxMissingKeysPerBatch,
    maxSignaturesPerBuildTrace,
    renderBatchError,
    renderResultsMismatch,
  )
import Cachix.API.V3.BuildTraces.Codes (BuildTraceError (..), PublishWarning)
import Cachix.API.V3.CacheName (CacheName (..))
import Cachix.API.V3.Codes (OrUnknown (..), Warning, warningList)
import Cachix.API.V3.Response (Failure (..), FailureResponse (..), Success (..), unchecked)
import Cachix.Client.BuildTrace.Graph (ResolvedChain (..))
import Cachix.Client.Deprecation qualified as Deprecation
import Cachix.Client.Secrets (SigningKey (..))
import Cachix.Client.V3 (renderCode, renderFailure, runV3, v3Client)
import Cachix.Nix.BuildTrace (BuildTrace (..), BuildTraceKey (..), BuildTraceValue (..), buildTraceFingerprint)
import Cachix.Nix.Signature (KeyName, Signature (..), makeSignatureBytes, parseKeyName)
import Cachix.Nix.StorePath (renderDerivationBasename, renderOutputName)
import Cachix.Types.Capabilities (Capabilities)
import Cachix.Types.Capabilities qualified as Capabilities
import Crypto.Sign.Ed25519 (PublicKey (..), dsign, toPublicKey, unSignature)
import Data.ByteString.Base64 qualified as B64
import Data.List (nub)
import Data.List.Extra (chunksOf)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Protolude hiding (from)
import Servant.Auth.Client (Token (..))
import Servant.Client.Streaming (ClientEnv)

data PublishOutcomeReport = PublishOutcomeReport
  { porErrors :: [Text],
    porServerWarnings :: [OrUnknown (Warning PublishWarning)],
    porWarnings :: [Text]
  }
  deriving stock (Eq, Show)

emptyPublishOutcomeReport :: PublishOutcomeReport
emptyPublishOutcomeReport = PublishOutcomeReport [] [] []

instance Semigroup PublishOutcomeReport where
  a <> b =
    PublishOutcomeReport
      (porErrors a <> porErrors b)
      (porServerWarnings a <> porServerWarnings b)
      (porWarnings a <> porWarnings b)

instance Monoid PublishOutcomeReport where
  mempty = emptyPublishOutcomeReport

-- | Emit deduplicated V3 server warnings and client-side build-trace warnings
-- through 'Deprecation.NoticeTracker'.
emitPublishReportWarnings :: Deprecation.NoticeTracker -> PublishOutcomeReport -> IO ()
emitPublishReportWarnings tracker PublishOutcomeReport {porServerWarnings, porWarnings} = do
  Deprecation.emitV3Warnings tracker porServerWarnings
  for_ porWarnings $ \w ->
    Deprecation.emitNotice tracker ("build-trace-warning:" <> w) ("build traces: " <> w)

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

-- | Select the signatures to attach to an outgoing build trace.
--
-- * Prefers a freshly generated cache signature (when a local 'SigningKey' is
--   configured).
-- * Filters existing local signatures to key names advertised by the target
--   cache so unrelated local/upstream signatures do not trigger server
--   @signature_ignored@ warnings or overflow 'maxSignaturesPerBuildTrace'.
selectTraceSignatures ::
  -- | Advertised @publicSigningKeys@ of the cache (@"<key-name>:<base64>"@).
  [Text] ->
  -- | Optional signature created with the local cache 'SigningKey'.
  Maybe TraceSignature ->
  -- | Existing signatures read from the local Nix store.
  [Signature] ->
  [TraceSignature]
selectTraceSignatures publicKeys mLocalSig existingSigs =
  let advertisedNames =
        Set.fromList
          [ kn
          | entry <- publicKeys,
            let (namePart, rest) = T.breakOn ":" entry,
            not (T.null rest),
            Just kn <- [parseKeyName namePart]
          ]
      extra = maybeToList mLocalSig
      filteredExisting
        | not (Set.null advertisedNames) =
            [TraceSignature kn sb | Signature kn sb <- existingSigs, Set.member kn advertisedNames]
        | not (null extra) =
            []
        | otherwise =
            [TraceSignature kn sb | Signature kn sb <- existingSigs]
   in take (fromIntegral maxSignaturesPerBuildTrace) (ordNub (extra <> filteredExisting))

-- | Query @POST \/api\/v3-alpha\/cache\/{cache}\/build-traces\/missing@ in chunks.
-- Returns @Left report@ on authentication, permission, billing, or not-found
-- failures, and @Right (missingKeys, report)@ otherwise (falling back to
-- treating a transiently failed chunk as missing so publishing can proceed).
queryMissingBuildTraces ::
  ClientEnv ->
  Token ->
  Text ->
  [TraceKey] ->
  IO (Either PublishOutcomeReport (Set TraceKey, PublishOutcomeReport))
queryMissingBuildTraces _ _ _ [] = pure (Right (Set.empty, emptyPublishOutcomeReport))
queryMissingBuildTraces clientEnv token cacheName keysList = do
  let cn = CacheName cacheName
      batches = chunksOf (fromIntegral maxMissingKeysPerBatch) (ordNub keysList)
  go cn batches Set.empty emptyPublishOutcomeReport
  where
    liftMissingWarnings = map (fmap (fmap absurd)) . warningList

    go _ [] accKeys accReport =
      pure $
        Right
          ( accKeys,
            accReport
              { porServerWarnings = nub (porServerWarnings accReport),
                porWarnings = ordNub (porWarnings accReport)
              }
          )
    go cn (chunk : rest) accKeys accReport =
      case makeMissingTracesBatch chunk of
        Left errs ->
          go
            cn
            rest
            (accKeys <> Set.fromList chunk)
            (accReport <> PublishOutcomeReport [] [] ["Invalid missing-traces request batch: " <> show errs])
        Right batch -> do
          res <- runV3 clientEnv (V3.missingBuildTraces v3Client token cn (unchecked batch))
          case res of
            Right (Right (Success (MissingTracesResponse absent) _ warnings)) ->
              go
                cn
                rest
                (accKeys <> Set.fromList absent)
                (accReport <> PublishOutcomeReport [] (liftMissingWarnings warnings) [])
            Right (Left failureResp)
              | isFatalMissingFailure (failureReason failureResp) ->
                  pure $
                    Left $
                      accReport
                        <> PublishOutcomeReport
                          [renderFailure failureResp]
                          (liftMissingWarnings (failureWarnings failureResp))
                          []
              | otherwise ->
                  go
                    cn
                    rest
                    (accKeys <> Set.fromList chunk)
                    ( accReport
                        <> PublishOutcomeReport
                          []
                          (liftMissingWarnings (failureWarnings failureResp))
                          ["Failed to query missing build traces (will upload chunk): " <> renderFailure failureResp]
                    )
            Left err ->
              go
                cn
                rest
                (accKeys <> Set.fromList chunk)
                (accReport <> PublishOutcomeReport [] [] ["HTTP error querying missing build traces (will upload chunk): " <> show err])

    isFatalMissingFailure = \case
      Unauthenticated _ -> True
      PaymentRequired _ -> True
      PermissionDenied _ -> True
      NotFound _ -> True
      _ -> False

-- | Publish a single validated 'BuildTraceBatch' and inspect per-trace outcomes
-- via 'matchBuildTraceResults' as well as server warnings.
publishBuildTraceBatch ::
  ClientEnv ->
  Token ->
  Text ->
  BuildTraceBatch ->
  IO PublishOutcomeReport
publishBuildTraceBatch clientEnv token cacheName batch =
  bpoReport <$> publishBuildTraceBatchDetailed clientEnv token cacheName batch

data BatchPublishOutcome = BatchPublishOutcome
  { bpoReport :: PublishOutcomeReport,
    bpoRejectedSources :: Set TraceKey,
    bpoUnusableTargets :: Set TraceKey
  }

-- | Like 'publishBuildTraceBatch', also recording rejected source traces and
-- unusable dependency targets (matching server @filterAcceptedEdges@).
publishBuildTraceBatchDetailed ::
  ClientEnv ->
  Token ->
  Text ->
  BuildTraceBatch ->
  IO BatchPublishOutcome
publishBuildTraceBatchDetailed clientEnv token cacheName batch = do
  let cn = CacheName cacheName
  res <- runV3 clientEnv (V3.publishBuildTraces v3Client token cn (unchecked batch))
  pure $ case res of
    Left err ->
      BatchPublishOutcome (PublishOutcomeReport [show err] [] []) Set.empty Set.empty
    Right (Left failureResp) ->
      BatchPublishOutcome
        (PublishOutcomeReport [renderFailure failureResp] (warningList (failureWarnings failureResp)) [])
        Set.empty
        Set.empty
    Right (Right (Success results _ warnings)) ->
      let serverWarnings = warningList warnings
       in case matchBuildTraceResults batch results of
            Left mismatches ->
              BatchPublishOutcome
                (PublishOutcomeReport (map renderResultsMismatch (toList mismatches)) serverWarnings [])
                Set.empty
                Set.empty
            Right outcomes ->
              let (outcomeErrors, outcomeWarnings) =
                    foldMap (uncurry classifyBuildTraceOutcome) (Map.toAscList outcomes)
                  rejectedSources =
                    Set.fromList
                      [ tk
                      | (tk, outcome) <- Map.toAscList outcomes,
                        not (isStored outcome)
                      ]
                  unusableTargets =
                    Set.fromList
                      [ tk
                      | (tk, outcome) <- Map.toAscList outcomes,
                        not (isUsableDependencyTarget outcome)
                      ]
               in BatchPublishOutcome
                    (PublishOutcomeReport outcomeErrors serverWarnings outcomeWarnings)
                    rejectedSources
                    unusableTargets

-- | Whether a per-trace publish outcome leaves a compatible trace stored in
-- the cache that subsequent dependency edges can reference as a target.
--
-- 'OutcomeStored' and a compatible 'KeyConflict' (same drv basename,
-- first-write-wins, without 'DerivationConflict') leave a compatible trace
-- stored. 'DerivationConflict', standalone 'InvalidSignature', unknown
-- rejections, and 'OutcomeUnknown' do not.
isUsableDependencyTarget :: BuildTraceOutcome -> Bool
isUsableDependencyTarget = \case
  OutcomeStored -> True
  OutcomeRejected errs -> any isKeyConflict errs && not (any isDerivationConflict errs)
  OutcomeUnknown _ -> False
  where
    isKeyConflict = \case
      Known KeyConflict {} -> True
      _ -> False

    isDerivationConflict = \case
      Known DerivationConflict {} -> True
      _ -> False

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

renderTraceKey :: TraceKey -> Text
renderTraceKey TraceKey {drvBasename, outputName} =
  renderDerivationBasename drvBasename <> "^" <> renderOutputName outputName

-- | Prune dependency entries referencing rejected source traces (including
-- 'KeyConflict', matching server @filterAcceptedEdges@) or unusable target
-- traces, preventing subsequent dependency batches from failing with
-- server-side validation errors.
pruneDependenciesForUnstoredTraces ::
  -- | Trace keys rejected as dependency sources.
  Set TraceKey ->
  -- | Trace keys unusable as dependency targets.
  Set TraceKey ->
  [DependencyEntry] ->
  ([DependencyEntry], [Text])
pruneDependenciesForUnstoredTraces rejectedSources unusableTargets deps
  | Set.null rejectedSources && Set.null unusableTargets = (deps, [])
  | otherwise =
      let (kept, dropped) = foldl' step ([], 0 :: Int) deps
          warns =
            [ "Skipped " <> show dropped <> " build-trace dependency edge(s) referencing unstored or conflicted trace(s)."
            | dropped > 0
            ]
       in (reverse kept, warns)
  where
    step (acc, dropped) entry@DependencyEntry {from, dependsOn = DependencyTargets {traces = mTs}} =
      let targets = fromMaybe [] mTs
          sourceRejected = case from of
            SourceTrace d o -> Set.member (TraceKey d o) rejectedSources
            SourceOutput _ -> False
       in if sourceRejected
            then (acc, dropped + length targets)
            else
              let keptTargets = filter (\t -> not (Set.member t unusableTargets)) targets
                  droppedHere = length targets - length keptTargets
               in case keptTargets of
                    [] -> (acc, dropped + droppedHere)
                    _ -> (entry {dependsOn = DependencyTargets (Just keptTargets)} : acc, dropped + droppedHere)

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
          []
  | otherwise = do
      let supportsDeps = Capabilities.hasCapability Capabilities.buildTraceDependencies caps
          allKeys = Map.keys (rcTraces chain)
      eMissing <-
        if supportsDeps
          then queryMissingBuildTraces clientEnv token cacheName allKeys
          else pure (Right (Set.fromList allKeys, emptyPublishOutcomeReport))
      case eMissing of
        Left fatalReport ->
          pure
            fatalReport
              { porErrors = ordNub (porErrors fatalReport),
                porServerWarnings = nub (porServerWarnings fatalReport),
                porWarnings = ordNub (porWarnings fatalReport)
              }
        Right (missingKeys, missingReport) -> do
          let signerKeyName = mSigningKey >>= resolveSigningKeyName cacheName domain publicKeys
              wireTrace bt@(BuildTrace (BuildTraceKey d o) (BuildTraceValue out sigs)) =
                let mLocalSig = join (signBuildTrace <$> signerKeyName <*> mSigningKey <*> pure bt)
                    selectedSigs = selectTraceSignatures publicKeys mLocalSig sigs
                 in Trace (TraceKey d o) (TraceValue out selectedSigs)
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
          combined <- publishSequentially missingReport Set.empty Set.empty batches
          pure
            PublishOutcomeReport
              { porErrors = ordNub (porErrors combined),
                porServerWarnings = nub (porServerWarnings combined),
                porWarnings = ordNub (porWarnings combined)
              }
  where
    publishSequentially acc _ _ [] = pure acc
    publishSequentially acc rejSources badTargets ((ts, ds) : rest) = do
      let (prunedDeps, pruneWarns) = pruneDependenciesForUnstoredTraces rejSources badTargets ds
          accWithPrune = acc <> PublishOutcomeReport [] [] pruneWarns
      if null ts && null prunedDeps
        then publishSequentially accWithPrune rejSources badTargets rest
        else do
          outcome <- case makeBuildTraceBatchWithDeps ts prunedDeps of
            Left errs ->
              pure $
                BatchPublishOutcome
                  (PublishOutcomeReport ["Invalid build trace batch: " <> T.intercalate "; " (map renderBatchError (toList errs))] [] [])
                  Set.empty
                  Set.empty
            Right batch ->
              publishBuildTraceBatchDetailed clientEnv token cacheName batch
          let acc' = accWithPrune <> bpoReport outcome
              rejSources' = rejSources <> bpoRejectedSources outcome
              badTargets' = badTargets <> bpoUnusableTargets outcome
          if null (porErrors (bpoReport outcome))
            then publishSequentially acc' rejSources' badTargets' rest
            else pure acc'
