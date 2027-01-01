{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DuplicateRecordFields #-}

-- | Typed V3 HTTP client and batch publisher for build traces and dependency edges.
module Cachix.Client.BuildTrace.Client
  ( -- * Outcome reporting
    PublishOutcomeReport (..),
    emptyPublishOutcomeReport,
    mkPublishOutcomeReport,
    emitPublishReportWarnings,

    -- * Public signing keys
    PublicKeyEntry (..),
    parsePublicKeyEntry,
    parsePublicKeyEntries,
    resolveSigningKeyName,
    resolveSigningKeyNameFromEntries,

    -- * Signing
    signBuildTrace,
    selectTraceSignatures,
    selectTraceSignaturesFromEntries,

    -- * Publishing
    Domain (..),
    PublishConfig (..),
    PublishContext (..),
    PublishProgress (..),
    emptyPublishProgress,
    BatchOutcome (..),
    BatchOutcomeStatus (..),
    mkBatchOutcome,
    queryMissingBuildTraces,
    publishBuildTraceBatch,
    publishResolvedChain,
    publishResolvedChainTyped,
    publishSequentially,

    -- * Outcome classification
    OutcomeDisposition (..),
    OutcomeReport (..),
    classifyBuildTraceOutcome,
    classifyBuildTraceOutcomeReport,
    outcomeDispositionIsStored,
    outcomeDispositionIsUsableDependencyTarget,

    -- * Pure helpers (exported for testing)
    pruneDependenciesForUnstoredTraces,
    splitDependencies,
    packByWeight,
    planPublishBatches,
  )
where

import Cachix.API.V3.CacheName (CacheName (..), renderCacheName)
import Cachix.API.V3.Codes (OrUnknown (..), Warning, warningList)
import Cachix.API.V3.Response (Failure (..), FailureResponse (..), Success (..), unchecked)
import Cachix.API.V3Alpha qualified as V3Alpha
import Cachix.API.V3Alpha.BuildTraces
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
    dependencyTargetKeys,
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
import Cachix.API.V3Alpha.BuildTraces.Codes (BuildTraceError (..), PublishWarning)
import Cachix.Client.BuildTrace.Graph (ResolvedChain (..))
import Cachix.Client.BuildTrace.Graph qualified as Graph
import Cachix.Client.Deprecation qualified as Deprecation
import Cachix.Client.Secrets (SigningKey (..))
import Cachix.Client.V3 (renderCode, renderFailure, runV3)
import Cachix.Client.V3Alpha (v3AlphaClient)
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
emptyPublishOutcomeReport = mkPublishOutcomeReport [] [] []

-- | Construct a report with the canonical deduplication and ordering invariants
-- for errors, server warnings, and client warnings.
mkPublishOutcomeReport ::
  [Text] ->
  [OrUnknown (Warning PublishWarning)] ->
  [Text] ->
  PublishOutcomeReport
mkPublishOutcomeReport errors serverWarnings warnings =
  PublishOutcomeReport
    { porErrors = ordNub errors,
      porServerWarnings = nub serverWarnings,
      porWarnings = ordNub warnings
    }

normalizePublishOutcomeReport :: PublishOutcomeReport -> PublishOutcomeReport
normalizePublishOutcomeReport PublishOutcomeReport {porErrors, porServerWarnings, porWarnings} =
  mkPublishOutcomeReport porErrors porServerWarnings porWarnings

instance Semigroup PublishOutcomeReport where
  a <> b =
    mkPublishOutcomeReport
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
    Deprecation.emitNoticeKey tracker (Deprecation.BuildTraceWarningNotice w) ("build traces: " <> w)

-- | A parsed @publicSigningKeys@ entry: @@"<key-name>:<base64-pubkey>"@.
data PublicKeyEntry = PublicKeyEntry
  { pkeKeyName :: KeyName,
    pkePublicKey :: Text
  }
  deriving stock (Eq, Show)

parsePublicKeyEntry :: Text -> Maybe PublicKeyEntry
parsePublicKeyEntry entry = do
  let (namePart, rest) = T.breakOn ":" entry
  keyName <- parseKeyName namePart
  publicKey <- T.stripPrefix ":" rest
  guard (not (T.null publicKey))
  pure PublicKeyEntry {pkeKeyName = keyName, pkePublicKey = publicKey}

parsePublicKeyEntries :: [Text] -> [PublicKeyEntry]
parsePublicKeyEntries = mapMaybe parsePublicKeyEntry

-- | Resolve the authoritative signing 'KeyName' for a cache's 'SigningKey'.
--
-- Matches the Ed25519 public key derived from 'SigningKey' against the cache's
-- advertised @publicSigningKeys@ (@"<key-name>:<base64-pubkey>"@). Falls back
-- to @cacheName.domain-1@ only when no matching public key is listed.
resolveSigningKeyName :: Text -> Text -> [Text] -> SigningKey -> Maybe KeyName
resolveSigningKeyName cacheName domain publicKeys =
  resolveSigningKeyNameFromEntries cacheName domain (parsePublicKeyEntries publicKeys)

resolveSigningKeyNameFromEntries :: Text -> Text -> [PublicKeyEntry] -> SigningKey -> Maybe KeyName
resolveSigningKeyNameFromEntries cacheName domain publicKeys (SigningKey sk) =
  let expectedPubB64 = decodeUtf8With lenientDecode (B64.encode (unPublicKey (toPublicKey sk)))
      matchingName = pkeKeyName <$> find ((== expectedPubB64) . pkePublicKey) publicKeys
      fallbackName = parseKeyName (cacheName <> "." <> domain <> "-1")
   in matchingName <|> fallbackName

-- | Sign a build trace with the cache's secret Ed25519 key (for self-signed caches).
signBuildTrace :: KeyName -> SigningKey -> BuildTrace -> Maybe TraceSignature
signBuildTrace kn (SigningKey sk) bt =
  let fp = buildTraceFingerprint bt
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
selectTraceSignatures publicKeys =
  selectTraceSignaturesFromEntries (parsePublicKeyEntries publicKeys)

selectTraceSignaturesFromEntries ::
  [PublicKeyEntry] ->
  Maybe TraceSignature ->
  [Signature] ->
  [TraceSignature]
selectTraceSignaturesFromEntries publicKeys mLocalSig existingSigs =
  let advertisedNames = Set.fromList (map pkeKeyName publicKeys)
      extra = maybeToList mLocalSig
      filteredExisting
        | not (Set.null advertisedNames) =
            [TraceSignature kn sb | Signature kn sb <- existingSigs, Set.member kn advertisedNames]
        | not (null extra) =
            []
        | otherwise =
            [TraceSignature kn sb | Signature kn sb <- existingSigs]
   in take (fromIntegral maxSignaturesPerBuildTrace) (ordNub (extra <> filteredExisting))

-- | Typed publishing configuration shared by the publishing entry points.
newtype Domain = Domain {renderDomain :: Text}
  deriving stock (Eq, Show)

data PublishConfig = PublishConfig
  { pcCacheName :: CacheName,
    pcDomain :: Domain,
    pcPublicKeys :: [PublicKeyEntry],
    pcAuthToken :: Maybe Token
  }

data PublishContext = PublishContext
  { pctxClientEnv :: ClientEnv,
    pctxConfig :: PublishConfig,
    pctxSigningKey :: Maybe SigningKey,
    pctxCapabilities :: Capabilities
  }

-- | Accumulated report plus the dependency pruning state shared by later batches.
data PublishProgress = PublishProgress
  { ppReport :: PublishOutcomeReport,
    ppRejectedSources :: Set TraceKey,
    ppUnusableTargets :: Set TraceKey
  }
  deriving stock (Eq, Show)

emptyPublishProgress :: PublishProgress
emptyPublishProgress = PublishProgress emptyPublishOutcomeReport Set.empty Set.empty

instance Semigroup PublishProgress where
  a <> b =
    PublishProgress
      { ppReport = ppReport a <> ppReport b,
        ppRejectedSources = ppRejectedSources a <> ppRejectedSources b,
        ppUnusableTargets = ppUnusableTargets a <> ppUnusableTargets b
      }

instance Monoid PublishProgress where
  mempty = emptyPublishProgress

data BatchOutcomeStatus = BatchContinue | BatchHalt
  deriving stock (Eq, Show)

-- | The result of publishing one batch and whether later batches may proceed.
data BatchOutcome = BatchOutcome
  { boProgress :: PublishProgress,
    boStatus :: BatchOutcomeStatus
  }
  deriving stock (Eq, Show)

mkBatchOutcome :: PublishProgress -> BatchOutcome
mkBatchOutcome progress =
  BatchOutcome
    { boProgress = progress,
      boStatus = if null (porErrors (ppReport progress)) then BatchContinue else BatchHalt
    }

data MissingQueryProgress = MissingQueryProgress
  { mqpMissingKeys :: Set TraceKey,
    mqpReport :: PublishOutcomeReport
  }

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
  let batches = chunksOf (fromIntegral maxMissingKeysPerBatch) (ordNub keysList)
  result <- runExceptT (foldM step (MissingQueryProgress Set.empty emptyPublishOutcomeReport) batches)
  pure $ case result of
    Left fatalReport -> Left (normalizePublishOutcomeReport fatalReport)
    Right progress ->
      Right
        ( mqpMissingKeys progress,
          normalizePublishOutcomeReport (mqpReport progress)
        )
  where
    cn = CacheName cacheName
    liftMissingWarnings = map (fmap (fmap absurd)) . warningList

    step progress chunk =
      case makeMissingTracesBatch chunk of
        Left errs ->
          pure $
            addQueryReport
              (mkPublishOutcomeReport [] [] ["Invalid missing-traces request batch: " <> show errs])
              (addQueryKeys chunk progress)
        Right batch -> do
          res <- liftIO (runV3 clientEnv (V3Alpha.missingBuildTraces v3AlphaClient token cn (unchecked batch)))
          case res of
            Right (Right (Success (MissingTracesResponse absent) _ warnings)) ->
              pure $
                addQueryKeys absent $
                  addQueryReport
                    (mkPublishOutcomeReport [] (liftMissingWarnings warnings) [])
                    progress
            Right (Left failureResp)
              | isFatalMissingFailure (failureReason failureResp) ->
                  throwE $
                    mqpReport progress
                      <> mkPublishOutcomeReport
                        [renderFailure failureResp]
                        (liftMissingWarnings (failureWarnings failureResp))
                        []
              | otherwise ->
                  pure $
                    addQueryKeys chunk $
                      addQueryReport
                        ( mkPublishOutcomeReport
                            []
                            (liftMissingWarnings (failureWarnings failureResp))
                            ["Failed to query missing build traces (will upload chunk): " <> renderFailure failureResp]
                        )
                        progress
            Left err ->
              pure $
                addQueryKeys chunk $
                  addQueryReport
                    (mkPublishOutcomeReport [] [] ["HTTP error querying missing build traces (will upload chunk): " <> show err])
                    progress

    isFatalMissingFailure = \case
      Unauthenticated _ -> True
      PaymentRequired _ -> True
      PermissionDenied _ -> True
      NotFound _ -> True
      _ -> False

addQueryKeys :: [TraceKey] -> MissingQueryProgress -> MissingQueryProgress
addQueryKeys keys progress =
  progress {mqpMissingKeys = mqpMissingKeys progress <> Set.fromList keys}

addQueryReport :: PublishOutcomeReport -> MissingQueryProgress -> MissingQueryProgress
addQueryReport report progress =
  progress {mqpReport = mqpReport progress <> report}

-- | Publish a single validated 'BuildTraceBatch' and inspect per-trace outcomes
-- via 'matchBuildTraceResults' as well as server warnings.
publishBuildTraceBatch ::
  ClientEnv ->
  Token ->
  Text ->
  BuildTraceBatch ->
  IO PublishOutcomeReport
publishBuildTraceBatch clientEnv token cacheName batch =
  ppReport . boProgress <$> publishBuildTraceBatchDetailed clientEnv token cacheName batch

-- | Like 'publishBuildTraceBatch', also recording rejected source traces,
-- unusable dependency targets, and whether later batches should stop.
publishBuildTraceBatchDetailed ::
  ClientEnv ->
  Token ->
  Text ->
  BuildTraceBatch ->
  IO BatchOutcome
publishBuildTraceBatchDetailed clientEnv token cacheName batch = do
  let cn = CacheName cacheName
  res <- runV3 clientEnv (V3Alpha.publishBuildTraces v3AlphaClient token cn (unchecked batch))
  pure $ case res of
    Left err ->
      errorBatchOutcome (mkPublishOutcomeReport [show err] [] [])
    Right (Left failureResp) ->
      errorBatchOutcome
        (mkPublishOutcomeReport [renderFailure failureResp] (warningList (failureWarnings failureResp)) [])
    Right (Right (Success results _ warnings)) ->
      let serverWarnings = warningList warnings
       in case matchBuildTraceResults batch results of
            Left mismatches ->
              errorBatchOutcome
                (mkPublishOutcomeReport (map renderResultsMismatch (toList mismatches)) serverWarnings [])
            Right outcomes ->
              let outcomeReports =
                    [ (tk, classifyBuildTraceOutcomeReport tk outcome)
                    | (tk, outcome) <- Map.toAscList outcomes
                    ]
                  outcomeErrors = concatMap (orErrors . snd) outcomeReports
                  outcomeWarnings = concatMap (orWarnings . snd) outcomeReports
                  rejectedSources =
                    Set.fromList
                      [ tk
                      | (tk, outcomeReport) <- outcomeReports,
                        not (outcomeDispositionIsStored (orDisposition outcomeReport))
                      ]
                  unusableTargets =
                    Set.fromList
                      [ tk
                      | (tk, outcomeReport) <- outcomeReports,
                        not (outcomeDispositionIsUsableDependencyTarget (orDisposition outcomeReport))
                      ]
               in mkBatchOutcome
                    PublishProgress
                      { ppReport = mkPublishOutcomeReport outcomeErrors serverWarnings outcomeWarnings,
                        ppRejectedSources = rejectedSources,
                        ppUnusableTargets = unusableTargets
                      }
  where
    errorBatchOutcome report =
      mkBatchOutcome
        PublishProgress
          { ppReport = report,
            ppRejectedSources = Set.empty,
            ppUnusableTargets = Set.empty
          }

-- | How a per-trace publish outcome affects storage and dependency usability.
data OutcomeDisposition
  = DispositionStored
  | DispositionKeyConflict
  | DispositionDerivationConflict
  | DispositionInvalidSignature
  | DispositionRejectedUnknown
  | DispositionUnknownOutcome
  deriving stock (Eq, Show)

-- | Classified per-trace result: disposition plus rendered errors/warnings.
data OutcomeReport = OutcomeReport
  { orDisposition :: OutcomeDisposition,
    orErrors :: [Text],
    orWarnings :: [Text]
  }
  deriving stock (Eq, Show)

-- | Classify a per-trace publish outcome with explicit precedence:
-- derivation conflict, then key conflict, then invalid signature, then unknown
-- rejection, and finally unknown outcome. Conflicts take precedence over
-- invalid-signature errors.
classifyBuildTraceOutcomeReport :: TraceKey -> BuildTraceOutcome -> OutcomeReport
classifyBuildTraceOutcomeReport tk outcome = case outcome of
  OutcomeStored -> mkOutcomeReport DispositionStored [] []
  OutcomeRejected errs
    | any isDerivationConflict errs ->
        mkOutcomeReport
          DispositionDerivationConflict
          [renderTraceKey tk <> " rejected: " <> renderOutcomeErrors errs]
          []
    | any isKeyConflict errs ->
        mkOutcomeReport
          DispositionKeyConflict
          [renderTraceKey tk <> " rejected: " <> renderOutcomeErrors errs]
          []
    | any isInvalidSig errs ->
        mkOutcomeReport
          DispositionInvalidSignature
          [renderTraceKey tk <> " rejected: " <> renderOutcomeErrors errs]
          []
    | otherwise ->
        mkOutcomeReport
          DispositionRejectedUnknown
          []
          [renderTraceKey tk <> " rejected with unknown error: " <> renderOutcomeErrors errs]
  OutcomeUnknown raw ->
    mkOutcomeReport
      DispositionUnknownOutcome
      []
      [renderTraceKey tk <> " returned unknown outcome: " <> raw]
  where
    isKeyConflict = \case
      Known KeyConflict {} -> True
      _ -> False

    isDerivationConflict = \case
      Known DerivationConflict {} -> True
      _ -> False

    isInvalidSig = \case
      Known InvalidSignature -> True
      _ -> False

    renderOutcomeErrors = T.intercalate "; " . map renderCode . toList

mkOutcomeReport :: OutcomeDisposition -> [Text] -> [Text] -> OutcomeReport
mkOutcomeReport disposition errors warnings =
  let report = mkPublishOutcomeReport errors [] warnings
   in OutcomeReport
        { orDisposition = disposition,
          orErrors = porErrors report,
          orWarnings = porWarnings report
        }

-- | Compatibility wrapper returning the rendered @(errors, warnings)@ pair.
classifyBuildTraceOutcome :: TraceKey -> BuildTraceOutcome -> ([Text], [Text])
classifyBuildTraceOutcome tk outcome =
  let OutcomeReport {orErrors, orWarnings} = classifyBuildTraceOutcomeReport tk outcome
   in (orErrors, orWarnings)

outcomeDispositionIsStored :: OutcomeDisposition -> Bool
outcomeDispositionIsStored = \case
  DispositionStored -> True
  _ -> False

outcomeDispositionIsUsableDependencyTarget :: OutcomeDisposition -> Bool
outcomeDispositionIsUsableDependencyTarget = \case
  DispositionStored -> True
  DispositionKeyConflict -> True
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
      let outcomes = map pruneEntry deps
          kept = mapMaybe fst outcomes
          dropped = sum (map snd outcomes)
          warns =
            [ "Skipped " <> show dropped <> " build-trace dependency edge(s) referencing unstored or conflicted trace(s)."
            | dropped > 0
            ]
       in (kept, warns)
  where
    pruneEntry entry@DependencyEntry {from, dependsOn} =
      let targets = dependencyTargetKeys dependsOn
          sourceRejected = case from of
            SourceTrace d o -> Set.member (TraceKey d o) rejectedSources
            SourceOutput _ -> False
       in if sourceRejected
            then (Nothing, length targets)
            else
              let keptTargets = filter (`Set.notMember` unusableTargets) targets
                  droppedHere = length targets - length keptTargets
               in case keptTargets of
                    [] -> (Nothing, droppedHere)
                    _ -> (Just entry {dependsOn = mkDependencyTargets keptTargets}, droppedHere)

mkDependencyTargets :: [TraceKey] -> DependencyTargets
mkDependencyTargets targets = DependencyTargets {traces = targets}

-- | Split any oversized single-source 'DependencyEntry' entries and group into
-- batches each within 'maxDependencyEdgesPerBatch'.
splitDependencies :: Int -> [DependencyEntry] -> [[DependencyEntry]]
splitDependencies maxEdges deps =
  packByWeight entryWeight maxEdges expanded
  where
    entryWeight DependencyEntry {dependsOn} =
      length (dependencyTargetKeys dependsOn)
    expanded =
      concatMap
        ( \DependencyEntry {from, dependsOn} ->
            [ mkDependencyEntry from chunk
            | chunk <- chunksOf maxEdges (dependencyTargetKeys dependsOn)
            ]
        )
        deps

mkDependencyEntry :: DependencySource -> [TraceKey] -> DependencyEntry
mkDependencyEntry from targets =
  DependencyEntry
    { from,
      dependsOn = mkDependencyTargets targets
    }

packByWeight :: (a -> Int) -> Int -> [a] -> [[a]]
packByWeight weight maxWeight items =
  map reverse . reverse . snd $ foldl' place (0 :: Int, []) items
  where
    place (currentWeight, chunks) item =
      let itemWeight = weight item
       in case chunks of
            chunk : rest
              | currentWeight + itemWeight <= maxWeight ->
                  (currentWeight + itemWeight, (item : chunk) : rest)
            _ -> (itemWeight, [item] : chunks)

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

-- | Publish a planned sequence of batches, pruning dependencies against
-- accumulated rejected/unusable trace sets and stopping immediately after a
-- batch reports an error.
publishSequentially ::
  (BuildTraceBatch -> IO BatchOutcome) ->
  PublishProgress ->
  [([Trace], [DependencyEntry])] ->
  IO PublishProgress
publishSequentially publishBatch initialProgress batches =
  either identity identity <$> runExceptT (foldM step initialProgress batches)
  where
    step progress (traces, deps) = do
      let (prunedDeps, pruneWarnings) =
            pruneDependenciesForUnstoredTraces
              (ppRejectedSources progress)
              (ppUnusableTargets progress)
              deps
          progressWithPrune =
            progress {ppReport = ppReport progress <> mkPublishOutcomeReport [] [] pruneWarnings}
      if null traces && null prunedDeps
        then pure progressWithPrune
        else do
          outcome <-
            case makeBuildTraceBatchWithDeps traces prunedDeps of
              Left errs ->
                pure $
                  mkBatchOutcome
                    PublishProgress
                      { ppReport =
                          mkPublishOutcomeReport
                            ["Invalid build trace batch: " <> T.intercalate "; " (map renderBatchError (toList errs))]
                            []
                            [],
                        ppRejectedSources = Set.empty,
                        ppUnusableTargets = Set.empty
                      }
              Right batch -> liftIO (publishBatch batch)
          let next = progressWithPrune <> boProgress outcome
          case boStatus outcome of
            BatchContinue -> pure next
            BatchHalt -> throwE next

usableAuthToken :: Maybe Token -> Maybe Token
usableAuthToken mToken =
  case mToken of
    Just token | token /= Token "" -> Just token
    _ -> Nothing

-- | Publish missing build traces and dependency edges for a 'ResolvedChain'
-- using typed context and configuration.
--
-- Respects server capabilities: if @publish-build-traces-alpha@ is absent, it does
-- nothing. Otherwise, it queries @\/build-traces\/missing@ first and sends
-- @dependencies@ after publishing missing traces.
publishResolvedChainTyped :: PublishContext -> ResolvedChain -> IO PublishOutcomeReport
publishResolvedChainTyped ctx chain
  | not (Capabilities.hasCapability Capabilities.publishBuildTraces caps) = pure emptyPublishOutcomeReport
  | not (Graph.resolvedChainHasWork chain) = pure emptyPublishOutcomeReport
  | otherwise =
      case usableAuthToken (pcAuthToken cfg) of
        Nothing ->
          pure $
            mkPublishOutcomeReport
              ["Publishing build traces requires an auth token (CACHIX_AUTH_TOKEN or 'cachix authtoken'), even for self-signed caches."]
              []
              []
        Just token -> do
          let allKeys = Map.keys (rcTraces chain)
          eMissing <-
            queryMissingBuildTraces (pctxClientEnv ctx) token (renderCacheName (pcCacheName cfg)) allKeys
          case eMissing of
            Left fatalReport ->
              pure (normalizePublishOutcomeReport fatalReport)
            Right (missingKeys, missingReport) -> do
              let signerKeyName =
                    mSigningKey
                      >>= resolveSigningKeyNameFromEntries
                        (renderCacheName (pcCacheName cfg))
                        (renderDomain (pcDomain cfg))
                        (pcPublicKeys cfg)
                  wireTrace bt@(BuildTrace (BuildTraceKey d o) (BuildTraceValue out sigs)) =
                    let mLocalSig = join (signBuildTrace <$> signerKeyName <*> mSigningKey <*> pure bt)
                        selectedSigs = selectTraceSignaturesFromEntries (pcPublicKeys cfg) mLocalSig sigs
                     in Trace (TraceKey d o) (TraceValue out selectedSigs)
                  missingTraces =
                    [ wireTrace bt
                    | (tk, bt) <- Map.toAscList (rcTraces chain),
                      Set.member tk missingKeys
                    ]
                  allDeps =
                    [ mkDependencyEntry src (Set.toAscList ds)
                    | (src, ds) <- Map.toAscList (rcDependencies chain)
                    ]
                  batches = planPublishBatches missingTraces allDeps
              finalProgress <-
                publishSequentially
                  ( publishBuildTraceBatchDetailed
                      (pctxClientEnv ctx)
                      token
                      (renderCacheName (pcCacheName cfg))
                  )
                  (emptyPublishProgress {ppReport = missingReport})
                  batches
              pure (normalizePublishOutcomeReport (ppReport finalProgress))
  where
    cfg = pctxConfig ctx
    caps = pctxCapabilities ctx
    mSigningKey = pctxSigningKey ctx

-- | Compatibility wrapper for callers that still pass positional arguments.
-- New callers should use 'publishResolvedChainTyped' with 'PublishContext'.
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
publishResolvedChain clientEnv token cacheName domain publicKeys mSigningKey caps chain =
  publishResolvedChainTyped
    PublishContext
      { pctxClientEnv = clientEnv,
        pctxConfig =
          PublishConfig
            { pcCacheName = CacheName cacheName,
              pcDomain = Domain domain,
              pcPublicKeys = parsePublicKeyEntries publicKeys,
              pcAuthToken = usableAuthToken (Just token)
            },
        pctxSigningKey = mSigningKey,
        pctxCapabilities = caps
      }
    chain
