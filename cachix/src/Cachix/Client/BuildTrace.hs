{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DuplicateRecordFields #-}

-- | Content-addressed derivation build trace resolution and publishing facade.
--
-- Pure/effect-polymorphic graph resolution lives in
-- "Cachix.Client.BuildTrace.Graph", Nix @libstore@ queries live in
-- "Cachix.Client.CNix", and typed V3 HTTP publishing lives in
-- "Cachix.Client.BuildTrace.Client".
module Cachix.Client.BuildTrace
  ( -- * Resolved trace chain & push target planning
    ResolvedChain (..),
    resolvedChainHasWork,
    rcOutputPaths,
    rcCaDrvInputs,
    emptyResolvedChain,
    combineResolvedChains,
    pruneChainToOutputs,
    pruneChainToStorePaths,
    StoreObjectRef (..),
    StoreDrvRef (..),
    renderStoreObjectRef,
    renderStoreDrvRef,
    RootWitness (..),
    ResolveWarning (..),
    renderResolveWarning,
    TraceSupport (..),
    PushPlan (..),
    PushArg (..),
    PushSpec (..),
    parsePushArg,
    renderResolvedPushSpec,
    resolveChain,
    resolveChainWith,
    planPushTargets,
    planPushTargetsWith,
    resolvePushTarget,
    CaRelevance (..),
    isCaRelevantDrv,
    classifyCaRelevantDrv,

    -- * Publishing
    PublishOutcomeReport (..),
    emptyPublishOutcomeReport,
    emitPublishReportWarnings,
    publishResolvedChain,
    queryMissingBuildTraces,
    publishBuildTraceBatch,
    signBuildTrace,
    resolveSigningKeyName,

    -- * Graph types & pure helpers (re-exported for testing)
    DrvOutputKind (..),
    InputRef (..),
    DrvInputNode (..),
    DrvSummary (..),
    ResolvedInputSrc (..),
    ResolvedInputDeriver (..),
    DrvOutputSelection (..),
    PushTarget (..),
    ResolvedPushTarget (..),
    GraphRoot (..),
    CaSupport (..),
    DrvResolution (..),
    classifyDrv,
    OutputFilter (..),
    parsePushTarget,
    renderDrvOutputSelection,
    renderResolvedPushTarget,
    buildInputTree,
    encodeInputRef,
    parseInputRef,
    isCaRelevantSummary,
    ResolveEnv (..),
    resolveGraphM,
    resolveGraphWithRootsM,
    resolveGraphPure,
    splitDependencies,
    planPublishBatches,
  )
where

import Cachix.Client.BuildTrace.Client
import Cachix.Client.BuildTrace.Graph
import Cachix.Client.CNix qualified as CNix
import Cachix.Nix.StorePath
  ( Basename,
    DerivationBasename,
    parseBasename,
    parseDerivationBasename,
    renderBasename,
  )
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Hercules.CNix.Store (Store, StorePath)
import Hercules.CNix.Store qualified as Store
import Protolude hiding (toS)
import Protolude.Conv (toS)
import System.FilePath (takeFileName)

-- | Result of planning a list of CLI or daemon push arguments: validated
-- 'StorePath's to upload, invalid arguments for warning/event reporting, and
-- the build-trace chain already pruned to 'ppValidPaths'.
data PushPlan = PushPlan
  { ppValidPaths :: [StorePath],
    ppInvalidPaths :: [(FilePath, CNix.StorePathError)],
    ppChain :: ResolvedChain
  }

-- | Follow symlinks and validate a parsed 'PushTarget' against the Nix store,
-- classifying derivations and plain store objects explicitly.
resolvePushTarget :: Store -> PushTarget -> IO (Either CNix.StorePathError ResolvedPushTarget)
resolvePushTarget store target = fmap snd <$> resolvePushTargetWithStorePath store target

resolvePushTargetWithStorePath ::
  Store ->
  PushTarget ->
  IO (Either CNix.StorePathError (StorePath, ResolvedPushTarget))
resolvePushTargetWithStorePath store = \case
  TargetOutputPath fp -> resolveStoreOrDrv fp
  TargetBareDrv fp -> resolveStoreOrDrv fp
  TargetDrvOutputs drvFp sel ->
    CNix.resolveStorePath store drvFp >>= \case
      Left err -> pure (Left err)
      Right sp -> do
        (resolvedPath, baseText) <- storePathParts sp
        pure $ case parseDerivationBasename baseText of
          Just drvBase -> Right (sp, ResolvedDrvOutputs resolvedPath drvBase sel)
          Nothing -> Left (CNix.StorePathError "not a derivation path")
  where
    resolveStoreOrDrv fp =
      CNix.resolveStorePath store fp >>= \case
        Left err -> pure (Left err)
        Right sp -> do
          (resolvedPath, baseText) <- storePathParts sp
          pure $ case parseDerivationBasename baseText of
            Just drvBase -> Right (sp, ResolvedBareDrv resolvedPath drvBase)
            Nothing -> case parseBasename baseText of
              Just base -> Right (sp, ResolvedOutputPath resolvedPath base)
              Nothing -> Left (CNix.StorePathError ("invalid store path basename: " <> baseText))

    storePathParts sp = do
      resolvedPath <- toS . decodeUtf8With lenientDecode <$> Store.storePathToPath store sp
      baseText <- decodeUtf8With lenientDecode <$> Store.getStorePathBaseName sp
      pure (resolvedPath, baseText)

-- | Resolve build traces and 1-hop dependency edges for a mix of
-- @<drv>^<outputs>@ specs, bare @.drv@ paths, and realized output store paths.
resolveChain :: Store -> [FilePath] -> IO ResolvedChain
resolveChain store rawPaths = resolveChainWith store TraceSupported (PushArg <$> rawPaths)

-- | Whether the remote cache supports build-trace uploads and queries.
data TraceSupport
  = TraceSupported
  | TraceUnsupported
  deriving stock (Eq, Show)

resolveChainWith :: Store -> TraceSupport -> [PushArg] -> IO ResolvedChain
resolveChainWith store support args = (\(_, _, chain) -> chain) <$> planPush store support args

-- | Plan the validated 'StorePath's to upload and the build-trace chain to
-- publish for a list of CLI or daemon push arguments.
--
-- * Explicit @<drv>^*@ / @<drv>^out,dev@ targets resolve to their selected
--   realized output paths, even when talking to a server without build-trace
--   support.
-- * Bare @.drv@ targets push realized outputs and build traces when the
--   derivation is CA-relevant and the server supports build traces, and
--   preserve legacy @.drv@ NAR uploads for classic IA, FOD, and unrealized
--   derivations.
-- * Plain output paths are uploaded directly and recover build traces via
--   @ValidPathInfo.deriver@ when the server supports build traces.
-- * The returned 'ppChain' is already pruned to outputs present in 'ppValidPaths'.
planPushTargets :: Store -> Bool -> [FilePath] -> IO PushPlan
planPushTargets store supportsTraces rawPaths =
  planPushTargetsWith
    store
    (if supportsTraces then TraceSupported else TraceUnsupported)
    (PushArg <$> rawPaths)

planPushTargetsWith :: Store -> TraceSupport -> [PushArg] -> IO PushPlan
planPushTargetsWith store support args = do
  (validPaths, invalidPaths, chain) <- planPush store support args
  pure
    PushPlan
      { ppValidPaths = validPaths,
        ppInvalidPaths = invalidPaths,
        ppChain = chain
      }

data TargetResolution = TargetResolution
  { trWarnings :: [ResolveWarning],
    trExplicitDrvs :: [(DerivationBasename, DrvOutputSelection)],
    trBareDrvs :: [(StorePath, DerivationBasename)],
    trOutputPaths :: [(StorePath, FilePath, Basename)],
    trInvalidStorePaths :: [(FilePath, CNix.StorePathError)],
    trInvalidExplicitWarnings :: [ResolveWarning]
  }

parseTargets :: [PushArg] -> ([(FilePath, PushTarget)], [ResolveWarning])
parseTargets args =
  let parsed = [(unPushArg arg, parsePushArg arg) | arg <- args]
   in ( [(fp, target) | (fp, Right target) <- parsed],
        [InvalidPushTarget fp err | (fp, Left err) <- parsed]
      )

resolveTargets :: Store -> [ResolveWarning] -> [(FilePath, PushTarget)] -> IO TargetResolution
resolveTargets store parseWarnings validTargets = do
  storeDir <- decodeUtf8With lenientDecode <$> Store.storeDir store
  resolved <- for validTargets $ \(rawFp, target) -> do
    res <- resolvePushTargetWithStorePath store target
    pure (rawFp, target, res)
  pure
    TargetResolution
      { trWarnings = parseWarnings,
        trExplicitDrvs =
          [ (drvBase, sel)
          | (_, _, Right (_, ResolvedDrvOutputs _ drvBase sel)) <- resolved
          ],
        trBareDrvs =
          [ (sp, drvBase)
          | (_, _, Right (sp, ResolvedBareDrv _ drvBase)) <- resolved
          ],
        trOutputPaths =
          [ (sp, resolvedFp, outBase)
          | (_, _, Right (sp, ResolvedOutputPath resolvedFp outBase)) <- resolved
          ],
        trInvalidStorePaths =
          [ (rawFp, err)
          | (rawFp, target, Left err) <- resolved,
            case target of TargetDrvOutputs {} -> False; _ -> True
          ],
        trInvalidExplicitWarnings =
          [ explicitDrvWarning storeDir drvFp (CNix.formatStorePathError err)
          | (_, TargetDrvOutputs drvFp _, Left err) <- resolved
          ]
      }
  where
    explicitDrvWarning storeDir drvFp err = case parseDerivationBasename (toS (takeFileName drvFp)) of
      Just drvBase -> DerivationLoadFailed (StoreDrvRef storeDir drvBase) err
      Nothing -> InvalidPushTarget drvFp err

-- | Shared planning core returning @(validPaths, invalidPaths, chain)@ so
-- 'resolveChainWith' does not need to construct a 'PushPlan'.
planPush :: Store -> TraceSupport -> [PushArg] -> IO ([StorePath], [(FilePath, CNix.StorePathError)], ResolvedChain)
planPush _ _ [] = pure ([], [], emptyResolvedChain)
planPush store support args = do
  let (validTargets, parseWarnings) = parseTargets args
      hasExplicitDrv =
        any (\(_, target) -> case target of TargetDrvOutputs {} -> True; _ -> False) validTargets
  case support of
    TraceUnsupported
      | not hasExplicitDrv -> do
          (invalidPaths, validPaths) <- CNix.resolveStorePaths store [fp | (fp, _) <- validTargets]
          pure (validPaths, invalidPaths, emptyResolvedChain {rcWarnings = parseWarnings})
    _ -> do
      targets <- resolveTargets store parseWarnings validTargets
      planResolvedTargets store support targets

planResolvedTargets ::
  Store ->
  TraceSupport ->
  TargetResolution ->
  IO ([StorePath], [(FilePath, CNix.StorePathError)], ResolvedChain)
planResolvedTargets store support TargetResolution {..} =
  case support of
    TraceUnsupported -> do
      chain <-
        resolveDrvRoots
          store
          [ExplicitDrvRoot drvBase sel | (drvBase, sel) <- trExplicitDrvs]
          []
      (invalidDrvOuts, validDrvOuts) <- CNix.resolveStorePaths store (rcOutputPaths chain)
      let allValid =
            ordNub $
              [sp | (sp, _, _) <- trOutputPaths]
                <> [sp | (sp, _) <- trBareDrvs]
                <> validDrvOuts
          trimmedChain =
            emptyResolvedChain
              { rcOutputs = rcOutputs chain,
                rcWarnings = trWarnings <> trInvalidExplicitWarnings <> rcWarnings chain
              }
      pure (allValid, trInvalidStorePaths <> invalidDrvOuts, trimmedChain)
    TraceSupported -> do
      chain0 <-
        resolveDrvRoots
          store
          ( [ExplicitDrvRoot drvBase sel | (drvBase, sel) <- trExplicitDrvs]
              <> [BareDrvRoot drvBase | (_, drvBase) <- trBareDrvs]
          )
          [(resolvedFp, outBase) | (_, resolvedFp, outBase) <- trOutputPaths]
      let chain = chain0 {rcWarnings = trWarnings <> trInvalidExplicitWarnings <> rcWarnings chain0}
          legacyBareDrvs =
            [ sp
            | (sp, drvBase) <- trBareDrvs,
              not (Set.member drvBase (rcCaDrvInputs chain))
            ]
          alreadyValidSet = Set.fromList [resolvedFp | (_, resolvedFp, _) <- trOutputPaths]
          newDrvOutputPaths = [fp | fp <- rcOutputPaths chain, not (Set.member fp alreadyValidSet)]
      (invalidDrvOuts, validDrvOuts) <- CNix.resolveStorePaths store newDrvOutputPaths
      let allValid =
            ordNub $
              [sp | (sp, _, _) <- trOutputPaths]
                <> validDrvOuts
                <> legacyBareDrvs
      prunedChain <- pruneChainToStorePaths store allValid chain
      pure (allValid, trInvalidStorePaths <> invalidDrvOuts, prunedChain)

-- | Restrict a 'ResolvedChain' to traces and dependency edges reachable from
-- the store paths that passed local validation.
pruneChainToStorePaths :: Store -> [StorePath] -> ResolvedChain -> IO ResolvedChain
pruneChainToStorePaths _ [] chain = pure (pruneChainToOutputs Set.empty chain)
pruneChainToStorePaths _ validPaths chain
  | not (resolvedChainHasWork chain) = pure chain
  | otherwise = do
      bases <-
        Set.fromList
          . catMaybes
          <$> for validPaths (fmap (parseBasename . decodeUtf8With lenientDecode) . Store.getStorePathBaseName)
      pure (pruneChainToOutputs bases chain)

data ExplicitOrBareRoot
  = ExplicitDrvRoot DerivationBasename DrvOutputSelection
  | BareDrvRoot DerivationBasename

data MergedDrvSpec
  = MergedExplicit DrvOutputSelection
  | MergedBare

resolveDrvRoots ::
  Store ->
  [ExplicitOrBareRoot] ->
  [(FilePath, Basename)] ->
  IO ResolvedChain
resolveDrvRoots store explicitRoots outputInputs = do
  storeDir <- decodeUtf8With lenientDecode <$> Store.storeDir store
  caEnabled <- CNix.isBuildTraceFeatureEnabled
  let mergedExplicit = mergeExplicitRoots explicitRoots
      coveredAllDrvs =
        Set.fromList
          [ drvBase
          | root <- mergedExplicit,
            drvBase <- case root of
              RootExplicitDrv d SelectAllOutputs -> [d]
              RootBareDrv d -> [d]
              _ -> []
          ]
  (derivedDrvs, deriverWarnings) <- resolveOutputDerivers store storeDir coveredAllDrvs outputInputs
  let derivedRoots =
        [ RootOutputDeriver drvBase bases
        | (drvBase, bases) <-
            Map.toAscList $
              Map.fromListWith Set.union [(drvBase, Set.singleton outBase) | (drvBase, outBase) <- derivedDrvs],
          not (Set.member drvBase coveredAllDrvs)
        ]
      allRoots = mergedExplicit <> derivedRoots
  if null allRoots
    then pure emptyResolvedChain {rcWarnings = deriverWarnings}
    else do
      -- Cache raw .drv bytes for the duration of this graph walk so each
      -- derivation is read from the store at most once across inspect + resolve.
      drvBytesRef <- newIORef (Map.empty :: Map DerivationBasename ByteString)
      let loadDrvBytes drvBase = do
            cached <- Map.lookup drvBase <$> readIORef drvBytesRef
            case cached of
              Just rawBytes -> pure (Right rawBytes)
              Nothing ->
                CNix.readDerivationFile store drvBase >>= \case
                  Left err -> pure (Left (CNix.msg err))
                  Right rawBytes -> do
                    modifyIORef' drvBytesRef (Map.insert drvBase rawBytes)
                    pure (Right rawBytes)
          env =
            ResolveEnv
              { envStoreDir = storeDir,
                envCaSupport = if caEnabled then CaSupported else CaDisabled,
                envReadDrv = \drvBase ->
                  loadDrvBytes drvBase >>= \case
                    Left err -> pure (Left err)
                    Right rawBytes -> first CNix.msg <$> CNix.summarizeDerivationBytes store drvBase rawBytes,
                envResolveDrv = \drvBase inputs ->
                  loadDrvBytes drvBase >>= \case
                    Left err -> pure (Left err)
                    Right rawBytes -> first CNix.msg <$> CNix.resolveDerivationBytes store drvBase rawBytes inputs,
                envLookupTrace = fmap (first CNix.msg) . CNix.queryBuildTrace store,
                envLookupResolvedInputDrvs = \_ srcs -> collectResolvedInputDrvs store storeDir (Set.toAscList srcs)
              }
      chain <- resolveGraphWithRootsM env allRoots
      pure chain {rcWarnings = deriverWarnings <> rcWarnings chain}

mergeExplicitRoots :: [ExplicitOrBareRoot] -> [GraphRoot]
mergeExplicitRoots =
  map (uncurry toRoot) . Map.toAscList . foldl' insertRoot Map.empty
  where
    insertRoot acc = \case
      ExplicitDrvRoot drv sel -> Map.insertWith mergeSpec drv (MergedExplicit sel) acc
      BareDrvRoot drv -> Map.insertWith mergeSpec drv MergedBare acc

    mergeSpec (MergedExplicit SelectAllOutputs) _ = MergedExplicit SelectAllOutputs
    mergeSpec _ (MergedExplicit SelectAllOutputs) = MergedExplicit SelectAllOutputs
    mergeSpec (MergedExplicit (SelectNamedOutputs a)) (MergedExplicit (SelectNamedOutputs b)) =
      MergedExplicit (SelectNamedOutputs (mergeNonEmpty a b))
    mergeSpec (MergedExplicit _) MergedBare = MergedExplicit SelectAllOutputs
    mergeSpec MergedBare (MergedExplicit _) = MergedExplicit SelectAllOutputs
    mergeSpec MergedBare MergedBare = MergedBare

    mergeNonEmpty a b =
      fromMaybe a (nonEmpty (Set.toAscList (Set.fromList (toList a <> toList b))))

    toRoot drv = \case
      MergedExplicit sel -> RootExplicitDrv drv sel
      MergedBare -> RootBareDrv drv

-- | Typed result of checking whether a @.drv@ file is CA-relevant.
data CaRelevance
  = CaRelevant
  | CaNotRelevant
  | CaCannotInspect ResolveWarning
  deriving stock (Eq, Show)

-- | Check whether a @.drv@ file involves floating-CA outputs, deferred-IA
-- outputs, or dynamic inputs, preserving the reason inspection failed.
classifyCaRelevantDrv :: Store -> FilePath -> IO CaRelevance
classifyCaRelevantDrv store fp =
  case parseDerivationBasename (toS (takeFileName fp)) of
    Nothing -> pure (CaCannotInspect (InvalidDerivationPath fp))
    Just drvBase ->
      CNix.readDerivationInfo store drvBase >>= \case
        Left err -> do
          storeDir <- decodeUtf8With lenientDecode <$> Store.storeDir store
          pure (CaCannotInspect (DerivationLoadFailed (StoreDrvRef storeDir drvBase) (CNix.msg err)))
        Right summary ->
          pure (if isCaRelevantSummary summary then CaRelevant else CaNotRelevant)

-- | Backwards-compatible boolean view of 'classifyCaRelevantDrv'.
isCaRelevantDrv :: Store -> FilePath -> IO Bool
isCaRelevantDrv store fp = (== CaRelevant) <$> classifyCaRelevantDrv store fp

data OutputDeriverLookup
  = OutputDeriverFound DerivationBasename
  | OutputDeriverSkipped
  | OutputDeriverNone
  | OutputDeriverWarn ResolveWarning

resolveOutputDerivers ::
  Store ->
  Text ->
  Set DerivationBasename ->
  [(FilePath, Basename)] ->
  IO ([(DerivationBasename, Basename)], [ResolveWarning])
resolveOutputDerivers store storeDir coveredAllDrvs outputPaths = do
  results <- for outputPaths $ \(fp, outBase) -> do
    let outRef = StoreObjectRef storeDir outBase
    lookupOne store storeDir coveredAllDrvs outRef fp outBase
      `CNix.catchNixError` (pure . OutputDeriverWarn . OutputPathLoadFailed outRef . CNix.msg)
  pure
    ( [ (drvBase, outBase)
      | ((_, outBase), OutputDeriverFound drvBase) <- zip outputPaths results
      ],
      [warning | OutputDeriverWarn warning <- results]
    )

lookupOne ::
  Store ->
  Text ->
  Set DerivationBasename ->
  StoreObjectRef ->
  FilePath ->
  Basename ->
  IO OutputDeriverLookup
lookupOne store storeDir coveredAllDrvs outRef fp outBase = do
  sp <- Store.parseStorePath store (encodeUtf8 (toS fp :: Text))
  pi' <- Store.queryPathInfo store sp
  mDeriver <- Store.validPathInfoDeriver store pi'
  mCa <- CNix.validPathInfoCA pi'
  case mDeriver of
    Nothing ->
      -- Only warn about a missing deriver when the output itself is CA;
      -- plain source files and non-CA paths routinely lack a deriver.
      pure $ case mCa of
        Nothing -> OutputDeriverNone
        Just _ -> OutputDeriverWarn (MissingLocalDeriver outRef)
    Just drvSp -> do
      drvBaseBytes <- Store.getStorePathBaseName drvSp
      let drvBaseText = decodeUtf8With lenientDecode drvBaseBytes
          drvFp = toS (storeDir <> "/" <> drvBaseText)
      case parseDerivationBasename drvBaseText of
        Nothing -> pure (OutputDeriverWarn (InvalidDerivationPath drvFp))
        Just drvBase
          | Set.member drvBase coveredAllDrvs -> pure OutputDeriverSkipped
          | otherwise -> do
              exists <- CNix.derivationExistsInStore store drvBase
              if exists
                then pure (OutputDeriverFound drvBase)
                else pure $ case mCa of
                  Nothing -> OutputDeriverNone
                  Just _ -> OutputDeriverWarn (AbsentLocalDeriver outRef drvBase)

collectResolvedInputDrvs :: Store -> Text -> [Basename] -> IO [ResolvedInputSrc]
collectResolvedInputDrvs store storeDir inputSrcs =
  for inputSrcs $ \srcBase ->
    let fullSrc = storeDir <> "/" <> renderBasename srcBase
        mk srcDeriver = ResolvedInputSrc srcBase srcDeriver
     in ( do
            sp <- Store.parseStorePath store (encodeUtf8 fullSrc)
            valid <- Store.isValidPath store sp
            if not valid
              then pure (mk InputDeriverNone)
              else do
                pi' <- Store.queryPathInfo store sp
                mDeriver <- Store.validPathInfoDeriver store pi'
                mCa <- CNix.validPathInfoCA pi'
                case mDeriver of
                  Nothing -> pure (mk InputDeriverNone)
                  Just drvSp -> do
                    drvBaseBytes <- Store.getStorePathBaseName drvSp
                    let drvBaseText = decodeUtf8With lenientDecode drvBaseBytes
                    case parseDerivationBasename drvBaseText of
                      Nothing -> pure (mk (InputDeriverLookupFailed ("invalid deriver path: " <> drvBaseText)))
                      Just drvBase -> do
                        exists <- CNix.derivationExistsInStore store drvBase
                        if exists
                          then pure (mk (InputDeriverPresent drvBase))
                          else pure $ case mCa of
                            Nothing -> mk InputDeriverNone
                            Just _ -> mk (InputDeriverAbsentCa drvBase)
        )
          `CNix.catchNixError` (pure . mk . InputDeriverLookupFailed . CNix.msg)
