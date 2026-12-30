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
    emptyResolvedChain,
    combineResolvedChains,
    pruneChainToOutputs,
    pruneChainToStorePaths,
    ResolveWarning (..),
    renderResolveWarning,
    PushPlan (..),
    resolvePushTarget,
    resolveChain,
    planPushTargets,
    isCaRelevantDrv,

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
    DrvOutputSelection (..),
    PushTarget (..),
    ResolvedPushTarget (..),
    GraphRoot (..),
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
resolveChain store rawPaths = ppChain <$> planPushTargets store True rawPaths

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
planPushTargets _ _ [] = pure (PushPlan [] [] emptyResolvedChain)
planPushTargets store supportsTraces rawPaths = do
  let parsed = [(fp, parsePushTarget fp) | fp <- rawPaths]
      parseWarnings = [DerivationLoadFailed fp err | (fp, Left err) <- parsed]
      validTargets = [(fp, t) | (fp, Right t) <- parsed]
      hasExplicitDrv = any (\(_, t) -> case t of TargetDrvOutputs {} -> True; _ -> False) validTargets
  if not supportsTraces && not hasExplicitDrv
    then do
      (invalidPaths, validPaths) <- CNix.resolveStorePaths store [fp | (fp, _) <- validTargets]
      pure
        PushPlan
          { ppValidPaths = validPaths,
            ppInvalidPaths = invalidPaths,
            ppChain = emptyResolvedChain {rcWarnings = parseWarnings}
          }
    else do
      resolved <- for validTargets $ \(rawFp, target) -> do
        res <- resolvePushTargetWithStorePath store target
        pure (rawFp, target, res)
      let explicitDrvs =
            [ (drvBase, sel)
            | (_, _, Right (_, ResolvedDrvOutputs _ drvBase sel)) <- resolved
            ]
          bareDrvs =
            [ (sp, drvBase)
            | (_, _, Right (sp, ResolvedBareDrv _ drvBase)) <- resolved
            ]
          outputPaths =
            [ (sp, resolvedFp, outBase)
            | (_, _, Right (sp, ResolvedOutputPath resolvedFp outBase)) <- resolved
            ]
          invalidStorePaths =
            [ (rawFp, err)
            | (rawFp, target, Left err) <- resolved,
              case target of TargetDrvOutputs {} -> False; _ -> True
            ]
          invalidExplicitWarnings =
            [ DerivationLoadFailed drvFp (CNix.formatStorePathError err)
            | (_, TargetDrvOutputs drvFp _, Left err) <- resolved
            ]
      if not supportsTraces
        then do
          chain <-
            resolveDrvRoots
              store
              [ExplicitDrvRoot drvBase sel | (drvBase, sel) <- explicitDrvs]
              []
          (invalidDrvOuts, validDrvOuts) <- CNix.resolveStorePaths store (rcOutputPaths chain)
          let allValid =
                ordNub $
                  [sp | (sp, _, _) <- outputPaths]
                    <> [sp | (sp, _) <- bareDrvs]
                    <> validDrvOuts
              trimmedChain =
                emptyResolvedChain
                  { rcOutputPaths = rcOutputPaths chain,
                    rcWarnings = parseWarnings <> invalidExplicitWarnings <> rcWarnings chain
                  }
          pure
            PushPlan
              { ppValidPaths = allValid,
                ppInvalidPaths = invalidStorePaths <> invalidDrvOuts,
                ppChain = trimmedChain
              }
        else do
          chain0 <-
            resolveDrvRoots
              store
              ( [ExplicitDrvRoot drvBase sel | (drvBase, sel) <- explicitDrvs]
                  <> [BareDrvRoot drvBase | (_, drvBase) <- bareDrvs]
              )
              [(resolvedFp, outBase) | (_, resolvedFp, outBase) <- outputPaths]
          let chain = chain0 {rcWarnings = parseWarnings <> invalidExplicitWarnings <> rcWarnings chain0}
              legacyBareDrvs =
                [ sp
                | (sp, drvBase) <- bareDrvs,
                  not (Set.member drvBase (rcCaDrvInputs chain))
                ]
              alreadyValidSet = Set.fromList [resolvedFp | (_, resolvedFp, _) <- outputPaths]
              newDrvOutputPaths = [fp | fp <- rcOutputPaths chain, not (Set.member fp alreadyValidSet)]
          (invalidDrvOuts, validDrvOuts) <- CNix.resolveStorePaths store newDrvOutputPaths
          let allValid =
                ordNub $
                  [sp | (sp, _, _) <- outputPaths]
                    <> validDrvOuts
                    <> legacyBareDrvs
          prunedChain <- pruneChainToStorePaths store allValid chain
          pure
            PushPlan
              { ppValidPaths = allValid,
                ppInvalidPaths = invalidStorePaths <> invalidDrvOuts,
                ppChain = prunedChain
              }

-- | Restrict a 'ResolvedChain' to traces and dependency edges reachable from
-- the store paths that passed local validation.
pruneChainToStorePaths :: Store -> [StorePath] -> ResolvedChain -> IO ResolvedChain
pruneChainToStorePaths _ [] chain = pure (pruneChainToOutputs Set.empty chain)
pruneChainToStorePaths _ validPaths chain
  | Map.null (rcTraces chain) && Map.null (rcDependencies chain) = pure chain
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
                envCaEnabled = caEnabled,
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

-- | Check whether a @.drv@ file involves floating-CA outputs, deferred-IA
-- outputs, or dynamic inputs.
isCaRelevantDrv :: Store -> FilePath -> IO Bool
isCaRelevantDrv store fp =
  case parseDerivationBasename (toS (takeFileName fp)) of
    Nothing -> pure False
    Just drvBase ->
      CNix.readDerivationInfo store drvBase >>= \case
        Left _ -> pure False
        Right summary -> pure (isCaRelevantSummary summary)

resolveOutputDerivers ::
  Store ->
  Text ->
  Set DerivationBasename ->
  [(FilePath, Basename)] ->
  IO ([(DerivationBasename, Basename)], [ResolveWarning])
resolveOutputDerivers store storeDir coveredAllDrvs outputPaths = do
  results <- for outputPaths $ \(fp, outBase) ->
    ( do
        sp <- Store.parseStorePath store (encodeUtf8 (toS fp :: Text))
        pi' <- Store.queryPathInfo store sp
        mDeriver <- Store.validPathInfoDeriver store pi'
        mCa <- CNix.validPathInfoCA pi'
        case mDeriver of
          Nothing ->
            -- Only warn about a missing deriver when the output itself is CA;
            -- plain source files and non-CA paths routinely lack a deriver.
            pure (Nothing, if isJust mCa then Just (MissingLocalDeriver fp) else Nothing)
          Just drvSp -> do
            drvBaseBytes <- Store.getStorePathBaseName drvSp
            let drvBaseText = decodeUtf8With lenientDecode drvBaseBytes
                drvFp = toS (storeDir <> "/" <> drvBaseText)
            case parseDerivationBasename drvBaseText of
              Nothing -> pure (Nothing, Just (InvalidDerivationPath drvFp))
              Just drvBase
                | Set.member drvBase coveredAllDrvs -> pure (Nothing, Nothing)
                | otherwise -> do
                    exists <- CNix.derivationExistsInStore store drvBase
                    if exists
                      then pure (Just (drvBase, outBase), Nothing)
                      else pure (Nothing, if isJust mCa then Just (AbsentLocalDeriver fp drvFp) else Nothing)
    )
      `CNix.catchNixError` (\err -> pure (Nothing, Just (DerivationLoadFailed fp (CNix.msg err))))
  pure (mapMaybe fst results, mapMaybe snd results)

collectResolvedInputDrvs :: Store -> Text -> [Basename] -> IO [ResolvedInputSrc]
collectResolvedInputDrvs store storeDir inputSrcs =
  for inputSrcs $ \srcBase ->
    let fullSrc = storeDir <> "/" <> renderBasename srcBase
     in ( do
            sp <- Store.parseStorePath store (encodeUtf8 fullSrc)
            valid <- Store.isValidPath store sp
            if not valid
              then pure (ResolvedInputSrc srcBase Nothing Nothing)
              else do
                pi' <- Store.queryPathInfo store sp
                mDeriver <- Store.validPathInfoDeriver store pi'
                mCa <- CNix.validPathInfoCA pi'
                case mDeriver of
                  Nothing -> pure (ResolvedInputSrc srcBase Nothing Nothing)
                  Just drvSp -> do
                    drvBaseBytes <- Store.getStorePathBaseName drvSp
                    case parseDerivationBasename (decodeUtf8With lenientDecode drvBaseBytes) of
                      Nothing -> pure (ResolvedInputSrc srcBase Nothing Nothing)
                      Just drvBase -> do
                        exists <- CNix.derivationExistsInStore store drvBase
                        if exists
                          then pure (ResolvedInputSrc srcBase (Just drvBase) Nothing)
                          else
                            pure $
                              ResolvedInputSrc
                                srcBase
                                Nothing
                                (if isJust mCa then Just drvBase else Nothing)
        )
          `CNix.catchNixError` const (pure (ResolvedInputSrc srcBase Nothing Nothing))
