{-# LANGUAGE DuplicateRecordFields #-}

-- | Pure / effect-polymorphic bottom-up derivation graph resolver for build
-- trace chains, intermediate IA derivation hubs, and arbitrarily nested
-- dynamic derivations.
module Cachix.Client.BuildTrace.Graph
  ( -- * Resolved chain & warnings
    ResolvedChain (..),
    emptyResolvedChain,
    ResolveWarning (..),
    renderResolveWarning,
    iaHubMinDeps,

    -- * Effect-polymorphic resolution core
    ResolveEnv (..),
    resolveGraphM,
    resolveGraphPure,
  )
where

import Cachix.API.V3.BuildTraces (DependencySource (..), DependencyTarget (..), TraceKey (..))
import Cachix.Client.BuildTrace.ATerm
  ( InputDrvNode (..),
    ParsedDrv (..),
    computedPlaceholder,
    downstreamPlaceholder,
    resolveDerivationInMemory,
  )
import Cachix.Nix.BuildTrace (BuildTrace (..), BuildTraceKey (..), BuildTraceValue (..))
import Cachix.Nix.StorePath
  ( Basename,
    DerivationBasename,
    OutputName,
    derivationBasenameHash,
    parseDerivationBasename,
    renderBasename,
    renderDerivationBasename,
    renderOutputName,
  )
import Control.Monad.Trans.State.Strict (StateT, modify', runStateT)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Protolude hiding (StateT, runStateT, toS)
import Protolude.Conv (toS)
import System.FilePath (takeFileName)

-- | Structured warnings emitted while resolving a derivation graph.
data ResolveWarning
  = InvalidDerivationPath FilePath
  | DerivationLoadFailed FilePath Text
  | DerivationResolveFailed FilePath Text
  | BuildTraceQueryFailed BuildTraceKey Text
  | MissingLocalDeriver FilePath
  | AbsentLocalDeriver FilePath FilePath
  deriving stock (Eq, Show)

renderResolveWarning :: ResolveWarning -> Text
renderResolveWarning = \case
  InvalidDerivationPath fp ->
    "Skipping invalid derivation path: " <> toS fp
  DerivationLoadFailed fp err ->
    toS fp <> ": " <> err
  DerivationResolveFailed fp err ->
    toS fp <> ": " <> err
  BuildTraceQueryFailed (BuildTraceKey drv out) err ->
    "Failed to query local build trace for "
      <> renderDerivationBasename drv
      <> "^"
      <> renderOutputName out
      <> ": "
      <> err
  MissingLocalDeriver fp ->
    toS fp <> ": no local deriver recorded; transitive build-time traces require the .drv"
  AbsentLocalDeriver fp drvFp ->
    toS fp <> ": deriver " <> toS drvFp <> " is absent locally; transitive build-time traces require the .drv"

-- | Minimum number of distinct CA/derivation dependencies for an intermediate
-- IA derivation to be emitted as a shared @derivation@ node rather than
-- collapsed directly into its consumers.
iaHubMinDeps :: Int
iaHubMinDeps = 4

-- | Resolved build traces, 1-hop dependency edges (from traces, intermediate
-- IA derivations, and deferred-IA outputs), and top-level outputs.
data ResolvedChain = ResolvedChain
  { rcTraces :: Map TraceKey BuildTrace,
    rcDependencies :: Map DependencySource (Set DependencyTarget),
    rcOutputPaths :: [FilePath],
    rcRootKeys :: [TraceKey],
    rcWarnings :: [ResolveWarning]
  }
  deriving stock (Eq, Show)

emptyResolvedChain :: ResolvedChain
emptyResolvedChain = ResolvedChain Map.empty Map.empty [] [] []

-- | Callbacks supplied by the IO edge (or pure maps in unit tests).
data ResolveEnv m = ResolveEnv
  { envStoreDir :: Text,
    envLoadDrv :: FilePath -> m (Either Text ParsedDrv),
    envLookupTrace :: BuildTraceKey -> m (Either Text (Maybe BuildTraceValue)),
    -- | For an already-resolved @.drv@ (no @inputDrvs@), recover build-time
    -- input @.drv@ paths by inspecting @inputSrcs -> deriver@.
    envLookupResolvedInputDrvs :: FilePath -> Set FilePath -> m [FilePath]
  }

data GraphState = GraphState
  { gsMemo :: Map FilePath (DerivationBasename, Map OutputName (Maybe Basename, Set DependencyTarget)),
    gsTraces :: Map TraceKey BuildTrace,
    gsDeps :: Map DependencySource (Set DependencyTarget),
    gsWarnings :: [ResolveWarning]
  }

-- | Effect-polymorphic bottom-up graph resolution.
--
-- Walks unresolved @.drv@ DAGs (including arbitrarily nested dynamic
-- derivations and already-resolved @.drv@ files via 'envLookupResolvedInputDrvs'),
-- resolves each derivation in memory, queries local build traces on demand by
-- resolved key, collapses small IA wrappers, and factors larger IA hubs into
-- first-class @derivation@ dependency nodes.
resolveGraphM :: forall m. (Monad m) => ResolveEnv m -> [FilePath] -> m ResolvedChain
resolveGraphM env rootDrvPaths = do
  let initState = GraphState Map.empty Map.empty Map.empty []
  (rootResults, finalState) <- runStateT (traverse resolveRoot rootDrvPaths) initState
  let rootKeys = ordNub (concatMap fst rootResults)
      outPaths = ordNub (concatMap snd rootResults)
  pure
    ResolvedChain
      { rcTraces = gsTraces finalState,
        rcDependencies = Map.filter (not . Set.null) (gsDeps finalState),
        rcOutputPaths = outPaths,
        rcRootKeys = rootKeys,
        rcWarnings = reverse (gsWarnings finalState)
      }
  where
    storeDir = envStoreDir env

    resolveRoot :: FilePath -> StateT GraphState m ([TraceKey], [FilePath])
    resolveRoot drvPath = do
      mRes <- resolveDrvNode drvPath
      case mRes of
        Nothing -> pure ([], [])
        Just (resolvedDrv, outsMap) -> do
          traces <- gets gsTraces
          let keys =
                [ tk
                | (outName, _) <- Map.toAscList outsMap,
                  let tk = TraceKey resolvedDrv outName,
                  Map.member tk traces
                ]
              paths =
                [ toS storeDir <> "/" <> toS (renderBasename b)
                | (_, (Just b, _)) <- Map.toAscList outsMap
                ]
          -- For top-level deferred-IA outputs with no trace of their own, emit output dependencies.
          for_ (Map.toAscList outsMap) $ \(outName, (mOutBase, effDeps)) -> do
            let tk = TraceKey resolvedDrv outName
            when (not (Map.member tk traces) && not (Set.null effDeps)) $
              for_ mOutBase $ \outBase ->
                addDeps (SourceOutput outBase) effDeps
          pure (keys, paths)

    resolveDrvNode ::
      FilePath ->
      StateT GraphState m (Maybe (DerivationBasename, Map OutputName (Maybe Basename, Set DependencyTarget)))
    resolveDrvNode drvPath = do
      memo <- gets gsMemo
      case Map.lookup drvPath memo of
        Just cached -> pure (Just cached)
        Nothing -> case parseDerivationBasename (toS (takeFileName drvPath)) of
          Nothing -> do
            addWarn (InvalidDerivationPath drvPath)
            pure Nothing
          Just drvBase -> do
            loaded <- lift (envLoadDrv env drvPath)
            case loaded of
              Left err -> do
                addWarn (DerivationLoadFailed drvPath err)
                pure Nothing
              Right parsed -> do
                -- 1. Recurse on inputDrvs (including nested dynamic derivation trees),
                --    or for already-resolved .drv files recover build-time deps via inputSrcs -> deriver.
                (placeholders, extraSrcs, childDeps) <-
                  if Map.null (drvInputDrvs parsed)
                    then do
                      srcDrvs <- lift (envLookupResolvedInputDrvs env drvPath (drvInputSrcs parsed))
                      depSets <- for srcDrvs $ \srcDrvPath -> do
                        mChild <- resolveDrvNode srcDrvPath
                        pure $ case mChild of
                          Nothing -> Set.empty
                          Just (_, childOuts) -> foldMap snd (Map.elems childOuts)
                      pure (Map.empty, Set.empty, Set.unions depSets)
                    else resolveInputDrvs (Map.toAscList (drvInputDrvs parsed))
                -- 2. Resolve this derivation in memory to compute D_r.
                case resolveDerivationInMemory storeDir drvBase parsed placeholders extraSrcs of
                  Left err -> do
                    addWarn (DerivationResolveFailed drvPath err)
                    pure Nothing
                  Right (resolvedDrv, detOuts) -> do
                    let outNames = Map.keys (drvOutputs parsed)
                    outEntries <- for outNames $ \outName -> do
                      let btk = BuildTraceKey resolvedDrv outName
                          tk = TraceKey resolvedDrv outName
                      mTraceVal <- lookupLocalTrace btk
                      case mTraceVal of
                        Just tv -> do
                          let bt = BuildTrace btk tv
                              outBase = outPath tv
                          recordTrace tk bt
                          addDeps (SourceTrace resolvedDrv outName) childDeps
                          pure (outName, (Just outBase, Set.singleton (TargetTrace tk)))
                        Nothing ->
                          if Set.size childDeps >= iaHubMinDeps
                            then do
                              addDeps (SourceDerivation resolvedDrv) childDeps
                              pure (outName, (Map.lookup outName detOuts, Set.singleton (TargetDerivation resolvedDrv)))
                            else
                              pure (outName, (Map.lookup outName detOuts, childDeps))
                    let result = (resolvedDrv, Map.fromList outEntries)
                    modify' $ \st -> st {gsMemo = Map.insert drvPath result (gsMemo st)}
                    pure (Just result)

    resolveInputDrvs ::
      [(FilePath, InputDrvNode)] ->
      StateT GraphState m (Map Text Text, Set FilePath, Set DependencyTarget)
    resolveInputDrvs = foldM step (Map.empty, Set.empty, Set.empty)
      where
        step acc (depPath, node) = do
          mDep <- resolveDrvNode depPath
          case (parseDerivationBasename (toS (takeFileName depPath)), mDep) of
            (Just depBase, Just (_depResolved, depOuts)) ->
              resolveNodeOutputs (downstreamPlaceholder depBase) depOuts Set.empty node acc
            _ -> pure acc

    -- Recursively resolves both direct outputs and arbitrarily nested dynamic
    -- derivation children (InputDrvNode trees of any depth).
    resolveNodeOutputs ::
      (OutputName -> Text) ->
      Map OutputName (Maybe Basename, Set DependencyTarget) ->
      Set DependencyTarget ->
      InputDrvNode ->
      (Map Text Text, Set FilePath, Set DependencyTarget) ->
      StateT GraphState m (Map Text Text, Set FilePath, Set DependencyTarget)
    resolveNodeOutputs mkPlaceholder outsMap producerDeps node (phs, srcs, deps) = do
      let (phs1, srcs1, deps1) =
            foldl'
              ( \(pAcc, sAcc, dAcc) reqOut ->
                  case Map.lookup reqOut outsMap of
                    Just (Just outBase, effDeps) ->
                      let fullOut = storeDir <> "/" <> renderBasename outBase
                          ph = mkPlaceholder reqOut
                       in (Map.insert ph fullOut pAcc, Set.insert (toS fullOut) sAcc, dAcc <> effDeps <> producerDeps)
                    Just (Nothing, effDeps) ->
                      (pAcc, sAcc, dAcc <> effDeps <> producerDeps)
                    Nothing ->
                      (pAcc, sAcc, dAcc <> producerDeps)
              )
              (phs, srcs, deps)
              (Set.toAscList (nodeOutputs node))
      foldM
        ( \(pAcc, sAcc, dAcc) (outName, childNode) ->
            case Map.lookup outName outsMap of
              Just (Just dynDrvBase, prodDeps) -> do
                let dynDrvPath = toS storeDir <> "/" <> toS (renderBasename dynDrvBase)
                    basePh = mkPlaceholder outName
                    allProdDeps = producerDeps <> prodDeps
                mDyn <- resolveDrvNode dynDrvPath
                case mDyn of
                  Just (dynResolved, dynOuts) -> do
                    -- Link the dynamically produced derivation's requested outputs to its producer traces.
                    for_ (Set.toAscList (nodeOutputs childNode)) $ \childOut ->
                      addDeps (SourceTrace dynResolved childOut) allProdDeps
                    resolveNodeOutputs (computedPlaceholder basePh) dynOuts allProdDeps childNode (pAcc, sAcc, dAcc)
                  Nothing -> pure (pAcc, sAcc, dAcc <> allProdDeps)
              _ -> pure (pAcc, sAcc, dAcc)
        )
        (phs1, srcs1, deps1)
        (Map.toAscList (nodeChildren node))

    lookupLocalTrace :: BuildTraceKey -> StateT GraphState m (Maybe BuildTraceValue)
    lookupLocalTrace btk = do
      let tk = TraceKey (drvPath btk) (outputName btk)
      cached <- gets gsTraces
      case Map.lookup tk cached of
        Just bt -> pure (Just (value bt))
        Nothing ->
          lift (envLookupTrace env btk) >>= \case
            Right mVal -> pure mVal
            Left err -> do
              addWarn (BuildTraceQueryFailed btk err)
              pure Nothing

    recordTrace tk bt =
      modify' $ \st -> st {gsTraces = Map.insert tk bt (gsTraces st)}

    addDeps source targets =
      let filtered = Set.filter (not . isSelfEdge source) targets
       in unless (Set.null filtered) $
            modify' $ \st ->
              st {gsDeps = Map.insertWith Set.union source filtered (gsDeps st)}

    isSelfEdge :: DependencySource -> DependencyTarget -> Bool
    isSelfEdge (SourceTrace d1 o1) (TargetTrace (TraceKey d2 o2)) =
      derivationBasenameHash d1 == derivationBasenameHash d2 && o1 == o2
    isSelfEdge (SourceDerivation d1) (TargetDerivation d2) =
      derivationBasenameHash d1 == derivationBasenameHash d2
    isSelfEdge _ _ = False

    addWarn msg =
      modify' $ \st -> st {gsWarnings = msg : gsWarnings st}

-- | Pure specialization of 'resolveGraphM' for unit testing.
resolveGraphPure ::
  Text ->
  (FilePath -> Either Text ParsedDrv) ->
  Map TraceKey BuildTrace ->
  [FilePath] ->
  ResolvedChain
resolveGraphPure storeDir loadDrv localTraces rootDrvPaths =
  runIdentity $
    resolveGraphM
      ResolveEnv
        { envStoreDir = storeDir,
          envLoadDrv = Identity . loadDrv,
          envLookupTrace = \(BuildTraceKey d o) -> Identity (Right (value <$> Map.lookup (TraceKey d o) localTraces)),
          envLookupResolvedInputDrvs = \_ _ -> Identity []
        }
      rootDrvPaths
