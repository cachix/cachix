{-# LANGUAGE DuplicateRecordFields #-}

-- | Pure / effect-polymorphic bottom-up derivation graph resolver for build
-- trace chains and arbitrarily nested dynamic derivations.
module Cachix.Client.BuildTrace.Graph
  ( -- * Derivation summary & target types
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

    -- * Resolved chain & warnings
    ResolvedChain (..),
    emptyResolvedChain,
    combineResolvedChains,
    pruneChainToOutputs,
    ResolveWarning (..),
    renderResolveWarning,

    -- * Effect-polymorphic resolution core
    ResolveEnv (..),
    resolveGraphM,
    resolveGraphWithRootsM,
    resolveGraphPure,
  )
where

import Cachix.API.V3.BuildTraces (DependencySource (..), TraceKey (..))
import Cachix.Nix.BuildTrace (BuildTrace (..), BuildTraceKey (..), BuildTraceValue (..))
import Cachix.Nix.StorePath
  ( Basename,
    DerivationBasename,
    OutputName,
    derivationBasenameHash,
    parseBasename,
    parseDerivationBasename,
    parseOutputName,
    renderBasename,
    renderDerivationBasename,
    renderOutputName,
  )
import Control.Monad.Trans.State.Strict (StateT, modify', runStateT)
import Data.List (partition)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Protolude hiding (StateT, runStateT, toS)
import Protolude.Conv (toS)
import System.FilePath (takeFileName)

-- | Output kind of a derivation as reported by Nix's @libstore@.
data DrvOutputKind
  = -- | Classic input-addressed output with a statically known store path.
    OutInputAddressed Basename
  | -- | Fixed-output derivation with a statically known store path.
    OutCAFixed Basename
  | -- | Floating content-addressed output (the only kind that uses build traces).
    OutCAFloating
  | -- | Deferred input-addressed output (deterministic once inputs are resolved;
    -- does not need a build trace of its own).
    OutDeferred
  | -- | Impure derivation output (not cacheable).
    OutImpure
  deriving stock (Eq, Show)

-- | A concrete dependency reference inside a derivation's input graph:
-- a root input derivation basename, an optional chain of dynamic-derivation
-- intermediate output names, and the requested output name.
data InputRef = InputRef
  { irDrv :: DerivationBasename,
    irChain :: [OutputName],
    irOutput :: OutputName
  }
  deriving stock (Eq, Ord, Show)

-- | Tree representation of requested outputs (and nested dynamic derivation
-- children) for a single input derivation.
data DrvInputNode = DrvInputNode
  { dinOutputs :: Set OutputName,
    dinChildren :: Map OutputName DrvInputNode
  }
  deriving stock (Eq, Show)

-- | Summary of a Nix derivation obtained from @libnixstore@.
data DrvSummary = DrvSummary
  { dsOutputs :: Map OutputName DrvOutputKind,
    dsInputDrvs :: Map DerivationBasename DrvInputNode,
    dsInputSrcs :: Set Basename
  }
  deriving stock (Eq, Show)

-- | Metadata recovered for one @inputSrc@ of an already-resolved derivation.
data ResolvedInputSrc = ResolvedInputSrc
  { risOutPath :: Basename,
    risDeriver :: Maybe DerivationBasename,
    -- | Set when a deriver was recorded in Nix's DB, the input is CA, and the
    -- @.drv@ is absent from the store.
    risAbsentDeriver :: Maybe DerivationBasename
  }
  deriving stock (Eq, Show)

-- | Build the nested 'DrvInputNode' map from a flat list of 'InputRef's.
buildInputTree :: [InputRef] -> Map DerivationBasename DrvInputNode
buildInputTree = foldl' insertRef Map.empty
  where
    insertRef acc InputRef {irDrv, irChain, irOutput} =
      Map.alter (Just . insertChain irChain irOutput . fromMaybe emptyNode) irDrv acc

    emptyNode = DrvInputNode Set.empty Map.empty

    insertChain [] out node =
      node {dinOutputs = Set.insert out (dinOutputs node)}
    insertChain (c : cs) out node =
      node
        { dinChildren =
            Map.alter (Just . insertChain cs out . fromMaybe emptyNode) c (dinChildren node)
        }

-- | Encode an 'InputRef' as @<drvBase>^<chain0>^...^<output>@ for the C++ FFI.
encodeInputRef :: InputRef -> Text
encodeInputRef InputRef {irDrv, irChain, irOutput} =
  T.intercalate "^" $
    renderDerivationBasename irDrv : map renderOutputName (irChain <> [irOutput])

-- | Parse an encoded @<drvBase>^<chain0>^...^<output>@ reference.
parseInputRef :: Text -> Maybe InputRef
parseInputRef raw = case T.splitOn "^" raw of
  (drvText : rest) | not (null rest) -> do
    drv <- parseDerivationBasename drvText
    outs <- traverse parseOutputName rest
    case reverse outs of
      [] -> Nothing
      (finalOut : revChain) -> Just (InputRef drv (reverse revChain) finalOut)
  _ -> Nothing

-- | Output selection for an explicit @<drv>^<outputs>@ specification, matching
-- Nix's @ExtendedOutputsSpec@ (@^*@ or @^out,dev@).
data DrvOutputSelection
  = SelectAllOutputs
  | SelectNamedOutputs (NonEmpty OutputName)
  deriving stock (Eq, Ord, Show, Generic)

-- | A parsed CLI or daemon push argument before store symlink resolution.
data PushTarget
  = -- | Plain store path or symlink (not ending in @.drv@).
    TargetOutputPath FilePath
  | -- | Bare @.drv@ path or symlink.
    TargetBareDrv FilePath
  | -- | Explicit @<drv>^*@ or @<drv>^out,dev@ target.
    TargetDrvOutputs FilePath DrvOutputSelection
  deriving stock (Eq, Show)

-- | A validated push target resolved against the Nix store.
data ResolvedPushTarget
  = -- | A concrete, non-derivation store object.
    ResolvedOutputPath FilePath Basename
  | -- | A bare @.drv@ in the Nix store.
    ResolvedBareDrv FilePath DerivationBasename
  | -- | A @.drv@ in the Nix store with an explicit @^@ output selection.
    ResolvedDrvOutputs FilePath DerivationBasename DrvOutputSelection
  deriving stock (Eq, Show)

-- | A root derivation request for graph resolution.
data GraphRoot
  = -- | Explicit @<drv>^<outputs>@ request: always include resolved outputs.
    RootExplicitDrv DerivationBasename DrvOutputSelection
  | -- | Bare @.drv@ request: include outputs only when CA-relevant.
    RootBareDrv DerivationBasename
  | -- | Deriver discovered from concrete output path(s): match only outputs
    -- whose realized basename is in the set.
    RootOutputDeriver DerivationBasename (Set Basename)
  deriving stock (Eq, Show)

-- | Parse a raw push argument into an explicit 'PushTarget'.
-- Non-@.drv@ paths containing @^@ are preserved as 'TargetOutputPath'.
parsePushTarget :: FilePath -> Either Text PushTarget
parsePushTarget fp =
  let raw = toS fp :: Text
   in case T.breakOnEnd "^" raw of
        ("", _) -> Right (classifyPath fp)
        (prefixWithCaret, specText) ->
          case T.stripSuffix "^" prefixWithCaret of
            Just drvPart
              | ".drv" `T.isSuffixOf` drvPart ->
                  case specText of
                    "*" -> Right (TargetDrvOutputs (toS drvPart) SelectAllOutputs)
                    "" -> Left ("Empty output specification in " <> raw)
                    _ -> do
                      let parts = T.splitOn "," specText
                      outs <-
                        for parts $ \p ->
                          maybeToRight ("Invalid output name '" <> p <> "' in " <> raw) (parseOutputName p)
                      case nonEmpty (Set.toAscList (Set.fromList outs)) of
                        Nothing -> Left ("Empty output specification in " <> raw)
                        Just outsNE -> Right (TargetDrvOutputs (toS drvPart) (SelectNamedOutputs outsNE))
            _ -> Right (classifyPath fp)
  where
    classifyPath p
      | ".drv" `isSuffixOf` p = TargetBareDrv p
      | otherwise = TargetOutputPath p

-- | Render a 'DrvOutputSelection' in Nix @^@ output syntax.
renderDrvOutputSelection :: DrvOutputSelection -> Text
renderDrvOutputSelection = \case
  SelectAllOutputs -> "*"
  SelectNamedOutputs outs -> T.intercalate "," (map renderOutputName (toList outs))

-- | Render a 'ResolvedPushTarget' back into its canonical CLI/protocol string.
renderResolvedPushTarget :: ResolvedPushTarget -> FilePath
renderResolvedPushTarget = \case
  ResolvedOutputPath fp _ -> fp
  ResolvedBareDrv fp _ -> fp
  ResolvedDrvOutputs fp _ sel -> fp <> "^" <> toS (renderDrvOutputSelection sel)

-- | Structured warnings emitted while resolving a derivation graph.
data ResolveWarning
  = InvalidDerivationPath FilePath
  | DerivationLoadFailed FilePath Text
  | DerivationResolveFailed FilePath Text
  | UnknownDerivationOutput FilePath OutputName
  | BuildTraceQueryFailed BuildTraceKey Text
  | MissingLocalDeriver FilePath
  | AbsentLocalDeriver FilePath FilePath
  | CaFeatureDisabled FilePath
  deriving stock (Eq, Show)

renderResolveWarning :: ResolveWarning -> Text
renderResolveWarning = \case
  InvalidDerivationPath fp ->
    "Skipping invalid derivation path: " <> toS fp
  DerivationLoadFailed fp err ->
    toS fp <> ": " <> err
  DerivationResolveFailed fp err ->
    toS fp <> ": " <> err
  UnknownDerivationOutput fp out ->
    toS fp <> ": derivation has no output named '" <> renderOutputName out <> "'"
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
  CaFeatureDisabled fp ->
    toS fp <> ": CA derivation found, but Nix is configured without 'ca-derivations'; enable it in nix.conf or NIX_CONFIG to publish build traces"

-- | Resolved build traces, 1-hop dependency edges (from traces and deferred-IA
-- outputs to build traces), and top-level outputs.
data ResolvedChain = ResolvedChain
  { rcTraces :: Map TraceKey BuildTrace,
    rcDependencies :: Map DependencySource (Set TraceKey),
    -- | Realized outputs for root derivations that have CA traces or CA
    -- dependencies (used to upload runtime closures for CA @.drv@ inputs).
    rcOutputPaths :: [FilePath],
    -- | Root derivations that resolved to CA traces or CA dependencies.
    rcCaDrvInputs :: Set DerivationBasename,
    rcRootKeys :: [TraceKey],
    rcWarnings :: [ResolveWarning]
  }
  deriving stock (Eq, Show)

emptyResolvedChain :: ResolvedChain
emptyResolvedChain = ResolvedChain Map.empty Map.empty [] Set.empty [] []

-- | Merge multiple resolved chains into one.
combineResolvedChains :: [ResolvedChain] -> ResolvedChain
combineResolvedChains chains =
  ResolvedChain
    { rcTraces = Map.unions (map rcTraces chains),
      rcDependencies = Map.unionsWith Set.union (map rcDependencies chains),
      rcOutputPaths = ordNub (concatMap rcOutputPaths chains),
      rcCaDrvInputs = Set.unions (map rcCaDrvInputs chains),
      rcRootKeys = ordNub (concatMap rcRootKeys chains),
      rcWarnings = concatMap rcWarnings chains
    }

-- | Restrict a 'ResolvedChain' to traces and dependency edges reachable from
-- root outputs present in @validOutputs@.
pruneChainToOutputs :: Set Basename -> ResolvedChain -> ResolvedChain
pruneChainToOutputs validOutputs chain =
  let keptRootKeys =
        [ tk
        | tk <- rcRootKeys chain,
          Just bt <- [Map.lookup tk (rcTraces chain)],
          Set.member (outPath (value bt)) validOutputs
        ]
      keptOutputSources =
        Map.filterWithKey
          ( \src _ -> case src of
              SourceOutput b -> Set.member b validOutputs
              SourceTrace {} -> False
          )
          (rcDependencies chain)
      initialSeeds =
        Set.fromList keptRootKeys <> Set.unions (Map.elems keptOutputSources)
      reachableTraces = reach initialSeeds Set.empty
      keptTraces = Map.restrictKeys (rcTraces chain) reachableTraces
      keptTraceDeps =
        Map.mapMaybeWithKey
          ( \src targets -> case src of
              SourceTrace d o
                | Set.member (TraceKey d o) reachableTraces ->
                    let kept = Set.intersection targets reachableTraces
                     in if Set.null kept then Nothing else Just kept
              _ -> Nothing
          )
          (rcDependencies chain)
      keptOutputDeps =
        Map.mapMaybe
          ( \targets ->
              let kept = Set.intersection targets reachableTraces
               in if Set.null kept then Nothing else Just kept
          )
          keptOutputSources
      keptOutPaths =
        [ fp
        | fp <- rcOutputPaths chain,
          maybe False (`Set.member` validOutputs) (parseBasename (toS (takeFileName fp)))
        ]
   in chain
        { rcTraces = keptTraces,
          rcDependencies = Map.unionWith Set.union keptTraceDeps keptOutputDeps,
          rcOutputPaths = keptOutPaths,
          rcRootKeys = keptRootKeys
        }
  where
    reach frontier visited
      | Set.null frontier = visited
      | otherwise =
          let newNodes = Set.difference frontier visited
              visited' = Set.union visited newNodes
              nextFrontier =
                Set.unions
                  [ Map.findWithDefault Set.empty (SourceTrace d o) (rcDependencies chain)
                  | TraceKey d o <- Set.toList newNodes
                  ]
           in reach (Set.difference nextFrontier visited') visited'

-- | Callbacks supplied by the IO edge (or pure maps in unit tests).
data ResolveEnv m = ResolveEnv
  { envStoreDir :: Text,
    -- | Whether @ca-derivations@ is enabled for querying local build traces.
    envCaEnabled :: Bool,
    -- | Read a derivation summary via @libnixstore@.
    envReadDrv :: DerivationBasename -> m (Either Text DrvSummary),
    -- | Resolve a derivation using Nix's own @tryResolve@ + @computeStorePath@.
    -- Returns @Right Nothing@ when Nix cannot resolve the derivation with the
    -- supplied input map.
    envResolveDrv ::
      DerivationBasename ->
      Map InputRef Basename ->
      m (Either Text (Maybe (DerivationBasename, Map OutputName Basename))),
    -- | Query a local build trace for a resolved floating-CA derivation output.
    envLookupTrace :: BuildTraceKey -> m (Either Text (Maybe BuildTraceValue)),
    -- | For an already-resolved @.drv@ (no @inputDrvs@), inspect @inputSrcs@
    -- to recover build-time input derivers.
    envLookupResolvedInputDrvs :: DerivationBasename -> Set Basename -> m [ResolvedInputSrc]
  }

data ResolvedDrvInfo = ResolvedDrvInfo
  { rdiSummary :: DrvSummary,
    rdiResolvedDrv :: DerivationBasename,
    rdiDetOuts :: Map OutputName Basename,
    rdiChildDeps :: Set TraceKey
  }

data GraphState = GraphState
  { gsDrvMemo :: Map DerivationBasename (Maybe ResolvedDrvInfo),
    gsVisiting :: Set DerivationBasename,
    gsTraceCache :: Map TraceKey (Maybe BuildTraceValue),
    gsTraces :: Map TraceKey BuildTrace,
    gsDeps :: Map DependencySource (Set TraceKey),
    gsWarnings :: [ResolveWarning],
    gsWarnedCaDisabled :: Bool
  }

-- | Effect-polymorphic bottom-up graph resolution.
--
-- Walks derivation DAGs via Nix's own derivation metadata and resolver,
-- stops at static input-addressed and fixed-output derivations, queries local
-- build traces strictly for floating-CA outputs, aborts node resolution when
-- any required input cannot be resolved, and collapses intermediate IA
-- derivations directly into trace-to-trace (and deferred-IA output-to-trace)
-- dependency edges.
resolveGraphM :: forall m. (Monad m) => ResolveEnv m -> [FilePath] -> m ResolvedChain
resolveGraphM env rootDrvPaths = do
  let parsed = [(fp, parseDerivationBasename (toS (takeFileName fp))) | fp <- rootDrvPaths]
      badWarns = [InvalidDerivationPath fp | (fp, Nothing) <- parsed]
      roots = [RootBareDrv drvBase | (_, Just drvBase) <- parsed]
  chain <- resolveGraphWithRootsM env roots
  pure chain {rcWarnings = badWarns <> rcWarnings chain}

-- | Effect-polymorphic bottom-up graph resolution with explicit 'GraphRoot's.
resolveGraphWithRootsM ::
  forall m.
  (Monad m) =>
  ResolveEnv m ->
  [GraphRoot] ->
  m ResolvedChain
resolveGraphWithRootsM env roots = do
  let initState = GraphState Map.empty Set.empty Map.empty Map.empty Map.empty [] False
  (rootResults, finalState) <- runStateT (traverse resolveRoot roots) initState
  let rootKeys = ordNub (concatMap rrKeys rootResults)
      outPaths = ordNub (concatMap rrOutPaths rootResults)
      caDrvs = Set.fromList [rootDrvBase root | (root, rr) <- zip roots rootResults, rrIsCaRelevant rr]
      rootOutputs = Set.unions (map rrResolvedBases rootResults)
      rawChain =
        ResolvedChain
          { rcTraces = gsTraces finalState,
            rcDependencies = Map.filter (not . Set.null) (gsDeps finalState),
            rcOutputPaths = outPaths,
            rcCaDrvInputs = caDrvs,
            rcRootKeys = rootKeys,
            rcWarnings = reverse (gsWarnings finalState)
          }
  pure (pruneChainToOutputs rootOutputs rawChain)
  where
    storeDir = envStoreDir env

    drvPathText :: DerivationBasename -> FilePath
    drvPathText drv = toS (storeDir <> "/" <> renderDerivationBasename drv)

    rootDrvBase :: GraphRoot -> DerivationBasename
    rootDrvBase = \case
      RootExplicitDrv drv _ -> drv
      RootBareDrv drv -> drv
      RootOutputDeriver drv _ -> drv

    resolveRoot :: GraphRoot -> StateT GraphState m RootResult
    resolveRoot root = do
      let drvBase = rootDrvBase root
          drvPath = drvPathText drvBase
      resolveDrvBase drvBase >>= \case
        Nothing -> pure emptyRootResult
        Just info -> do
          let available = dsOutputs (rdiSummary info)
          outResults <- case root of
            RootBareDrv _ ->
              for (Map.keys available) $ \outName -> do
                res <- resolveDrvOutput info outName
                pure (outName, res)
            RootExplicitDrv _ SelectAllOutputs ->
              for (Map.keys available) $ \outName -> do
                res <- resolveDrvOutput info outName
                when (isNothing (fst res)) $
                  addWarn (DerivationResolveFailed drvPath ("output '" <> renderOutputName outName <> "' is not realized locally"))
                pure (outName, res)
            RootExplicitDrv _ (SelectNamedOutputs wanted) -> do
              let (known, missing) = partition (`Map.member` available) (toList wanted)
              for_ missing (addWarn . UnknownDerivationOutput drvPath)
              for known $ \outName -> do
                res <- resolveDrvOutput info outName
                when (isNothing (fst res)) $
                  addWarn (DerivationResolveFailed drvPath ("output '" <> renderOutputName outName <> "' is not realized locally"))
                pure (outName, res)
            RootOutputDeriver _ targetOuts ->
              resolveRootOutputsMatchingPaths info targetOuts
          traces <- gets gsTraces
          let keys =
                [ tk
                | (outName, (Just _, _)) <- outResults,
                  let tk = TraceKey (rdiResolvedDrv info) outName,
                  Map.member tk traces
                ]
              resolvedBases = Set.fromList [b | (_, (Just b, _)) <- outResults]
              hasAnyDeps = any (\(_, (mOut, effDeps)) -> isJust mOut && not (Set.null effDeps)) outResults
              isCaRelevant = not (null keys) || hasAnyDeps
              includeOutputPaths = case root of
                RootExplicitDrv {} -> True
                RootBareDrv {} -> isCaRelevant
                RootOutputDeriver {} -> False
              paths
                | includeOutputPaths =
                    [ toS storeDir <> "/" <> toS (renderBasename b)
                    | (_, (Just b, _)) <- outResults
                    ]
                | otherwise = []
          -- For top-level deferred-IA (or resolved-IA with CA inputs) outputs
          -- with no trace of their own, emit output-to-trace dependencies.
          for_ outResults $ \(outName, (mOutBase, effDeps)) -> do
            let tk = TraceKey (rdiResolvedDrv info) outName
            when (not (Map.member tk traces) && not (Set.null effDeps)) $
              for_ mOutBase $ \outBase ->
                addDeps (SourceOutput outBase) effDeps
          pure
            RootResult
              { rrKeys = keys,
                rrOutPaths = paths,
                rrResolvedBases = resolvedBases,
                rrIsCaRelevant = isCaRelevant
              }

    -- Resolve and record only root outputs whose realized basename is in 'targetOuts'.
    resolveRootOutputsMatchingPaths ::
      ResolvedDrvInfo ->
      Set Basename ->
      StateT GraphState m [(OutputName, (Maybe Basename, Set TraceKey))]
    resolveRootOutputsMatchingPaths info targetOuts =
      catMaybes
        <$> for
          (Map.keys (dsOutputs (rdiSummary info)))
          ( \outName -> do
              res@(mOut, _) <- resolveDrvOutputWhen (`Set.member` targetOuts) info outName
              pure ((outName, res) <$ mOut)
          )

    -- Resolve the derivation metadata and compute its resolved derivation
    -- basename once per derivation (memoized). Per-output build-trace queries
    -- are performed lazily by 'resolveDrvOutput' so unrequested outputs of
    -- dependency derivations are never queried or uploaded.
    resolveDrvBase :: DerivationBasename -> StateT GraphState m (Maybe ResolvedDrvInfo)
    resolveDrvBase drvBase = do
      memo <- gets gsDrvMemo
      case Map.lookup drvBase memo of
        Just cached -> pure cached
        Nothing -> do
          visiting <- gets gsVisiting
          if Set.member drvBase visiting
            then pure Nothing
            else do
              modify' $ \st -> st {gsVisiting = Set.insert drvBase (gsVisiting st)}
              result <- computeDrvBase drvBase
              modify' $ \st ->
                st
                  { gsVisiting = Set.delete drvBase (gsVisiting st),
                    gsDrvMemo = Map.insert drvBase result (gsDrvMemo st)
                  }
              pure result

    computeDrvBase :: DerivationBasename -> StateT GraphState m (Maybe ResolvedDrvInfo)
    computeDrvBase drvBase = do
      let drvFp = drvPathText drvBase
      loaded <- lift (envReadDrv env drvBase)
      case loaded of
        Left err -> do
          addWarn (DerivationLoadFailed drvFp err)
          pure Nothing
        Right summary
          | hasImpureOutputs summary ->
              pure Nothing
          | needsResolution summary -> do
              if not (envCaEnabled env)
                then do
                  warnCaDisabledOnce drvFp
                  pure Nothing
                else do
                  mInputs <- resolveInputDrvs (Map.toAscList (dsInputDrvs summary))
                  case mInputs of
                    Nothing ->
                      -- Abort cleanly rather than resolving with partial inputs.
                      pure Nothing
                    Just (resolvedInputs, childDeps) -> do
                      eRes <- lift (envResolveDrv env drvBase resolvedInputs)
                      case eRes of
                        Left err -> do
                          addWarn (DerivationResolveFailed drvFp err)
                          pure Nothing
                        Right Nothing -> do
                          addWarn (DerivationResolveFailed drvFp "could not resolve derivation inputs")
                          pure Nothing
                        Right (Just (resolvedDrv, detOuts)) ->
                          pure $
                            Just
                              ResolvedDrvInfo
                                { rdiSummary = summary,
                                  rdiResolvedDrv = resolvedDrv,
                                  rdiDetOuts = detOuts,
                                  rdiChildDeps = childDeps
                                }
          | Map.null (dsInputDrvs summary) -> do
              -- Leaf or already-resolved derivation (no inputDrvs).
              if hasFloatingOutputs summary && not (envCaEnabled env)
                then do
                  warnCaDisabledOnce drvFp
                  pure Nothing
                else do
                  childDeps <-
                    if Set.null (dsInputSrcs summary) || not (envCaEnabled env)
                      then pure Set.empty
                      else resolveAlreadyResolvedInputs drvBase (dsInputSrcs summary)
                  pure $
                    Just
                      ResolvedDrvInfo
                        { rdiSummary = summary,
                          rdiResolvedDrv = drvBase,
                          rdiDetOuts = extractStaticOutputs (dsOutputs summary),
                          rdiChildDeps = childDeps
                        }
          | otherwise ->
              -- Static classic IA or FOD derivation with no dynamic inputs:
              -- output paths are already statically known and never need
              -- build-trace traversal.
              pure $
                Just
                  ResolvedDrvInfo
                    { rdiSummary = summary,
                      rdiResolvedDrv = drvBase,
                      rdiDetOuts = extractStaticOutputs (dsOutputs summary),
                      rdiChildDeps = Set.empty
                    }

    -- Resolve a single requested output of an already-resolved derivation.
    -- Only floating-CA outputs query and record build traces.
    resolveDrvOutput ::
      ResolvedDrvInfo ->
      OutputName ->
      StateT GraphState m (Maybe Basename, Set TraceKey)
    resolveDrvOutput = resolveDrvOutputWhen (const True)

    resolveDrvOutputWhen ::
      (Basename -> Bool) ->
      ResolvedDrvInfo ->
      OutputName ->
      StateT GraphState m (Maybe Basename, Set TraceKey)
    resolveDrvOutputWhen acceptBase info outName =
      case Map.lookup outName (dsOutputs (rdiSummary info)) of
        Just OutCAFloating -> do
          let btk = BuildTraceKey (rdiResolvedDrv info) outName
              tk = TraceKey (rdiResolvedDrv info) outName
          mTraceVal <- lookupLocalTrace btk
          case mTraceVal of
            Just tv | acceptBase (outPath tv) -> do
              recordTrace tk (BuildTrace btk tv)
              addDeps (SourceTrace (rdiResolvedDrv info) outName) (rdiChildDeps info)
              pure (Just (outPath tv), Set.singleton tk)
            _ ->
              pure (Nothing, Set.empty)
        Just OutDeferred ->
          pure (matchDet (Map.lookup outName (rdiDetOuts info)))
        Just (OutInputAddressed staticBase) ->
          pure (matchDet (Map.lookup outName (rdiDetOuts info) <|> Just staticBase))
        Just (OutCAFixed staticBase) ->
          pure (matchDet (Map.lookup outName (rdiDetOuts info) <|> Just staticBase))
        Just OutImpure ->
          pure (Nothing, Set.empty)
        Nothing ->
          pure (Nothing, Set.empty)
      where
        matchDet (Just b) | acceptBase b = (Just b, rdiChildDeps info)
        matchDet _ = (Nothing, Set.empty)

    -- For an already-resolved derivation (no inputDrvs), recover build-time
    -- CA trace dependencies via inputSrcs -> deriver, matching only the
    -- output(s) whose realized path equals the specific inputSrc.
    resolveAlreadyResolvedInputs ::
      DerivationBasename ->
      Set Basename ->
      StateT GraphState m (Set TraceKey)
    resolveAlreadyResolvedInputs parentDrv inputSrcs = do
      srcInfos <- lift (envLookupResolvedInputDrvs env parentDrv inputSrcs)
      depSets <- for srcInfos $ \ResolvedInputSrc {..} -> do
        for_ risAbsentDeriver $ \absentDrv ->
          addWarn (AbsentLocalDeriver (toS (storeDir <> "/" <> renderBasename risOutPath)) (drvPathText absentDrv))
        case risDeriver of
          Nothing -> pure Set.empty
          Just srcDrv -> resolveMatchingOutputsForPath srcDrv risOutPath
      pure (Set.unions depSets)

    resolveMatchingOutputsForPath ::
      DerivationBasename ->
      Basename ->
      StateT GraphState m (Set TraceKey)
    resolveMatchingOutputsForPath srcDrv targetOut =
      resolveDrvBase srcDrv >>= \case
        Nothing -> pure Set.empty
        Just info -> do
          matches <- resolveRootOutputsMatchingPaths info (Set.singleton targetOut)
          pure (Set.unions [effDeps | (_, (_, effDeps)) <- matches])

    -- Resolve all inputDrvs of a derivation. Returns Nothing if any required
    -- input fails to resolve to a concrete store path.
    resolveInputDrvs ::
      [(DerivationBasename, DrvInputNode)] ->
      StateT GraphState m (Maybe (Map InputRef Basename, Set TraceKey))
    resolveInputDrvs = foldM step (Just (Map.empty, Set.empty))
      where
        step Nothing _ = pure Nothing
        step (Just acc) (depBase, node) = do
          mDep <- resolveDrvBase depBase
          case mDep of
            Nothing -> pure Nothing
            Just depInfo ->
              resolveNodeOutputs depBase [] depInfo Set.empty node acc

    -- Recursively resolves direct outputs and arbitrarily nested dynamic
    -- derivation children (DrvInputNode trees of any depth).
    resolveNodeOutputs ::
      DerivationBasename ->
      [OutputName] ->
      ResolvedDrvInfo ->
      Set TraceKey ->
      DrvInputNode ->
      (Map InputRef Basename, Set TraceKey) ->
      StateT GraphState m (Maybe (Map InputRef Basename, Set TraceKey))
    resolveNodeOutputs rootDrv chain drvInfo producerDeps node (refs0, deps0) = do
      eDirect <-
        foldM
          ( \mAcc reqOut -> case mAcc of
              Nothing -> pure Nothing
              Just (rAcc, dAcc) -> do
                (mOutBase, effDeps) <- resolveDrvOutput drvInfo reqOut
                case mOutBase of
                  Nothing -> pure Nothing
                  Just outBase ->
                    let ref = InputRef rootDrv chain reqOut
                     in pure $ Just (Map.insert ref outBase rAcc, dAcc <> effDeps <> producerDeps)
          )
          (Just (refs0, deps0))
          (Set.toAscList (dinOutputs node))
      case eDirect of
        Nothing -> pure Nothing
        Just directAcc ->
          foldM
            ( \mAcc (outName, childNode) -> case mAcc of
                Nothing -> pure Nothing
                Just acc -> do
                  (mDynOutBase, prodDeps) <- resolveDrvOutput drvInfo outName
                  case mDynOutBase >>= parseDerivationBasename . renderBasename of
                    Nothing -> pure Nothing
                    Just dynDrvBase -> do
                      let allProdDeps = producerDeps <> prodDeps
                      mDynInfo <- resolveDrvBase dynDrvBase
                      case mDynInfo of
                        Nothing -> pure Nothing
                        Just dynInfo -> do
                          mChildRes <-
                            resolveNodeOutputs
                              rootDrv
                              (chain <> [outName])
                              dynInfo
                              allProdDeps
                              childNode
                              acc
                          when (isJust mChildRes) $ do
                            -- Link each traced output of the dynamic derivation
                            -- to its producer traces.
                            traces <- gets gsTraces
                            let requestedChildOuts =
                                  Set.toAscList (dinOutputs childNode <> Map.keysSet (dinChildren childNode))
                            for_ requestedChildOuts $ \childOut -> do
                              let childTk = TraceKey (rdiResolvedDrv dynInfo) childOut
                              when (Map.member childTk traces) $
                                addDeps (SourceTrace (rdiResolvedDrv dynInfo) childOut) allProdDeps
                          pure mChildRes
            )
            (Just directAcc)
            (Map.toAscList (dinChildren node))

    lookupLocalTrace :: BuildTraceKey -> StateT GraphState m (Maybe BuildTraceValue)
    lookupLocalTrace btk = do
      let tk = TraceKey (drvPath btk) (outputName btk)
      cache <- gets gsTraceCache
      case Map.lookup tk cache of
        Just cached -> pure cached
        Nothing -> do
          mVal <-
            lift (envLookupTrace env btk) >>= \case
              Right v -> pure v
              Left err -> do
                addWarn (BuildTraceQueryFailed btk err)
                pure Nothing
          modify' $ \st -> st {gsTraceCache = Map.insert tk mVal (gsTraceCache st)}
          pure mVal

    recordTrace tk bt =
      modify' $ \st -> st {gsTraces = Map.insert tk bt (gsTraces st)}

    addDeps source targets =
      let filtered = Set.filter (not . isSelfEdge source) targets
       in unless (Set.null filtered) $
            modify' $ \st ->
              st {gsDeps = Map.insertWith Set.union source filtered (gsDeps st)}

    isSelfEdge :: DependencySource -> TraceKey -> Bool
    isSelfEdge (SourceTrace d1 o1) (TraceKey d2 o2) =
      derivationBasenameHash d1 == derivationBasenameHash d2 && o1 == o2
    isSelfEdge _ _ = False

    addWarn msg =
      modify' $ \st -> st {gsWarnings = msg : gsWarnings st}

    warnCaDisabledOnce fp = do
      already <- gets gsWarnedCaDisabled
      unless already $ do
        modify' $ \st -> st {gsWarnedCaDisabled = True}
        addWarn (CaFeatureDisabled fp)

data RootResult = RootResult
  { rrKeys :: [TraceKey],
    rrOutPaths :: [FilePath],
    rrResolvedBases :: Set Basename,
    rrIsCaRelevant :: Bool
  }

emptyRootResult :: RootResult
emptyRootResult = RootResult [] [] Set.empty False

hasFloatingOutputs :: DrvSummary -> Bool
hasFloatingOutputs = elem OutCAFloating . Map.elems . dsOutputs

hasDeferredOutputs :: DrvSummary -> Bool
hasDeferredOutputs = elem OutDeferred . Map.elems . dsOutputs

hasDynamicInputs :: DrvSummary -> Bool
hasDynamicInputs = not . all (Map.null . dinChildren) . Map.elems . dsInputDrvs

hasImpureOutputs :: DrvSummary -> Bool
hasImpureOutputs = elem OutImpure . Map.elems . dsOutputs

-- | Whether a derivation involves floating-CA outputs, deferred-IA outputs, or
-- dynamic derivation inputs.
isCaRelevantSummary :: DrvSummary -> Bool
isCaRelevantSummary summary =
  hasFloatingOutputs summary || hasDeferredOutputs summary || hasDynamicInputs summary

needsResolution :: DrvSummary -> Bool
needsResolution summary
  | hasImpureOutputs summary = False
  | hasDynamicInputs summary = True
  | not (Map.null (dsInputDrvs summary)) =
      hasFloatingOutputs summary || hasDeferredOutputs summary
  | otherwise = False

extractStaticOutputs :: Map OutputName DrvOutputKind -> Map OutputName Basename
extractStaticOutputs =
  Map.mapMaybe $ \case
    OutInputAddressed base -> Just base
    OutCAFixed base -> Just base
    _ -> Nothing

-- | Pure specialization of 'resolveGraphM' for unit testing.
resolveGraphPure ::
  Text ->
  (DerivationBasename -> Either Text DrvSummary) ->
  (DerivationBasename -> Map InputRef Basename -> Either Text (Maybe (DerivationBasename, Map OutputName Basename))) ->
  Map TraceKey BuildTrace ->
  [FilePath] ->
  ResolvedChain
resolveGraphPure storeDir readDrv resolveDrv localTraces rootDrvPaths =
  runIdentity $
    resolveGraphM
      ResolveEnv
        { envStoreDir = storeDir,
          envCaEnabled = True,
          envReadDrv = Identity . readDrv,
          envResolveDrv = \d m -> Identity (resolveDrv d m),
          envLookupTrace = \(BuildTraceKey d o) -> Identity (Right (value <$> Map.lookup (TraceKey d o) localTraces)),
          envLookupResolvedInputDrvs = \_ _ -> Identity []
        }
      rootDrvPaths
