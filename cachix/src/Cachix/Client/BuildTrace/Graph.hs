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
    ResolvedInputDeriver (..),
    DrvOutputSelection (..),
    PushArg (..),
    PushSpec (..),
    PushTarget (..),
    ResolvedPushTarget (..),
    GraphRoot (..),
    parsePushTarget,
    parsePushArg,
    renderDrvOutputSelection,
    renderResolvedPushTarget,
    renderResolvedPushSpec,
    buildInputTree,
    encodeInputRef,
    parseInputRef,
    isCaRelevantSummary,

    -- * Resolved chain & warnings
    StoreObjectRef (..),
    StoreDrvRef (..),
    renderStoreObjectRef,
    renderStoreDrvRef,
    RootWitness (..),
    ResolvedChain (..),
    resolvedChainHasWork,
    rcOutputPaths,
    rcCaDrvInputs,
    emptyResolvedChain,
    combineResolvedChains,
    pruneChainToOutputs,
    ResolveWarning (..),
    renderResolveWarning,

    -- * Effect-polymorphic resolution core
    CaSupport (..),
    DrvResolution (..),
    classifyDrv,
    OutputFilter (..),
    ResolveEnv (..),
    resolveGraphM,
    resolveGraphWithRootsM,
    resolveGraphPure,
  )
where

import Cachix.API.V3Alpha.BuildTraces (DependencySource (..), TraceKey (..))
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
import Control.Monad.Trans.Except (ExceptT, runExceptT, throwE)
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
    risDeriverInfo :: ResolvedInputDeriver
  }
  deriving stock (Eq, Show)

data ResolvedInputDeriver
  = InputDeriverPresent DerivationBasename
  | InputDeriverAbsentCa DerivationBasename
  | InputDeriverNone
  | InputDeriverLookupFailed Text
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

-- | Raw push argument from the CLI or daemon protocol.
newtype PushArg = PushArg {unPushArg :: FilePath}
  deriving stock (Eq, Ord, Show)

-- | Canonical protocol push specification rendered from a resolved target.
newtype PushSpec = PushSpec {unPushSpec :: FilePath}
  deriving stock (Eq, Ord, Show)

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

-- | Parse a raw push argument into an explicit 'PushTarget'.
parsePushArg :: PushArg -> Either Text PushTarget
parsePushArg (PushArg fp) = parsePushTarget fp

-- | Render a 'ResolvedPushTarget' back into its canonical CLI/protocol string.
renderResolvedPushTarget :: ResolvedPushTarget -> FilePath
renderResolvedPushTarget = unPushSpec . renderResolvedPushSpec

renderResolvedPushSpec :: ResolvedPushTarget -> PushSpec
renderResolvedPushSpec = \case
  ResolvedOutputPath fp _ -> PushSpec fp
  ResolvedBareDrv fp _ -> PushSpec fp
  ResolvedDrvOutputs fp _ sel -> PushSpec (fp <> "^" <> toS (renderDrvOutputSelection sel))

-- | Typed store references used in chains and warnings.
data StoreObjectRef = StoreObjectRef
  { sorStoreDir :: Text,
    sorBasename :: Basename
  }
  deriving stock (Eq, Ord, Show)

data StoreDrvRef = StoreDrvRef
  { sdrStoreDir :: Text,
    sdrDerivation :: DerivationBasename
  }
  deriving stock (Eq, Ord, Show)

renderStoreObjectRef :: StoreObjectRef -> FilePath
renderStoreObjectRef StoreObjectRef {..} =
  toS (sorStoreDir <> "/" <> renderBasename sorBasename)

renderStoreDrvRef :: StoreDrvRef -> FilePath
renderStoreDrvRef StoreDrvRef {..} =
  toS (sdrStoreDir <> "/" <> renderDerivationBasename sdrDerivation)

-- | Structured warnings emitted while resolving a derivation graph.
data ResolveWarning
  = InvalidDerivationPath FilePath
  | InvalidPushTarget FilePath Text
  | DerivationLoadFailed StoreDrvRef Text
  | DerivationResolveFailed StoreDrvRef Text
  | DerivationOutputUnrealized StoreDrvRef OutputName
  | OutputPathLoadFailed StoreObjectRef Text
  | UnknownDerivationOutput StoreDrvRef OutputName
  | BuildTraceQueryFailed BuildTraceKey Text
  | MissingLocalDeriver StoreObjectRef
  | AbsentLocalDeriver StoreObjectRef DerivationBasename
  | LocalDeriverLookupFailed StoreObjectRef Text
  | CaFeatureDisabled StoreDrvRef
  deriving stock (Eq, Show)

renderResolveWarning :: ResolveWarning -> Text
renderResolveWarning = \case
  InvalidDerivationPath fp ->
    "Skipping invalid derivation path: " <> toS fp
  InvalidPushTarget fp err ->
    toS fp <> ": " <> err
  DerivationLoadFailed drvRef err ->
    toS (renderStoreDrvRef drvRef) <> ": " <> err
  DerivationResolveFailed drvRef err ->
    toS (renderStoreDrvRef drvRef) <> ": " <> err
  DerivationOutputUnrealized drvRef out ->
    toS (renderStoreDrvRef drvRef) <> ": output '" <> renderOutputName out <> "' is not realized locally"
  OutputPathLoadFailed outRef err ->
    toS (renderStoreObjectRef outRef) <> ": " <> err
  UnknownDerivationOutput drvRef out ->
    toS (renderStoreDrvRef drvRef) <> ": derivation has no output named '" <> renderOutputName out <> "'"
  BuildTraceQueryFailed (BuildTraceKey drv out) err ->
    "Failed to query local build trace for "
      <> renderDerivationBasename drv
      <> "^"
      <> renderOutputName out
      <> ": "
      <> err
  MissingLocalDeriver outRef ->
    toS (renderStoreObjectRef outRef) <> ": no local deriver recorded; transitive build-time traces require the .drv"
  AbsentLocalDeriver outRef drv ->
    toS (renderStoreObjectRef outRef)
      <> ": deriver "
      <> toS (renderStoreDrvRef (StoreDrvRef (sorStoreDir outRef) drv))
      <> " is absent locally; transitive build-time traces require the .drv"
  LocalDeriverLookupFailed outRef err ->
    toS (renderStoreObjectRef outRef) <> ": failed to inspect local deriver: " <> err
  CaFeatureDisabled drvRef ->
    toS (renderStoreDrvRef drvRef)
      <> ": Content-addressed derivation found, but Nix is configured without 'ca-derivations'.\n"
      <> "Add this to nix.conf or NIX_CONFIG:\n"
      <> "  extra-experimental-features = ca-derivations dynamic-derivations"

-- | Per-root witness recording which trace keys and output-to-trace edges make
-- that root CA-relevant. Preserved through chain combination and pruning so
-- 'rcCaDrvInputs' can be recomputed from surviving state.
data RootWitness = RootWitness
  { rwTraceKeys :: Set TraceKey,
    rwOutputDeps :: Set Basename
  }
  deriving stock (Eq, Show)

instance Semigroup RootWitness where
  RootWitness a b <> RootWitness c d = RootWitness (Set.union a c) (Set.union b d)

instance Monoid RootWitness where
  mempty = RootWitness Set.empty Set.empty

-- | Resolved build traces, 1-hop dependency edges (from traces and deferred-IA
-- outputs to build traces), and top-level outputs.
data ResolvedChain = ResolvedChain
  { rcTraces :: Map TraceKey BuildTrace,
    rcDependencies :: Map DependencySource (Set TraceKey),
    rcOutputs :: Set StoreObjectRef,
    rcRootWitnesses :: Map DerivationBasename RootWitness,
    rcRootKeys :: Set TraceKey,
    rcWarnings :: [ResolveWarning]
  }
  deriving stock (Eq, Show)

-- | Whether a resolved chain has traces or dependency edges worth publishing.
resolvedChainHasWork :: ResolvedChain -> Bool
resolvedChainHasWork chain =
  not (Map.null (rcTraces chain))
    || not (Map.null (rcDependencies chain))

-- | Realized outputs for root derivations that have CA traces or CA
-- dependencies (used to upload runtime closures for CA @.drv@ inputs).
rcOutputPaths :: ResolvedChain -> [FilePath]
rcOutputPaths chain =
  Set.toAscList (Set.map renderStoreObjectRef (rcOutputs chain))

-- | Root derivations that resolved to surviving CA traces or CA dependencies.
rcCaDrvInputs :: ResolvedChain -> Set DerivationBasename
rcCaDrvInputs chain =
  Set.fromList
    [ drv
    | (drv, witness) <- Map.toList (rcRootWitnesses chain),
      witnessIsCaRelevant chain witness
    ]

witnessIsCaRelevant :: ResolvedChain -> RootWitness -> Bool
witnessIsCaRelevant chain RootWitness {..} =
  any (`Map.member` rcTraces chain) (Set.toList rwTraceKeys)
    || any hasSurvivingOutputDeps (Set.toList rwOutputDeps)
  where
    hasSurvivingOutputDeps b =
      maybe False (not . Set.null) (Map.lookup (SourceOutput b) (rcDependencies chain))

emptyResolvedChain :: ResolvedChain
emptyResolvedChain =
  ResolvedChain
    { rcTraces = Map.empty,
      rcDependencies = Map.empty,
      rcOutputs = Set.empty,
      rcRootWitnesses = Map.empty,
      rcRootKeys = Set.empty,
      rcWarnings = []
    }

-- | Merge multiple resolved chains into one.
combineResolvedChains :: [ResolvedChain] -> ResolvedChain
combineResolvedChains chains =
  ResolvedChain
    { rcTraces = Map.unions (map rcTraces chains),
      rcDependencies = Map.unionsWith Set.union (map rcDependencies chains),
      rcOutputs = Set.unions (map rcOutputs chains),
      rcRootWitnesses = Map.unionsWith (<>) (map rcRootWitnesses chains),
      rcRootKeys = Set.unions (map rcRootKeys chains),
      rcWarnings = concatMap rcWarnings chains
    }

-- | Restrict a 'ResolvedChain' to traces and dependency edges reachable from
-- root outputs present in @validOutputs@.
pruneChainToOutputs :: Set Basename -> ResolvedChain -> ResolvedChain
pruneChainToOutputs validOutputs chain =
  let keptRootKeys =
        Set.filter
          ( \tk -> case Map.lookup tk (rcTraces chain) of
              Just bt -> Set.member (outBasename (value bt)) validOutputs
              Nothing -> False
          )
          (rcRootKeys chain)
      keptOutputSources =
        Map.filterWithKey
          ( \src _ -> case src of
              SourceOutput b -> Set.member b validOutputs
              SourceTrace {} -> False
          )
          (rcDependencies chain)
      initialSeeds =
        keptRootKeys <> Set.unions (Map.elems keptOutputSources)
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
      keptOutputs =
        Set.filter (\ref -> Set.member (sorBasename ref) validOutputs) (rcOutputs chain)
   in chain
        { rcTraces = keptTraces,
          rcDependencies = Map.unionWith Set.union keptTraceDeps keptOutputDeps,
          rcOutputs = keptOutputs,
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

data CaSupport
  = CaSupported
  | CaDisabled
  deriving stock (Eq, Show)

data OutputFilter
  = AcceptAllOutputs
  | AcceptOutputs (Set Basename)
  deriving stock (Eq, Show)

acceptOutput :: OutputFilter -> Basename -> Bool
acceptOutput AcceptAllOutputs _ = True
acceptOutput (AcceptOutputs wanted) base = Set.member base wanted

data DrvResolution
  = DrvResolutionImpure
  | DrvResolutionNeedsInputs
  | DrvResolutionLeafFloating
  | DrvResolutionLeafDeferred
  | DrvResolutionLeafStatic
  | DrvResolutionStatic
  deriving stock (Eq, Show)

classifyDrv :: DrvSummary -> DrvResolution
classifyDrv summary
  | OutImpure `elem` kinds = DrvResolutionImpure
  | hasDynamic || (hasInputs && (hasFloating || hasDeferred)) = DrvResolutionNeedsInputs
  | not hasInputs && hasFloating = DrvResolutionLeafFloating
  | not hasInputs && hasDeferred = DrvResolutionLeafDeferred
  | not hasInputs = DrvResolutionLeafStatic
  | otherwise = DrvResolutionStatic
  where
    kinds = Map.elems (dsOutputs summary)
    hasFloating = OutCAFloating `elem` kinds
    hasDeferred = OutDeferred `elem` kinds
    hasInputs = not (Map.null (dsInputDrvs summary))
    hasDynamic = not (all (Map.null . dinChildren) (Map.elems (dsInputDrvs summary)))

-- | Callbacks supplied by the IO edge (or pure maps in unit tests).
data ResolveEnv m = ResolveEnv
  { envStoreDir :: Text,
    envCaSupport :: CaSupport,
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

data TraceMemo
  = TraceMemoFound BuildTraceValue
  | TraceMemoAbsent
  | TraceMemoFailed Text
  deriving stock (Eq, Show)

data WarningLatch = WarningLatchCaFeatureDisabled
  deriving stock (Eq, Ord, Show)

newtype WarningLog = WarningLog {unWarningLog :: [ResolveWarning]}
  deriving stock (Eq, Show)

prependWarning :: ResolveWarning -> WarningLog -> WarningLog
prependWarning warning (WarningLog warnings) = WarningLog (warning : warnings)

warningLogToList :: WarningLog -> [ResolveWarning]
warningLogToList (WarningLog warnings) = reverse warnings

data GraphState = GraphState
  { gsDrvMemo :: Map DerivationBasename ResolvedDrvInfo,
    gsVisiting :: Set DerivationBasename,
    gsTraceCache :: Map TraceKey TraceMemo,
    gsTraces :: Map TraceKey BuildTrace,
    gsDeps :: Map DependencySource (Set TraceKey),
    gsWarnings :: WarningLog,
    gsWarningLatches :: Set WarningLatch
  }

initGraphState :: GraphState
initGraphState =
  GraphState
    { gsDrvMemo = Map.empty,
      gsVisiting = Set.empty,
      gsTraceCache = Map.empty,
      gsTraces = Map.empty,
      gsDeps = Map.empty,
      gsWarnings = WarningLog [],
      gsWarningLatches = Set.empty
    }

data RootResult = RootResult
  { rrRoot :: GraphRoot,
    rrKeys :: Set TraceKey,
    rrOutPaths :: Set StoreObjectRef,
    rrResolvedBases :: Set Basename,
    rrWitness :: RootWitness
  }
  deriving stock (Eq, Show)

type ResolveM m = ExceptT ResolveFailure (StateT GraphState m)

data ResolveFailure
  = ResolveFailureOutputUnavailable DerivationBasename OutputName
  | ResolveFailureTraceQuery BuildTraceKey Text
  | ResolveFailureDynamicOutputNotDerivation DerivationBasename OutputName Basename
  | ResolveFailureDependencyUnresolved DerivationBasename
  deriving stock (Eq, Show)

data DrvOutputResult
  = DrvOutputResolved Basename (Set TraceKey)
  | DrvOutputMissing
  | DrvOutputFailed ResolveFailure
  deriving stock (Eq, Show)

data RootOutput
  = RootOutputResolved OutputName Basename (Set TraceKey)
  | RootOutputMissing OutputName
  deriving stock (Eq, Show)

data InputResolution = InputResolution
  { irRefs :: Map InputRef Basename,
    irDeps :: Set TraceKey
  }
  deriving stock (Eq, Show)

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
  (rootResults, finalState) <- runStateT (traverse resolveRoot roots) initGraphState
  let rootKeys = Set.unions (map rrKeys rootResults)
      outPaths = Set.unions (map rrOutPaths rootResults)
      rootWitnesses =
        Map.fromListWith
          (<>)
          [ (rootDrvBase (rrRoot rr), rrWitness rr)
          | rr <- rootResults
          ]
      rootOutputs = Set.unions (map rrResolvedBases rootResults)
      rawChain =
        ResolvedChain
          { rcTraces = gsTraces finalState,
            rcDependencies = Map.filter (not . Set.null) (gsDeps finalState),
            rcOutputs = outPaths,
            rcRootWitnesses = rootWitnesses,
            rcRootKeys = rootKeys,
            rcWarnings = warningLogToList (gsWarnings finalState)
          }
  pure (pruneChainToOutputs rootOutputs rawChain)
  where
    storeDir = envStoreDir env
    caSupported = case envCaSupport env of
      CaSupported -> True
      CaDisabled -> False

    drvRefOf drv = StoreDrvRef storeDir drv
    outRefOf base = StoreObjectRef storeDir base

    rootDrvBase :: GraphRoot -> DerivationBasename
    rootDrvBase = \case
      RootExplicitDrv drv _ -> drv
      RootBareDrv drv -> drv
      RootOutputDeriver drv _ -> drv

    resolveRoot :: GraphRoot -> StateT GraphState m RootResult
    resolveRoot root = do
      let drvBase = rootDrvBase root
      resolveDrvBase drvBase >>= \case
        Nothing -> pure (emptyRootResult root)
        Just info -> do
          let available = dsOutputs (rdiSummary info)
              drvRef = drvRefOf drvBase
          outResults <- case root of
            RootBareDrv _ ->
              for (Map.keys available) $ \outName ->
                toRootOutput outName <$> resolveDrvOutput info outName
            RootExplicitDrv _ SelectAllOutputs ->
              for (Map.keys available) (resolveExplicitRootOutput info drvRef)
            RootExplicitDrv _ (SelectNamedOutputs wanted) -> do
              let (known, missing) = partition (`Map.member` available) (toList wanted)
              for_ missing (addWarn . UnknownDerivationOutput drvRef)
              for known (resolveExplicitRootOutput info drvRef)
            RootOutputDeriver _ targetOuts ->
              resolveRootOutputsMatchingPaths info targetOuts
          traces <- gets gsTraces
          let resolvedOutputs =
                [ (outName, base, deps)
                | RootOutputResolved outName base deps <- outResults
                ]
              keys =
                Set.fromList
                  [ tk
                  | (outName, _, _) <- resolvedOutputs,
                    let tk = TraceKey (rdiResolvedDrv info) outName,
                    Map.member tk traces
                  ]
              resolvedBases = Set.fromList [base | (_, base, _) <- resolvedOutputs]
              outputDepBases =
                Set.fromList
                  [ base
                  | (outName, base, deps) <- resolvedOutputs,
                    let tk = TraceKey (rdiResolvedDrv info) outName,
                    not (Map.member tk traces),
                    not (Set.null deps)
                  ]
              isCaRelevant = not (Set.null keys) || not (Set.null outputDepBases)
              includeOutputPaths = case root of
                RootExplicitDrv {} -> True
                RootBareDrv {} -> isCaRelevant
                RootOutputDeriver {} -> False
              outPaths
                | includeOutputPaths =
                    Set.fromList [outRefOf base | (_, base, _) <- resolvedOutputs]
                | otherwise = Set.empty
          -- For top-level deferred-IA (or resolved-IA with CA inputs) outputs
          -- with no trace of their own, emit output-to-trace dependencies.
          for_ resolvedOutputs $ \(outName, base, effDeps) -> do
            let tk = TraceKey (rdiResolvedDrv info) outName
            when (not (Map.member tk traces) && not (Set.null effDeps)) $
              addDeps (SourceOutput base) effDeps
          pure
            RootResult
              { rrRoot = root,
                rrKeys = keys,
                rrOutPaths = outPaths,
                rrResolvedBases = resolvedBases,
                rrWitness = RootWitness keys outputDepBases
              }

    toRootOutput outName = \case
      DrvOutputResolved base deps -> RootOutputResolved outName base deps
      DrvOutputMissing -> RootOutputMissing outName
      DrvOutputFailed _ -> RootOutputMissing outName

    resolveExplicitRootOutput info drvRef outName = do
      result <- resolveDrvOutput info outName
      case result of
        DrvOutputResolved base deps ->
          pure (RootOutputResolved outName base deps)
        DrvOutputMissing -> do
          addWarn (DerivationOutputUnrealized drvRef outName)
          pure (RootOutputMissing outName)
        DrvOutputFailed _ -> do
          addWarn (DerivationOutputUnrealized drvRef outName)
          pure (RootOutputMissing outName)

    -- Resolve and record only root outputs whose realized basename is in 'targetOuts'.
    resolveRootOutputsMatchingPaths info targetOuts =
      catMaybes
        <$> for
          (Map.keys (dsOutputs (rdiSummary info)))
          ( \outName -> do
              result <- resolveDrvOutputWhen (AcceptOutputs targetOuts) info outName
              pure $ case result of
                DrvOutputResolved base deps -> Just (RootOutputResolved outName base deps)
                _ -> Nothing
          )

    -- Resolve the derivation metadata and compute its resolved derivation
    -- basename once per derivation (memoized). Per-output build-trace queries
    -- are performed lazily by 'resolveDrvOutput' so unrequested outputs of
    -- dependency derivations are never queried or uploaded.
    resolveDrvBase :: DerivationBasename -> StateT GraphState m (Maybe ResolvedDrvInfo)
    resolveDrvBase drvBase = do
      memo <- gets gsDrvMemo
      case Map.lookup drvBase memo of
        Just cached -> pure (Just cached)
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
                    gsDrvMemo =
                      maybe
                        (gsDrvMemo st)
                        (\info -> Map.insert drvBase info (gsDrvMemo st))
                        result
                  }
              pure result

    computeDrvBase :: DerivationBasename -> StateT GraphState m (Maybe ResolvedDrvInfo)
    computeDrvBase drvBase = do
      let drvRef = drvRefOf drvBase
      loaded <- lift (envReadDrv env drvBase)
      case loaded of
        Left err -> do
          addWarn (DerivationLoadFailed drvRef err)
          pure Nothing
        Right summary ->
          case classifyDrv summary of
            DrvResolutionImpure -> pure Nothing
            DrvResolutionNeedsInputs ->
              if not caSupported
                then do
                  warnCaDisabledOnce drvRef
                  pure Nothing
                else do
                  eInputs <- runExceptT (resolveInputDrvs (Map.toAscList (dsInputDrvs summary)))
                  case eInputs of
                    Left _ ->
                      -- Abort cleanly rather than resolving with partial inputs.
                      pure Nothing
                    Right resolution -> do
                      eRes <- lift (envResolveDrv env drvBase (irRefs resolution))
                      case eRes of
                        Left err -> do
                          addWarn (DerivationResolveFailed drvRef err)
                          pure Nothing
                        Right Nothing -> do
                          addWarn (DerivationResolveFailed drvRef "could not resolve derivation inputs")
                          pure Nothing
                        Right (Just (resolvedDrv, detOuts)) ->
                          pure $
                            Just
                              ResolvedDrvInfo
                                { rdiSummary = summary,
                                  rdiResolvedDrv = resolvedDrv,
                                  rdiDetOuts = detOuts,
                                  rdiChildDeps = irDeps resolution
                                }
            DrvResolutionLeafFloating ->
              if not caSupported
                then do
                  warnCaDisabledOnce drvRef
                  pure Nothing
                else do
                  childDeps <- resolveLeafInputDeps drvBase summary
                  pure (Just (leafInfo drvBase summary childDeps))
            DrvResolutionLeafDeferred -> do
              childDeps <- resolveLeafInputDeps drvBase summary
              pure (Just (leafInfo drvBase summary childDeps))
            DrvResolutionLeafStatic -> do
              childDeps <- resolveLeafInputDeps drvBase summary
              pure (Just (leafInfo drvBase summary childDeps))
            DrvResolutionStatic ->
              -- Static classic IA or FOD derivation with no dynamic inputs:
              -- output paths are already statically known and never need
              -- build-trace traversal.
              pure (Just (leafInfo drvBase summary Set.empty))

    resolveLeafInputDeps drvBase summary =
      if Set.null (dsInputSrcs summary) || not caSupported
        then pure Set.empty
        else resolveAlreadyResolvedInputs drvBase (dsInputSrcs summary)

    -- Resolve a single requested output of an already-resolved derivation.
    -- Only floating-CA outputs query and record build traces.
    resolveDrvOutput ::
      ResolvedDrvInfo ->
      OutputName ->
      StateT GraphState m DrvOutputResult
    resolveDrvOutput = resolveDrvOutputWhen AcceptAllOutputs

    resolveDrvOutputWhen ::
      OutputFilter ->
      ResolvedDrvInfo ->
      OutputName ->
      StateT GraphState m DrvOutputResult
    resolveDrvOutputWhen outputFilter info outName =
      case Map.lookup outName (dsOutputs (rdiSummary info)) of
        Just OutCAFloating -> do
          let btk = BuildTraceKey (rdiResolvedDrv info) outName
              tk = TraceKey (rdiResolvedDrv info) outName
          lookupLocalTrace btk >>= \case
            Left failure -> pure (DrvOutputFailed failure)
            Right (Just tv)
              | acceptOutput outputFilter (outBasename tv) -> do
                  recordTrace tk (BuildTrace btk tv)
                  addDeps (SourceTrace (rdiResolvedDrv info) outName) (rdiChildDeps info)
                  pure (DrvOutputResolved (outBasename tv) (Set.singleton tk))
            Right _ -> pure DrvOutputMissing
        Just OutDeferred ->
          pure (matchDet (Map.lookup outName (rdiDetOuts info)))
        Just (OutInputAddressed staticBase) ->
          pure (matchDet (Map.lookup outName (rdiDetOuts info) <|> Just staticBase))
        Just (OutCAFixed staticBase) ->
          pure (matchDet (Map.lookup outName (rdiDetOuts info) <|> Just staticBase))
        Just OutImpure ->
          pure DrvOutputMissing
        Nothing ->
          pure DrvOutputMissing
      where
        matchDet (Just b)
          | acceptOutput outputFilter b = DrvOutputResolved b (rdiChildDeps info)
        matchDet _ = DrvOutputMissing

    -- For an already-resolved derivation (no inputDrvs), recover build-time
    -- CA trace dependencies via inputSrcs -> deriver, matching only the
    -- output(s) whose realized path equals the specific inputSrc.
    resolveAlreadyResolvedInputs ::
      DerivationBasename ->
      Set Basename ->
      StateT GraphState m (Set TraceKey)
    resolveAlreadyResolvedInputs parentDrv inputSrcs = do
      srcInfos <- lift (envLookupResolvedInputDrvs env parentDrv inputSrcs)
      depSets <- for srcInfos $ \(ResolvedInputSrc outPath deriver) ->
        let outRef = outRefOf outPath
         in case deriver of
              InputDeriverPresent srcDrv ->
                resolveMatchingOutputsForPath srcDrv outPath
              InputDeriverAbsentCa absentDrv -> do
                addWarn (AbsentLocalDeriver outRef absentDrv)
                pure Set.empty
              InputDeriverNone -> pure Set.empty
              InputDeriverLookupFailed err -> do
                addWarn (LocalDeriverLookupFailed outRef err)
                pure Set.empty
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
          pure (Set.unions [deps | RootOutputResolved _ _ deps <- matches])

    -- Resolve all inputDrvs of a derivation. Fails the current node if any
    -- required input cannot resolve to a concrete store path.
    resolveInputDrvs ::
      [(DerivationBasename, DrvInputNode)] ->
      ResolveM m InputResolution
    resolveInputDrvs = foldM step (InputResolution Map.empty Set.empty)
      where
        step !acc (depBase, node) = do
          eDep <- lift (resolveDrvBase depBase)
          depInfo <-
            maybe
              (throwE (ResolveFailureDependencyUnresolved depBase))
              pure
              eDep
          resolveNodeOutputs depBase [] depInfo Set.empty node acc

    -- Recursively resolves direct outputs and arbitrarily nested dynamic
    -- derivation children (DrvInputNode trees of any depth).
    resolveNodeOutputs ::
      DerivationBasename ->
      [OutputName] ->
      ResolvedDrvInfo ->
      Set TraceKey ->
      DrvInputNode ->
      InputResolution ->
      ResolveM m InputResolution
    resolveNodeOutputs rootDrv chain drvInfo producerDeps node initial = do
      directAcc <-
        foldM resolveDirectOutput initial (Set.toAscList (dinOutputs node))
      foldM resolveChild directAcc (Map.toAscList (dinChildren node))
      where
        requireResolvedOutput outName =
          lift (resolveDrvOutput drvInfo outName) >>= \case
            DrvOutputResolved base deps -> pure (base, deps)
            DrvOutputMissing ->
              throwE (ResolveFailureOutputUnavailable (rdiResolvedDrv drvInfo) outName)
            DrvOutputFailed failure -> throwE failure

        resolveDirectOutput acc reqOut = do
          (outBase, effDeps) <- requireResolvedOutput reqOut
          let ref = InputRef rootDrv chain reqOut
          pure
            InputResolution
              { irRefs = Map.insert ref outBase (irRefs acc),
                irDeps = irDeps acc <> effDeps <> producerDeps
              }

        resolveChild acc (outName, childNode) = do
          (dynOutBase, prodDeps) <- requireResolvedOutput outName
          dynDrvBase <-
            maybe
              ( throwE $
                  ResolveFailureDynamicOutputNotDerivation
                    (rdiResolvedDrv drvInfo)
                    outName
                    dynOutBase
              )
              pure
              (parseDerivationBasename (renderBasename dynOutBase))
          eDynInfo <- lift (resolveDrvBase dynDrvBase)
          dynInfo <-
            maybe
              (throwE (ResolveFailureDependencyUnresolved dynDrvBase))
              pure
              eDynInfo
          let allProdDeps = producerDeps <> prodDeps
          childAcc <-
            resolveNodeOutputs
              rootDrv
              (chain <> [outName])
              dynInfo
              allProdDeps
              childNode
              acc
          lift $ do
            traces <- gets gsTraces
            let requestedChildOuts =
                  Set.toAscList (dinOutputs childNode <> Map.keysSet (dinChildren childNode))
            for_ requestedChildOuts $ \childOut -> do
              let childTk = TraceKey (rdiResolvedDrv dynInfo) childOut
              when (Map.member childTk traces) $
                addDeps (SourceTrace (rdiResolvedDrv dynInfo) childOut) allProdDeps
          pure childAcc

    lookupLocalTrace :: BuildTraceKey -> StateT GraphState m (Either ResolveFailure (Maybe BuildTraceValue))
    lookupLocalTrace btk = do
      let tk = TraceKey (drvBasename btk) (outputName btk)
      cache <- gets gsTraceCache
      case Map.lookup tk cache of
        Just (TraceMemoFound tv) -> pure (Right (Just tv))
        Just TraceMemoAbsent -> pure (Right Nothing)
        Just (TraceMemoFailed err) -> pure (Left (ResolveFailureTraceQuery btk err))
        Nothing ->
          lift (envLookupTrace env btk) >>= \case
            Right mVal -> do
              let memo = maybe TraceMemoAbsent TraceMemoFound mVal
              modify' $ \st -> st {gsTraceCache = Map.insert tk memo (gsTraceCache st)}
              pure (Right mVal)
            Left err -> do
              addWarn (BuildTraceQueryFailed btk err)
              modify' $ \st -> st {gsTraceCache = Map.insert tk (TraceMemoFailed err) (gsTraceCache st)}
              pure (Left (ResolveFailureTraceQuery btk err))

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
      modify' $ \st -> st {gsWarnings = prependWarning msg (gsWarnings st)}

    warnCaDisabledOnce drvRef = do
      latched <- gets (Set.member WarningLatchCaFeatureDisabled . gsWarningLatches)
      unless latched $ do
        modify' $ \st ->
          st
            { gsWarningLatches = Set.insert WarningLatchCaFeatureDisabled (gsWarningLatches st),
              gsWarnings = prependWarning (CaFeatureDisabled drvRef) (gsWarnings st)
            }

emptyRootResult :: GraphRoot -> RootResult
emptyRootResult root =
  RootResult
    { rrRoot = root,
      rrKeys = Set.empty,
      rrOutPaths = Set.empty,
      rrResolvedBases = Set.empty,
      rrWitness = mempty
    }

leafInfo :: DerivationBasename -> DrvSummary -> Set TraceKey -> ResolvedDrvInfo
leafInfo drvBase summary childDeps =
  ResolvedDrvInfo
    { rdiSummary = summary,
      rdiResolvedDrv = drvBase,
      rdiDetOuts = extractStaticOutputs (dsOutputs summary),
      rdiChildDeps = childDeps
    }

-- | Whether a derivation involves floating-CA outputs, deferred-IA outputs, or
-- dynamic derivation inputs.
isCaRelevantSummary :: DrvSummary -> Bool
isCaRelevantSummary summary = case classifyDrv summary of
  DrvResolutionNeedsInputs -> True
  DrvResolutionLeafFloating -> True
  DrvResolutionLeafDeferred -> True
  DrvResolutionImpure -> False
  DrvResolutionLeafStatic -> False
  DrvResolutionStatic -> False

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
          envCaSupport = CaSupported,
          envReadDrv = Identity . readDrv,
          envResolveDrv = \d m -> Identity (resolveDrv d m),
          envLookupTrace = \(BuildTraceKey d o) -> Identity (Right (value <$> Map.lookup (TraceKey d o) localTraces)),
          envLookupResolvedInputDrvs = \_ _ -> Identity []
        }
      rootDrvPaths
