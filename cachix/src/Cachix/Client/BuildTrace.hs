{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DuplicateRecordFields #-}

-- | Content-addressed derivation build trace resolution and publishing facade.
--
-- Pure ATerm parsing/resolution lives in "Cachix.Client.BuildTrace.ATerm",
-- pure/effect-polymorphic graph resolution lives in
-- "Cachix.Client.BuildTrace.Graph", and typed V3 HTTP publishing lives in
-- "Cachix.Client.BuildTrace.Client". This module wires the IO edges (Nix C++
-- store queries via "Cachix.Client.CNix" and filesystem @.drv@ reads).
module Cachix.Client.BuildTrace
  ( -- * Resolved trace chain
    ResolvedChain (..),
    emptyResolvedChain,
    ResolveWarning (..),
    renderResolveWarning,
    resolveChain,
    resolvePinTraceRoots,

    -- * Publishing
    PublishOutcomeReport (..),
    emptyPublishOutcomeReport,
    publishResolvedChain,
    queryMissingBuildTraces,
    publishBuildTraceBatch,
    signBuildTrace,
    resolveSigningKeyName,

    -- * Pure ATerm parsing & resolution (re-exported for testing)
    ParsedDrv (..),
    DrvOutput (..),
    InputDrvNode (..),
    parseATermDrv,
    parseATermDrvBytes,
    renderATermDrv,
    renderATermDrvBytes,
    downstreamPlaceholder,
    computedPlaceholder,
    resolveDerivationInMemory,
    ResolveEnv (..),
    resolveGraphM,
    resolveGraphPure,
    iaHubMinDeps,
    splitDependencies,
    planPublishBatches,
  )
where

import Cachix.API.V3.BuildTraces (TraceKey (..))
import Cachix.Client.BuildTrace.ATerm
import Cachix.Client.BuildTrace.Client
import Cachix.Client.BuildTrace.Graph
import Cachix.Client.CNix qualified as CNix
import Cachix.Nix.BuildTrace (BuildTrace (..), BuildTraceKey (..), BuildTraceValue (..))
import Cachix.Nix.StorePath (parseBasename)
import Control.Exception.Safe (catchAny)
import Data.ByteString qualified as BS
import Data.List (partition)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Hercules.CNix.Store (Store, StorePath)
import Hercules.CNix.Store qualified as Store
import Protolude hiding (toS)
import Protolude.Conv (toS)
import System.Directory (doesFileExist)
import System.FilePath (takeFileName)

-- | Resolve build traces and 1-hop dependency edges for a mix of @.drv@ paths
-- and realized output store paths using the Nix C++ store API (no @nix@ CLI
-- subprocesses).
resolveChain :: Store -> [FilePath] -> IO ResolvedChain
resolveChain _ [] = pure emptyResolvedChain
resolveChain store rawPaths = do
  storeDir <- decodeUtf8With lenientDecode <$> Store.storeDir store
  let (drvInputs, outputInputs) = partition (".drv" `isSuffixOf`) rawPaths
  (derivedDrvs, deriverWarnings) <- resolveOutputDerivers store outputInputs
  let allDrvInputs = ordNub (drvInputs <> derivedDrvs)
  if null allDrvInputs
    then pure emptyResolvedChain {rcWarnings = deriverWarnings}
    else do
      let env =
            ResolveEnv
              { envStoreDir = storeDir,
                envLoadDrv = loadDrvFromDisk,
                envLookupTrace = \btk -> first CNix.msg <$> CNix.queryBuildTrace store btk,
                envLookupResolvedInputDrvs = \_ srcs -> collectResolvedInputDrvs store (Set.toList srcs)
              }
      chain <- resolveGraphM env allDrvInputs
      pure chain {rcWarnings = deriverWarnings <> rcWarnings chain}

loadDrvFromDisk :: FilePath -> IO (Either Text ParsedDrv)
loadDrvFromDisk fp = do
  exists <- doesFileExist fp
  if not exists
    then pure (Left "derivation file not found on disk")
    else do
      eBytes <- (Right <$> BS.readFile fp) `catchAny` (pure . Left . toS . displayException)
      pure (eBytes >>= parseATermDrvBytes)

resolveOutputDerivers :: Store -> [FilePath] -> IO ([FilePath], [ResolveWarning])
resolveOutputDerivers store outputPaths = do
  results <- for outputPaths $ \fp ->
    ( do
        sp <- Store.followLinksToStorePath store (encodeUtf8 (toS fp :: Text))
        pi' <- Store.queryPathInfo store sp
        mDeriver <- Store.validPathInfoDeriver store pi'
        case mDeriver of
          Nothing ->
            pure (Nothing, Just (MissingLocalDeriver fp))
          Just drvSp -> do
            drvBytes <- Store.storePathToPath store drvSp
            let drvFp = toS (decodeUtf8With lenientDecode drvBytes :: Text)
            exists <- doesFileExist drvFp
            if exists
              then pure (Just drvFp, Nothing)
              else pure (Nothing, Just (AbsentLocalDeriver fp drvFp))
    )
      `CNix.catchNixError` (\err -> pure (Nothing, Just (DerivationLoadFailed fp (CNix.msg err))))
  pure (catMaybes (map fst results), catMaybes (map snd results))

collectResolvedInputDrvs :: Store -> [FilePath] -> IO [FilePath]
collectResolvedInputDrvs store inputSrcs = do
  found <- for inputSrcs $ \srcFp ->
    ( do
        sp <- Store.parseStorePath store (encodeUtf8 (toS srcFp :: Text))
        valid <- Store.isValidPath store sp
        if not valid
          then pure Nothing
          else do
            pi' <- Store.queryPathInfo store sp
            mDeriver <- Store.validPathInfoDeriver store pi'
            case mDeriver of
              Nothing -> pure Nothing
              Just drvSp -> do
                drvBytes <- Store.storePathToPath store drvSp
                let drvFp = toS (decodeUtf8With lenientDecode drvBytes :: Text)
                exists <- doesFileExist drvFp
                pure (if exists then Just drvFp else Nothing)
    )
      `CNix.catchNixError` const (pure Nothing)
  pure (ordNub (catMaybes found))

-- | Discover the build trace root key(s) for @cachix pin@ matching the exact
-- pinned store path.
resolvePinTraceRoots :: Store -> StorePath -> IO (Maybe [BuildTraceKey])
resolvePinTraceRoots store sp = do
  pathBytes <- Store.storePathToPath store sp
  let fp = toS (decodeUtf8With lenientDecode pathBytes :: Text)
      mTargetBase = parseBasename (toS (takeFileName fp))
  chain <- resolveChain store [fp]
  let matching =
        case mTargetBase of
          Nothing -> rcRootKeys chain
          Just targetBase ->
            [ tk
            | tk <- rcRootKeys chain,
              Just bt <- [Map.lookup tk (rcTraces chain)],
              outPath (value bt) == targetBase
            ]
  pure $ case matching of
    [] -> Nothing
    ks -> Just [BuildTraceKey drv out | TraceKey drv out <- ks]
