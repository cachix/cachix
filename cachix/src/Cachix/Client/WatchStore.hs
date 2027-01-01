module Cachix.Client.WatchStore
  ( startWorkers,
    startWorkersWithTraces,
    parseCaLockPath,
    LockFileTarget (..),
    parseLockFileTarget,
    chainHasTraceWork,
  )
where

import Cachix.Client.BuildTrace qualified as BuildTrace
import Cachix.Client.CNix (logStorePathWarning, queryBuildTrace, resolveStorePath)
import Cachix.Client.Push
import Cachix.Client.PushQueue qualified as PushQueue
import Cachix.Nix.BuildTrace (BuildTraceKey (..), BuildTraceValue (..))
import Cachix.Nix.StorePath (DerivationBasename, OutputName, parseDerivationBasename, parseOutputName, renderBasename)
import Control.Concurrent.Async qualified as Async
import Control.Concurrent.STM (TVar, modifyTVar', newTVarIO, readTVar, readTVarIO, swapTVar)
import Control.Concurrent.STM.TBMQueue qualified as TBMQueue
import Control.Concurrent.STM.TBQueue qualified as TBQueue
import Control.Exception.Safe (catchAny)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Time (NominalDiffTime, UTCTime, diffUTCTime, getCurrentTime)
import Hercules.CNix.Store (Store)
import Hercules.CNix.Store qualified as Store
import Protolude hiding (toS)
import Protolude.Conv (toS)
import System.Console.Pretty (Color (..), color)
import System.FSNotify
import System.FilePath (takeFileName, (</>))
import System.Systemd.Daemon qualified as Systemd

-- | Maximum time an unresolved @.drv@ path is retained in memory in
-- long-running @cachix watch-store@ sessions before being evicted.
observedDrvTTL :: NominalDiffTime
observedDrvTTL = 600

-- | Explicit classification state of an observed @.drv@ path in @watch-store@.
data ObservedDrvState
  = DrvUnchecked
  | DrvCaRelevant
  | DrvNotCaRelevant
  deriving stock (Eq, Show)

-- | An observed derivation with its observation time and classification.
data ObservedDrv = ObservedDrv
  { odObservedAt :: !UTCTime,
    odState :: !ObservedDrvState
  }
  deriving stock (Eq, Show)

-- | Visibly owned shared state for observed derivations.
newtype ObservedDrvTracker = ObservedDrvTracker (TVar (Map FilePath ObservedDrv))

newObservedDrvTracker :: IO ObservedDrvTracker
newObservedDrvTracker = ObservedDrvTracker <$> newTVarIO Map.empty

observeDrv :: ObservedDrvTracker -> FilePath -> UTCTime -> IO ()
observeDrv (ObservedDrvTracker tracker) drvPath observedAt =
  atomically $ modifyTVar' tracker (Map.insert drvPath (ObservedDrv observedAt DrvUnchecked))

takeObservedDrvs :: ObservedDrvTracker -> IO (Map FilePath ObservedDrv)
takeObservedDrvs (ObservedDrvTracker tracker) = atomically $ swapTVar tracker Map.empty

classifyObservedDrv :: Store -> FilePath -> ObservedDrv -> IO ObservedDrv
classifyObservedDrv store drvPath observed =
  case odState observed of
    DrvUnchecked -> do
      isCa <- BuildTrace.isCaRelevantDrv store drvPath
      pure observed {odState = if isCa then DrvCaRelevant else DrvNotCaRelevant}
    _ -> pure observed

-- | Whether a resolved chain has trace data worth publishing.
chainHasTraceWork :: BuildTrace.ResolvedChain -> Bool
chainHasTraceWork = BuildTrace.resolvedChainHasWork

startWorkers :: Store -> Int -> PushParams IO () -> IO ()
startWorkers store numWorkers pushParams =
  startWorkersWithTraces store numWorkers pushParams (const pass)

-- | Watch the Nix store directory for newly realized store paths.
--
-- Store path outputs are uploaded via 'PushQueue', and their build traces are
-- resolved and dispatched to an asynchronous trace worker strictly after the
-- NAR closure has been uploaded or verified present on the cache.
startWorkersWithTraces :: Store -> Int -> PushParams IO () -> (BuildTrace.ResolvedChain -> IO ()) -> IO ()
startWorkersWithTraces store numWorkers pushParams onTraceChain = do
  void Systemd.notifyReady
  traceQueue <- TBMQueue.newTBMQueueIO 100_000
  observedDrvTracker <- newObservedDrvTracker
  let onPathReady sp = do
        fpBytes <- Store.storePathToPath store sp
        let fp = toS (decodeUtf8With lenientDecode fpBytes :: Text)
        atomically $ TBMQueue.writeTBMQueue traceQueue fp
  Async.withAsync (traceWorker store numWorkers pushParams traceQueue observedDrvTracker onTraceChain) $ \workerAsync ->
    withManager
      ( \mgr ->
          PushQueue.startWorkersWithCallback
            numWorkers
            (producer store mgr observedDrvTracker)
            pushParams
            onPathReady
      )
      `finally` do
        atomically $ TBMQueue.closeTBMQueue traceQueue
        Async.wait workerAsync

traceWorker ::
  Store ->
  Int ->
  PushParams IO () ->
  TBMQueue.TBMQueue FilePath ->
  ObservedDrvTracker ->
  (BuildTrace.ResolvedChain -> IO ()) ->
  IO ()
traceWorker store numWorkers pushParams queue observedDrvTracker onTraceChain = loop
  where
    loop =
      atomically (TBMQueue.readTBMQueue queue) >>= \case
        Nothing -> do
          -- Flush any remaining observed CA-relevant .drv paths on shutdown,
          -- uploading any missing realized NAR outputs before publishing traces.
          pending <- takeObservedDrvs observedDrvTracker
          caDrvs <- filterPendingCa store pending
          unless (null caDrvs) $
            ( do
                BuildTrace.PushPlan {..} <- BuildTrace.planPushTargets store True caDrvs
                unless (null ppValidPaths) $
                  void $
                    pushClosure (mapConcurrentlyBounded numWorkers) pushParams ppValidPaths
                dispatchIfNonEmpty ppChain
            )
              `catchAny` \err ->
                putErrText $ color Red $ "Error: build trace worker failed: " <> toS (displayException err)
        Just firstPath -> do
          -- Coalesce any immediately available uploaded paths into one pass.
          more <- atomically (drainAvailable queue [])
          ( do
              outputChain <- BuildTrace.resolveChain store (ordNub (firstPath : more))
              drvChain <- collectReadyObservedDrvs store observedDrvTracker
              dispatchIfNonEmpty (BuildTrace.combineResolvedChains [outputChain, drvChain])
            )
            `catchAny` \err ->
              putErrText $ color Red $ "Error: build trace worker failed: " <> toS (displayException err)
          loop

    dispatchIfNonEmpty chain =
      unless (not (chainHasTraceWork chain) && null (BuildTrace.rcWarnings chain)) $
        onTraceChain chain

    filterPendingCa s entries =
      fmap catMaybes $
        for (Map.toAscList entries) $ \(fp, entry) -> do
          classified <- classifyObservedDrv s fp entry
          pure $ if odState classified == DrvCaRelevant then Just fp else Nothing

    drainAvailable q acc =
      TBMQueue.tryReadTBMQueue q >>= \case
        Just (Just fp) -> drainAvailable q (fp : acc)
        _ -> pure (reverse acc)

-- | Resolve observed @.drv@ paths that have realized without dropping
-- in-flight CA builds:
--
-- * Evicts entries older than 'observedDrvTTL'.
-- * Checks 'isCaRelevantDrv' at most once per @.drv@ and drops non-CA entries immediately.
-- * Removes realized CA derivations from the map and returns their resolved chain directly.
collectReadyObservedDrvs :: Store -> ObservedDrvTracker -> IO BuildTrace.ResolvedChain
collectReadyObservedDrvs store (ObservedDrvTracker tracker) = do
  now <- getCurrentTime
  snapshot <- readTVarIO tracker
  if Map.null snapshot
    then pure BuildTrace.emptyResolvedChain
    else do
      let (expired, fresh) = Map.partition (\e -> diffUTCTime now (odObservedAt e) > observedDrvTTL) snapshot
      classified <- Map.traverseWithKey (classifyObservedDrv store) fresh
      let caCandidates = [fp | (fp, e) <- Map.toAscList classified, odState e == DrvCaRelevant]
          nonCa = Set.fromList [fp | (fp, e) <- Map.toAscList classified, odState e == DrvNotCaRelevant]
      chain <-
        if null caCandidates
          then pure BuildTrace.emptyResolvedChain
          else BuildTrace.resolveChain store caCandidates
      let realizedDrvs = BuildTrace.rcCaDrvInputs chain
          realized =
            Set.fromList
              [ fp
              | fp <- caCandidates,
                Just drvBase <- [parseDerivationBasename (toS (takeFileName fp))],
                Set.member drvBase realizedDrvs
              ]
          toDrop = Map.keysSet expired <> nonCa <> realized
          updateEntry fp currentEntry =
            case Map.lookup fp snapshot of
              Just observed
                | odObservedAt observed == odObservedAt currentEntry ->
                    fromMaybe currentEntry (Map.lookup fp classified)
              _ -> currentEntry
      atomically $ modifyTVar' tracker $ \current ->
        let updated = Map.mapWithKey updateEntry current
            stillMatchesSnapshot fp entry =
              case Map.lookup fp snapshot of
                Just observed -> odObservedAt observed == odObservedAt entry
                Nothing -> False
            toDropCurrent = Set.filter (\fp -> maybe False (stillMatchesSnapshot fp) (Map.lookup fp updated)) toDrop
         in Map.withoutKeys updated toDropCurrent
      pure chain

producer :: Store -> WatchManager -> ObservedDrvTracker -> PushQueue.Queue -> IO (IO ())
producer store mgr observedDrvTracker queue = do
  storeDirText <- decodeUtf8With lenientDecode <$> Store.storeDir store
  let storeDirPath = toS storeDirText
  inFlight <- newTVarIO (0 :: Int)
  putErrText $ "Watching " <> storeDirText <> " for new store paths ..."
  stopWatch <-
    watchDir
      mgr
      storeDirPath
      filterStoreLockEvents
      ( bracket_
          (atomically $ modifyTVar' inFlight (+ 1))
          (atomically $ modifyTVar' inFlight (\n -> n - 1))
          . queueStorePathAction store storeDirPath observedDrvTracker queue
      )
  pure $ do
    -- Allow kernel-buffered inotify events from a just-finished build to be
    -- dispatched before removing the watch, then wait for in-flight callbacks
    -- to finish queueing paths before PushQueue checks if its queues are empty.
    threadDelay 100_000
    stopWatch
    atomically $ readTVar inFlight >>= check . (== 0)

-- | Parse a floating-CA derivation lock path (after stripping @.lock@),
-- which Nix creates as @<storeDir>/<resolved-drv>.drv.<outputName>.lock@.
--
-- Splits on the *last* @.drv.@ occurrence so derivation names containing
-- @.drv.@ still parse correctly.
parseCaLockPath :: FilePath -> Maybe (DerivationBasename, OutputName)
parseCaLockPath fp =
  let base = toS (takeFileName fp) :: Text
      (prefixWithSep, outPart) = T.breakOnEnd ".drv." base
   in case T.stripSuffix "." prefixWithSep of
        Nothing -> Nothing
        Just drvPart -> do
          drvBase <- parseDerivationBasename drvPart
          outName <- parseOutputName outPart
          pure (drvBase, outName)

-- | Identify what kind of store path a removed @.lock@ file refers to.
data LockFileTarget
  = LockFileDrv FilePath
  | LockFileCaOutput DerivationBasename OutputName
  | LockFileOutput FilePath
  deriving stock (Eq, Show)

-- | Parse a removed store lock path without partial string slicing.
parseLockFileTarget :: FilePath -> Maybe LockFileTarget
parseLockFileTarget lockFile = do
  withoutLock <- T.stripSuffix ".lock" (toS lockFile :: Text)
  let filePath = toS withoutLock :: FilePath
  pure $
    if ".drv" `isSuffixOf` filePath
      then LockFileDrv filePath
      else case parseCaLockPath filePath of
        Just (drvBase, outName) -> LockFileCaOutput drvBase outName
        Nothing -> LockFileOutput filePath

queueStorePathAction :: Store -> FilePath -> ObservedDrvTracker -> PushQueue.Queue -> Event -> IO ()
queueStorePathAction store storeDirPath observedDrvTracker queue (Removed lockFile _ _) =
  case parseLockFileTarget lockFile of
    Just (LockFileDrv drvPath) -> do
      now <- getCurrentTime
      observeDrv observedDrvTracker drvPath now
    Just (LockFileCaOutput drvBase outName) ->
      -- Floating-CA derivation build finished: Nix locked <resolved>.drv.<out>.lock.
      -- Resolve the realized output path via the local build trace DB and queue it.
      queryBuildTrace store (BuildTraceKey drvBase outName) >>= \case
        Right (Just (BuildTraceValue outBase _)) -> do
          let outPath = storeDirPath </> toS (renderBasename outBase)
          queueOutput outPath
        _ ->
          -- Failed or cancelled builds also remove their .drv.<out>.lock without registering a trace.
          pass
    Just (LockFileOutput filePath) ->
      queueOutput filePath
    Nothing -> pass
  where
    queueOutput fp =
      resolveStorePath store fp >>= \case
        Left err -> logStorePathWarning fp err
        Right p -> atomically $ TBQueue.writeTBQueue queue p
queueStorePathAction _ _ _ _ _ = return ()

-- we queue store paths after their lock has been removed
filterStoreLockEvents :: ActionPredicate
filterStoreLockEvents (Removed fp _ _) = isJust (parseLockFileTarget fp)
filterStoreLockEvents _ = False
