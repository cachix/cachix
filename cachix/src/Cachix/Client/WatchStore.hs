module Cachix.Client.WatchStore
  ( startWorkers,
    startWorkersWithTraces,
    parseCaLockPath,
  )
where

import Cachix.Client.BuildTrace qualified as BuildTrace
import Cachix.Client.CNix (logStorePathWarning, queryBuildTrace, resolveStorePath)
import Cachix.Client.Push
import Cachix.Client.PushQueue qualified as PushQueue
import Cachix.Nix.BuildTrace (BuildTraceKey (..), BuildTraceValue (..))
import Cachix.Nix.StorePath (DerivationBasename, OutputName, parseDerivationBasename, parseOutputName, renderBasename)
import Control.Concurrent.Async qualified as Async
import Control.Concurrent.STM (modifyTVar', newTVarIO, readTVar)
import Control.Concurrent.STM.TBMQueue qualified as TBMQueue
import Control.Concurrent.STM.TBQueue qualified as TBQueue
import Control.Exception.Safe (catchAny)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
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
  deriving stock (Eq, Show)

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
  observedDrvsRef <- newIORef (Map.empty :: Map FilePath (UTCTime, ObservedDrvState))
  let onPathReady sp = do
        fpBytes <- Store.storePathToPath store sp
        let fp = toS (decodeUtf8With lenientDecode fpBytes :: Text)
        atomically $ TBMQueue.writeTBMQueue traceQueue fp
  Async.withAsync (traceWorker store numWorkers pushParams traceQueue observedDrvsRef onTraceChain) $ \workerAsync ->
    withManager
      ( \mgr ->
          PushQueue.startWorkersWithCallback
            numWorkers
            (producer store mgr observedDrvsRef)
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
  IORef (Map FilePath (UTCTime, ObservedDrvState)) ->
  (BuildTrace.ResolvedChain -> IO ()) ->
  IO ()
traceWorker store numWorkers pushParams queue observedDrvsRef onTraceChain = loop
  where
    loop =
      atomically (TBMQueue.readTBMQueue queue) >>= \case
        Nothing -> do
          -- Flush any remaining observed CA-relevant .drv paths on shutdown,
          -- uploading any missing realized NAR outputs before publishing traces.
          pending <- atomicModifyIORef' observedDrvsRef (\m -> (Map.empty, Map.toAscList m))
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
              drvChain <- collectReadyObservedDrvs store observedDrvsRef
              dispatchIfNonEmpty (BuildTrace.combineResolvedChains [outputChain, drvChain])
            )
            `catchAny` \err ->
              putErrText $ color Red $ "Error: build trace worker failed: " <> toS (displayException err)
          loop

    dispatchIfNonEmpty chain =
      unless (Map.null (BuildTrace.rcTraces chain) && Map.null (BuildTrace.rcDependencies chain) && null (BuildTrace.rcWarnings chain)) $
        onTraceChain chain

    filterPendingCa s entries =
      fmap catMaybes $
        for entries $ \(fp, (_, st)) -> case st of
          DrvCaRelevant -> pure (Just fp)
          DrvUnchecked -> do
            isCa <- BuildTrace.isCaRelevantDrv s fp
            pure (if isCa then Just fp else Nothing)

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
collectReadyObservedDrvs :: Store -> IORef (Map FilePath (UTCTime, ObservedDrvState)) -> IO BuildTrace.ResolvedChain
collectReadyObservedDrvs store observedDrvsRef = do
  now <- getCurrentTime
  snapshot <- readIORef observedDrvsRef
  if Map.null snapshot
    then pure BuildTrace.emptyResolvedChain
    else do
      let (expired, fresh) = Map.partition (\(ts, _) -> diffUTCTime now ts > observedDrvTTL) snapshot
      classified <- for (Map.toAscList fresh) $ \(fp, (ts, st)) -> case st of
        DrvCaRelevant -> pure (fp, ts, True, False)
        DrvUnchecked -> do
          isCa <- BuildTrace.isCaRelevantDrv store fp
          pure (fp, ts, isCa, True)
      let nonCa = Set.fromList [fp | (fp, _, False, _) <- classified]
          newlyConfirmedCa = Map.fromList [(fp, (ts, DrvCaRelevant)) | (fp, ts, True, True) <- classified]
          caCandidates = [fp | (fp, _, True, _) <- classified]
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
      unless (Set.null toDrop && Map.null newlyConfirmedCa) $
        atomicModifyIORef'
          observedDrvsRef
          (\m -> (Map.withoutKeys (Map.union newlyConfirmedCa m) toDrop, ()))
      pure chain

producer :: Store -> WatchManager -> IORef (Map FilePath (UTCTime, ObservedDrvState)) -> PushQueue.Queue -> IO (IO ())
producer store mgr observedDrvsRef queue = do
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
          . queueStorePathAction store storeDirPath observedDrvsRef queue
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

queueStorePathAction :: Store -> FilePath -> IORef (Map FilePath (UTCTime, ObservedDrvState)) -> PushQueue.Queue -> Event -> IO ()
queueStorePathAction store storeDirPath observedDrvsRef queue (Removed lockFile _ _) = do
  let filePath = dropLast 5 lockFile
  if ".drv" `isSuffixOf` filePath
    then do
      now <- getCurrentTime
      atomicModifyIORef' observedDrvsRef (\m -> (Map.insert filePath (now, DrvUnchecked) m, ()))
    else case parseCaLockPath filePath of
      Just (drvBase, outName) ->
        -- Floating-CA derivation build finished: Nix locked <resolved>.drv.<out>.lock.
        -- Resolve the realized output path via the local build trace DB and queue it.
        queryBuildTrace store (BuildTraceKey drvBase outName) >>= \case
          Right (Just (BuildTraceValue outBase _)) -> do
            let outPath = storeDirPath </> toS (renderBasename outBase)
            queueOutput outPath
          _ ->
            -- Failed or cancelled builds also remove their .drv.<out>.lock without registering a trace.
            pass
      Nothing ->
        queueOutput filePath
  where
    queueOutput fp =
      resolveStorePath store fp >>= \case
        Left err -> logStorePathWarning fp err
        Right p -> atomically $ TBQueue.writeTBQueue queue p
queueStorePathAction _ _ _ _ _ = return ()

dropLast :: Int -> [a] -> [a]
dropLast index xs = take (length xs - index) xs

-- we queue store paths after their lock has been removed
filterStoreLockEvents :: ActionPredicate
filterStoreLockEvents (Removed fp _ _)
  | ".lock" `isSuffixOf` fp = True
filterStoreLockEvents _ = False
