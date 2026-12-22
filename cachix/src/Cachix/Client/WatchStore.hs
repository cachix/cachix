module Cachix.Client.WatchStore
  ( startWorkers,
    startWorkersWithTraces,
    parseCaLockPath,
  )
where

import Cachix.Client.CNix (logStorePathWarning, queryBuildTrace, resolveStorePath)
import Cachix.Client.Push
import Cachix.Client.PushQueue qualified as PushQueue
import Cachix.Nix.BuildTrace (BuildTraceKey (..), BuildTraceValue (..))
import Cachix.Nix.StorePath (DerivationBasename, OutputName, parseDerivationBasename, parseOutputName, renderBasename)
import Control.Concurrent.Async qualified as Async
import Control.Concurrent.STM (TVar, check, modifyTVar', newTVarIO, readTVar)
import Control.Concurrent.STM.TBMQueue qualified as TBMQueue
import Control.Concurrent.STM.TBQueue qualified as TBQueue
import Control.Exception.Safe (catchAny)
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.Set qualified as Set
import Data.Text qualified as T
import Hercules.CNix.Store (Store)
import Hercules.CNix.Store qualified as Store
import Protolude hiding (toS)
import Protolude.Conv (toS)
import System.Console.Pretty (Color (..), color)
import System.FSNotify
import System.FilePath (takeFileName, (</>))
import System.Systemd.Daemon qualified as Systemd

startWorkers :: Store -> Int -> PushParams IO () -> IO ()
startWorkers store numWorkers pushParams =
  startWorkersWithTraces store numWorkers pushParams (\_ -> pass)

-- | Watch the Nix store directory for newly realized store paths.
--
-- Store path outputs are queued for NAR upload as before, and also dispatched
-- to an asynchronous trace publisher worker (never blocking the FSNotify
-- callback thread) once the output lock file is removed (build finished).
startWorkersWithTraces :: Store -> Int -> PushParams IO () -> ([FilePath] -> IO ()) -> IO ()
startWorkersWithTraces store numWorkers pushParams onTracePaths = do
  void Systemd.notifyReady
  traceQueue <- TBMQueue.newTBMQueueIO 1024
  observedDrvsRef <- newIORef (Set.empty :: Set FilePath)
  Async.withAsync (traceWorker traceQueue observedDrvsRef onTracePaths) $ \workerAsync ->
    (withManager $ \mgr -> PushQueue.startWorkers numWorkers (producer store mgr traceQueue observedDrvsRef) pushParams)
      `finally` do
        atomically $ TBMQueue.closeTBMQueue traceQueue
        Async.wait workerAsync

traceWorker :: TBMQueue.TBMQueue FilePath -> IORef (Set FilePath) -> ([FilePath] -> IO ()) -> IO ()
traceWorker queue observedDrvsRef onTracePaths = loop
  where
    loop =
      atomically (TBMQueue.readTBMQueue queue) >>= \case
        Nothing -> do
          -- Flush any .drv paths observed during the session (including
          -- early-cutoff derivations that produced no new output lock event).
          pendingDrvs <- atomicModifyIORef' observedDrvsRef (\s -> (Set.empty, Set.toAscList s))
          unless (null pendingDrvs) $
            onTracePaths pendingDrvs `catchAny` \err ->
              putErrText $ color Red $ "Error: build trace worker failed: " <> toS (displayException err)
        Just firstPath -> do
          -- Coalesce any immediately available paths into one resolution pass.
          more <- atomically (drainAvailable queue [])
          pendingDrvs <- atomicModifyIORef' observedDrvsRef (\s -> (Set.empty, Set.toAscList s))
          onTracePaths (ordNub (firstPath : more <> pendingDrvs)) `catchAny` \err ->
            putErrText $ color Red $ "Error: build trace worker failed: " <> toS (displayException err)
          loop

    drainAvailable q acc =
      TBMQueue.tryReadTBMQueue q >>= \case
        Just (Just fp) -> drainAvailable q (fp : acc)
        _ -> pure (reverse acc)

producer :: Store -> WatchManager -> TBMQueue.TBMQueue FilePath -> IORef (Set FilePath) -> PushQueue.Queue -> IO (IO ())
producer store mgr traceQueue observedDrvsRef queue = do
  storeDirText <- decodeUtf8With lenientDecode <$> Store.storeDir store
  let storeDirPath = toS storeDirText
  inFlight <- newTVarIO (0 :: Int)
  putErrText $ "Watching " <> storeDirText <> " for new store paths ..."
  stopWatch <-
    watchDir
      mgr
      storeDirPath
      filterStoreLockEvents
      ( \ev ->
          bracket_
            (atomically $ modifyTVar' inFlight (+ 1))
            (atomically $ modifyTVar' inFlight (\n -> n - 1))
            (queueStorePathAction store storeDirPath traceQueue observedDrvsRef queue ev)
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
parseCaLockPath :: FilePath -> Maybe (DerivationBasename, OutputName)
parseCaLockPath fp =
  let base = toS (takeFileName fp) :: Text
      (prefix, rest) = T.breakOn ".drv." base
   in case T.stripPrefix ".drv." rest of
        Nothing -> Nothing
        Just outPart -> do
          drvBase <- parseDerivationBasename (prefix <> ".drv")
          outName <- parseOutputName outPart
          pure (drvBase, outName)

queueStorePathAction :: Store -> FilePath -> TBMQueue.TBMQueue FilePath -> IORef (Set FilePath) -> PushQueue.Queue -> Event -> IO ()
queueStorePathAction store storeDirPath traceQueue observedDrvsRef queue (Removed lockFile _ _) = do
  let filePath = dropLast 5 lockFile
  if ".drv" `isSuffixOf` filePath
    then atomicModifyIORef' observedDrvsRef (\s -> (Set.insert filePath s, ()))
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
        Right p -> do
          atomically $ TBQueue.writeTBQueue queue p
          void $ atomically $ TBMQueue.tryWriteTBMQueue traceQueue fp
queueStorePathAction _ _ _ _ _ _ = return ()

dropLast :: Int -> [a] -> [a]
dropLast index xs = take (length xs - index) xs

-- we queue store paths after their lock has been removed
filterStoreLockEvents :: ActionPredicate
filterStoreLockEvents (Removed fp _ _)
  | ".lock" `isSuffixOf` fp = True
filterStoreLockEvents _ = False
