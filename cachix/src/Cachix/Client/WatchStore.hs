module Cachix.Client.WatchStore
  ( startWorkers,
    startWorkersWithTraces,
  )
where

import Cachix.Client.CNix (logStorePathWarning, resolveStorePath)
import Cachix.Client.Push
import Cachix.Client.PushQueue qualified as PushQueue
import Control.Concurrent.Async qualified as Async
import Control.Concurrent.STM.TBMQueue qualified as TBMQueue
import Control.Concurrent.STM.TBQueue qualified as TBQueue
import Control.Exception.Safe (catchAny)
import Hercules.CNix.Store (Store)
import Hercules.CNix.Store qualified as Store
import Protolude hiding (toS)
import Protolude.Conv (toS)
import System.Console.Pretty (Color (..), color)
import System.FSNotify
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
  Async.withAsync (traceWorker traceQueue onTracePaths) $ \workerAsync ->
    (withManager $ \mgr -> PushQueue.startWorkers numWorkers (producer store mgr traceQueue) pushParams)
      `finally` do
        atomically $ TBMQueue.closeTBMQueue traceQueue
        Async.wait workerAsync

traceWorker :: TBMQueue.TBMQueue FilePath -> ([FilePath] -> IO ()) -> IO ()
traceWorker queue onTracePaths = loop
  where
    loop =
      atomically (TBMQueue.readTBMQueue queue) >>= \case
        Nothing -> pass
        Just firstPath -> do
          -- Coalesce any immediately available paths into one resolution pass.
          more <- atomically (drainAvailable queue [])
          onTracePaths (firstPath : more) `catchAny` \err ->
            putErrText $ color Yellow $ "Warning: build trace worker error: " <> toS (displayException err)
          loop

    drainAvailable q acc =
      TBMQueue.tryReadTBMQueue q >>= \case
        Just (Just fp) -> drainAvailable q (fp : acc)
        _ -> pure (reverse acc)

producer :: Store -> WatchManager -> TBMQueue.TBMQueue FilePath -> PushQueue.Queue -> IO (IO ())
producer store mgr traceQueue queue = do
  storeDirText <- decodeUtf8With lenientDecode <$> Store.storeDir store
  let storeDirPath = toS storeDirText
  putErrText $ "Watching " <> storeDirText <> " for new store paths ..."
  watchDir mgr storeDirPath filterStoreLockEvents (queueStorePathAction store traceQueue queue)

queueStorePathAction :: Store -> TBMQueue.TBMQueue FilePath -> PushQueue.Queue -> Event -> IO ()
queueStorePathAction store traceQueue queue (Removed lockFile _ _) = do
  let filePath = dropLast 5 lockFile
  -- Only queue realized output store paths (not .drv files whose lock is
  -- released at evaluation time before the build has even started).
  unless (".drv" `isSuffixOf` filePath) $
    resolveStorePath store filePath >>= \case
      Left err -> logStorePathWarning filePath err
      Right p -> do
        atomically $ TBQueue.writeTBQueue queue p
        void $ atomically $ TBMQueue.tryWriteTBMQueue traceQueue filePath
queueStorePathAction _ _ _ _ = return ()

dropLast :: Int -> [a] -> [a]
dropLast index xs = take (length xs - index) xs

-- we queue store paths after their lock has been removed
filterStoreLockEvents :: ActionPredicate
filterStoreLockEvents (Removed fp _ _)
  | ".lock" `isSuffixOf` fp = True
filterStoreLockEvents _ = False
