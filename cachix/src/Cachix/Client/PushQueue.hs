{- Implements a queue with the following properties:

- waits for the queue to be fully pushed when exiting using ctrl-c (SIGINT)
- allows stopping the producer
- avoids pushing duplicate store paths

Use SIGINT to safely exit on demand.
-}
module Cachix.Client.PushQueue
  ( startWorkers,
    startWorkersWithCallback,
    Queue,
  )
where

import Cachix.Client.CNix (logStorePathWarning', validateStorePath)
import Cachix.Client.Push (getMissingPathsForClosure)
import Cachix.Client.Push qualified as Push
import Cachix.Client.Retry (retryAll)
import Control.Concurrent.Async
import Control.Concurrent.Extra (once)
import Control.Concurrent.STM (TVar, modifyTVar', newTVarIO, readTVar, writeTVar)
import Control.Concurrent.STM.Lock qualified as Lock
import Control.Concurrent.STM.TBQueue qualified as TBQueue
import Data.Set qualified as S
import Hercules.CNix.Store (StorePath)
import Protolude
import System.Posix.Signals qualified as Signals
import System.Systemd.Daemon qualified as Systemd

type Queue = TBQueue.TBQueue StorePath

-- | Coupled queue state, updated atomically as one STM record.
data QueueState = QueueState
  { qsQueryQueue :: Queue,
    qsPushQueue :: Queue,
    qsInProgress :: !Int,
    qsAlreadyQueued :: S.Set StorePath,
    qsLock :: !Lock.Lock
  }

newtype QueueWorkers = QueueWorkers (TVar QueueState)

data WorkerKind = PushWorker | QueryWorker
  deriving stock (Eq, Show)

data WorkerUnexpectedExit = WorkerUnexpectedExit WorkerKind
  deriving stock (Eq, Show)

instance Exception WorkerUnexpectedExit

worker :: Push.PushParams IO () -> QueueWorkers -> (StorePath -> IO ()) -> IO ()
worker pushParams (QueueWorkers stateVar) onPathReady =
  forever $
    bracket
      ( atomically $ do
          queueState <- readTVar stateVar
          storePath <- TBQueue.readTBQueue (qsPushQueue queueState)
          writeTVar stateVar queueState {qsInProgress = qsInProgress queueState + 1}
          pure storePath
      )
      ( \storePath -> atomically $
          modifyTVar' stateVar $ \queueState ->
            queueState
              { qsInProgress = qsInProgress queueState - 1,
                qsAlreadyQueued = S.delete storePath (qsAlreadyQueued queueState)
              }
      )
      ( \storePath -> do
          let store = Push.pushParamsStore pushParams
          validateStorePath store storePath >>= \case
            Left err -> logStorePathWarning' store storePath err
            Right validStorePath -> do
              (_, missingPaths) <- getMissingPathsForClosure pushParams [validStorePath]
              for_ missingPaths $ \missingPath ->
                retryAll $ Push.uploadStorePath pushParams missingPath
              onPathReady validStorePath
      )

-- NOTE: producer is responsible for signaling SIGINT upon termination
-- NOTE: producer should return an `IO ()` that should be a blocking operation for terminating it
startWorkers :: Int -> (Queue -> IO (IO ())) -> Push.PushParams IO () -> IO ()
startWorkers numWorkers mkProducer pushParams =
  startWorkersWithCallback numWorkers mkProducer pushParams (const pass)

-- | Like 'startWorkers', but invokes @onPathReady@ for each store path strictly
-- after its NAR closure has been uploaded (or verified already present on the
-- cache).
startWorkersWithCallback :: Int -> (Queue -> IO (IO ())) -> Push.PushParams IO () -> (StorePath -> IO ()) -> IO ()
startWorkersWithCallback numWorkers mkProducer pushParams onPathReady = do
  -- start query worker
  (newQueryQueue, newPushQueue, newLock) <-
    atomically $
      (,,) <$> TBQueue.newTBQueue 100_000 <*> TBQueue.newTBQueue 100_000 <*> Lock.new
  stateVar <-
    newTVarIO $
      QueueState
        { qsQueryQueue = newQueryQueue,
          qsPushQueue = newPushQueue,
          qsInProgress = 0,
          qsAlreadyQueued = S.empty,
          qsLock = newLock
        }
  let workers = QueueWorkers stateVar
  queryWorker <- async $ do
    queryLoop workers pushParams
    pure QueryWorker

  -- start push workers
  stopProducerCallback <- mkProducer newQueryQueue
  pushWorker <- async $ do
    replicateConcurrently_ numWorkers $ worker pushParams workers onPathReady
    pure PushWorker

  -- Gracefully shutdown the workers on interrupt
  let handler =
        Signals.CatchOnce $
          exitOnceQueueIsEmpty stopProducerCallback pushWorker queryWorker workers
  for_ [Signals.sigINT, Signals.sigTERM] $ \signal ->
    Signals.installHandler signal handler Nothing

  (_, result) <- waitAnyCatchCancel [pushWorker, queryWorker]
  case result of
    Left exc | fromException exc == Just StopWorker -> pure ()
    Left exc -> throwIO exc
    Right workerKind -> throwIO $ WorkerUnexpectedExit workerKind

data StopWorker = StopWorker
  deriving (Eq, Show)

instance Exception StopWorker

queryLoop :: QueueWorkers -> Push.PushParams IO () -> IO ()
queryLoop workers@(QueueWorkers stateVar) pushParams = do
  -- this blocks until item is available and doesn't remove it from the queue
  _ <- atomically $ do
    queueState <- readTVar stateVar
    TBQueue.peekTBQueue (qsQueryQueue queueState)
  lock <- atomically $ qsLock <$> readTVar stateVar
  Lock.with lock $ do
    queryQueue <- atomically $ qsQueryQueue <$> readTVar stateVar
    storePaths <- atomically $ TBQueue.flushTBQueue queryQueue
    (closurePaths, _) <- Push.getMissingPathsForClosure pushParams storePaths
    let closurePathSet = S.fromList closurePaths
    atomically $ do
      queueState <- readTVar stateVar
      let uncachedPaths = S.difference closurePathSet (qsAlreadyQueued queueState)
      for_ uncachedPaths $ TBQueue.writeTBQueue (qsPushQueue queueState)
      writeTVar stateVar queueState {qsAlreadyQueued = S.union uncachedPaths (qsAlreadyQueued queueState)}
  queryLoop workers pushParams

-- | Stop watching the store and push all pending store paths.
exitOnceQueueIsEmpty :: IO () -> Async WorkerKind -> Async WorkerKind -> QueueWorkers -> IO ()
exitOnceQueueIsEmpty stopProducerCallback pushWorker queryWorker (QueueWorkers stateVar) =
  join . once $ do
    putErrText "Stopped watching /nix/store and waiting for queue to empty ..."

    -- Skip uploading the remaining paths when run in an interruptible mask to avoid hanging on IO.
    getMaskingState >>= \case
      MaskedUninterruptible -> stopWorkers
      _ -> do
        void Systemd.notifyStopping
        stopProducerCallback
        go
  where
    -- We can safely skip calling the interrupt handler on Nix and
    -- avoid seeing the generic interrupt message.
    -- Nix only uses it to cancel file transfers, which we don't use.
    stopWorkers = do
      cancelWith queryWorker StopWorker
      cancelWith pushWorker StopWorker

    go = do
      (isDone, inprogress, queueLength) <- atomically $ do
        queueState <- readTVar stateVar
        pushQueueEmpty <- TBQueue.isEmptyTBQueue (qsPushQueue queueState)
        queryQueueEmpty <- TBQueue.isEmptyTBQueue (qsQueryQueue queueState)
        isLocked <- Lock.locked (qsLock queueState)
        let isDone = pushQueueEmpty && queryQueueEmpty && qsInProgress queueState == 0 && not isLocked
        if isDone
          then pure (True, qsInProgress queueState, 0)
          else do
            pushQueueLength <- TBQueue.lengthTBQueue (qsPushQueue queueState)
            pure (False, qsInProgress queueState, pushQueueLength)
      if isDone
        then do
          stopWorkers
          putErrText "Done."
        else do
          -- extend shutdown for another 90s
          void $ Systemd.notify False $ "EXTEND_TIMEOUT_USEC=" <> show (90 * 1000 * 1000 :: Int)
          putErrText $ "Waiting to finish: " <> show inprogress <> " pushing, " <> show queueLength <> " in queue"
          threadDelay (1000 * 1000)
          go
