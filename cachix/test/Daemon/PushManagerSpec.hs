module Daemon.PushManagerSpec where

import Cachix.API.V3Alpha.BuildTraces qualified as V3Alpha.BuildTraces
import Cachix.Client.BuildTrace qualified as BuildTrace
import Cachix.Client.Deprecation qualified as Deprecation
import Cachix.Client.Env qualified as Env
import Cachix.Client.OptionsParser (defaultPushOptions)
import Cachix.Client.Push (PushSecret (PushToken))
import Cachix.Daemon.Log qualified as Log
import Cachix.Daemon.NarinfoQuery (defaultNarinfoQueryOptions)
import Cachix.Daemon.Protocol qualified as Protocol
import Cachix.Daemon.Push qualified as Daemon.Push
import Cachix.Daemon.PushManager
import Cachix.Daemon.PushManager.PushJob qualified as PushJob
import Cachix.Daemon.ShutdownLatch qualified as ShutdownLatch
import Cachix.Daemon.TaskQueue qualified as TaskQueue
import Cachix.Daemon.Types.PushEvent (PushEvent (..), PushEventMessage (..))
import Cachix.Daemon.Types.PushManager
import Cachix.Nix.BuildTrace (BuildTrace (..), BuildTraceKey (..), BuildTraceValue (..))
import Cachix.Nix.StorePath (parseBasename, parseDerivationBasename, parseOutputName)
import Cachix.Types.BinaryCache qualified as BinaryCache
import Cachix.Types.Permission (Permission (Write))
import Control.Concurrent.Async qualified as Async
import Control.Concurrent.MVar qualified as MVar
import Control.Concurrent.STM.TVar
import Control.Monad (fail)
import Control.Retry (defaultRetryStatus)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Time (getCurrentTime)
import Hercules.CNix qualified as CNix
import Protolude
import Servant.Auth.Client (Token (Token))
import System.IO.Temp (withSystemTempDirectory)
import System.Timeout qualified as Timeout
import Test.Hspec

instance MonadFail PushManager where
  fail msg = liftIO (expectationFailure msg) >> mzero

spec :: Spec
spec = do
  describe "push job" $ do
    it "starts in the queued state" $ do
      let request = requestFor ["foo", "bar"]
      pushJob <- PushJob.new request
      PushJob.status pushJob `shouldBe` Queued
      PushJob.isQueued pushJob `shouldBe` True
      PushJob.buildTraceState pushJob `shouldBe` Just TracesUnplanned

    it "can be resolved" $ do
      let request = requestFor ["foo", "bar"]
          pathSet = Set.fromList ["foo", "bar"]
          closure = PushJob.ResolvedClosure pathSet pathSet
      initPushJob <- PushJob.new request
      timestamp <- getCurrentTime
      let pushJob = PushJob.populateQueue closure timestamp initPushJob
      PushJob.status <$> pushJob `shouldBe` Just Running
      PushJob.isRunning <$> pushJob `shouldBe` Just True
      PushJob.queue <$> pushJob `shouldBe` Just pathSet
      PushJob.result <$> pushJob `shouldBe` Just mempty

    it "marks paths as pushed" $
      do
        let request = requestFor ["foo", "bar"]
            pathSet = Set.fromList ["foo", "bar"]
            closure = PushJob.ResolvedClosure pathSet pathSet
        timestamp <- getCurrentTime

        initPushJob <- PushJob.new request

        let pushJob =
              PushJob.populateQueue closure timestamp initPushJob
                >>= PushJob.markStorePathPushed "foo"
        PushJob.status <$> pushJob `shouldBe` Just Running
        PushJob.queue <$> pushJob `shouldBe` Just (Set.fromList ["bar"])
        PushJob.result <$> pushJob
          `shouldBe` Just
            PushJob.PushResult
              { PushJob.prFailedPaths = mempty,
                PushJob.prPushedPaths = Set.fromList ["foo"],
                PushJob.prSkippedPaths = mempty
              }

    it "tracks explicit BuildTraceState transitions on a push job" $ do
      let drv = fromMaybe (panic "bad drv") (parseDerivationBasename "00000000000000000000000000000001-ca.drv")
          outName = fromMaybe (panic "bad out") (parseOutputName "out")
          outBase = fromMaybe (panic "bad base") (parseBasename "11111111111111111111111111111111-ca")
          tk = V3Alpha.BuildTraces.TraceKey drv outName
          chain =
            BuildTrace.emptyResolvedChain
              { BuildTrace.rcTraces = Map.singleton tk (BuildTrace (BuildTraceKey drv outName) (BuildTraceValue outBase []))
              }
      initPushJob <- PushJob.new (requestFor ["foo"])
      PushJob.buildTraceState initPushJob `shouldBe` Just TracesUnplanned
      PushJob.hasPendingTraces initPushJob `shouldBe` False
      preResolvedJob <- PushJob.newWithResolvedTraces (requestFor ["foo"]) chain
      PushJob.buildTraceState preResolvedJob `shouldBe` Just (TracesPreResolved chain)
      PushJob.hasPendingTraces preResolvedJob `shouldBe` False
      let withChain = PushJob.setPlannedTraces chain initPushJob
      (withChain >>= PushJob.buildTraceState) `shouldBe` Just (TracesPending chain)
      PushJob.hasPendingTraces <$> withChain `shouldBe` Just True
      let done = withChain >>= PushJob.markBuildTracesDone
      (done >>= PushJob.buildTraceState) `shouldBe` Just TracesDone
      PushJob.hasPendingTraces <$> done `shouldBe` Just False

    it "marks paths as failed" $
      do
        let request = requestFor ["foo", "bar"]
            pathSet = Set.fromList ["foo", "bar"]
            closure = PushJob.ResolvedClosure pathSet pathSet

        timestamp <- getCurrentTime
        initPushJob <- PushJob.new request
        let pushJob =
              PushJob.populateQueue closure timestamp initPushJob
                >>= PushJob.markStorePathFailed "foo"
        PushJob.status <$> pushJob `shouldBe` Just Running
        PushJob.queue <$> pushJob `shouldBe` Just (Set.fromList ["bar"])
        PushJob.result <$> pushJob
          `shouldBe` Just
            PushJob.PushResult
              { PushJob.prFailedPaths = Set.fromList ["foo"],
                PushJob.prPushedPaths = mempty,
                PushJob.prSkippedPaths = mempty
              }

    it "unmark paths as failed after successful retry" $
      do
        let request = requestFor ["foo", "bar"]
            pathSet = Set.fromList ["foo", "bar"]
            closure = PushJob.ResolvedClosure pathSet pathSet

        timestamp <- getCurrentTime
        initPushJob <- PushJob.new request
        let pushJob =
              PushJob.populateQueue closure timestamp initPushJob
                >>= PushJob.markStorePathFailed "foo"
                >>= PushJob.markStorePathPushed "foo"
        PushJob.status <$> pushJob `shouldBe` Just Running
        PushJob.result <$> pushJob
          `shouldBe` Just
            PushJob.PushResult
              { PushJob.prFailedPaths = mempty,
                PushJob.prPushedPaths = Set.fromList ["foo"],
                PushJob.prSkippedPaths = mempty
              }

    it "records terminal transitions with their timestamps" $ do
      timestamp <- getCurrentTime
      initPushJob <- PushJob.new (requestFor ["foo"])
      let closure = PushJob.ResolvedClosure (Set.singleton "foo") (Set.singleton "foo")
          running = PushJob.populateQueue closure timestamp initPushJob
          completed = running >>= PushJob.complete timestamp
          failed = running >>= PushJob.fail timestamp
          queuedFailed = PushJob.fail timestamp initPushJob
      PushJob.complete timestamp initPushJob `shouldBe` Nothing
      fmap PushJob.status completed `shouldBe` Just Completed
      fmap PushJob.completedAt completed `shouldBe` Just (Just timestamp)
      fmap PushJob.buildTraceState completed `shouldBe` Just Nothing
      fmap PushJob.status failed `shouldBe` Just Failed
      fmap PushJob.completedAt failed `shouldBe` Just (Just timestamp)
      fmap PushJob.status queuedFailed `shouldBe` Just Failed
      fmap PushJob.startedAt queuedFailed `shouldBe` Just Nothing
      fmap PushJob.completedAt queuedFailed `shouldBe` Just (Just timestamp)

    it "rejects transitions once a job is terminal" $ do
      timestamp <- getCurrentTime
      initPushJob <- PushJob.new (requestFor ["foo"])
      let closure = PushJob.ResolvedClosure (Set.singleton "foo") (Set.singleton "foo")
          completedJob = PushJob.populateQueue closure timestamp initPushJob >>= PushJob.complete timestamp
          failedJob = PushJob.populateQueue closure timestamp initPushJob >>= PushJob.fail timestamp
      completedJob `shouldSatisfy` maybe False PushJob.isCompleted
      failedJob `shouldSatisfy` maybe False PushJob.isFailed
      forM_ [completedJob, failedJob] $ \terminalJob -> do
        (terminalJob >>= PushJob.populateQueue closure timestamp) `shouldBe` Nothing
        (terminalJob >>= PushJob.markStorePathPushed "foo") `shouldBe` Nothing
        (terminalJob >>= PushJob.markStorePathFailed "foo") `shouldBe` Nothing
        (terminalJob >>= PushJob.setPlannedTraces BuildTrace.emptyResolvedChain) `shouldBe` Nothing
        (terminalJob >>= PushJob.markBuildTracesDone) `shouldBe` Nothing
        (terminalJob >>= PushJob.complete timestamp) `shouldBe` Nothing
        (terminalJob >>= PushJob.fail timestamp) `shouldBe` Nothing
        (terminalJob >>= PushJob.transitionIfDone timestamp) `shouldBe` Nothing

    it "does not complete a queued job before its closure is resolved" $ do
      timestamp <- getCurrentTime
      initPushJob <- PushJob.new (requestFor ["foo"])
      PushJob.transitionIfDone timestamp initPushJob `shouldBe` Just initPushJob

  describe "push manager" $ do
    it "queues push jobs " $ inPushManager $ do
      let request = requestFor ["foo", "bar"]
      Just pushId <- addPushJobFromRequest request
      Just pushJob <- lookupPushJob pushId
      liftIO $ do
        PushJob.pushId pushJob `shouldBe` pushId
        PushJob.pushRequest pushJob `shouldBe` request

    it "manages the lifecycle of a push job" $ inPushManager $ do
      let paths = ["bar", "foo"]

      let pushRequest = requestFor paths
      Just pushId <- addPushJobFromRequest pushRequest

      let pathSet = Set.fromList paths
          closure = PushJob.ResolvedClosure pathSet pathSet
      resolvePushJob pushId closure

      withPushJob pushId $ \pushJob -> liftIO $ do
        PushJob.status pushJob `shouldBe` Running
        PushJob.startedAt pushJob `shouldSatisfy` isJust

      forM_ paths $ \path -> do
        pushStorePathAttempt path 1 defaultRetryStatus
        pushStorePathDone path

      withPushJob pushId $ \pushJob -> liftIO $ do
        PushJob.status pushJob `shouldBe` Completed
        PushJob.completedAt pushJob `shouldSatisfy` isJust
        PushJob.result pushJob
          `shouldBe` PushResult
            { prFailedPaths = mempty,
              prPushedPaths = Set.fromList paths,
              prSkippedPaths = mempty
            }

    describe "failing jobs" $ do
      it "notifies subscribers when a batched narinfo query fails" $ do
        events <- newTVarIO []
        withPushManagerOnEvent (recordEvents events) $ \pm -> do
          runPushManager pm $ do
            let request = subscribedRequestFor ["foo"]
            Just pushId <- addPushJobFromRequest request
            handleTask $ HandleMissingPathsResponse pushId (Left "Failed to query missing paths")
            withPushJob pushId $ \pushJob ->
              liftIO $ PushJob.status pushJob `shouldBe` Failed
            count <- pendingJobCount
            liftIO $ count `shouldBe` 0

          messages <- map eventMessage . reverse <$> readTVarIO events
          messages
            `shouldBe` [ PushStorePathFailed "foo" "Failed to query missing paths",
                         PushFinished
                       ]

      it "notifies subscribers when a job fails before closure resolution" $ do
        events <- newTVarIO []
        withPushManagerOnEvent (recordEvents events) $ \pm -> do
          runPushManager pm $ do
            let request = subscribedRequestFor ["foo", "bar"]
            Just pushId <- addPushJobFromRequest request
            failPushJob pushId "closure resolution failed"

            withPushJob pushId $ \pushJob ->
              liftIO $ PushJob.status pushJob `shouldBe` Failed

          messages <- map eventMessage . reverse <$> readTVarIO events
          messages
            `shouldBe` [ PushStorePathFailed "bar" "closure resolution failed",
                         PushStorePathFailed "foo" "closure resolution failed",
                         PushFinished
                       ]

      it "does not emit further events for failed jobs on shutdown" $ do
        events <- newTVarIO []
        withPushManagerOnEvent (recordEvents events) $ \pm -> do
          runPushManager pm $ do
            let request = subscribedRequestFor ["foo"]
            Just pushId <- addPushJobFromRequest request
            failPushJob pushId "closure resolution failed"

          eventsAfterFailure <- readTVarIO events
          failed <- runPushManager pm $ failPendingJobs "daemon stopped"
          length failed `shouldBe` 0
          eventsAfterShutdown <- readTVarIO events
          eventsAfterShutdown `shouldBe` eventsAfterFailure

      it "only reports paths that were not pushed when failing a resolved job" $ do
        events <- newTVarIO []
        withPushManagerOnEvent (recordEvents events) $ \pm -> do
          runPushManager pm $ do
            let paths = ["bar", "foo"]
                pathSet = Set.fromList paths
            let request = subscribedRequestFor paths
            Just pushId <- addPushJobFromRequest request
            resolvePushJob pushId (PushJob.ResolvedClosure pathSet pathSet)
            pushStorePathDone "bar"
            void $ failPendingJobs "daemon stopped"

          messages <- map eventMessage . reverse <$> readTVarIO events
          messages
            `shouldBe` [ PushStarted,
                         PushStorePathDone "bar",
                         PushStorePathFailed "foo" "daemon stopped",
                         PushFinished
                       ]

      it "does not emit events for a failed job when its in-flight paths finish" $ do
        events <- newTVarIO []
        withPushManagerOnEvent (recordEvents events) $ \pm -> do
          runPushManager pm $ do
            let paths = ["bar", "foo"]
                pathSet = Set.fromList paths
            let request = subscribedRequestFor paths
            Just pushId <- addPushJobFromRequest request
            resolvePushJob pushId (PushJob.ResolvedClosure pathSet pathSet)
            failPushJob pushId "daemon stopped"

          eventsAfterFailure <- readTVarIO events
          lastMay (map eventMessage (reverse eventsAfterFailure)) `shouldBe` Just PushFinished

          -- The uploads that were in flight when the job failed report back.
          runPushManager pm $ do
            pushStorePathAttempt "foo" 1 defaultRetryStatus
            pushStorePathProgress "foo" 1 1
            pushStorePathDone "foo"
            pushStorePathFailed "bar" "upload failed"

          eventsAfterUploads <- readTVarIO events
          eventsAfterUploads `shouldBe` eventsAfterFailure

      it "ignores closure resolution for a job that already failed" $ do
        events <- newTVarIO []
        withPushManagerOnEvent (recordEvents events) $ \pm -> do
          pushId <- runPushManager pm $ do
            let request = subscribedRequestFor ["foo"]
            Just pushId <- addPushJobFromRequest request
            failPushJob pushId "daemon stopped"
            pure pushId

          eventsAfterFailure <- readTVarIO events
          lastMay (map eventMessage (reverse eventsAfterFailure)) `shouldBe` Just PushFinished

          runPushManager pm $ do
            let pathSet = Set.fromList ["foo"]
            resolvePushJob pushId (PushJob.ResolvedClosure pathSet pathSet)
            pushStorePathDone "foo"

            withPushJob pushId $ \pushJob ->
              liftIO $ PushJob.status pushJob `shouldBe` Failed
            count <- pendingJobCount
            liftIO $ count `shouldBe` 0

          eventsAfterResolve <- readTVarIO events
          eventsAfterResolve `shouldBe` eventsAfterFailure

      it "keeps a shutdown-failed job immutable when its missing-path query runs" $ do
        events <- newTVarIO []
        withPushManagerOnEvent (recordEvents events) $ \pm -> do
          pushId <- runPushManager pm $ do
            let request = subscribedRequestFor ["foo"]
            Just pushId <- addPushJobFromRequest request
            void $ failPendingJobs "daemon stopped"
            pure pushId

          eventsAfterShutdown <- readTVarIO events
          lastMay (map eventMessage (reverse eventsAfterShutdown)) `shouldBe` Just PushFinished

          runPushManager pm $ do
            handleTask $ QueryMissingPaths pushId
            withPushJob pushId $ \pushJob ->
              liftIO $ do
                PushJob.status pushJob `shouldBe` Failed
                PushJob.buildTraceState pushJob `shouldBe` Nothing

          eventsAfterQuery <- readTVarIO events
          eventsAfterQuery `shouldBe` eventsAfterShutdown

      it "serializes closure resolution with failure" $ do
        events <- newTVarIO []
        startedEvent <- MVar.newEmptyMVar
        releaseStartedEvent <- MVar.newEmptyMVar
        let onEvent pushId event = do
              recordEvents events pushId event
              when (eventMessage event == PushStarted) $ do
                MVar.putMVar startedEvent ()
                MVar.takeMVar releaseStartedEvent

        withPushManagerOnEvent onEvent $ \pm -> do
          pushId <- runPushManager pm $ do
            let request = subscribedRequestFor ["foo"]
            Just pushId <- addPushJobFromRequest request
            pure pushId

          let pathSet = Set.singleton "foo"
              resolve = runPushManager pm $ resolvePushJob pushId (PushJob.ResolvedClosure pathSet pathSet)
              failJob = runPushManager pm $ failPushJob pushId "daemon stopped"
          Async.withAsync resolve $ \resolveThread -> do
            MVar.takeMVar startedEvent
            failureInvoked <- MVar.newEmptyMVar
            Async.withAsync (MVar.putMVar failureInvoked () >> failJob) $ \failureThread -> do
              MVar.takeMVar failureInvoked
              assertStillRunning failureThread
              MVar.putMVar releaseStartedEvent ()
              Async.wait resolveThread
              Async.wait failureThread

          runPushManager pm $ do
            pushStorePathAttempt "foo" 1 defaultRetryStatus
            pushStorePathProgress "foo" 1 1
            pushStorePathDone "foo"

          messages <- map eventMessage . reverse <$> readTVarIO events
          messages
            `shouldBe` [ PushStarted,
                         PushStorePathFailed "foo" "daemon stopped",
                         PushFinished
                       ]

      it "serializes in-flight progress events with failure" $ do
        events <- newTVarIO []
        progressEvent <- MVar.newEmptyMVar
        releaseProgressEvent <- MVar.newEmptyMVar
        let onEvent pushId event = do
              recordEvents events pushId event
              when (isProgressEvent event) $ do
                MVar.putMVar progressEvent ()
                MVar.takeMVar releaseProgressEvent

        withPushManagerOnEvent onEvent $ \pm -> do
          pushId <- runPushManager pm $ do
            let request = subscribedRequestFor ["foo"]
                pathSet = Set.singleton "foo"
            Just pushId <- addPushJobFromRequest request
            resolvePushJob pushId (PushJob.ResolvedClosure pathSet pathSet)
            pure pushId

          let failJob = runPushManager pm $ failPushJob pushId "daemon stopped"
          Async.withAsync (runPushManager pm $ pushStorePathProgress "foo" 1 1) $ \progressThread -> do
            MVar.takeMVar progressEvent
            failureInvoked <- MVar.newEmptyMVar
            Async.withAsync (MVar.putMVar failureInvoked () >> failJob) $ \failureThread -> do
              MVar.takeMVar failureInvoked
              assertStillRunning failureThread
              MVar.putMVar releaseProgressEvent ()
              Async.wait progressThread
              Async.wait failureThread

          runPushManager pm $ do
            pushStorePathAttempt "foo" 1 defaultRetryStatus
            pushStorePathDone "foo"

          messages <- map eventMessage . reverse <$> readTVarIO events
          messages
            `shouldBe` [ PushStarted,
                         PushStorePathProgress "foo" 1 1,
                         PushStorePathFailed "foo" "daemon stopped",
                         PushFinished
                       ]

      it "keeps shared paths active for jobs that have not failed" $ do
        events <- newTVarIO []
        withPushManagerOnEvent (recordEvents events) $ \pm -> do
          (failedId, completedId) <- runPushManager pm $ do
            let request = subscribedRequestFor ["foo"]
                pathSet = Set.singleton "foo"
                closure = PushJob.ResolvedClosure pathSet pathSet
            Just failedId <- addPushJobFromRequest request
            Just completedId <- addPushJobFromRequest request
            resolvePushJob failedId closure
            resolvePushJob completedId closure
            failPushJob failedId "daemon stopped"
            pushStorePathDone "foo"
            pure (failedId, completedId)

          recordedEvents <- reverse <$> readTVarIO events
          messagesFor failedId recordedEvents
            `shouldBe` [ PushStarted,
                         PushStorePathFailed "foo" "daemon stopped",
                         PushFinished
                       ]
          messagesFor completedId recordedEvents
            `shouldBe` [ PushStarted,
                         PushStorePathDone "foo",
                         PushFinished
                       ]

          failedJob <- runPushManager pm $ lookupPushJob failedId
          PushJob.status <$> failedJob `shouldBe` Just Failed
          completedJob <- runPushManager pm $ lookupPushJob completedId
          completedJob `shouldBe` Nothing
          runPushManager pm pendingJobCount `shouldReturn` 0

    describe "graceful shutdown" $ do
      it "shuts down with no jobs" $
        inPushManager drain `shouldReturn` True

      it "waits for the outcomes of every accepted job" $ inPushManager $ do
        mapM_ queueResolvedPath ["foo", "bar"]
        initiateShutdown
        addPushJobFromRequest (requestFor ["late"]) `shouldReturnM` Nothing
        pushStorePathDone "foo"
        pendingJobCount `shouldReturnM` 1
        pushStorePathFailed "bar" "upload failed"
        pendingJobCount `shouldReturnM` 0
        drain `shouldReturnM` True
        failedJobCount `shouldReturnM` 1

      it "retains failures after their job records are removed" $ inPushManager $ do
        pushId <- queueResolvedPath "foo"
        pushStorePathFailed "foo" "upload failed"
        lookupPushJob pushId `shouldReturnM` Nothing
        drain `shouldReturnM` True
        failedJobCount `shouldReturnM` 1

      it "does not wait for a job rejected by the task queue" $ inPushManager $ do
        closeTaskQueue
        addPushJobFromRequest (requestFor ["foo"]) `shouldReturnM` Nothing
        drain `shouldReturnM` True

      it "shuts down on job stall" $ inPushManager $ do
        _ <- addPushJobFromRequest (requestFor ["foo"])
        drain `shouldReturnM` False

  describe "STM" $
    describe "timeout" $ do
      it "times out a transaction after n seconds" $ do
        timestamp <- newTVarIO =<< getCurrentTime
        result <- atomicallyWithTimeout timeoutOptions timestamp retry
        result `shouldBe` False

withPushManager :: (PushManagerEnv -> IO a) -> IO a
withPushManager = withPushManagerOnEvent mempty

withPushManagerOnEvent :: OnPushEvent -> (PushManagerEnv -> IO a) -> IO a
withPushManagerOnEvent onPushEvent f = do
  CNix.init
  withTempStore $ \store -> do
    logger <- liftIO $ Log.new "daemon" Nothing Log.Debug
    cachixOptions <- Env.defaultCachixOptions
    clientEnv <- Env.createClientEnv cachixOptions
    let binaryCache = newBinaryCache "test"
        pushSecret = PushToken (Token "test")
        pushOptions = defaultPushOptions
        batchOptions = defaultNarinfoQueryOptions
        pushParams = Daemon.Push.newPushParams store clientEnv binaryCache pushSecret pushOptions
    tracker <- Deprecation.newNoticeTracker
    newPushManagerEnv pushOptions batchOptions pushParams binaryCache "cachix.org" tracker onPushEvent logger >>= f

recordEvents :: TVar [PushEvent] -> OnPushEvent
recordEvents events _ event = atomically $ modifyTVar' events (event :)

assertStillRunning :: Async.Async () -> IO ()
assertStillRunning thread = do
  result <- Timeout.timeout 100000 $ Async.wait thread
  result `shouldBe` Nothing

isProgressEvent :: PushEvent -> Bool
isProgressEvent PushEvent {eventMessage = PushStorePathProgress {}} = True
isProgressEvent _ = False

messagesFor :: Protocol.PushRequestId -> [PushEvent] -> [PushEventMessage]
messagesFor pushId = map eventMessage . filter ((== pushId) . eventPushId)

inPushManager :: PushManager a -> IO a
inPushManager f = withPushManager (`runPushManager` f)

requestFor :: [FilePath] -> Protocol.PushRequest
requestFor paths =
  Protocol.PushRequest {Protocol.storePaths = paths, Protocol.subscribeToUpdates = False}

subscribedRequestFor :: [FilePath] -> Protocol.PushRequest
subscribedRequestFor paths = (requestFor paths) {Protocol.subscribeToUpdates = True}

queueResolvedPath :: FilePath -> PushManager Protocol.PushRequestId
queueResolvedPath path = do
  Just pushId <- addPushJobFromRequest (requestFor [path])
  resolvePushJob pushId (PushJob.ResolvedClosure paths paths)
  pure pushId
  where
    paths = Set.singleton path

initiateShutdown :: PushManager ()
initiateShutdown = do
  latch <- asks pmShutdownLatch
  ShutdownLatch.initiateShutdown () latch

closeTaskQueue :: PushManager ()
closeTaskQueue = do
  queue <- asks pmTaskQueue
  liftIO $ atomically $ TaskQueue.closeTaskQueue queue

drain :: PushManager Bool
drain = do
  env <- ask
  liftIO $ drainPushManager timeoutOptions env

infix 1 `shouldReturnM`

shouldReturnM :: (HasCallStack, MonadIO m, Eq a, Show a) => m a -> a -> m ()
shouldReturnM action expected = do
  actual <- action
  liftIO $ actual `shouldBe` expected

withTempStore :: (CNix.Store -> IO a) -> IO a
withTempStore f =
  withSystemTempDirectory "cnix-test-store" $ \d ->
    CNix.withStoreFromURI (toS d) f

newBinaryCache :: BinaryCache.BinaryCacheName -> BinaryCache.BinaryCache
newBinaryCache name =
  BinaryCache.BinaryCache
    { BinaryCache.name = name,
      BinaryCache.uri = "https://" <> name <> ".cachix.org",
      BinaryCache.isPublic = True,
      BinaryCache.publicSigningKeys = [],
      BinaryCache.githubUsername = "",
      BinaryCache.permission = Write,
      BinaryCache.preferredCompressionMethod = BinaryCache.ZSTD,
      BinaryCache.capabilities = mempty
    }

timeoutOptions :: TimeoutOptions
timeoutOptions = TimeoutOptions {toTimeout = 0.2, toPollingInterval = 0.1}
