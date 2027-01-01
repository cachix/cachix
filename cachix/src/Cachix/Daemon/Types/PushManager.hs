{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE TypeFamilies #-}

module Cachix.Daemon.Types.PushManager
  ( PushManagerEnv (..),
    PushManager (..),
    PushJobStore,
    PushJob (..),
    BuildTraceState (..),
    JobStatus (..),
    JobPhase (..),
    PushResult (..),
    OnPushEvent,
    Task (..),
    TimeoutOptions (..),
  )
where

import Cachix.Client.BuildTrace qualified as BuildTrace
import Cachix.Client.Deprecation (NoticeTracker)
import Cachix.Client.Push (PushParams)
import Cachix.Daemon.Log qualified as Log
import Cachix.Daemon.NarinfoQuery (NarinfoQueryManager)
import Cachix.Daemon.NarinfoQuery qualified as NarinfoQuery
import Cachix.Daemon.Protocol qualified as Protocol
import Cachix.Daemon.ShutdownLatch (ShutdownLatch)
import Cachix.Daemon.Types.Log (Logger)
import Cachix.Daemon.Types.PushEvent (PushEvent (..))
import Cachix.Daemon.Types.TaskQueue (TaskQueue)
import Cachix.Types.BinaryCache qualified as BinaryCache
import Control.Concurrent.STM.TVar
import Control.Monad.Catch
import Control.Monad.IO.Unlift (MonadUnliftIO)
import Data.HashMap.Strict (HashMap)
import Data.Sequence qualified as Seq
import Data.Time (UTCTime)
import Katip qualified
import Protolude

-- | A task to be processed by the PushManager
-- Tasks are prioritized by their Ord instance
data Task
  = QueryMissingPaths Protocol.PushRequestId
  | HandleMissingPathsResponse Protocol.PushRequestId (Either Text NarinfoQuery.NarinfoResponse)
  | PushPath FilePath
  | PublishBuildTraces Protocol.PushRequestId
  deriving stock (Eq)

-- | Ord instance that only compares constructors for priority
-- PublishBuildTraces > PushPath > HandleMissingPathsResponse > QueryMissingPaths
instance Ord Task where
  compare = comparing taskPriority
    where
      taskPriority :: Task -> Int
      taskPriority (PublishBuildTraces _) = 4
      taskPriority (PushPath _) = 3
      taskPriority (HandleMissingPathsResponse _ _) = 2
      taskPriority (QueryMissingPaths _) = 1

type PushJobStore = TVar (HashMap Protocol.PushRequestId PushJob)

type StorePathIndex = TVar (HashMap FilePath (Seq.Seq Protocol.PushRequestId))

-- TODO: a lot of the logic surrounding deduping, search, and job tracking could be replaced by sqlite.
-- sqlite can run in-memory if we don't need persistence.
-- If we do, then we can we get stop/resume for free.
data PushManagerEnv = PushManagerEnv
  { pmPushParams :: PushParams PushManager (),
    pmBinaryCache :: BinaryCache.BinaryCache,
    pmDomain :: Text,
    pmNoticeTracker :: NoticeTracker,
    -- | A store of push jobs indexed by a PushRequestId.
    pmPushJobs :: PushJobStore,
    -- | A mapping of store paths to push requests.
    -- Used when deduplicating pushes.
    pmStorePathIndex :: StorePathIndex,
    -- | Priority queue of push tasks.
    pmTaskQueue :: TaskQueue Task,
    -- | A semaphore to control task concurrency.
    pmTaskSemaphore :: QSem,
    -- | A callback for push events.
    pmOnPushEvent :: OnPushEvent,
    -- | The timestamp of the most recent event. This is used to track activity internally.
    pmLastEventTimestamp :: TVar UTCTime,
    -- | Minimum interval between progress events (monotonic time, in nanoseconds).
    pmProgressEmitIntervalNs :: Word64,
    -- | Accepted jobs that still need a terminal outcome.
    pmPendingJobCount :: TVar Int,
    -- | Failed jobs since startup, including jobs whose records were removed.
    pmFailedJobCount :: TVar Int,
    -- | Serializes job transitions with their externally visible events and
    -- store path index updates.
    pmJobLock :: MVar (),
    -- | Manager for batching narinfo queries
    pmNarinfoQueryManager :: NarinfoQueryManager Protocol.PushRequestId,
    -- | Latch to coordinate graceful shutdown of the push pipeline
    pmShutdownLatch :: ShutdownLatch () (),
    pmLogger :: Logger
  }

type OnPushEvent = Protocol.PushRequestId -> PushEvent -> IO ()

newtype PushManager a = PushManager {unPushManager :: ReaderT PushManagerEnv IO a}
  deriving newtype
    ( Functor,
      Applicative,
      Monad,
      MonadIO,
      MonadUnliftIO,
      MonadReader PushManagerEnv,
      MonadCatch,
      MonadMask,
      MonadThrow,
      Alternative,
      MonadPlus
    )

instance Katip.Katip PushManager where
  getLogEnv = Log.getKatipLogEnv <$> asks pmLogger
  localLogEnv f (PushManager m) = PushManager (local (\s -> s {pmLogger = Log.localLogEnv f (pmLogger s)}) m)

instance Katip.KatipContext PushManager where
  getKatipContext = Log.getKatipContext <$> asks pmLogger
  localKatipContext f (PushManager m) = PushManager (local (\s -> s {pmLogger = Log.localKatipContext f (pmLogger s)}) m)

  getKatipNamespace = Log.getKatipNamespace <$> asks pmLogger
  localKatipNamespace f (PushManager m) = PushManager (local (\s -> s {pmLogger = Log.localKatipNamespace f (pmLogger s)}) m)

-- | Explicit lifecycle of build-trace resolution and publishing for a 'PushJob'.
data BuildTraceState
  = -- | Newly queued job; build traces have not been planned yet.
    TracesUnplanned
  | -- | Build traces were already resolved before queueing; skip re-walking
    -- derivations during closure resolution, then validate and prune.
    TracesPreResolved BuildTrace.ResolvedChain
  | -- | Build traces are pruned to valid outputs and waiting to be published
    -- after all NAR uploads finish.
    TracesPending BuildTrace.ResolvedChain
  | -- | Build trace publishing is not needed or has completed.
    TracesDone
  deriving stock (Eq, Show)

-- | Coarse job status derived from 'JobPhase' for reporting.
data JobStatus = Queued | Running | Completed | Failed
  deriving stock (Eq, Show)

-- | Lifecycle phase of a push job with its timestamps and, while active, its
-- build-trace state. Terminal phases carry no build-trace state so illegal
-- combinations cannot be represented.
--
-- Fields: @JobQueued createdAt traceState@; @JobRunning createdAt startedAt
-- traceState@; @JobCompleted createdAt startedAt completedAt@; @JobFailed
-- createdAt startedAt completedAt@.
data JobPhase
  = JobQueued UTCTime BuildTraceState
  | JobRunning UTCTime UTCTime BuildTraceState
  | JobCompleted UTCTime (Maybe UTCTime) UTCTime
  | JobFailed UTCTime (Maybe UTCTime) UTCTime
  deriving stock (Eq, Show)

-- | A push request that has been queued for processing.
data PushJob = PushJob
  { -- | A unique identifier for this push request.
    pushId :: Protocol.PushRequestId,
    -- | The original push request.
    pushRequest :: Protocol.PushRequest,
    -- | Paths that need to be pushed.
    pushQueue :: Set FilePath,
    -- | Track whether paths were pushed, skipped, or failed to push.
    pushResult :: PushResult,
    -- | Lifecycle phase with timestamps and active build-trace state.
    pushPhase :: JobPhase
  }
  deriving stock (Eq, Show)

data PushResult = PushResult
  { prPushedPaths :: Set FilePath,
    prFailedPaths :: Set FilePath,
    prSkippedPaths :: Set FilePath
  }
  deriving stock (Eq, Show)

instance Semigroup PushResult where
  PushResult a1 b1 c1 <> PushResult a2 b2 c2 =
    PushResult (a1 <> a2) (b1 <> b2) (c1 <> c2)

instance Monoid PushResult where
  mempty = PushResult mempty mempty mempty

data TimeoutOptions = TimeoutOptions
  { -- | The maximum time to wait in seconds.
    toTimeout :: Float,
    -- | The interval at which to check the timeout condition.
    toPollingInterval :: Float
  }
  deriving stock (Eq, Show)
