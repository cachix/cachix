module Cachix.Daemon.PushManager.PushJob
  ( module Cachix.Daemon.PushManager.PushJob,
    module Types,
  )
where

import Cachix.Client.BuildTrace qualified as BuildTrace
import Cachix.Daemon.Protocol qualified as Protocol
import Cachix.Daemon.Types.PushManager as Types
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Time (NominalDiffTime, UTCTime, diffUTCTime, getCurrentTime)
import Protolude

new :: (MonadIO m) => Protocol.PushRequest -> m PushJob
new pushRequest = newWithTraceState pushRequest TracesUnplanned

newWithResolvedTraces :: (MonadIO m) => Protocol.PushRequest -> BuildTrace.ResolvedChain -> m PushJob
newWithResolvedTraces pushRequest chain = newWithTraceState pushRequest (TracesPreResolved chain)

newWithTraceState :: (MonadIO m) => Protocol.PushRequest -> BuildTraceState -> m PushJob
newWithTraceState pushRequest pushBuildTraceState = do
  pushId <- Protocol.newPushRequestId
  timestamp <- liftIO getCurrentTime
  return $
    PushJob
      { pushId,
        pushRequest,
        pushStatus = Queued,
        pushQueue = mempty,
        pushResult = mempty,
        pushStats = newStats timestamp,
        pushBuildTraceState
      }

newStats :: UTCTime -> JobStats
newStats createdAt =
  JobStats
    { jsCreatedAt = createdAt,
      jsStartedAt = Nothing,
      jsCompletedAt = Nothing
    }

data ResolvedClosure p = ResolvedClosure
  { rcAllPaths :: Set p,
    rcMissingPaths :: Set p
  }

populateQueue :: ResolvedClosure FilePath -> UTCTime -> PushJob -> PushJob
populateQueue ResolvedClosure {..} timestamp pushJob@PushJob {..} = do
  let skippedPaths = Set.difference rcAllPaths rcMissingPaths
  pushJob
    { pushStatus = Running,
      pushStats = pushStats {jsStartedAt = Just timestamp},
      pushQueue = rcMissingPaths,
      pushResult = pushResult {prSkippedPaths = skippedPaths}
    }

markStorePathPushed :: FilePath -> PushJob -> PushJob
markStorePathPushed storePath pushJob@(PushJob {pushQueue, pushResult}) =
  pushJob
    { pushQueue = Set.delete storePath pushQueue,
      pushResult =
        pushResult
          { prPushedPaths = Set.insert storePath (prPushedPaths pushResult),
            prFailedPaths = Set.delete storePath (prFailedPaths pushResult)
          }
    }

markStorePathFailed :: FilePath -> PushJob -> PushJob
markStorePathFailed storePath pushJob@(PushJob {pushQueue, pushResult}) =
  pushJob
    { pushQueue = Set.delete storePath pushQueue,
      pushResult = pushResult {prFailedPaths = Set.insert storePath (prFailedPaths pushResult)}
    }

status :: PushJob -> JobStatus
status PushJob {pushStatus} = pushStatus

queue :: PushJob -> Set FilePath
queue PushJob {pushQueue} = pushQueue

result :: PushJob -> PushResult
result PushJob {pushResult} = pushResult

buildTraceState :: PushJob -> BuildTraceState
buildTraceState PushJob {pushBuildTraceState} = pushBuildTraceState

setPlannedTraces :: BuildTrace.ResolvedChain -> PushJob -> PushJob
setPlannedTraces chain pushJob =
  let hasWork = not (Map.null (BuildTrace.rcTraces chain)) || not (Map.null (BuildTrace.rcDependencies chain))
   in pushJob
        { pushBuildTraceState = if hasWork then TracesPending chain else TracesDone
        }

markBuildTracesDone :: PushJob -> PushJob
markBuildTracesDone pushJob =
  pushJob
    { pushBuildTraceState = TracesDone
    }

hasPendingTraces :: PushJob -> Bool
hasPendingTraces PushJob {pushBuildTraceState} = case pushBuildTraceState of
  TracesPending _ -> True
  _ -> False

hasQueuedPaths :: PushJob -> Bool
hasQueuedPaths = not . Set.null . queue

hasFailedPaths :: PushJob -> Bool
hasFailedPaths = not . Set.null . prFailedPaths . result

complete :: UTCTime -> PushJob -> PushJob
complete timestamp pushJob@PushJob {..} = do
  pushJob
    { pushStatus =
        case pushStatus of
          Running -> Completed
          _ -> pushStatus,
      pushStats = pushStats {jsCompletedAt = Just timestamp}
    }

fail :: UTCTime -> PushJob -> PushJob
fail timestamp pushJob@PushJob {..} = do
  pushJob
    { pushStatus = Failed,
      pushStats = pushStats {jsCompletedAt = Just timestamp}
    }

isCompleted :: PushJob -> Bool
isCompleted PushJob {pushStatus} = pushStatus == Completed

isFailed :: PushJob -> Bool
isFailed PushJob {pushStatus} = pushStatus == Failed

isProcessed :: PushJob -> Bool
isProcessed pushJob = isCompleted pushJob || isFailed pushJob

startedAt :: PushJob -> Maybe UTCTime
startedAt PushJob {pushStats = JobStats {jsStartedAt}} = jsStartedAt

completedAt :: PushJob -> Maybe UTCTime
completedAt PushJob {pushStats = JobStats {jsCompletedAt}} = jsCompletedAt

duration :: PushJob -> Maybe NominalDiffTime
duration PushJob {pushStats} = do
  t1 <- jsStartedAt pushStats
  t2 <- jsCompletedAt pushStats
  pure $ diffUTCTime t2 t1
