module Cachix.Daemon.PushManager.PushJob
  ( module Cachix.Daemon.PushManager.PushJob,
    module Types,
  )
where

import Cachix.Client.BuildTrace qualified as BuildTrace
import Cachix.Daemon.Protocol qualified as Protocol
import Cachix.Daemon.Types.PushManager as Types
import Data.Set qualified as Set
import Data.Time (NominalDiffTime, UTCTime, diffUTCTime, getCurrentTime)
import Protolude

new :: (MonadIO m) => Protocol.PushRequest -> m PushJob
new pushRequest = newWithTraceState pushRequest TracesUnplanned

newWithResolvedTraces :: (MonadIO m) => Protocol.PushRequest -> BuildTrace.ResolvedChain -> m PushJob
newWithResolvedTraces pushRequest chain = newWithTraceState pushRequest (TracesPreResolved chain)

newWithTraceState :: (MonadIO m) => Protocol.PushRequest -> BuildTraceState -> m PushJob
newWithTraceState pushRequest traceState = do
  pushId <- Protocol.newPushRequestId
  timestamp <- liftIO getCurrentTime
  pure
    PushJob
      { pushId,
        pushRequest,
        pushQueue = mempty,
        pushResult = mempty,
        pushPhase = JobQueued timestamp traceState
      }

data ResolvedClosure p = ResolvedClosure
  { rcAllPaths :: Set p,
    rcMissingPaths :: Set p
  }

populateQueue :: ResolvedClosure FilePath -> UTCTime -> PushJob -> Maybe PushJob
populateQueue ResolvedClosure {..} timestamp pushJob@PushJob {pushPhase, pushResult} =
  let skippedPaths = Set.difference rcAllPaths rcMissingPaths
      start createdAt started traceState =
        pushJob
          { pushPhase = JobRunning createdAt started traceState,
            pushQueue = rcMissingPaths,
            pushResult = pushResult {prSkippedPaths = skippedPaths}
          }
   in case pushPhase of
        JobQueued createdAt traceState -> Just $ start createdAt timestamp traceState
        JobRunning createdAt started traceState -> Just $ start createdAt started traceState
        JobCompleted {} -> Nothing
        JobFailed {} -> Nothing

markStorePathPushed :: FilePath -> PushJob -> Maybe PushJob
markStorePathPushed storePath = modifyActiveJob $ \pushJob@PushJob {pushQueue, pushResult} ->
  pushJob
    { pushQueue = Set.delete storePath pushQueue,
      pushResult =
        pushResult
          { prPushedPaths = Set.insert storePath (prPushedPaths pushResult),
            prFailedPaths = Set.delete storePath (prFailedPaths pushResult)
          }
    }

markStorePathFailed :: FilePath -> PushJob -> Maybe PushJob
markStorePathFailed storePath = modifyActiveJob $ \pushJob@PushJob {pushQueue, pushResult} ->
  pushJob
    { pushQueue = Set.delete storePath pushQueue,
      pushResult = pushResult {prFailedPaths = Set.insert storePath (prFailedPaths pushResult)}
    }

status :: PushJob -> JobStatus
status PushJob {pushPhase} = case pushPhase of
  JobQueued {} -> Queued
  JobRunning {} -> Running
  JobCompleted {} -> Completed
  JobFailed {} -> Failed

queue :: PushJob -> Set FilePath
queue PushJob {pushQueue} = pushQueue

result :: PushJob -> PushResult
result PushJob {pushResult} = pushResult

buildTraceState :: PushJob -> Maybe BuildTraceState
buildTraceState PushJob {pushPhase} = case pushPhase of
  JobQueued _ traceState -> Just traceState
  JobRunning _ _ traceState -> Just traceState
  JobCompleted {} -> Nothing
  JobFailed {} -> Nothing

setPlannedTraces :: BuildTrace.ResolvedChain -> PushJob -> Maybe PushJob
setPlannedTraces chain =
  let nextState = if BuildTrace.resolvedChainHasWork chain then TracesPending chain else TracesDone
   in setBuildTraceState nextState

markBuildTracesDone :: PushJob -> Maybe PushJob
markBuildTracesDone = setBuildTraceState TracesDone

setBuildTraceState :: BuildTraceState -> PushJob -> Maybe PushJob
setBuildTraceState traceState pushJob@PushJob {pushPhase} = case pushPhase of
  JobQueued createdAt _ -> Just pushJob {pushPhase = JobQueued createdAt traceState}
  JobRunning createdAt started _ -> Just pushJob {pushPhase = JobRunning createdAt started traceState}
  JobCompleted {} -> Nothing
  JobFailed {} -> Nothing

modifyActiveJob :: (PushJob -> PushJob) -> PushJob -> Maybe PushJob
modifyActiveJob update pushJob
  | isActive pushJob = Just (update pushJob)
  | otherwise = Nothing

hasPendingTraces :: PushJob -> Bool
hasPendingTraces PushJob {pushPhase} = case pushPhase of
  JobQueued _ (TracesPending _) -> True
  JobRunning _ _ (TracesPending _) -> True
  _ -> False

hasQueuedPaths :: PushJob -> Bool
hasQueuedPaths = not . Set.null . queue

hasFailedPaths :: PushJob -> Bool
hasFailedPaths = not . Set.null . prFailedPaths . result

complete :: UTCTime -> PushJob -> Maybe PushJob
complete timestamp pushJob@PushJob {pushPhase} = case pushPhase of
  JobRunning createdAt started _ ->
    Just pushJob {pushPhase = JobCompleted createdAt (Just started) timestamp}
  JobQueued {} -> Nothing
  JobCompleted {} -> Nothing
  JobFailed {} -> Nothing

fail :: UTCTime -> PushJob -> Maybe PushJob
fail timestamp pushJob@PushJob {pushPhase} = case pushPhase of
  JobQueued createdAt _ ->
    Just pushJob {pushPhase = JobFailed createdAt Nothing timestamp}
  JobRunning createdAt started _ ->
    Just pushJob {pushPhase = JobFailed createdAt (Just started) timestamp}
  JobCompleted {} -> Nothing
  JobFailed {} -> Nothing

-- | Derive a terminal transition when no queued work or pending traces remain.
-- The result is 'Nothing' when the job is already terminal, leaving the stored
-- job unchanged.
transitionIfDone :: UTCTime -> PushJob -> Maybe PushJob
transitionIfDone timestamp pushJob@PushJob {pushPhase} =
  case pushPhase of
    JobQueued {} -> Just pushJob
    JobRunning {}
      | hasQueuedPaths pushJob -> Just pushJob
      | hasFailedPaths pushJob -> fail timestamp pushJob
      | hasPendingTraces pushJob -> Just pushJob
      | otherwise -> complete timestamp pushJob
    JobCompleted {} -> Nothing
    JobFailed {} -> Nothing

isQueued :: PushJob -> Bool
isQueued PushJob {pushPhase} = case pushPhase of
  JobQueued {} -> True
  _ -> False

isRunning :: PushJob -> Bool
isRunning PushJob {pushPhase} = case pushPhase of
  JobRunning {} -> True
  _ -> False

isActive :: PushJob -> Bool
isActive pushJob = isQueued pushJob || isRunning pushJob

isCompleted :: PushJob -> Bool
isCompleted PushJob {pushPhase} = case pushPhase of
  JobCompleted {} -> True
  _ -> False

isFailed :: PushJob -> Bool
isFailed PushJob {pushPhase} = case pushPhase of
  JobFailed {} -> True
  _ -> False

isProcessed :: PushJob -> Bool
isProcessed pushJob = isCompleted pushJob || isFailed pushJob

startedAt :: PushJob -> Maybe UTCTime
startedAt PushJob {pushPhase} = case pushPhase of
  JobQueued {} -> Nothing
  JobRunning _ started _ -> Just started
  JobCompleted _ started _ -> started
  JobFailed _ started _ -> started

completedAt :: PushJob -> Maybe UTCTime
completedAt PushJob {pushPhase} = case pushPhase of
  JobCompleted _ _ completed -> Just completed
  JobFailed _ _ completed -> Just completed
  _ -> Nothing

duration :: PushJob -> Maybe NominalDiffTime
duration pushJob = do
  t1 <- startedAt pushJob
  t2 <- completedAt pushJob
  pure $ diffUTCTime t2 t1
