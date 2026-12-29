module Cachix.Daemon.Progress
  ( UploadProgress,
    ProgressState,
    new,
    complete,
    fail,
    tick,
    update,
    newProgressState,
    displayPushEvent,
  )
where

import Cachix.Client.HumanSize (humanSize)
import Cachix.Client.Progress qualified as Progress
import Cachix.Client.Terminal (useInteractiveProgressForHandles)
import Cachix.Daemon.Types (PushRetryStatus (..))
import Cachix.Daemon.Types.PushEvent (PushEvent (..), PushEventMessage (..))
import Data.HashMap.Strict qualified as HashMap
import Data.IORef
import Data.String (String)
import Protolude
import System.Console.AsciiProgress qualified as Ascii
import System.Console.Pretty

data UploadProgress
  = ProgressBar
      { path :: String,
        size :: Int64,
        progressBar :: Ascii.ProgressBar,
        lastBytesRef :: IORef Int64
      }
  | FallbackText
      { path :: String,
        size :: Int64,
        lastBytesRef :: IORef Int64
      }

-- | State for tracking multiple progress bars
type ProgressState = IORef (HashMap.HashMap FilePath (UploadProgress, PushRetryStatus))

-- | Create a new progress state for tracking multiple progress bars
newProgressState :: IO ProgressState
newProgressState = newIORef HashMap.empty

new :: Handle -> String -> Int64 -> PushRetryStatus -> IO UploadProgress
new hdl path size retryStatus = do
  lastBytesRef <- newIORef 0
  interactiveProgress <- useInteractiveProgressForHandles [stdout, hdl]
  if interactiveProgress
    then do
      progressBar <- newProgressBar path size retryStatus
      return $ ProgressBar {..}
    else do
      hPutStr stderr $ uploadStartFallback path size retryStatus
      return $ FallbackText {..}

complete :: UploadProgress -> IO ()
complete ProgressBar {..} = Ascii.complete progressBar
complete _ = pure ()

tick :: UploadProgress -> Int64 -> IO ()
tick ProgressBar {..} deltaBytes = Ascii.tickN progressBar (fromIntegral deltaBytes)
tick _ _ = pure ()

tickAbsolute :: UploadProgress -> Int64 -> IO ()
tickAbsolute progress currentBytes = do
  lastBytes <- readIORef (lastBytesRef progress)
  let delta = max 0 (currentBytes - lastBytes)
  when (delta > 0) $ tick progress delta
  writeIORef (lastBytesRef progress) currentBytes

fail :: UploadProgress -> IO ()
fail ProgressBar {..} =
  Progress.clearProgressBarWith progressBar (uploadFailed path)
fail FallbackText {path} =
  hPutStr stderr $ uploadFailed path

update :: UploadProgress -> PushRetryStatus -> IO UploadProgress
update pg@ProgressBar {..} retryStatus = do
  let opts = newProgressBarOptions path size retryStatus
  pg' <- Progress.newAsciiProgressBarInPlace progressBar opts

  return $ pg {progressBar = pg'}
update fbt _ = return fbt

newProgressBar :: String -> Int64 -> PushRetryStatus -> IO Ascii.ProgressBar
newProgressBar path size retryStatus =
  Progress.newAsciiProgressBar $ newProgressBarOptions path size retryStatus

newProgressBarOptions :: String -> Int64 -> PushRetryStatus -> Ascii.Options
newProgressBarOptions path size retryStatus =
  Progress.uploadProgressBarOptions path size (retryText retryStatus)

retryText :: PushRetryStatus -> String
retryText PushRetryStatus {retryCount} =
  if retryCount == 0
    then ""
    else color Yellow $ "retry #" <> show retryCount <> " "

uploadFailed :: String -> String
uploadFailed path =
  color Red "✗ " <> path

uploadStartFallback :: String -> Int64 -> PushRetryStatus -> String
uploadStartFallback path size retryStatus =
  let hSize = toS $ humanSize $ fromIntegral size
   in retryText retryStatus <> "Pushing " <> path <> " (" <> hSize <> ")\n"

-- | Display push events as progress bars, deduplicating by path and retry status
displayPushEvent :: ProgressState -> PushEvent -> IO ()
displayPushEvent statsRef PushEvent {eventMessage} = do
  stats <- readIORef statsRef
  case eventMessage of
    PushStorePathAttempt path pathSize retryStatus -> do
      case HashMap.lookup path stats of
        Just (progress, prevRetryStatus)
          | prevRetryStatus == retryStatus -> return ()
          | otherwise -> do
              newProgress <- update progress retryStatus
              writeIORef statsRef $ HashMap.insert path (newProgress, retryStatus) stats
        Nothing -> do
          progress <- new stderr (toS path) pathSize retryStatus
          writeIORef statsRef $ HashMap.insert path (progress, retryStatus) stats
    PushStorePathProgress path currentBytes _deltaBytes -> do
      case HashMap.lookup path stats of
        Nothing -> return ()
        Just (progress, _) -> tickAbsolute progress currentBytes
    PushStorePathDone path -> do
      mapM_ (complete . fst) (HashMap.lookup path stats)
    PushStorePathFailed path _ -> do
      mapM_ (fail . fst) (HashMap.lookup path stats)
    _ -> return ()
