module Cachix.Client.Progress
  ( Ascii.displayConsoleRegions,
    withConsoleRegions,
    setConsoleRegionStrict,
    uploadProgressBarOptions,
    newUploadProgressBar,
    newAsciiProgressBar,
    newAsciiProgressBarInPlace,
    newAsciiProgressBarWithRegion,
    tickProgressBar,
    completeProgressBar,
    cancelProgressBar,
    clearProgressBarWith,
  )
where

import Cachix.Client.HumanSize (humanSize)
import Cachix.Client.Terminal (useInteractiveProgressForHandles)
import Control.Concurrent.Async qualified as Async
import Data.String (String)
import Data.Text qualified as T
import Protolude hiding (toS)
import Protolude.Conv (toS)
import System.Console.AsciiProgress qualified as Ascii
import System.Console.AsciiProgress.Internal qualified as Ascii.Internal
import System.Console.Pretty (Color (Blue, Green), color)

-- | Run an action inside 'Ascii.displayConsoleRegions' only when interactive
-- progress bars can be rendered.
withConsoleRegions :: IO a -> IO a
withConsoleRegions action = do
  interactive <- useInteractiveProgressForHandles [stdout, stderr]
  if interactive
    then Ascii.displayConsoleRegions action
    else action

-- | Update a console region with an eagerly evaluated 'Text' value.
--
-- Passing a lazy 'String' to 'Ascii.setConsoleRegion' leaves an unevaluated
-- thunk inside the region TVar. When @concurrent-output@'s @displayThread@
-- evaluates that thunk inside its nested STM transaction, a stack overflow
-- combined with a concurrent TVar update can abort the transaction and leave
-- @displayThread@ blocked on its own blackhole.
setConsoleRegionStrict :: Ascii.ConsoleRegion -> String -> IO ()
setConsoleRegionStrict region str = do
  txt <- evaluate (T.pack str)
  Ascii.setConsoleRegion region (pure txt :: STM Text)

-- | Build 'Ascii.Options' for an upload progress bar.
uploadProgressBarOptions :: String -> Int64 -> String -> Ascii.Options
uploadProgressBarOptions path size retryPrefix =
  let hSize = toS $ humanSize $ fromIntegral size
      bar = color Blue "[:bar] " <> retryPrefix <> path <> " (:percent of " <> hSize <> ")"
      barLength = T.length $ T.replace ":percent" "  0%" (T.replace "[:bar]" "" (toS bar))
   in Ascii.def
        { Ascii.pgTotal = fromIntegral size,
          -- https://github.com/yamadapc/haskell-ascii-progress/issues/24
          Ascii.pgWidth = 20 + barLength,
          Ascii.pgOnCompletion = Just $ color Green "✓ " <> path <> " (" <> hSize <> ")",
          Ascii.pgFormat = bar
        }

-- | Create an upload progress bar backed by a strict console region.
newUploadProgressBar :: String -> Int64 -> String -> IO Ascii.ProgressBar
newUploadProgressBar path size retryPrefix =
  newAsciiProgressBar $ uploadProgressBarOptions path size retryPrefix

-- | Advance a progress bar by the given number of bytes.
tickProgressBar :: Ascii.ProgressBar -> Int -> IO ()
tickProgressBar = Ascii.tickN

-- | Complete a progress bar and wait for its final update to finish.
completeProgressBar :: Ascii.ProgressBar -> IO ()
completeProgressBar = Ascii.complete

-- | Create a new progress bar backed by a console region that updates strictly.
newAsciiProgressBar :: Ascii.Options -> IO Ascii.ProgressBar
newAsciiProgressBar opts = do
  region <- Ascii.openConsoleRegion Ascii.Linear
  newAsciiProgressBarWithRegion opts region

-- | Create a new progress bar in place of an existing one, reusing its console region.
newAsciiProgressBarInPlace :: Ascii.ProgressBar -> Ascii.Options -> IO Ascii.ProgressBar
newAsciiProgressBarInPlace pg opts = do
  cancelProgressBar pg
  newAsciiProgressBarWithRegion opts (Ascii.pgRegion pg)

-- | Create a new progress bar using the provided console region.
newAsciiProgressBarWithRegion :: Ascii.Options -> Ascii.ConsoleRegion -> IO Ascii.ProgressBar
newAsciiProgressBarWithRegion opts region = do
  info <- Ascii.Internal.newProgressBarInfo opts

  -- Display initial progress bar
  pgStr <- Ascii.pgGetProgressStr opts opts <$> Ascii.Internal.getInfoStats info
  setConsoleRegionStrict region pgStr

  future <- Async.async $ start info
  return $ Ascii.ProgressBar info future region
  where
    start info@Ascii.Internal.ProgressBarInfo {..} = do
      c <- readMVar pgCompleted
      unlessDone c $ do
        n <- readChan pgChannel
        handleMessage info n
        unlessDone (c + n) $ start info
      where
        unlessDone c action | c < Ascii.pgTotal opts = action
        unlessDone _ _ = do
          let fmt = fromMaybe (Ascii.pgFormat opts) (Ascii.pgOnCompletion opts)
          onCompletion <- Ascii.pgGetProgressStr opts opts {Ascii.pgFormat = fmt} <$> Ascii.Internal.getInfoStats info
          setConsoleRegionStrict region onCompletion

    handleMessage info n = do
      -- Update the completed tick count
      modifyMVar_ (Ascii.Internal.pgCompleted info) (\c -> return (c + n))
      -- Find and update the current and first tick times
      stats <- Ascii.Internal.getInfoStats info
      let progressStr = Ascii.Internal.pgGetProgressStr opts opts stats
      setConsoleRegionStrict region progressStr

-- | Cancel async updates for a progress bar.
cancelProgressBar :: Ascii.ProgressBar -> IO ()
cancelProgressBar (Ascii.ProgressBar _ future _) = Async.cancel future

-- | Cancel async updates and replace the console region with the given string.
clearProgressBarWith :: Ascii.ProgressBar -> String -> IO ()
clearProgressBarWith pg@(Ascii.ProgressBar _ _ region) str = do
  cancelProgressBar pg
  setConsoleRegionStrict region str
