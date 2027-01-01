module Cachix.Client.Command.Watch
  ( watchExec,
    watchStore,
    watchExecDaemon,
    watchExecStore,
  )
where

import Cachix.Client.BuildTrace qualified as BuildTrace
import Cachix.Client.Command.Push
import Cachix.Client.Config qualified as Config
import Cachix.Client.Env (Env (..))
import Cachix.Client.InstallationMode qualified as InstallationMode
import Cachix.Client.OptionsParser
  ( DaemonOptions (..),
    PushOptions (..),
    WatchExecMode (..),
    defaultKeepAliveInterval,
    defaultKeepAliveTimeout,
  )
import Cachix.Client.Progress qualified as Progress
import Cachix.Client.Push (PushParams (..))
import Cachix.Client.WatchStore qualified as WatchStore
import Cachix.Daemon qualified as Daemon
import Cachix.Daemon.Log qualified as Daemon.Log
import Cachix.Daemon.NarinfoQuery (NarinfoQueryOptions)
import Cachix.Daemon.PostBuildHook qualified as Daemon.PostBuildHook
import Cachix.Daemon.Progress qualified as Daemon.Progress
import Cachix.Daemon.PushManager qualified as PushManager
import Cachix.Daemon.Types
import Cachix.Daemon.Types.Daemon qualified as Daemon.Types
import Cachix.Types.BinaryCache (BinaryCacheName)
import Cachix.Types.BinaryCache qualified as BinaryCache
import Cachix.Types.Capabilities qualified as Capabilities
import Conduit
import Control.Concurrent.Async qualified as Async
import Control.Concurrent.STM (modifyTVar', newTVarIO, readTVar)
import Control.Exception.Safe (catchAny)
import Control.Monad.Catch (generalBracket)
import Data.Conduit.Combinators qualified as C
import Data.Conduit.TMChan qualified as C
import Data.Generics.Labels ()
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
import Data.Set qualified as Set
import Data.Text.IO (hGetLine)
import GHC.IO.Handle (hDuplicate, hDuplicateTo)
import Hercules.CNix.Store (storeDir, withStore)
import Protolude hiding (toS)
import Protolude.Conv
import Servant.Conduit ()
import System.Console.Pretty
import System.Environment (getEnvironment, lookupEnv)
import System.FSNotify qualified as FSNotify
import System.IO.Error (isEOFError)
import System.IO.Temp (withTempFile)
import System.Posix.Signals qualified as Signals
import System.Process qualified

watchStore :: Env -> PushOptions -> Text -> IO ()
watchStore env opts name =
  Progress.withConsoleRegions $
    withPushParamsWithCacheInfo env opts name $ \pushParams cacheInfo ->
      WatchStore.startWorkersWithTraces
        (pushParamsStore pushParams)
        (numJobs opts)
        pushParams
        (publishChainAndReport env pushParams cacheInfo)

-- | Run a command and upload any new paths to the binary cache.
--
-- In auto mode, registers a post-build hook if the user is trusted.
-- Otherwise, falls back to watching the entire Nix store.
watchExec :: Env -> WatchExecMode -> PushOptions -> NarinfoQueryOptions -> BinaryCacheName -> Text -> [Text] -> IO ()
watchExec env watchExecMode pushOptions batchOptions cacheName cmd args = do
  case watchExecMode of
    PostBuildHook ->
      watchExecDaemon env pushOptions batchOptions cacheName cmd args
    Store ->
      watchExecStore env pushOptions cacheName cmd args
    Auto -> do
      nixEnv <- InstallationMode.getNixEnv

      if InstallationMode.isTrusted nixEnv
        then watchExecDaemon env pushOptions batchOptions cacheName cmd args
        else do
          putErrText fallbackWarning
          watchExecStore env pushOptions cacheName cmd args
  where
    fallbackWarning =
      color Yellow "WARNING: " <> "failed to register a post-build hook for this command because you're not a trusted user. Falling back to watching the entire Nix store for new paths."

-- | Cache capabilities relevant to publishing build traces.
newtype TraceSupport = TraceSupport
  { traceSupportCapabilities :: Capabilities.Capabilities
  }

traceSupportFor :: BinaryCache.BinaryCache -> Maybe TraceSupport
traceSupportFor bc =
  let support = TraceSupport (BinaryCache.capabilities bc)
   in if Capabilities.hasCapability Capabilities.publishBuildTraces (traceSupportCapabilities support)
        then Just support
        else Nothing

-- | Run a command and push any new paths to the binary cache.
--
-- Requires the user to be a trusted user in a multi-user installation.
watchExecDaemon :: Env -> PushOptions -> NarinfoQueryOptions -> BinaryCacheName -> Text -> [Text] -> IO ()
watchExecDaemon env pushOpts batchOptions cacheName cmd args = do
  envSocketPath <- lookupEnv "CACHIX_DAEMON_SOCKET"
  Daemon.PostBuildHook.withSetup envSocketPath $ \hookEnv ->
    withTempFile (Daemon.PostBuildHook.tempDir hookEnv) "daemon-log-capture" $ \_ logHandle ->
      withStore $ \store -> do
        let daemonOptions =
              DaemonOptions
                { daemonAllowRemoteStop = False,
                  daemonNarinfoQueryOptions = batchOptions,
                  daemonSocketPath = Just (Daemon.PostBuildHook.daemonSock hookEnv),
                  daemonKeepAliveInterval = defaultKeepAliveInterval,
                  daemonKeepAliveTimeout = defaultKeepAliveTimeout
                }
        let logLevel =
              if Config.verbose (cachixoptions env)
                then Daemon.Log.Debug
                else Daemon.Log.Info
        logger <- Daemon.Log.new Daemon.Log.namespace (Just logHandle) logLevel
        exitCode <- Daemon.Log.withLogger logger $ \registeredLogger -> do
          daemon <- Daemon.new env store daemonOptions registeredLogger pushOpts cacheName
          observedDrvsRef <- newIORef (Set.empty :: Set FilePath)
          let bc = Daemon.Types.daemonBinaryCache daemon
              mTraceSupport = traceSupportFor bc
              hookScriptMode = case mTraceSupport of
                Just _ -> Daemon.PostBuildHook.HookScriptForwardDrvPath
                Nothing -> Daemon.PostBuildHook.HookScriptOutputsOnly
          Daemon.PostBuildHook.writeHookScript hookEnv hookScriptMode

          (cmdExit, daemonExit) <-
            generalBracket
              (startDaemonThread daemon)
              (\threads _exitCase -> shutdownDaemonThread daemon logHandle threads)
              $ \_ -> do
                let runCommand = do
                      processEnv <- getEnvironment
                      let newProcessEnv = Daemon.PostBuildHook.modifyEnv (Daemon.PostBuildHook.envVar hookEnv) processEnv
                      let process =
                            (System.Process.proc (toS cmd) (toS <$> args))
                              { System.Process.std_out = System.Process.Inherit,
                                System.Process.env = Just newProcessEnv,
                                System.Process.delegate_ctlc = True
                              }
                      System.Process.withCreateProcess process $ \_ _ _ processHandle ->
                        System.Process.waitForProcess processHandle
                cmdExit <-
                  case mTraceSupport of
                    Just _ -> withDrvWatcher store observedDrvsRef runCommand
                    Nothing -> runCommand

                -- Queue realized CA derivations observed during the command before
                -- shutdown so early-cutoff derivations (which never trigger
                -- post-build-hook) still publish their build traces and dependency
                -- edges through PushManager.
                when (isJust mTraceSupport) $ do
                  observedDrvs <- Set.toAscList <$> readIORef observedDrvsRef
                  unless (null observedDrvs) $ do
                    chain <- BuildTrace.resolveChain store observedDrvs
                    let outPaths = BuildTrace.rcOutputPaths chain
                    when (WatchStore.chainHasTraceWork chain && not (null outPaths)) $
                      void $
                        PushManager.runPushManager (Daemon.Types.daemonPushManager daemon) $
                          PushManager.addResolvedPushJob outPaths chain

                pure cmdExit

          pure $ case cmdExit of
            ExitFailure _ -> cmdExit
            ExitSuccess -> daemonExit

        exitWith exitCode
  where
    withDrvWatcher store ref action = do
      storeDirPath <- toS . decodeUtf8With lenientDecode <$> storeDir store
      inFlight <- newTVarIO (0 :: Int)
      let drvPathFromEvent = \case
            FSNotify.Removed fp _ _ ->
              case WatchStore.parseLockFileTarget fp of
                Just (WatchStore.LockFileDrv drvPath) -> Just drvPath
                _ -> Nothing
            _ -> Nothing
      FSNotify.withManager $ \mgr -> do
        stopWatch <-
          FSNotify.watchDir
            mgr
            storeDirPath
            (isJust . drvPathFromEvent)
            ( \event -> for_ (drvPathFromEvent event) $ \drvPath ->
                bracket_
                  (atomically $ modifyTVar' inFlight (+ 1))
                  (atomically $ modifyTVar' inFlight (\n -> n - 1))
                  (atomicModifyIORef' ref (\s -> (Set.insert drvPath s, ())))
            )
            `catchAny` \err -> do
              putErrText $ color Yellow $ "Warning: could not watch store for .drv files: " <> toS (displayException err)
              pure pass
        let drainAndStop = do
              -- Allow buffered kernel inotify / macOS FSEvents events from a
              -- just-finished build to arrive before removing the watch.
              threadDelay 100_000
              stopWatch
              atomically $ readTVar inFlight >>= check . (== 0)
        action `finally` drainAndStop
    -- Launch the daemon in the background and subscribe to all push events
    startDaemonThread daemon = do
      daemonThread <- Async.async $ Daemon.run daemon
      daemonChan <- Daemon.subscribeAll daemon
      return (daemonThread, daemonChan)

    shutdownDaemonThread daemon logHandle (daemonThread, daemonChan) = do
      -- TODO: process and fold events into a state during command execution
      daemonRes <- Async.withAsync (postWatchExec daemonChan) $ \_ -> do
        Daemon.stopIO daemon
        Async.wait daemonThread

      let code = toExitCode daemonRes
      -- Print the daemon log in case there was an internal error
      case code of
        ExitFailure _ -> printLog logHandle
        ExitSuccess -> return ()
      pure code

    postWatchExec chan =
      Progress.withConsoleRegions $ do
        progressState <- Daemon.Progress.newProgressState
        runConduit $
          C.sourceTMChan chan
            .| C.mapM_ (liftIO . Daemon.Progress.displayPushEvent progressState)

    printLog h = getLineLoop
      where
        getLineLoop = do
          eline <- try $ hGetLine h
          case eline of
            Left e
              | isEOFError e -> return ()
              | otherwise -> putErrText $ "Error reading daemon log: " <> show e
            Right line -> do
              hPutStr stderr line
              getLineLoop

-- | Runs a command while watching the entire Nix store and pushing any new paths.
--
-- Prefer to use the more granular 'watchExecDaemon' whenever possible.
watchExecStore :: Env -> PushOptions -> BinaryCacheName -> Text -> [Text] -> IO ()
watchExecStore env pushOpts name cmd args =
  withPushParamsWithCacheInfo env pushOpts name $ \pushParams cacheInfo -> do
    stdoutOriginal <- hDuplicate stdout
    let process =
          (System.Process.proc (toS cmd) (toS <$> args))
            { System.Process.std_out = System.Process.UseHandle stdoutOriginal
            }
        watch = do
          hDuplicateTo stderr stdout -- redirect all stdout to stderr
          Progress.withConsoleRegions $
            WatchStore.startWorkersWithTraces
              (pushParamsStore pushParams)
              (numJobs pushOpts)
              pushParams
              (publishChainAndReport env pushParams cacheInfo)

    (_, exitCode) <-
      Async.concurrently watch $ do
        exitCode <-
          bracketOnError
            (getProcessHandle <$> System.Process.createProcess process)
            ( \processHandle -> do
                -- Terminate the process
                uninterruptibleMask_ (System.Process.terminateProcess processHandle)
                -- Wait for the process to clean up and exit
                _ <- System.Process.waitForProcess processHandle
                -- Stop watching the store and wait for all paths to be pushed
                Signals.raiseSignal Signals.sigINT
            )
            System.Process.waitForProcess

        -- Stop watching the store and wait for all paths to be pushed
        Signals.raiseSignal Signals.sigINT
        return exitCode

    exitWith exitCode
  where
    getProcessHandle (_, _, _, processHandle) = processHandle
