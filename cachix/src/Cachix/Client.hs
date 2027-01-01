module Cachix.Client
  ( main,
    installSignalHandlers,
  )
where

import Cachix.Client.CNix qualified as Client.CNix
import Cachix.Client.Command qualified as Command
import Cachix.Client.Config qualified as Config
import Cachix.Client.Env (cachixoptions, mkEnv)
import Cachix.Client.Exception (CachixException (DeprecatedCommand))
import Cachix.Client.OptionsParser
  ( CachixCommand (..),
    DaemonCommand (..),
    PushArguments (..),
    daemonNarinfoQueryOptions,
    getOpts,
  )
import Cachix.Client.Version (cachixVersion)
import Cachix.Daemon qualified as Daemon
import Cachix.Daemon.Client qualified as Daemon.Client
import Cachix.Deploy.ActivateCommand as ActivateCommand
import Cachix.Deploy.Agent qualified as AgentCommand
import Cachix.Deploy.OptionsParser qualified as DeployOptions
import Hercules.CNix qualified as CNix
import Hercules.CNix.Util qualified as CNix.Util
import Protolude
import System.Mem.Weak (deRefWeak)
import System.Posix.Signals qualified as Signal

main :: IO ()
main = do
  (flags, command) <- getOpts
  env <- mkEnv flags

  let useNixStore = needsNixStore command
  when useNixStore initNixStore
  installSignalHandlers useNixStore

  let cachixOptions = cachixoptions env
  case command of
    AuthToken source store -> Command.authtoken env source store
    Config configCommand -> Config.run cachixOptions configCommand
    Daemon (DaemonDoctor daemonOptions) -> Command.daemonDoctor env daemonOptions
    Daemon (DaemonRun daemonOptions pushOptions mcacheName) -> Daemon.start env daemonOptions pushOptions mcacheName
    Daemon (DaemonStop daemonOptions) -> Daemon.Client.stop env daemonOptions
    Daemon (DaemonPushPaths daemonOptions daemonPushOptions storePaths) -> Daemon.Client.push env daemonOptions daemonPushOptions storePaths
    Daemon (DaemonWatchExec daemonOptions pushOptions cacheName cmd args) -> Command.watchExecDaemon env pushOptions (daemonNarinfoQueryOptions daemonOptions) cacheName cmd args
    DeployCommand (DeployOptions.Agent opts) -> AgentCommand.run cachixOptions opts
    DeployCommand (DeployOptions.Activate opts) -> ActivateCommand.run env opts
    Doctor doctorOptions -> Command.doctor env doctorOptions
    GenerateKeypair name store -> Command.generateKeypair env name store
    Import pushOptions name uri -> Command.import' env pushOptions name uri
    Pin pinArgs -> Command.pin env pinArgs
    PinGet pinArgs -> Command.getPin env pinArgs
    Push (PushPaths opts name cliPaths) -> Command.push env opts name cliPaths
    Push (PushWatchStore _ _) ->
      throwIO $ DeprecatedCommand "DEPRECATED: cachix watch-store has replaced cachix push --watch-store."
    List listOptions -> Command.list env listOptions
    Remove name useOptions -> Command.remove env name useOptions
    Use name useOptions -> Command.use env name useOptions
    Version -> putText cachixVersion
    WatchExec watchExecMode pushArgs batchOptions name cmd args ->
      Command.watchExec env watchExecMode pushArgs batchOptions name cmd args
    WatchStore watchArgs name -> Command.watchStore env watchArgs name

needsNixStore :: CachixCommand -> Bool
needsNixStore = \case
  Daemon (DaemonRun {}) -> True
  Daemon (DaemonPushPaths {}) -> True
  Daemon (DaemonWatchExec {}) -> True
  Import {} -> True
  Pin {} -> True
  Push (PushPaths {}) -> True
  WatchExec {} -> True
  WatchStore {} -> True
  _ -> False

-- | Install client-wide signal handlers.
installSignalHandlers :: Bool -> IO ()
installSignalHandlers useNixStore = do
  -- CNix drops its Haskell interrupt callback. Interrupt both Nix and the
  -- command thread so signals terminate work in either runtime.
  -- Hold a weak reference so the signal handler table does not retain a strong
  -- GC root to the main thread and disable GHC deadlock detection.
  weakMainThreadId <- mkWeakThreadId =<< myThreadId
  for_ [Signal.sigINT, Signal.sigTERM, Signal.sigHUP] $ \signal ->
    Signal.installHandler
      signal
      ( Signal.Catch $ do
          when useNixStore CNix.Util.triggerInterrupt
          -- Use an asynchronous exception so HTTP clients do not wrap it as
          -- a connection failure and retry the interrupted request.
          deRefWeak weakMainThreadId >>= traverse_ (`throwTo` UserInterrupt)
      )
      Nothing

  -- Ignore sigPIPE.
  -- The default handler terminates the process.
  -- WARN: may be reset to SIG_DFL when initializing the Nix library.
  _ <- Signal.installHandler Signal.sigPIPE Signal.Ignore Nothing

  return ()

-- | Initialize the Nix library via CNix.
initNixStore :: IO ()
initNixStore = do
  signalset <- Signal.getSignalMask

  -- Initialize the Nix library
  CNix.init
  -- Prefer nix-daemon over direct LocalStore when running as root on multi-user
  -- NixOS/Linux (avoids Nix >= 2.35's private mount namespace requirement and
  -- keeps daemon protocol compatibility across Nix versions).
  Client.CNix.preferDaemonStoreIfAvailable
  -- Enable ca-derivations when connecting to nix-daemon (or when already
  -- configured by the user), avoiding surprise SQLite schema migrations or
  -- read-only crashes on direct local stores of non-CA users.
  Client.CNix.configureBuildTraceFeature >>= \case
    Left err -> putErrText $ "Warning: could not configure build trace features: " <> err
    Right _ -> pass

  -- darwin: restore the signal mask modified by Nix
  -- https://github.com/cachix/cachix/issues/501
  Signal.setSignalMask signalset
