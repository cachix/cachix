module ProgressSpec (spec) where

import Cachix.Client qualified as Client
import Cachix.Client.Progress qualified as Progress
import Cachix.Client.WatchStore (LockFileTarget (..), parseLockFileTarget)
import Cachix.Deploy.Agent qualified as Agent
import Cachix.Nix.StorePath (parseDerivationBasename, parseOutputName)
import Control.Concurrent.Async (mapConcurrently_)
import Protolude
import System.Mem (performMajorGC)
import System.Posix.Signals qualified as Signal
import System.Timeout (timeout)
import Test.Hspec

spec :: Spec
spec = do
  describe "strict console region progress bars" $ do
    it "tears down concurrent progress bars without self-blackholing or hanging" $ do
      let paths =
            [ ("/nix/store/k0ya0qmvhv2d3q2r0cpg4iz78n266nam-cachix-test-floating-parent", 168),
              ("/nix/store/gi4ma8fl3pk0ispjsy8l8k8vcrbg7ysc-cachix-test-floating-parent-dev", 168),
              ("/nix/store/sfybn2q7qk0rx6rj1vm1alb745nlfb7q-cachix-test-input-addressed", 168)
            ]
      result <-
        timeout (30 * 1_000_000) $
          replicateM_ 50 $
            Progress.displayConsoleRegions $
              mapConcurrently_
                ( \(path, size) -> do
                    pg <- Progress.newUploadProgressBar path size ""
                    Progress.tickProgressBar pg (fromIntegral size)
                    Progress.completeProgressBar pg
                )
                paths
      result `shouldBe` Just ()

  describe "watch store lock path parsing" $ do
    let drvBasename = "00000000000000000000000000000000-pkg.drv"
        dottedDrvBasename = "00000000000000000000000000000000-pkg.drv.bar.drv"
        outputBasename = "00000000000000000000000000000000-pkg"
        outputName = fromMaybe (panic "invalid output name") (parseOutputName "out")
        parseDrv name = fromMaybe (panic "invalid derivation basename") (parseDerivationBasename (toS name :: Text))
    it "parses .drv.lock paths" $
      parseLockFileTarget ("/nix/store/" <> drvBasename <> ".lock")
        `shouldBe` Just (LockFileDrv ("/nix/store/" <> drvBasename))
    it "parses floating-CA .drv.<output>.lock paths" $
      parseLockFileTarget ("/nix/store/" <> drvBasename <> ".out.lock")
        `shouldBe` Just (LockFileCaOutput (parseDrv drvBasename) outputName)
    it "parses floating-CA paths whose derivation name contains .drv." $
      parseLockFileTarget ("/nix/store/" <> dottedDrvBasename <> ".out.lock")
        `shouldBe` Just (LockFileCaOutput (parseDrv dottedDrvBasename) outputName)
    it "parses output lock paths" $
      parseLockFileTarget ("/nix/store/" <> outputBasename <> ".lock")
        `shouldBe` Just (LockFileOutput ("/nix/store/" <> outputBasename))
    it "rejects paths without a .lock suffix" $
      parseLockFileTarget ("/nix/store/" <> drvBasename) `shouldBe` Nothing

  describe "signal handler weak thread references" $ do
    it "does not suppress deadlock detection in Cachix.Client.installSignalHandlers" $
      assertDeadlockDetectedAfter (Client.installSignalHandlers False)

    it "does not suppress deadlock detection in Cachix.Deploy.Agent.installSignalHandlers" $
      assertDeadlockDetectedAfter (Agent.installSignalHandlers (pure ()))

assertDeadlockDetectedAfter :: IO () -> Expectation
assertDeadlockDetectedAfter installHandlers =
  withSavedSignalHandlers [Signal.sigINT, Signal.sigTERM, Signal.sigHUP, Signal.sigPIPE] $ do
    installed <- newEmptyMVar
    resVar <- newEmptyMVar
    -- Do not retain the worker ThreadId here; only the signal handler table may reference it.
    void $ forkIO $ do
      installHandlers
      putMVar installed ()
      deadMVar <- newEmptyMVar :: IO (MVar ())
      res <- try (takeMVar deadMVar)
      putMVar resVar (res :: Either BlockedIndefinitelyOnMVar ())
    takeMVar installed
    result <- timeout (2 * 1_000_000) $ do
      let waitDeadlock = do
            performMajorGC
            tryTakeMVar resVar >>= \case
              Just r -> pure r
              Nothing -> threadDelay 10_000 >> waitDeadlock
      waitDeadlock
    case result of
      Just (Left BlockedIndefinitelyOnMVar) -> pure ()
      other -> expectationFailure $ "Expected BlockedIndefinitelyOnMVar, got: " <> show other

withSavedSignalHandlers :: [Signal.Signal] -> IO a -> IO a
withSavedSignalHandlers signals action =
  bracket save restore (const action)
  where
    save =
      forM signals $ \sig -> do
        old <- Signal.installHandler sig Signal.Ignore Nothing
        void $ Signal.installHandler sig old Nothing
        pure (sig, old)
    restore =
      traverse_ $ \(sig, old) ->
        void $ Signal.installHandler sig old Nothing
