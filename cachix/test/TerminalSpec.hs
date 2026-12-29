module TerminalSpec (spec) where

import Cachix.Client.Terminal (isCI, isDumbTerminal, useInteractiveProgress, useInteractiveProgressForHandles)
import Data.String (String)
import Protolude
import System.Environment (lookupEnv, setEnv, unsetEnv)
import System.IO (hClose)
import System.Posix.IO (closeFd, fdToHandle)
import System.Posix.Terminal (openPseudoTerminal)
import Test.Hspec

spec :: Spec
spec = do
  describe "isCI" $ do
    it "recognizes supported CI values" $ do
      fmap isCI [Just "true", Just "1", Just "TRUE"] `shouldBe` [True, True, True]

    it "does not treat other values as CI" $ do
      fmap isCI [Nothing, Just "false", Just "0", Just ""] `shouldBe` [False, False, False, False]

  describe "isDumbTerminal" $ do
    it "recognizes dumb terminal values" $ do
      fmap isDumbTerminal [Just "dumb", Just "DUMB"] `shouldBe` [True, True]

    it "does not treat capable or unset terminals as dumb" $ do
      fmap isDumbTerminal [Nothing, Just "", Just "xterm-256color"] `shouldBe` [False, False, False]

  describe "useInteractiveProgress" $ do
    it "rejects non-terminal handles" $ do
      withFile "/dev/null" WriteMode $ \hdl ->
        useInteractiveProgress hdl `shouldReturn` False

    it "enables progress on a terminal outside CI with a capable TERM" $
      withEnv [("CI", Nothing), ("TERM", Just "xterm-256color")] $
        withPseudoTerminalHandle $ \ptyHdl ->
          useInteractiveProgress ptyHdl `shouldReturn` True

    it "disables progress on a terminal when CI is true" $
      withEnv [("CI", Just "true"), ("TERM", Just "xterm-256color")] $
        withPseudoTerminalHandle $ \ptyHdl ->
          useInteractiveProgress ptyHdl `shouldReturn` False

    it "disables progress on a terminal when TERM is dumb" $
      withEnv [("CI", Nothing), ("TERM", Just "dumb")] $
        withPseudoTerminalHandle $ \ptyHdl ->
          useInteractiveProgress ptyHdl `shouldReturn` False

  describe "useInteractiveProgressForHandles" $ do
    it "rejects piped stdout with a terminal stderr" $
      withEnv [("CI", Nothing), ("TERM", Just "xterm-256color")] $
        withFile "/dev/null" WriteMode $ \nullHdl ->
          withPseudoTerminalHandle $ \ptyHdl -> do
            useInteractiveProgressForHandles [nullHdl, ptyHdl] `shouldReturn` False
            useInteractiveProgressForHandles [ptyHdl, nullHdl] `shouldReturn` False
            useInteractiveProgressForHandles [ptyHdl, ptyHdl] `shouldReturn` True

withPseudoTerminalHandle :: (Handle -> IO a) -> IO a
withPseudoTerminalHandle action =
  bracket acquire release $ \(_, slaveHdl) -> action slaveHdl
  where
    acquire = do
      (masterFd, slaveFd) <- openPseudoTerminal
      slaveHdl <- fdToHandle slaveFd `onException` (closeFd slaveFd >> closeFd masterFd)
      pure (masterFd, slaveHdl)
    release (masterFd, slaveHdl) = do
      hClose slaveHdl `finally` closeFd masterFd

withEnv :: [(String, Maybe String)] -> IO a -> IO a
withEnv overrides action =
  bracket save restore $ \_ -> do
    traverse_ apply overrides
    action
  where
    save = forM overrides $ \(k, _) -> (k,) <$> lookupEnv k
    restore = traverse_ apply
    apply (k, Nothing) = unsetEnv k
    apply (k, Just v) = setEnv k v
