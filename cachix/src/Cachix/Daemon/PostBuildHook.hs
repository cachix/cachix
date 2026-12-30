{-# LANGUAGE CPP #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TypeApplications #-}

module Cachix.Daemon.PostBuildHook
  ( -- * Post-build hook setup
    PostBuildHookEnv (..),
    withSetup,
    writeHookScript,

    -- * Set up env vars
    EnvVar,
    modifyEnv,

    -- * Internal
    buildNixConfEnv,
    buildNixUserConfFilesEnv,
    postBuildHookScript,
    withRunnerFriendlyTempDirectory,
    unixSocketMaxPath,
  )
where

import Control.Monad.Catch (MonadMask)
import Control.Monad.Catch qualified as E
import Data.Containers.ListUtils (nubOrd)
import Data.String (String)
import Data.String.Here
import Protolude
import System.Directory
  ( XdgDirectory (XdgConfig),
    XdgDirectoryList (XdgConfigDirs),
    getXdgDirectory,
    getXdgDirectoryList,
    removeDirectoryRecursive,
  )
import System.Environment (getExecutablePath, lookupEnv)
import System.FilePath ((</>))
import System.IO.Temp (getCanonicalTemporaryDirectory)
import System.Posix.Files
import System.Posix.Temp (mkdtemp)

type EnvVar = (String, String)

modifyEnv :: EnvVar -> [EnvVar] -> [EnvVar]
modifyEnv (envName, envValue) processEnv =
  nubOrd $ (envName, envValue) : processEnv

data PostBuildHookEnv = PostBuildHookEnv
  { tempDir :: !FilePath,
    postBuildHookConfigPath :: !FilePath,
    postBuildHookScriptPath :: !FilePath,
    daemonSock :: !FilePath,
    envVar :: !EnvVar
  }

withSetup :: Maybe FilePath -> (PostBuildHookEnv -> IO a) -> IO a
withSetup mdaemonSock f =
  withRunnerFriendlyTempDirectory "cachix-daemon" $ \tempDir -> do
    let postBuildHookScriptPath = tempDir </> "post-build-hook.sh"
        postBuildHookConfigPath = tempDir </> "nix.conf"
        daemonSock = fromMaybe (tempDir </> "daemon.sock") mdaemonSock

    cachixBin <- getExecutablePath
    writeFile postBuildHookScriptPath (postBuildHookScript False cachixBin daemonSock)
    setFileMode postBuildHookScriptPath 0o755

    mnixConfEnv <- buildNixConfEnv postBuildHookScriptPath
    nixUserConfFilesEnv <- buildNixUserConfFilesEnv postBuildHookConfigPath
    envVar <- case mnixConfEnv of
      Just nixConfEnv -> return nixConfEnv
      Nothing -> do
        writeFile postBuildHookConfigPath (postBuildHookConfig postBuildHookScriptPath)
        return nixUserConfFilesEnv

    f PostBuildHookEnv {..}

-- | Rewrite the post-build hook script, optionally forwarding @$DRV_PATH^*@
-- for caches that support CA build traces.
writeHookScript :: PostBuildHookEnv -> Bool -> IO ()
writeHookScript PostBuildHookEnv {postBuildHookScriptPath, daemonSock} includeDrvPath = do
  cachixBin <- getExecutablePath
  writeFile postBuildHookScriptPath (postBuildHookScript includeDrvPath cachixBin daemonSock)
  setFileMode postBuildHookScriptPath 0o755

-- | Build the NIX_CONF environment variable.
--
-- NIX_CONF completely overrides the nix.conf.
-- This is generally undesirable because the user and system nix.confs contain important settings, like substituters.
-- Therefore, this returns Nothing if NIX_CONF is not already set to allow fallback to NIX_USER_CONF_FILES.
buildNixConfEnv :: FilePath -> IO (Maybe EnvVar)
buildNixConfEnv postBuildHookScriptPath =
  fmap appendNixConf <$> lookupEnv "NIX_CONF"
  where
    appendNixConf :: String -> EnvVar
    appendNixConf conf =
      ( "NIX_CONF",
        conf <> "\n" <> toS (postBuildHookConfig postBuildHookScriptPath)
      )

-- | Build the NIX_USER_CONF_FILES environment variable.
--
-- From man nix.conf:
--
-- If NIX_USER_CONF_FILES is set, then each path separated by : will be loaded in reverse order.
--
-- Otherwise it will look for nix/nix.conf files in XDG_CONFIG_DIRS and XDG_CONFIG_HOME. If
-- unset, XDG_CONFIG_DIRS defaults to /etc/xdg, and XDG_CONFIG_HOME defaults to $HOME/.config
-- as per XDG Base Directory Specification.
--
-- We don't need to load the system config from $NIX_CONF_DIR/nix.conf.
-- Nix loads it by default and uses it as the base config.
buildNixUserConfFilesEnv :: FilePath -> IO EnvVar
buildNixUserConfFilesEnv nixConfPath = do
  -- A user can set NIX_USER_CONF_FILES to override the default nix.conf files.
  -- In that case, we reuse it and prepend our own config file.
  mexistingEnv <- lookupEnv "NIX_USER_CONF_FILES"

  newNixUserConfFiles <- case mexistingEnv of
    Just existingEnv -> return $ nixConfPath <> ":" <> existingEnv
    Nothing -> do
      userConfigFiles <- getUserConfigFiles

      -- Combine all the nix.conf paths into one string, separated by colons.
      -- Filter out empty paths.
      return $ intercalate ":" $ filter (not . null) $ nixConfPath : userConfigFiles

  return ("NIX_USER_CONF_FILES", newNixUserConfFiles)

getUserConfigFiles :: IO [FilePath]
getUserConfigFiles =
  fmap (</> "nix/nix.conf") <$> getUserConfigDirs

getUserConfigDirs :: IO [FilePath]
getUserConfigDirs = do
  configHome <- getXdgDirectory XdgConfig empty
  configDirs <- getXdgDirectoryList XdgConfigDirs

  return $ configHome : configDirs

postBuildHookConfig :: FilePath -> Text
postBuildHookConfig scriptPath =
  [iTrim|
post-build-hook = ${toS scriptPath :: Text}
  |]

postBuildHookScript :: Bool -> FilePath -> FilePath -> Text
postBuildHookScript includeDrvPath cachixBin socketPath
  | includeDrvPath =
      [iTrim|
\#!/bin/sh

\# set -eu
set -f # disable globbing

set -- $OUT_PATHS
if [ -n "$DRV_PATH" ]; then
  set -- "$@" "$DRV_PATH^*"
fi

exec ${toS cachixBin :: Text} daemon push \\
  --socket ${toS socketPath :: Text} \\
  "$@"
  |]
  | otherwise =
      [iTrim|
\#!/bin/sh

\# set -eu
set -f # disable globbing

exec ${toS cachixBin :: Text} daemon push \\
  --socket ${toS socketPath :: Text} \\
  $OUT_PATHS
  |]

-- | Maximum length for Unix socket paths (sizeof(sockaddr_un.sun_path)).
-- Linux: 108, macOS/BSD: 104.
unixSocketMaxPath :: Int
#if defined(linux_HOST_OS)
unixSocketMaxPath = 108
#else
unixSocketMaxPath = 104
#endif

-- | Run an action with a temporary directory.
--
-- Uses RUNNER_TEMP if set and the resulting socket path fits within Unix limits.
-- Falls back to system temp directory if the path would be too long.
-- The directory is deleted after use.
withRunnerFriendlyTempDirectory :: (MonadIO m, MonadMask m) => String -> (FilePath -> m a) -> m a
withRunnerFriendlyTempDirectory prefix action = do
  runnerTempDir <- liftIO $ lookupEnv "RUNNER_TEMP"
  systemTempDir <- liftIO getCanonicalTemporaryDirectory

  -- Check if RUNNER_TEMP would result in a path that's too long for Unix sockets.
  -- mkdtemp appends 6 random chars to the prefix.
  let wouldFit dir = length (dir </> prefix <> "XXXXXX" </> "daemon.sock") < unixSocketMaxPath
      baseDir = case runnerTempDir of
        Just rt | wouldFit rt -> rt
        _ -> systemTempDir

  let dirTemplate = baseDir </> prefix
  E.bracket
    (liftIO $ mkdtemp dirTemplate)
    (liftIO . ignoringIOErrors . removeDirectoryRecursive)
    action
  where
    ignoringIOErrors :: IO () -> IO ()
    ignoringIOErrors io = io `E.catch` (\(_ :: IOException) -> return ())
