module SecretSpecSpec (spec) where

import Cachix.Client.Command.Config (secretspecCacheMetadata)
import Cachix.Client.Command.Push (getConfigSigningKey, getPushSecretRequired)
import Cachix.Client.Config qualified as Config
import Cachix.Client.Push (PushSecret (..))
import Cachix.Client.SecretSpec qualified as SecretSpec
import Cachix.Client.URI qualified as URI
import Control.Monad.Fail (fail)
import Data.Aeson ((.:), (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Types (parseMaybe)
import Data.Bits qualified as Bits
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Text qualified as T
import Network.Socket.ByteString qualified as Socket
import Protolude
import Servant.Auth.Client (Token (..))
import StalledServer (withServer)
import System.Directory (Permissions (executable), canonicalizePath, createDirectoryIfMissing, doesFileExist, getPermissions, setPermissions, withCurrentDirectory)
import System.Environment (lookupEnv, setEnv, unsetEnv)
import System.FilePath (takeDirectory, (</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Posix.Files (fileMode, getFileStatus)
import System.Process qualified as Process
import Test.Hspec

spec :: Spec
spec = do
  describe "secretspec cache metadata" $ do
    it "retains one empty cache entry while removing legacy signing keys" $ do
      let caches =
            [ Config.BinaryCacheConfig "other" "other-key",
              Config.BinaryCacheConfig "example" "old-key",
              Config.BinaryCacheConfig "example" "older-key"
            ]
          result = secretspecCacheMetadata "example" caches
      map (\cache -> (Config.name cache, Config.secretKey cache)) result
        `shouldBe` [("other", "other-key"), ("example", "")]

    it "does not let empty metadata shadow secretspec key lookup" $ do
      let cfg =
            Config.Config
              (Token "auth-token")
              URI.defaultCachixURI
              [Config.BinaryCacheConfig "example" ""]
      getConfigSigningKey cfg "example" `shouldBe` Nothing

  describe "configured signing keys" $ do
    it "prefers the newest nonempty key for the requested cache" $ do
      let cfg =
            Config.Config
              (Token "auth-token")
              URI.defaultCachixURI
              [ Config.BinaryCacheConfig "example" "old-key",
                Config.BinaryCacheConfig "example" "new-key",
                Config.BinaryCacheConfig "example" "",
                Config.BinaryCacheConfig "other" "other-key"
              ]
      getConfigSigningKey cfg "example" `shouldBe` Just "new-key"
      getConfigSigningKey cfg "missing" `shouldBe` Nothing

  describe "generate-keypair --secretspec" $ do
    it "rejects an unavailable store before registering the public key" $
      withFakeSecretspec $ \_ argsPath _ -> do
        contacted <- newIORef False
        (code, _, _) <- runGenerateKeypair (writeIORef contacted True) (takeDirectory argsPath </> "config.dhall")
        code `shouldSatisfy` (/= ExitSuccess)
        readIORef contacted `shouldReturn` False
        doesFileExist argsPath `shouldReturn` False

    when SecretSpec.supported $
      it "never prints the stored signing key when saving cache metadata fails" $
        withFakeSecretspec $ \_ _ stdinPath ->
          withSetting "SECRETSPEC_PROVIDER" (Just "keyring") $ do
            -- The fake CLI creates a directory at the config path after storing the key.
            let config = takeDirectory stdinPath </> "config.dhall"
            (code, output, errors) <-
              withSetting "BLOCK_CONFIG" (Just config) $
                runGenerateKeypair (pure ()) config
            code `shouldSatisfy` (/= ExitSuccess)
            errors `shouldContain` "The signing key was saved in secretspec"
            (_, params) <- readRequests "resolver.set" stdinPath
            Just key <- pure $ parseMaybe (.: "value") params
            parseMaybe (.: "name") params `shouldBe` Just ("CACHIX_SIGNING_KEY" :: Text)
            T.null key `shouldBe` False
            T.isInfixOf key (toS (output <> errors)) `shouldBe` False

  when SecretSpec.supported $
    describe "secretspec integration" $ do
      it "detects configuration without invoking the CLI" $
        withFakeSecretspec $ \configPath argsPath _ -> do
          SecretSpec.isConfigured `shouldReturn` False
          withSetting "SECRETSPEC_PROVIDER" (Just "keyring") $
            SecretSpec.isConfigured `shouldReturn` True
          createDirectoryIfMissing True (takeDirectory configPath)
          writeFile configPath "[defaults]\nprovider = \"keyring\"\n"
          SecretSpec.isConfigured `shouldReturn` True
          doesFileExist argsPath `shouldReturn` False

      it "ignores audit settings, provider aliases and blank defaults" $
        withFakeSecretspec $ \configPath _ _ -> do
          createDirectoryIfMissing True (takeDirectory configPath)
          forM_ ["[audit]\nenabled = false", "[defaults.providers]\nwork = 'pass'", "defaults.provider = '   '"] $ \settings -> do
            writeFile configPath settings
            SecretSpec.isConfigured `shouldReturn` False
          writeFile configPath "defaults.provider = 'pass' # preferred"
          SecretSpec.isConfigured `shouldReturn` True

      it "checks resolver.set before registering a key with a read-only resolver" $
        withFakeSecretspec $ \_ argsPath stdinPath ->
          withSetting "SECRETSPEC_PROVIDER" (Just "keyring") $
            withSetting "FAKE_MODE" (Just "readonly") $ do
              contacted <- newIORef False
              (code, _, errors) <- runGenerateKeypair (writeIORef contacted True) (takeDirectory argsPath </> "config.dhall")
              code `shouldSatisfy` (/= ExitSuccess)
              errors `shouldContain` "writable SecretSpec IPC session"
              readIORef contacted `shouldReturn` False
              frames <- readFile stdinPath
              frames `shouldSatisfy` not . T.isInfixOf "resolver.set"

      it "retains the old token and suppresses resolver diagnostics on an unconfirmed write" $
        withFakeSecretspec $ \_ argsPath stdinPath ->
          withSetting "SECRETSPEC_PROVIDER" (Just "keyring") $
            withSetting "FAKE_MODE" (Just "unconfirmed") $ do
              let path = takeDirectory argsPath </> "cachix.dhall"
              writeFile path "{ authToken = \"existing-token\" }"
              (code, output, errors) <- Process.readProcessWithExitCode "cachix" ["--config", path, "authtoken", "--stdin"] "new-private-value"
              code `shouldSatisfy` (/= ExitSuccess)
              errors `shouldContain` "did not confirm storage"
              (output <> errors) `shouldNotContain` "new-private-value"
              Config.authToken <$> Config.getConfig path `shouldReturn` Token "existing-token"
              frames <- readFile stdinPath
              T.count "resolver.set" frames `shouldBe` 1

      it "uses a private stable base directory for relative dotenv providers" $
        withFakeSecretspec $ \_ _ stdinPath ->
          withSetting "SECRETSPEC_PROVIDER" (Just "dotenv") $ do
            let secret = "private-value-from-relative-dotenv"
            SecretSpec.setAuthToken (Just secret)
            (app, _) <- readRequests "resolver.set" stdinPath
            parseMaybe (.: "provider") app `shouldBe` Just ("dotenv" :: Text)
            parseMaybe (.: "profile") app `shouldBe` Just ("default" :: Text)
            Just manifest <- pure $ parseMaybe (.: "manifest") app
            parseMaybe (.: "kind") manifest `shouldBe` Just ("inline" :: Text)
            Just base <- pure $ parseMaybe (.: "base_dir") manifest
            status <- getFileStatus base
            fileMode status Bits..&. 0o077 `shouldBe` 0
            writeFile stdinPath ""
            SecretSpec.getAuthToken `shouldReturn` Just "fake-secret"
            (lookupApp, _) <- readRequests "resolver.get" stdinPath
            Just lookupManifest <- pure $ parseMaybe (.: "manifest") lookupApp
            Just lookupBase <- pure $ parseMaybe (.: "base_dir") lookupManifest
            canonicalizePath lookupBase `shouldReturn` base
            parseMaybe (.: "provider") lookupApp `shouldBe` Just ("dotenv" :: Text)

      it "skips provider lookups when a local signing key or token suffices" $
        withFakeSecretspec $ \_ argsPath _ ->
          withSetting "SECRETSPEC_PROVIDER" (Just "pass") $
            withSetting "CACHIX_AUTH_TOKEN" Nothing $
              withSetting "CACHIX_SIGNING_KEY" Nothing $ do
                let cfg = Config.Config (Token "") URI.defaultCachixURI []
                withSetting "CACHIX_SIGNING_KEY" (Just "local-key") $ do
                  PushSigningKey (Token "") _ <- getPushSecretRequired cfg "example"
                  pure ()
                PushSigningKey (Token "") _ <- getPushSecretRequired cfg {Config.binaryCaches = [Config.BinaryCacheConfig "example" "key"]} "example"
                PushToken (Token "token") <- getPushSecretRequired cfg {Config.authToken = Token "token"} "example"
                doesFileExist argsPath `shouldReturn` False

      it "combines a local token with a signing key recorded in secretspec" $
        withFakeSecretspec $ \_ _ stdinPath -> do
          let cfg = Config.Config (Token "local") URI.defaultCachixURI [Config.BinaryCacheConfig "example" ""]
          withSetting "CACHIX_AUTH_TOKEN" Nothing $
            withSetting "CACHIX_SIGNING_KEY" Nothing $ do
              PushSigningKey (Token "local") _ <- getPushSecretRequired cfg "example"
              (app, params) <- readRequests "resolver.get" stdinPath
              parseMaybe (.: "name") params `shouldBe` Just ("CACHIX_SIGNING_KEY" :: Text)
              Just manifest <- pure $ parseMaybe (.: "manifest") app
              Just toml <- pure $ parseMaybe (.: "toml") manifest
              toml `shouldSatisfy` T.isInfixOf "CACHIX_SIGNING_KEY_EXAMPLE"

      it "writes credentials only in the resolver.set frame and shuts down cleanly" $
        withFakeSecretspec $ \_ argsPath stdinPath -> do
          let secret = "private-value-never-in-argv"
          SecretSpec.setAuthToken (Just secret)
          readFile argsPath `shouldReturn` "serve\n"
          (app, params) <- readRequests "resolver.set" stdinPath
          parseMaybe (.: "name") params `shouldBe` Just ("CACHIX_AUTH_TOKEN" :: Text)
          parseMaybe (.: "value") params `shouldBe` Just secret
          parseMaybe (.: "purpose") params `shouldBe` Just (Aeson.object ["consumer" .= ("cachix" :: Text), "operation" .= ("authtoken" :: Text)])
          T.isInfixOf secret (show app) `shouldBe` False

      it "requests only the token from the nearest project using a read-only session" $
        withFakeSecretspec $ \_ argsPath stdinPath -> do
          let project = takeDirectory argsPath </> "project"
              subdir = project </> "nested"
              path = project </> "secretspec.toml"
          createDirectoryIfMissing True subdir
          writeFile path (projectManifest <> "CACHIX_AUTH_TOKEN = { description = 'Token' }\n")
          withSetting "SECRETSPEC_PROFILE" (Just "work") $
            withCurrentDirectory subdir $
              SecretSpec.getAuthToken `shouldReturn` Just "fake-secret"
          readFile argsPath `shouldReturn` "serve\n--read-only\n"
          (app, params) <- readRequests "resolver.get" stdinPath
          absolute <- canonicalizePath path
          parseMaybe (.: "manifest") app `shouldBe` Just (Aeson.object ["kind" .= ("path" :: Text), "path" .= absolute])
          parseMaybe (.: "profile") app `shouldBe` Just ("work" :: Text)
          parseMaybe (.: "name") params `shouldBe` Just ("CACHIX_AUTH_TOKEN" :: Text)
          parseMaybe (.: "representation") params `shouldBe` Just ("value" :: Text)

      it "falls back from a project miss to the embedded default profile" $
        withFakeSecretspec $ \_ argsPath stdinPath -> do
          writeFile (takeDirectory argsPath </> "secretspec.toml") projectManifest
          withSetting "SECRETSPEC_PROFILE" (Just "work") $
            withSetting "FAKE_MODE" (Just "fallback") $
              SecretSpec.getAuthToken `shouldReturn` Just "fake-secret"
          frames <- T.lines <$> readFile stdinPath
          (project, _) <- checkSession "resolver.get" (take 3 frames)
          parseMaybe (.: "profile") project `shouldBe` Just ("work" :: Text)
          (app, _) <- checkSession "resolver.get" (drop 3 frames)
          parseMaybe (.: "profile") app `shouldBe` Just ("default" :: Text)
          Just manifest <- pure $ parseMaybe (.: "manifest") app
          parseMaybe (.: "kind") manifest `shouldBe` Just ("inline" :: Text)

      it "treats a missing CLI, missing values and invalid representations as absent" $
        withFakeSecretspec $ \_ _ _ -> do
          withSetting "PATH" (Just "/nonexistent") $
            SecretSpec.getAuthToken `shouldReturn` Nothing
          forM_ ["missing", "empty", "invalid"] $ \mode ->
            withSetting "FAKE_MODE" (Just mode) $
              SecretSpec.getAuthToken `shouldReturn` Nothing

      it "pins the audit reason at initialization, using a fallback for blank input" $
        forM_ [("  ", "cachix credential store"), ("operator supplied reason", "operator supplied reason")] $ \(reason, expected) ->
          withFakeSecretspec $ \_ _ stdinPath ->
            withSetting "SECRETSPEC_REASON" (Just reason) $ do
              SecretSpec.setAuthToken (Just "private-value")
              (app, _) <- readRequests "resolver.set" stdinPath
              parseMaybe (.: "reason") app `shouldBe` Just (expected :: Text)

projectManifest :: Text
projectManifest =
  T.unlines
    [ "[project]",
      "name = 'test'",
      "revision = '1.0'",
      "[profiles.default]",
      "EXAMPLE = { description = 'Example', required = false }",
      "[profiles.work]",
      "UNRELATED = { description = 'Unrelated', required = true }"
    ]

readRequests :: Text -> FilePath -> IO (Aeson.Object, Aeson.Object)
readRequests method path = readFile path >>= checkSession method . T.lines

checkSession :: Text -> [Text] -> IO (Aeson.Object, Aeson.Object)
checkSession method frames = do
  let requests = mapMaybe (Aeson.decodeStrict . encodeUtf8) frames
  map (parseMaybe (.: "method")) requests
    `shouldBe` map Just (["rpc.initialize", method, "rpc.shutdown"] :: [Text])
  case requests of
    [start, request, _] -> do
      Just app <- pure $ parseMaybe (\o -> o .: "params" >>= (.: "application")) start
      Just params <- pure $ parseMaybe (.: "params") request
      pure (app, params)
    _ -> fail "Expected three IPC requests"

runGenerateKeypair :: IO () -> FilePath -> IO (ExitCode, [Char], [Char])
runGenerateKeypair onRequest config =
  withServer respond $ \port _ ->
    withSetting "CACHIX_AUTH_TOKEN" (Just "test-token") $
      withSetting "NO_PROXY" (Just "127.0.0.1") $
        withSetting "no_proxy" (Just "127.0.0.1") $
          Process.readProcessWithExitCode "cachix" ["--config", config, "--host", "http://127.0.0.1:" <> show port, "generate-keypair", "example", "--secretspec"] ""
  where
    respond connection = do
      onRequest
      void $ Socket.recv connection 4096
      Socket.sendAll connection "HTTP/1.1 200 OK\r\nContent-Type: application/json\r\nContent-Length: 0\r\nConnection: close\r\n\r\n"

writeExecutable :: FilePath -> Text -> IO ()
writeExecutable path contents = do
  writeFile path contents
  permissions <- getPermissions path
  setPermissions path permissions {executable = True}

withFakeSecretspec :: (FilePath -> FilePath -> FilePath -> IO a) -> IO a
withFakeSecretspec action =
  withSystemTempDirectory "cachix-fake-secretspec" $ \dir -> do
    oldPath <- lookupEnv "PATH"
    let binaryPath = dir </> "secretspec"
        configHome = dir </> "config"
        configPath = configHome </> "secretspec" </> "config.toml"
        argsPath = dir </> "args"
        stdinPath = dir </> "stdin"
        path = dir <> maybe "" (":" <>) oldPath
    writeExecutable binaryPath fakeSecretspec
    withSetting "PATH" (Just path) $
      withSetting "XDG_CONFIG_HOME" (Just configHome) $
        withSetting "SECRETSPEC_PROVIDER" Nothing $
          withSetting "FAKE_ARGS_FILE" (Just argsPath) $
            withSetting "FAKE_STDIN_FILE" (Just stdinPath) $
              withSetting "XDG_STATE_HOME" (Just (dir </> "state")) $
                withCurrentDirectory dir $
                  action configPath argsPath stdinPath

withSetting :: [Char] -> Maybe [Char] -> IO a -> IO a
withSetting name value action = bracket acquire restore (const action)
  where
    acquire = do
      oldValue <- lookupEnv name
      set value
      return oldValue
    restore = set
    set (Just newValue) = setEnv name newValue
    set Nothing = unsetEnv name

fakeSecretspec :: Text
fakeSecretspec =
  T.unlines
    [ "#!/bin/sh",
      "set -eu",
      "printf '%s\\n' \"$@\" > \"$FAKE_ARGS_FILE\"",
      "[ \"$*\" = serve ] || [ \"$*\" = \"serve --read-only\" ]",
      "methods='\"resolver.get\",\"resolver.release\"'",
      "[ \"${FAKE_MODE:-}\" = readonly ] || [ \"$*\" != serve ] || methods=\"$methods,\\\"resolver.set\\\"\"",
      "while IFS= read -r frame; do",
      "  printf '%s\\n' \"$frame\" >> \"$FAKE_STDIN_FILE\"",
      "  case \"$frame\" in",
      "    *rpc.initialize*)",
      "      kind=inline",
      "      case \"$frame\" in *'\"kind\":\"path\"'*) kind=path ;; esac",
      "      printf '{\"jsonrpc\":\"2.0\",\"id\":1,\"result\":{\"protocol\":\"secretspec.resolver\",\"version\":1,\"server\":{\"name\":\"fake\",\"version\":\"1\"},\"methods\":[%s],\"capabilities\":{},\"limits\":{\"max_frame_bytes\":1048576,\"max_in_flight\":1},\"application\":{\"manifest_kind\":\"%s\",\"supports_inline_manifest\":true}}}\\n' \"$methods\" \"$kind\" ;;",
      "    *resolver.get*)",
      "      [ \"$*\" = \"serve --read-only\" ]",
      "      case \"$kind:${FAKE_MODE:-}\" in",
      "        path:fallback|*:missing) result='{\"status\":\"missing\"}' ;;",
      "        *:invalid) result='{\"status\":\"resolved\",\"representation\":\"path\",\"value\":\"invalid\"}' ;;",
      "        *:empty) result='{\"status\":\"resolved\",\"representation\":\"value\",\"value\":\"\"}' ;;",
      "        *) result='{\"status\":\"resolved\",\"representation\":\"value\",\"value\":\"fake-secret\"}' ;;",
      "      esac",
      "      printf '{\"jsonrpc\":\"2.0\",\"id\":2,\"result\":%s}\\n' \"$result\" ;;",
      "    *resolver.set*)",
      "      if [ -n \"${BLOCK_CONFIG:-}\" ]; then mkdir \"$BLOCK_CONFIG\"; fi",
      "      if [ \"${FAKE_MODE:-}\" = unconfirmed ]; then",
      "        printf '%s\\n' \"$frame\" >&2",
      "        echo '{\"jsonrpc\":\"2.0\",\"id\":2,\"result\":{\"status\":\"unexpected\"}}'",
      "      else",
      "        echo '{\"jsonrpc\":\"2.0\",\"id\":2,\"result\":{\"status\":\"stored\"}}'",
      "      fi ;;",
      "    *rpc.shutdown*)",
      "      id=3",
      "      [ \"${FAKE_MODE:-}\" != readonly ] || id=2",
      "      printf '{\"jsonrpc\":\"2.0\",\"id\":%s,\"result\":{}}\\n' \"$id\"",
      "      exit 0 ;;",
      "    *) exit 1 ;;",
      "  esac",
      "done"
    ]
