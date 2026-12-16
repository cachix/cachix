{-# LANGUAGE CPP #-}
#ifdef USE_SECRETSPEC
{-# LANGUAGE QuasiQuotes #-}
#endif

-- | Integration with secretspec (https://secretspec.dev), a declarative
-- secrets manager.
--
-- Secrets are resolved from the project's secretspec.toml (walking up from the
-- working directory) and, failing that, from a manifest embedded in the binary
-- whose project name is "cachix". Providers namespace secrets by project name
-- (e.g. the keyring entry secretspec/cachix/default/CACHIX_AUTH_TOKEN), so a
-- secret stored once under that namespace is found from any directory. Signing
-- keys are per cache: the embedded manifest addresses them through a secret
-- reference with item CACHIX_SIGNING_KEY_<cache>, so each cache gets its own
-- slot in the provider.
--
-- Available when cachix is built with the @secretspec@ cabal flag; without it
-- resolution finds nothing, 'isConfigured' is False, and storing fails.
module Cachix.Client.SecretSpec
  ( supported,
    isConfigured,
    getAuthToken,
    getSigningKey,
    setAuthToken,
    setSigningKey,
  )
where

import Cachix.Client.Exception (CachixException (..))
import Protolude hiding (toS)
#ifdef USE_SECRETSPEC
import Cachix.Client.Version (versionNumber)
import Control.Exception.Safe qualified as Safe
import Data.Char qualified as Char
import Data.Map.Strict qualified as Map
import Data.String.Here
import Data.Text qualified as T
import Data.Text.IO qualified as T.IO
import Protolude.Conv
import SecretSpec.IPC qualified as IPC
import System.Directory (XdgDirectory (..), canonicalizePath, createDirectoryIfMissing, doesFileExist, findExecutable, getCurrentDirectory, getXdgDirectory, makeAbsolute)
import System.Environment (lookupEnv)
import System.FilePath.Posix (takeDirectory, (</>))
import System.IO (hFlush, hGetEcho, hIsTerminalDevice, hSetEcho)
import System.IO.Error (isAlreadyExistsError, isDoesNotExistError)
import System.Posix.Directory qualified as Posix
import System.Posix.Files (fileMode, getSymbolicLinkStatus, intersectFileModes, isDirectory)
import Toml qualified
#endif

-- | Whether this build of cachix was compiled with secretspec support.
supported :: Bool

-- | Whether secretspec can be used as a credential store on this machine: the
-- build supports it, the secretspec CLI is on PATH, and a default provider is
-- configured (SECRETSPEC_PROVIDER or the user configuration file).
isConfigured :: IO Bool

-- | Resolve CACHIX_AUTH_TOKEN, first from the project's secretspec.toml, then
-- from the embedded "cachix" namespace. Any resolution failure (no manifest,
-- provider error, missing required secrets) falls through to Nothing.
getAuthToken :: IO (Maybe Text)

-- | Resolve CACHIX_SIGNING_KEY for the given cache, first from the project's
-- secretspec.toml, then from the per cache slot in the embedded namespace.
getSigningKey :: Text -> IO (Maybe Text)

-- | Store via resolver.set. Nothing requests a hidden token prompt.
setAuthToken :: Maybe Text -> IO ()

-- | Establish a writable IPC session before registering a public key.
setSigningKey :: Text -> Text -> IO () -> IO ()

#ifdef USE_SECRETSPEC
supported = True

isConfigured = do
  maybeExecutable <- findExecutable "secretspec"
  case maybeExecutable of
    Nothing -> return False
    Just _ -> do
      maybeProvider <- lookupEnv "SECRETSPEC_PROVIDER"
      case maybeProvider of
        Just provider | not (T.null (T.strip (toS provider))) -> return True
        _ -> hasDefaultProvider

hasDefaultProvider :: IO Bool
hasDefaultProvider = do
  path <- getXdgDirectory XdgConfig ("secretspec" </> "config.toml")
  Safe.tryIO (T.IO.readFile path) >>= \case
    Left err | isDoesNotExistError err -> return False
    Left err -> throwIO err
    Right contents -> case Toml.parse contents of
      -- A parser diagnostic can contain credentials. Do not echo it or
      -- silently switch to plaintext storage on a broken configuration.
      Left _ -> throwIO $ SecretSpecError "Could not parse secretspec/config.toml. Check the file or use --no-secretspec."
      Right (Toml.MkTable config) -> return $ fromMaybe False $ do
        (_, Toml.Table' _ (Toml.MkTable defaults)) <- Map.lookup "defaults" config
        (_, Toml.Text' _ provider) <- Map.lookup "provider" defaults
        return $ not (T.null (T.strip provider))

getAuthToken = getSecret AuthTokenSecret

getSigningKey cacheName = getSecret (SigningKeySecret cacheName)

setAuthToken token = withStore AuthTokenSecret $ \store -> maybe readToken pure token >>= store

setSigningKey cacheName key register = withStore (SigningKeySecret cacheName) $ \store -> do
  register
  store key `Safe.onException`
    putErrText "The public key was registered, but private key storage was not confirmed. Check the provider before retrying and revoke the public key if the private key is unavailable."

-- | The two credentials cachix manages through the embedded manifest.
data EmbeddedSecret
  = AuthTokenSecret
  | SigningKeySecret Text

-- | The name requested in either manifest.
secretName :: EmbeddedSecret -> Text
secretName AuthTokenSecret = "CACHIX_AUTH_TOKEN"
secretName (SigningKeySecret _) = "CACHIX_SIGNING_KEY"

-- The IPC protocol takes an explicit manifest. Match SecretSpec's search for
-- the nearest secretspec.toml, including when invoked from a subdirectory.
findProject :: FilePath -> IO (Maybe FilePath)
findProject dir = do
  let path = dir </> "secretspec.toml"
      parent = takeDirectory dir
  found <- doesFileExist path
  if found
    then pure (Just path)
    else
      if dir == parent
        then pure Nothing
        else findProject parent

getSecret :: EmbeddedSecret -> IO (Maybe Text)
getSecret secret = lookupSecret `Safe.catchIO` const (pure Nothing)
  where
    lookupSecret = findExecutable "secretspec" >>= \case
      Nothing -> pure Nothing
      Just path -> do
        executable <- makeAbsolute path
        let resolve source = do
              options <- resolverOptions executable source "cachix credential lookup"
              let lookupValue = IPC.withResolver options IPC.ReadOnly $ \resolver ->
                    IPC.get resolver (IPC.Purpose "cachix" "lookup") (secretName secret)
              result <- lookupValue `Safe.catch` \(_ :: IPC.ResolverError) -> pure Nothing
              pure $ case result of
                Just "" -> Nothing
                _ -> result
        project <- getCurrentDirectory >>= findProject
        value <- maybe (pure Nothing) (resolve . IPC.Path) project
        case value of
          Just _ -> pure value
          Nothing -> do
            base <- storeDirectory >>= makeAbsolute
            resolve (IPC.Inline (embeddedManifest secret) base)

resolverOptions :: FilePath -> IPC.Manifest -> Text -> IO IPC.Options
resolverOptions executable source defaultReason = do
  profile <- case source of
    IPC.Path _ -> nonBlankEnv "SECRETSPEC_PROFILE"
    -- Embedded credentials always use the same profile for reads and writes.
    IPC.Inline _ _ -> pure (Just "default")
  provider <- nonBlankEnv "SECRETSPEC_PROVIDER"
  reason <- fromMaybe defaultReason <$> nonBlankEnv "SECRETSPEC_REASON"
  pure IPC.Options
    { IPC.executable = executable,
      IPC.clientName = "cachix",
      IPC.clientVersion = versionNumber,
      IPC.manifest = source,
      IPC.provider = provider,
      IPC.profile = profile,
      IPC.scope = Nothing,
      IPC.reason = Just reason
    }

withStore :: EmbeddedSecret -> ((Text -> IO ()) -> IO ()) -> IO ()
withStore secret action = do
  executable <- findExecutable "secretspec" >>= maybe (throwIO unavailable) makeAbsolute
  dir <- storeDirectory
  createDirectoryIfMissing True (takeDirectory dir)
  Posix.createDirectory dir 0o700 `Safe.catchIO` \err -> do
    unless (isAlreadyExistsError err) $ throwIO err
    status <- getSymbolicLinkStatus dir
    unless (isDirectory status && intersectFileModes (fileMode status) 0o077 == 0) $
      throwIO $ SecretSpecError $ "Expected a private directory with mode 0700 at " <> toS dir
  base <- canonicalizePath dir
  options <- resolverOptions executable (IPC.Inline (embeddedManifest secret) base) "cachix credential store"
  IPC.withResolver options IPC.ReadWrite (\resolver -> action (writeSecret resolver secret))
    `Safe.catch` \(_ :: IPC.ResolverError) -> throwIO unavailable
  where
    unavailable = SecretSpecError "Could not open a writable SecretSpec IPC session. Check the provider and install SecretSpec 0.21 or newer."

nonBlankEnv :: [Char] -> IO (Maybe Text)
nonBlankEnv name = do
  value <- lookupEnv name
  pure $ do
    text <- toS <$> value
    guard (not (T.null (T.strip text)))
    pure text

writeSecret :: IPC.Resolver -> EmbeddedSecret -> Text -> IO ()
writeSecret resolver secret value = do
  when (T.null value) $ throwIO $ SecretSpecError "Cannot store an empty credential."
  let operation = case secret of
        AuthTokenSecret -> "authtoken"
        SigningKeySecret _ -> "generate-keypair"
  IPC.set resolver (IPC.Purpose "cachix" operation) (secretName secret) value
    `Safe.catch` \(_ :: IPC.ResolverError) ->
      throwIO $ SecretSpecError $ "SecretSpec did not confirm storage of " <> secretName secret <> ". Check the provider before retrying."

-- The resolver's standard streams carry IPC frames. Keep the hidden prompt
-- in Cachix and restore terminal echo even when interrupted.
readToken :: IO Text
readToken = do
  interactive <- hIsTerminalDevice stdin
  if interactive
    then bracket (hGetEcho stdin) (hSetEcho stdin) $ \_ -> do
      hSetEcho stdin False
      T.IO.hPutStr stderr "Cachix auth token: "
      hFlush stderr
      T.strip <$> T.IO.hGetLine stdin `Safe.finally` T.IO.hPutStrLn stderr ""
    else T.strip <$> T.IO.getContents

-- SecretSpec resolves relative provider paths (including the default .env)
-- beside the manifest. Keep that directory private and stable across calls.
storeDirectory :: IO FilePath
storeDirectory = getXdgDirectory XdgConfig ("cachix" </> "secretspec")

-- | The global fallback manifest compiled into the binary. The project name
-- namespaces the secrets in the user's default provider, shared by every
-- directory cachix runs from. The signing key entry uses a secret reference so
-- each cache stores under its own item instead of one shared slot.
embeddedManifest :: EmbeddedSecret -> Text
embeddedManifest AuthTokenSecret =
  [iTrim|
[project]
name = "cachix"
revision = "1.0"

[profiles.default]
CACHIX_AUTH_TOKEN = { description = "Cachix auth token from https://app.cachix.org", required = false }
  |]
embeddedManifest (SigningKeySecret cacheName) =
  [iTrim|
[project]
name = "cachix"
revision = "1.0"

[profiles.default]
CACHIX_SIGNING_KEY = { description = "Cachix binary cache signing key", required = false, ref = { item = ${itemName} } }
  |]
  where
    -- The item doubles as a key in env-shaped stores (the dotenv provider
    -- rejects names with dashes on read), so the cache name is folded into a
    -- valid environment identifier. show adds the TOML quoting.
    itemName :: Text
    itemName = show ("CACHIX_SIGNING_KEY_" <> T.map sanitize (T.toUpper cacheName) :: Text)

    sanitize :: Char -> Char
    sanitize c = if Char.isAlphaNum c then c else '_'
#else
supported = False

isConfigured = return False

getAuthToken = return Nothing

getSigningKey _ = return Nothing

setAuthToken _ = throwIO unsupportedError

setSigningKey _ _ _ = throwIO unsupportedError

unsupportedError :: CachixException
unsupportedError = SecretSpecError "This cachix binary was built without secretspec support (cabal flag \"secretspec\")."
#endif
