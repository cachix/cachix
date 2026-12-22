{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TemplateHaskell #-}

module Cachix.Client.CNix
  ( -- * Store path validation
    StorePathError (..),
    resolveStorePath,
    resolveStorePaths,
    validateStorePath,
    formatStorePathError,
    formatStorePathWarning,
    logStorePathWarning,
    logStorePathWarning',

    -- * Legacy API (deprecated)
    filterInvalidStorePath,
    filterInvalidStorePaths,
    followLinksToStorePath,

    -- * Path info & build traces
    validPathInfoCA,
    enableBuildTraceFeature,
    preferDaemonStoreIfAvailable,
    queryBuildTrace,
    parseRealisationPayload,

    -- * Error handling
    NixError (..),
    catchNixError,
    handleCppExceptions,
  )
where

import Cachix.Nix.BuildTrace (BuildTraceKey (..), BuildTraceValue (..))
import Cachix.Nix.Signature (parseSignature)
import Cachix.Nix.StorePath (parseBasename, renderDerivationBasename, renderOutputName)
import Data.ByteString.Unsafe (unsafePackMallocCString)
import Data.Text qualified as T
import Foreign.ForeignPtr (ForeignPtr)
import Foreign.Ptr (nullPtr)
import Hercules.CNix.Store (Store (..), StorePath)
import Hercules.CNix.Store qualified as Store
import Hercules.CNix.Store.Context (Ref, ValidPathInfo, context)
import Language.C.Inline.Cpp qualified as C
import Language.C.Inline.Cpp.Exception
import Protolude
import System.Console.Pretty (Color (..), Style (..), color, style)

C.context (context <> C.bsCtx)

C.include "<nix/store/path.hh>"

C.include "<nix/store/path-info.hh>"

C.include "<nix/store/content-address.hh>"

C.include "<nix/store/store-api.hh>"

C.include "<nix/store/realisation.hh>"

C.include "<nix/store/globals.hh>"

C.include "<nix/util/configuration.hh>"

C.include "<nix/util/environment-variables.hh>"

C.include "<nix/util/experimental-features.hh>"

C.include "<nix/util/file-system.hh>"

C.include "<nix/util/users.hh>"

C.include "<hercules-ci-cnix/string.hxx>"

-- Copies of typedefs from hercules-ci-cnix/store.hxx.
-- Copying avoids including store.hxx, which fails outside the
-- hercules-ci-cnix-store build because only that build defines NIX_IS_AT_LEAST.
C.verbatim "typedef nix::ref<nix::Store> refStore;"

C.verbatim "typedef nix::ref<const nix::ValidPathInfo> refValidPathInfo;"

C.verbatim
  "static const char * cachix_query_build_trace(nix::Store & store, std::string_view drvBase, std::string_view outName) {\n\
  \  nix::experimentalFeatureSettings.require(nix::Xp::CaDerivations);\n\
  \  nix::StorePath drvSp(drvBase);\n\
  \  std::string outputName(outName);\n\
  \  auto realisation = store.queryRealisation(nix::DrvOutput{drvSp, outputName});\n\
  \  if (!realisation) return nullptr;\n\
  \  std::string encoded(realisation->outPath.to_string());\n\
  \  for (const auto & sig : realisation->signatures) {\n\
  \    encoded.push_back('\\n');\n\
  \    encoded.append(sig.to_string());\n\
  \  }\n\
  \  return hercules_ci_cnix::stringdup(encoded);\n\
  \}"

-- | Error when resolving a store path
data StorePathError
  = -- | Path could not be resolved (doesn't exist, bad symlink, etc.)
    StorePathNotFound Text
  | -- | Path exists but is not valid in the Nix store
    StorePathNotValid
  | -- | Error occurred during validation (e.g., permission denied)
    StorePathError Text
  deriving (Show, Eq)

-- | Resolve a file path to a validated store path.
--
-- Follows symlinks and validates the resulting store path.
resolveStorePath :: Store -> FilePath -> IO (Either StorePathError StorePath)
resolveStorePath store fp = do
  let pathBytes = encodeUtf8 (toS fp :: Text)
  resolveResult <- tryResolve pathBytes
  case resolveResult of
    Left err -> pure $ Left (StorePathNotFound (msg err))
    Right storePath -> validateStorePath store storePath
  where
    tryResolve pathBytes =
      (Right <$> Store.followLinksToStorePath store pathBytes)
        `catchNixError` (pure . Left)

-- | Resolve multiple file paths to validated store paths.
--
-- Returns a pair of (errors, valid paths). Errors are paired with their
-- original file path for error reporting.
resolveStorePaths :: Store -> [FilePath] -> IO ([(FilePath, StorePathError)], [StorePath])
resolveStorePaths store paths = do
  results <- mapM (resolveStorePath store) paths
  pure $ foldr go ([], []) (zip paths results)
  where
    go (path, Left err) (errs, oks) = ((path, err) : errs, oks)
    go (_, Right sp) (errs, oks) = (errs, sp : oks)

-- | Format a store path error as a reason string (without the path).
formatStorePathError :: StorePathError -> Text
formatStorePathError = \case
  StorePathNotFound reason -> reason
  StorePathNotValid -> "not valid"
  StorePathError reason -> reason

-- | Format a store path error as a user-friendly warning message.
formatStorePathWarning :: FilePath -> StorePathError -> Text
formatStorePathWarning path = \case
  StorePathNotFound reason -> toS path <> ": " <> reason
  StorePathNotValid -> toS path <> " is not valid"
  StorePathError reason -> toS path <> ": " <> reason

-- | Log a store path error as a warning (yellow, to stderr).
logStorePathWarning :: FilePath -> StorePathError -> IO ()
logStorePathWarning path err =
  putErrText $ color Yellow $ "Warning: " <> formatStorePathWarning path err <> ", skipping"

-- | Log a store path validation error as a warning.
--
-- Like 'logStorePathWarning' but for when you have a 'StorePath' instead of a 'FilePath'.
logStorePathWarning' :: Store -> StorePath -> StorePathError -> IO ()
logStorePathWarning' store storePath err = do
  pathBytes <- Store.storePathToPath store storePath
  let path = toS (decodeUtf8With lenientDecode pathBytes :: Text)
  logStorePathWarning path err

-- | Validate that an existing store path is still valid in the Nix store.
--
-- Use this to re-check a previously resolved path, e.g., before pushing
-- a path that may have been garbage collected since it was queued.
validateStorePath :: Store -> StorePath -> IO (Either StorePathError StorePath)
validateStorePath store storePath = do
  result <- tryValidate
  case result of
    Left err -> pure $ Left (StorePathError (msg err))
    Right True -> pure $ Right storePath
    Right False -> pure $ Left StorePathNotValid
  where
    tryValidate =
      (Right <$> Store.isValidPath store storePath)
        `catchNixError` (pure . Left)

{-# DEPRECATED filterInvalidStorePath "Use validateStorePath + logStorePathWarning' instead" #-}

-- | Like 'validateStorePath', but logs a warning when the path is invalid.
filterInvalidStorePath :: Store -> StorePath -> IO (Maybe StorePath)
filterInvalidStorePath store storePath =
  validateStorePath store storePath >>= \case
    Right sp -> return (Just sp)
    Left err -> do
      logStorePathWarning' store storePath err
      return Nothing

{-# DEPRECATED filterInvalidStorePaths "Use resolveStorePath + logStorePathWarning instead" #-}
filterInvalidStorePaths :: Store -> [StorePath] -> IO [Maybe StorePath]
filterInvalidStorePaths store =
  traverse (filterInvalidStorePath store)

{-# DEPRECATED followLinksToStorePath "Use resolveStorePath instead" #-}

-- | Follows all symlinks to a store path, returning the final store path.
--
-- Returns Nothing if the path is invalid.
followLinksToStorePath :: Store -> ByteString -> IO (Maybe StorePath)
followLinksToStorePath store storePath =
  (Just <$> Store.followLinksToStorePath store storePath)
    `catchNixError` \e -> do
      logNixError storePath e
      return Nothing

-- | The content address of a store path, in the format of the narinfo @CA@ field.
-- 'Nothing' for an input-addressed path.
validPathInfoCA :: ForeignPtr (Ref ValidPathInfo) -> IO (Maybe Text)
validPathInfoCA vpi = do
  cstr <-
    [throwBlock| const char * {
      const auto & ca = (*$fptr-ptr:(refValidPathInfo* vpi))->ca;
      if (!ca) return nullptr;
      return hercules_ci_cnix::stringdup(ca->render());
    }|]
  if cstr == nullPtr
    then pure Nothing
    else Just . decodeUtf8With lenientDecode <$> unsafePackMallocCString cstr

-- | Enable Nix's @ca-derivations@ experimental feature in the current process
-- before opening a 'Store'. Nix's local SQLite store only prepares its
-- @Realisations@ statements when @ca-derivations@ is enabled at open time;
-- calling 'queryBuildTrace' on a store opened without it triggers an assertion
-- abort inside Nix.
enableBuildTraceFeature :: IO ()
enableBuildTraceFeature =
  [throwBlock| void {
    nix::experimentalFeatureSettings.set("extra-experimental-features", "ca-derivations");
  }|]

-- | Prefer connecting to @nix-daemon@ over opening a @LocalStore@ directly when
-- running as root with @store = auto@ and the daemon socket is present.
--
-- In Nix >= 2.35, opening @LocalStore@ directly as root on a read-only
-- @/nix/store@ (such as NixOS) requires entering a private mount namespace via
-- @unshare(CLONE_NEWNS)@, which is unsafe to toggle from a single thread in
-- GHC's multi-threaded RTS. Connecting to @nix-daemon@ avoids remounting
-- @/nix/store@ and also uses the versioned daemon wire protocol when the host
-- runs a newer Nix daemon than the linked @libnixstore@.
preferDaemonStoreIfAvailable :: IO ()
preferDaemonStoreIfAvailable =
  [throwBlock| void {
    #ifndef _WIN32
    const auto & current = nix::settings.storeUri.get();
    if (nix::isRootUser()
        && std::holds_alternative<nix::StoreReference::Auto>(current.variant)) {
      auto envSock = nix::getEnv("NIX_DAEMON_SOCKET_PATH");
      std::filesystem::path sockPath = envSock
        ? std::filesystem::path(*envSock)
        : (nix::settings.nixStateDir / "daemon-socket" / "socket");
      if (nix::pathExists(sockPath)) {
        nix::settings.storeUri = nix::StoreReference::parse("daemon", current.params);
      }
    }
    #endif
  }|]

-- | Query a local Nix build trace (@build-trace-v2@, Nix >= 2.35) directly via
-- @nix::Store::queryRealisation@ without spawning the @nix@ CLI.
--
-- Returns @Right Nothing@ when the build trace is absent.
queryBuildTrace :: Store -> BuildTraceKey -> IO (Either NixError (Maybe BuildTraceValue))
queryBuildTrace (Store storePtr) (BuildTraceKey drvBase outName) =
  ( Right <$> do
      let drvBytes = encodeUtf8 (renderDerivationBasename drvBase)
          outBytes = encodeUtf8 (renderOutputName outName)
      cstr <-
        [throwBlock| const char * {
          auto & store = **$(refStore* storePtr);
          return cachix_query_build_trace(
            store,
            std::string_view($bs-ptr:drvBytes, $bs-len:drvBytes),
            std::string_view($bs-ptr:outBytes, $bs-len:outBytes)
          );
        }|]
      if cstr == nullPtr
        then pure Nothing
        else parseRealisationPayload . decodeUtf8With lenientDecode <$> unsafePackMallocCString cstr
  )
    `catchNixError` (pure . Left)

-- | Pure decoder for the newline-separated @outPath\\nsig1\\nsig2...@ payload
-- returned by 'queryBuildTrace'.
parseRealisationPayload :: Text -> Maybe BuildTraceValue
parseRealisationPayload raw =
  case T.lines raw of
    [] -> Nothing
    (outLine : sigLines) -> do
      outBase <- parseBasename outLine
      pure (BuildTraceValue outBase (mapMaybe parseSignature sigLines))

data NixError = NixError
  { typ :: Maybe Text,
    msg :: Text
  }
  deriving (Show)

-- | Capture and handle Nix errors
catchNixError :: IO a -> (NixError -> IO a) -> IO a
catchNixError f onError =
  handleJust selectNixError onError f
  where
    selectNixError (CppStdException _eptr msg typ) =
      Just $
        NixError
          { typ = decodeUtf8With lenientDecode <$> typ,
            msg = decodeUtf8With lenientDecode msg
          }
    selectNixError _ = Nothing

-- | Pretty-print a Nix error.
--
-- There might not be a valid store path at this point.
logNixError :: ByteString -> NixError -> IO ()
logNixError storePath (NixError {..}) =
  case typ of
    Just "nix::BadStorePath" -> logBadPath storePath
    _ -> putErrText $ color Red $ style Bold $ "Nix " <> msg

-- | Print a warning when the path is invalid.
--
-- There are two use-cases when this should be used:
-- 1. Converting a file path to a store path.
-- 2. Filtering out a store path that is not valid.
logBadPath :: ByteString -> IO ()
logBadPath path =
  putErrText $ color Yellow $ "Warning: " <> decodeUtf8With lenientDecode path <> " is not valid, skipping"

-- | Pretty-print unhandled C++ exceptions from Nix.
handleCppExceptions :: CppException -> IO ()
handleCppExceptions e = do
  putErrText ""

  case e of
    CppStdException _eptr msg _t ->
      putErrText $ color Red $ style Bold $ "Nix " <> decodeUtf8With lenientDecode msg
    CppNonStdException _eptr mmsg -> do
      let msg = fromMaybe "unknown exception" mmsg
      putErrText $ color Red $ style Bold $ "C++ exception: " <> decodeUtf8With lenientDecode msg
    CppHaskellException he ->
      putErrText $ color Red $ style Bold $ "Haskell exception: " <> toS (displayException he)

  exitFailure
