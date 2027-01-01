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

    -- * Path info, derivations & build traces
    validPathInfoCA,
    BuildTraceFeatureStatus (..),
    BuildTraceStoreKind (..),
    BuildTraceFeatureDecision (..),
    getBuildTraceFeatureStatus,
    decideBuildTraceFeature,
    resolveBuildTraceStoreKind,
    configureBuildTraceFeature,
    isBuildTraceFeatureEnabled,
    enableBuildTraceFeature,
    preferDaemonStoreIfAvailable,
    derivationExistsInStore,
    readDerivationFile,
    summarizeDerivationBytes,
    resolveDerivationBytes,
    readDerivationInfo,
    resolveDerivationWithNix,
    queryBuildTrace,
    parseRealisationPayload,
    parseDrvSummaryPayload,
    parseResolvedDrvPayload,

    -- * Error handling
    NixError (..),
    catchNixError,
    handleCppExceptions,
  )
where

import Cachix.Client.BuildTrace.Graph
  ( DrvOutputKind (..),
    DrvSummary (..),
    InputRef,
    buildInputTree,
    encodeInputRef,
    parseInputRef,
  )
import Cachix.Nix.BuildTrace (BuildTraceKey (..), BuildTraceValue (..))
import Cachix.Nix.Signature (parseSignature)
import Cachix.Nix.StorePath
  ( Basename,
    DerivationBasename,
    OutputName,
    parseBasename,
    parseDerivationBasename,
    parseOutputName,
    renderBasename,
    renderDerivationBasename,
    renderOutputName,
  )
import Data.ByteString.Unsafe (unsafePackMallocCString, unsafePackMallocCStringLen)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Foreign.ForeignPtr (ForeignPtr)
import Foreign.Marshal.Alloc (alloca)
import Foreign.Ptr (nullPtr)
import Foreign.Storable (peek)
import Hercules.CNix.Store (Store (..), StorePath)
import Hercules.CNix.Store qualified as Store
import Hercules.CNix.Store.Context (Ref, ValidPathInfo, context)
import Language.C.Inline.Cpp qualified as C
import Language.C.Inline.Cpp.Exception
import Protolude
import System.Console.Pretty (Color (..), Style (..), color, style)

C.context (context <> C.bsCtx)

C.include "<algorithm>"

C.include "<cstdlib>"

C.include "<cstring>"

C.include "<new>"

C.include "<unordered_map>"

C.include "<vector>"

C.include "<nix/store/path.hh>"

C.include "<nix/store/path-info.hh>"

C.include "<nix/store/content-address.hh>"

C.include "<nix/store/store-api.hh>"

C.include "<nix/store/store-open.hh>"

C.include "<nix/store/local-store.hh>"

C.include "<nix/store/derivations.hh>"

C.include "<nix/store/derived-path.hh>"

C.include "<nix/store/realisation.hh>"

C.include "<nix/store/globals.hh>"

C.include "<nix/util/canon-path.hh>"

C.include "<nix/util/configuration.hh>"

C.include "<nix/util/environment-variables.hh>"

C.include "<nix/util/experimental-features.hh>"

C.include "<nix/util/file-system.hh>"

C.include "<nix/util/source-accessor.hh>"

C.include "<nix/util/users.hh>"

C.include "<hercules-ci-cnix/string.hxx>"

C.verbatim
  "#ifndef _WIN32\n\
  \#include <sys/socket.h>\n\
  \#include <sys/un.h>\n\
  \#include <unistd.h>\n\
  \#endif\n\
  \#if __has_include(<nix/store/derivation/resolution.hh>)\n\
  \#include <nix/store/derivation/aterm.hh>\n\
  \#include <nix/store/derivation/resolution.hh>\n\
  \#define CACHIX_NIX_HAS_DERIVATION_NS 1\n\
  \#else\n\
  \#define CACHIX_NIX_HAS_DERIVATION_NS 0\n\
  \#endif"

-- Copies of typedefs from hercules-ci-cnix/store.hxx.
-- Copying avoids including store.hxx, which fails outside the
-- hercules-ci-cnix-store build because only that build defines NIX_IS_AT_LEAST.
C.verbatim "typedef nix::ref<nix::Store> refStore;"

C.verbatim "typedef nix::ref<const nix::ValidPathInfo> refValidPathInfo;"

C.verbatim
  "#ifndef CACHIX_SET_EXPERIMENTAL_FEATURES\n\
  \#define CACHIX_SET_EXPERIMENTAL_FEATURES\n\
  \static void cachix_set_experimental_features(bool enableCa, bool enableDynamic) {\n\
  \  std::string features;\n\
  \  if (enableCa) features = \"ca-derivations\";\n\
  \  if (enableDynamic) {\n\
  \    if (!features.empty()) features += \" \";\n\
  \    features += \"dynamic-derivations\";\n\
  \  }\n\
  \  if (!features.empty()) nix::experimentalFeatureSettings.set(\"extra-experimental-features\", features);\n\
  \}\n\
  \#endif"

C.verbatim
  "#ifndef _WIN32\n\
  \static bool cachix_can_connect_unix_socket(const std::filesystem::path & sockPath) {\n\
  \  std::string pathStr = sockPath.string();\n\
  \  struct sockaddr_un addr {};\n\
  \  if (pathStr.size() >= sizeof(addr.sun_path)) return false;\n\
  \  int fd = ::socket(AF_UNIX, SOCK_STREAM, 0);\n\
  \  if (fd < 0) return false;\n\
  \  addr.sun_family = AF_UNIX;\n\
  \  std::memcpy(addr.sun_path, pathStr.c_str(), pathStr.size() + 1);\n\
  \  bool ok = ::connect(fd, reinterpret_cast<struct sockaddr *>(&addr), sizeof(addr)) == 0;\n\
  \  ::close(fd);\n\
  \  return ok;\n\
  \}\n\
  \#endif\n\
  \\n\
  \static std::string cachix_encode_single_derived_path_key(\n\
  \    const nix::SingleDerivedPath & drvPath,\n\
  \    const std::string & outputName) {\n\
  \  std::vector<std::string> parts;\n\
  \  const nix::SingleDerivedPath * cur = &drvPath;\n\
  \  while (true) {\n\
  \    if (auto * op = std::get_if<nix::SingleDerivedPath::Opaque>(&cur->raw())) {\n\
  \      parts.emplace_back(op->path.to_string());\n\
  \      break;\n\
  \    } else {\n\
  \      const auto & built = std::get<nix::SingleDerivedPath::Built>(cur->raw());\n\
  \      parts.push_back(built.output);\n\
  \      cur = &*built.drvPath;\n\
  \    }\n\
  \  }\n\
  \  std::reverse(parts.begin(), parts.end());\n\
  \  parts.push_back(outputName);\n\
  \  std::string key;\n\
  \  for (size_t i = 0; i < parts.size(); ++i) {\n\
  \    if (i > 0) key.push_back('^');\n\
  \    key.append(parts[i]);\n\
  \  }\n\
  \  return key;\n\
  \}\n\
  \\n\
  \static char * cachix_read_derivation_file(\n\
  \    nix::Store & store,\n\
  \    std::string_view drvBase,\n\
  \    size_t * outLen) {\n\
  \  nix::StorePath drvSp(drvBase);\n\
  \  auto accessor = store.requireStoreObjectAccessor(drvSp, true);\n\
  \  auto contents = accessor->readFile(nix::CanonPath::root);\n\
  \  if (contents.empty()) {\n\
  \    throw nix::FormatError(\"derivation file is empty\");\n\
  \  }\n\
  \  *outLen = contents.size();\n\
  \  char * buf = static_cast<char *>(std::malloc(contents.size()));\n\
  \  if (!buf) throw std::bad_alloc();\n\
  \  std::memcpy(buf, contents.data(), contents.size());\n\
  \  return buf;\n\
  \}\n\
  \\n\
  \static nix::Derivation cachix_parse_derivation_bytes(\n\
  \    nix::Store & store,\n\
  \    std::string_view drvBase,\n\
  \    std::string_view atermBytes) {\n\
  \  if (atermBytes.empty()) {\n\
  \    throw nix::FormatError(\"derivation file is empty\");\n\
  \  }\n\
  \  nix::StorePath drvSp(drvBase);\n\
  \  std::string contents(atermBytes);\n\
  \  nix::ExperimentalFeatureSettings xp;\n\
  \  xp.set(\"extra-experimental-features\", \"ca-derivations dynamic-derivations impure-derivations\");\n\
  \#if CACHIX_NIX_HAS_DERIVATION_NS\n\
  \  return nix::derivation::parse(store, std::move(contents), nix::Derivation::nameFromPath(drvSp), xp);\n\
  \#else\n\
  \  return nix::parseDerivation(store, std::move(contents), nix::Derivation::nameFromPath(drvSp), xp);\n\
  \#endif\n\
  \}\n\
  \\n\
  \static const char * cachix_summarize_derivation_bytes(\n\
  \    nix::Store & store,\n\
  \    std::string_view drvBase,\n\
  \    std::string_view atermBytes) {\n\
  \  nix::Derivation drv = cachix_parse_derivation_bytes(store, drvBase, atermBytes);\n\
  \  std::string out;\n\
  \#if CACHIX_NIX_HAS_DERIVATION_NS\n\
  \  using DrvOut = nix::derivation::Output;\n\
  \#else\n\
  \  using DrvOut = nix::DerivationOutput;\n\
  \#endif\n\
  \  for (const auto & [outName, drvOut] : drv.outputs) {\n\
  \    if (auto * ia = std::get_if<DrvOut::InputAddressed>(&drvOut.raw)) {\n\
  \      out.append(\"O\\tia\\t\");\n\
  \      out.append(outName);\n\
  \      out.push_back('\\t');\n\
  \      out.append(ia->path.to_string());\n\
  \      out.push_back('\\n');\n\
  \    } else if (auto * fixed = std::get_if<DrvOut::CAFixed>(&drvOut.raw)) {\n\
  \      out.append(\"O\\tfixed\\t\");\n\
  \      out.append(outName);\n\
  \      out.push_back('\\t');\n\
  \      out.append(fixed->path(store, drv.name, outName).to_string());\n\
  \      out.push_back('\\n');\n\
  \    } else if (std::holds_alternative<DrvOut::CAFloating>(drvOut.raw)) {\n\
  \      out.append(\"O\\tfloating\\t\");\n\
  \      out.append(outName);\n\
  \      out.push_back('\\n');\n\
  \    } else if (std::holds_alternative<DrvOut::Deferred>(drvOut.raw)) {\n\
  \      out.append(\"O\\tdeferred\\t\");\n\
  \      out.append(outName);\n\
  \      out.push_back('\\n');\n\
  \    } else {\n\
  \      out.append(\"O\\timpure\\t\");\n\
  \      out.append(outName);\n\
  \      out.push_back('\\n');\n\
  \    }\n\
  \  }\n\
  \#if CACHIX_NIX_HAS_DERIVATION_NS\n\
  \  for (const auto & input : drv.inputs) {\n\
  \    if (auto * op = std::get_if<nix::SingleDerivedPath::Opaque>(&input.raw())) {\n\
  \      out.append(\"S\\t\");\n\
  \      out.append(op->path.to_string());\n\
  \      out.push_back('\\n');\n\
  \    } else if (auto * built = std::get_if<nix::SingleDerivedPath::Built>(&input.raw())) {\n\
  \      out.append(\"D\\t\");\n\
  \      out.append(cachix_encode_single_derived_path_key(*built->drvPath, built->output));\n\
  \      out.push_back('\\n');\n\
  \    }\n\
  \  }\n\
  \#else\n\
  \  for (const auto & src : drv.inputSrcs) {\n\
  \    out.append(\"S\\t\");\n\
  \    out.append(src.to_string());\n\
  \    out.push_back('\\n');\n\
  \  }\n\
  \  auto emitNode = [&](auto & self, const std::string & prefix, const auto & node) -> void {\n\
  \    for (const auto & outName : node.value) {\n\
  \      out.append(\"D\\t\");\n\
  \      out.append(prefix);\n\
  \      out.push_back('^');\n\
  \      out.append(outName);\n\
  \      out.push_back('\\n');\n\
  \    }\n\
  \    for (const auto & [childOut, childNode] : node.childMap) {\n\
  \      self(self, prefix + \"^\" + childOut, childNode);\n\
  \    }\n\
  \  };\n\
  \  for (const auto & [inDrv, inNode] : drv.inputDrvs.map) {\n\
  \    emitNode(emitNode, std::string(inDrv.to_string()), inNode);\n\
  \  }\n\
  \#endif\n\
  \  return hercules_ci_cnix::stringdup(out);\n\
  \}\n\
  \\n\
  \static const char * cachix_resolve_derivation_bytes(\n\
  \    nix::Store & store,\n\
  \    std::string_view drvBase,\n\
  \    std::string_view atermBytes,\n\
  \    std::string_view inputsEncoded) {\n\
  \  nix::experimentalFeatureSettings.require(nix::Xp::CaDerivations);\n\
  \  std::unordered_map<std::string, std::string> resolvedInputs;\n\
  \  size_t pos = 0;\n\
  \  while (pos < inputsEncoded.size()) {\n\
  \    size_t nl = inputsEncoded.find('\\n', pos);\n\
  \    if (nl == std::string_view::npos) nl = inputsEncoded.size();\n\
  \    std::string_view line = inputsEncoded.substr(pos, nl - pos);\n\
  \    pos = nl + 1;\n\
  \    if (line.empty()) continue;\n\
  \    size_t tab = line.find('\\t');\n\
  \    if (tab == std::string_view::npos) {\n\
  \      throw nix::Error(\"malformed resolved-input entry\");\n\
  \    }\n\
  \    resolvedInputs.emplace(\n\
  \      std::string(line.substr(0, tab)),\n\
  \      std::string(line.substr(tab + 1))\n\
  \    );\n\
  \  }\n\
  \  nix::Derivation drv = cachix_parse_derivation_bytes(store, drvBase, atermBytes);\n\
  \  auto lookupInput = [&](nix::ref<const nix::SingleDerivedPath> sdp, const std::string & outName) -> std::optional<nix::StorePath> {\n\
  \    auto key = cachix_encode_single_derived_path_key(*sdp, outName);\n\
  \    auto it = resolvedInputs.find(key);\n\
  \    if (it == resolvedInputs.end()) return std::nullopt;\n\
  \    return nix::StorePath(it->second);\n\
  \  };\n\
  \#if CACHIX_NIX_HAS_DERIVATION_NS\n\
  \  auto resolvedOpt = nix::derivation::tryResolve(drv, store, lookupInput);\n\
  \  if (!resolvedOpt) return nullptr;\n\
  \  nix::Derivation resolvedFull = nix::derivation::unresolve(*resolvedOpt);\n\
  \  nix::StorePath resolvedPath = nix::computeStorePath(store, resolvedFull);\n\
  \  auto outsAndPaths = nix::derivation::outputsAndOptPaths(resolvedFull, store);\n\
  \#else\n\
  \  auto resolvedOpt = drv.tryResolve(store, lookupInput);\n\
  \  if (!resolvedOpt) return nullptr;\n\
  \  nix::Derivation resolvedFull{*resolvedOpt};\n\
  \  nix::StorePath resolvedPath = nix::computeStorePath(store, resolvedFull);\n\
  \  auto outsAndPaths = resolvedFull.outputsAndOptPaths(store);\n\
  \#endif\n\
  \  std::string out(resolvedPath.to_string());\n\
  \  for (const auto & [outName, pair] : outsAndPaths) {\n\
  \    if (pair.second) {\n\
  \      out.push_back('\\n');\n\
  \      out.append(outName);\n\
  \      out.push_back('\\t');\n\
  \      out.append(pair.second->to_string());\n\
  \    }\n\
  \  }\n\
  \  return hercules_ci_cnix::stringdup(out);\n\
  \}\n\
  \\n\
  \static const char * cachix_query_build_trace(nix::Store & store, std::string_view drvBase, std::string_view outName) {\n\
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

-- | Experimental feature flags relevant to build-trace queries.
data BuildTraceFeatureStatus = BuildTraceFeatureStatus
  { btfsCaDerivations :: !Bool,
    btfsDynamicDerivations :: !Bool
  }
  deriving stock (Eq, Show)

data BuildTraceStoreKind
  = BuildTraceLocalStore
  | BuildTraceNonLocalStore
  deriving stock (Eq, Show)

data BuildTraceFeatureDecision
  = LeaveBuildTraceFeaturesUnchanged
  | EnableDynamicDerivationsOnly
  | EnableBothBuildTraceFeatures
  deriving stock (Eq, Show)

-- | Query both feature flags through one FFI call.
getBuildTraceFeatureStatus :: IO BuildTraceFeatureStatus
getBuildTraceFeatureStatus = do
  featureMask <-
    [throwBlock| int {
      int mask = 0;
      if (nix::experimentalFeatureSettings.isEnabled(nix::Xp::CaDerivations)) mask |= 1;
      if (nix::experimentalFeatureSettings.isEnabled(nix::Xp::DynamicDerivations)) mask |= 2;
      return mask;
    }|]
  pure
    BuildTraceFeatureStatus
      { btfsCaDerivations = testBit featureMask 0,
        btfsDynamicDerivations = testBit featureMask 1
      }

-- | Pure feature policy decision.
--
-- * If @ca-derivations@ is already enabled, also enable @dynamic-derivations@
--   for in-process resolution, without inspecting the store further.
-- * If @ca-derivations@ is disabled and the store is non-local (such as
--   @nix-daemon@), enable both features in-process without touching a local
--   SQLite schema.
-- * If the store is a direct local store, leave Nix settings untouched so
--   non-CA users do not trigger an exclusive store write lock, schema
--   migration, or crash on read-only databases.
decideBuildTraceFeature :: BuildTraceFeatureStatus -> Maybe BuildTraceStoreKind -> BuildTraceFeatureDecision
decideBuildTraceFeature status mStoreKind
  | btfsCaDerivations status =
      if btfsDynamicDerivations status
        then LeaveBuildTraceFeaturesUnchanged
        else EnableDynamicDerivationsOnly
  | otherwise = case mStoreKind of
      Just BuildTraceNonLocalStore -> EnableBothBuildTraceFeatures
      _ -> LeaveBuildTraceFeaturesUnchanged

applyBuildTraceFeatureDecision :: BuildTraceFeatureDecision -> IO ()
applyBuildTraceFeatureDecision = \case
  LeaveBuildTraceFeaturesUnchanged -> pass
  EnableDynamicDerivationsOnly ->
    [throwBlock| void {
      cachix_set_experimental_features(false, true);
    }|]
  EnableBothBuildTraceFeatures ->
    [throwBlock| void {
      cachix_set_experimental_features(true, true);
    }|]

-- | Check whether Nix's @ca-derivations@ experimental feature is currently
-- enabled in this process.
isBuildTraceFeatureEnabled :: IO Bool
isBuildTraceFeatureEnabled = btfsCaDerivations <$> getBuildTraceFeatureStatus

-- | Unconditionally enable Nix's @ca-derivations@ and @dynamic-derivations@
-- experimental features in the current process before opening a 'Store'.
--
-- Use this in tests or when opening a store known to support CA derivations.
-- For normal CLI startup, prefer 'configureBuildTraceFeature'.
enableBuildTraceFeature :: IO ()
enableBuildTraceFeature = applyBuildTraceFeatureDecision EnableBothBuildTraceFeatures

formatNixError :: NixError -> Text
formatNixError (NixError mtyp message) =
  maybe "" (<> ": ") mtyp <> message

-- | Resolve whether the configured store is local, exposing any Nix error
-- instead of silently swallowing store-resolution failures.
resolveBuildTraceStoreKind :: IO (Either Text BuildTraceStoreKind)
resolveBuildTraceStoreKind =
  ( do
      isLocal <-
        [throwBlock| int {
          auto cfg = nix::resolveStoreConfig(nix::StoreReference{nix::settings.storeUri.get()});
          return dynamic_cast<const nix::LocalStoreConfig *>(&*cfg) == nullptr ? 0 : 1;
        }|]
      pure $
        Right $
          if isLocal /= 0
            then BuildTraceLocalStore
            else BuildTraceNonLocalStore
  )
    `catchNixError` (pure . Left . formatNixError)

-- | Single entry point for build-trace feature setup during CLI startup.
--
-- Returns @Left@ when store resolution fails, without changing feature settings.
configureBuildTraceFeature :: IO (Either Text BuildTraceFeatureDecision)
configureBuildTraceFeature = do
  status <- getBuildTraceFeatureStatus
  storeResolution <-
    if btfsCaDerivations status
      then pure (Right Nothing)
      else fmap Just <$> resolveBuildTraceStoreKind
  case fmap (decideBuildTraceFeature status) storeResolution of
    Left err -> pure (Left err)
    Right decision -> do
      applyBuildTraceFeatureDecision decision
      pure (Right decision)

-- | Prefer connecting to @nix-daemon@ over opening a @LocalStore@ directly when
-- running as root with @store = auto@ and the daemon socket is accepting
-- connections.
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
      if (nix::pathExists(sockPath) && cachix_can_connect_unix_socket(sockPath)) {
        nix::settings.storeUri = nix::StoreReference::parse("daemon", current.params);
      }
    }
    #endif
  }|]

-- | Check whether a derivation exists in the given 'Store'.
derivationExistsInStore :: Store -> DerivationBasename -> IO Bool
derivationExistsInStore (Store storePtr) drvBase =
  ( do
      let drvBytes = encodeUtf8 (renderDerivationBasename drvBase)
      exists <-
        [throwBlock| int {
          auto & store = **$(refStore* storePtr);
          nix::StorePath drvSp(std::string_view($bs-ptr:drvBytes, $bs-len:drvBytes));
          return store.isValidPath(drvSp) ? 1 : 0;
        }|]
      pure (exists /= 0)
  )
    `catchNixError` const (pure False)

-- | Read raw ATerm derivation bytes from the store once.
readDerivationFile :: Store -> DerivationBasename -> IO (Either NixError ByteString)
readDerivationFile (Store storePtr) drvBase =
  ( do
      let drvBytes = encodeUtf8 (renderDerivationBasename drvBase)
      alloca $ \lenPtr -> do
        cptr <-
          [throwBlock| char * {
            auto & store = **$(refStore* storePtr);
            return cachix_read_derivation_file(
              store,
              std::string_view($bs-ptr:drvBytes, $bs-len:drvBytes),
              $(size_t* lenPtr)
            );
          }|]
        len <- peek lenPtr
        Right <$> unsafePackMallocCStringLen (cptr, fromIntegral len)
  )
    `catchNixError` (pure . Left)

-- | Summarize already-read derivation bytes using @libnixstore@.
summarizeDerivationBytes :: Store -> DerivationBasename -> ByteString -> IO (Either NixError DrvSummary)
summarizeDerivationBytes (Store storePtr) drvBase atermBytes =
  ( do
      let drvBytes = encodeUtf8 (renderDerivationBasename drvBase)
      cstr <-
        [throwBlock| const char * {
          auto & store = **$(refStore* storePtr);
          return cachix_summarize_derivation_bytes(
            store,
            std::string_view($bs-ptr:drvBytes, $bs-len:drvBytes),
            std::string_view($bs-ptr:atermBytes, $bs-len:atermBytes)
          );
        }|]
      raw <- decodeUtf8With lenientDecode <$> unsafePackMallocCString cstr
      pure $ first (NixError (Just "Cachix.ParseError")) (parseDrvSummaryPayload raw)
  )
    `catchNixError` (pure . Left)

-- | Resolve already-read derivation bytes using Nix's @tryResolve@ and
-- @computeStorePath@. Returns @Right Nothing@ when the derivation cannot be
-- resolved with the supplied input map.
resolveDerivationBytes ::
  Store ->
  DerivationBasename ->
  ByteString ->
  Map InputRef Basename ->
  IO (Either NixError (Maybe (DerivationBasename, Map OutputName Basename)))
resolveDerivationBytes (Store storePtr) drvBase atermBytes resolvedInputs =
  ( do
      let drvBytes = encodeUtf8 (renderDerivationBasename drvBase)
          inputsText =
            T.unlines
              [ encodeInputRef ref <> "\t" <> renderBasename outBase
              | (ref, outBase) <- Map.toAscList resolvedInputs
              ]
          inputsBytes = encodeUtf8 inputsText
      cstr <-
        [throwBlock| const char * {
          auto & store = **$(refStore* storePtr);
          return cachix_resolve_derivation_bytes(
            store,
            std::string_view($bs-ptr:drvBytes, $bs-len:drvBytes),
            std::string_view($bs-ptr:atermBytes, $bs-len:atermBytes),
            std::string_view($bs-ptr:inputsBytes, $bs-len:inputsBytes)
          );
        }|]
      if cstr == nullPtr
        then pure (Right Nothing)
        else do
          raw <- decodeUtf8With lenientDecode <$> unsafePackMallocCString cstr
          pure $
            bimap
              (NixError (Just "Cachix.ParseError"))
              Just
              (parseResolvedDrvPayload raw)
  )
    `catchNixError` (pure . Left)

-- | Read and summarize a Nix derivation through @libnixstore@.
readDerivationInfo :: Store -> DerivationBasename -> IO (Either NixError DrvSummary)
readDerivationInfo store drvBase =
  readDerivationFile store drvBase >>= \case
    Left err -> pure (Left err)
    Right rawBytes -> summarizeDerivationBytes store drvBase rawBytes

-- | Read and resolve a derivation using Nix's @tryResolve@ and @computeStorePath@.
resolveDerivationWithNix ::
  Store ->
  DerivationBasename ->
  Map InputRef Basename ->
  IO (Either NixError (Maybe (DerivationBasename, Map OutputName Basename)))
resolveDerivationWithNix store drvBase resolvedInputs =
  readDerivationFile store drvBase >>= \case
    Left err -> pure (Left err)
    Right rawBytes -> resolveDerivationBytes store drvBase rawBytes resolvedInputs

-- | Query a local Nix build trace (@build-trace-v2@, Nix >= 2.35) via
-- @nix::Store::queryRealisation@. Returns @Right Nothing@ when absent.
queryBuildTrace :: Store -> BuildTraceKey -> IO (Either NixError (Maybe BuildTraceValue))
queryBuildTrace (Store storePtr) (BuildTraceKey drvBase outName) =
  ( do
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
        then pure (Right Nothing)
        else do
          raw <- decodeUtf8With lenientDecode <$> unsafePackMallocCString cstr
          pure $
            bimap
              (NixError (Just "Cachix.ParseError"))
              Just
              (parseRealisationPayload raw)
  )
    `catchNixError` (pure . Left)

-- | Pure decoder for the newline-separated @outPath\\nsig1\\nsig2...@ payload
-- returned by 'queryBuildTrace'.
parseRealisationPayload :: Text -> Either Text BuildTraceValue
parseRealisationPayload raw =
  case T.lines raw of
    [] -> Left "empty build trace payload from libnixstore"
    (outLine : sigLines) -> do
      outBase <- maybeToRight ("invalid build trace output basename: " <> outLine) (parseBasename outLine)
      sigs <- traverse parseSig (filter (not . T.null) sigLines)
      pure (BuildTraceValue outBase sigs)
  where
    parseSig s = maybeToRight ("invalid build trace signature: " <> s) (parseSignature s)

-- | Pure decoder for the line-oriented derivation summary emitted by
-- @cachix_summarize_derivation_bytes@.
parseDrvSummaryPayload :: Text -> Either Text DrvSummary
parseDrvSummaryPayload raw = do
  (outputs, revRefs, srcs) <- foldM step (Map.empty, [], Set.empty) (filter (not . T.null) (T.lines raw))
  pure
    DrvSummary
      { dsOutputs = outputs,
        dsInputDrvs = buildInputTree (reverse revRefs),
        dsInputSrcs = srcs
      }
  where
    step (outputs, refs, srcs) line = case T.splitOn "\t" line of
      ["O", "ia", outT, baseT] -> do
        outName <- requireOutput outT
        base <- requireBasename baseT
        Right (Map.insert outName (OutInputAddressed base) outputs, refs, srcs)
      ["O", "fixed", outT, baseT] -> do
        outName <- requireOutput outT
        base <- requireBasename baseT
        Right (Map.insert outName (OutCAFixed base) outputs, refs, srcs)
      ["O", "floating", outT] -> do
        outName <- requireOutput outT
        Right (Map.insert outName OutCAFloating outputs, refs, srcs)
      ["O", "deferred", outT] -> do
        outName <- requireOutput outT
        Right (Map.insert outName OutDeferred outputs, refs, srcs)
      ["O", "impure", outT] -> do
        outName <- requireOutput outT
        Right (Map.insert outName OutImpure outputs, refs, srcs)
      ["S", srcT] -> do
        srcBase <- requireBasename srcT
        Right (outputs, refs, Set.insert srcBase srcs)
      ["D", refT] -> do
        ref <- maybeToRight ("invalid derivation input reference: " <> refT) (parseInputRef refT)
        Right (outputs, ref : refs, srcs)
      _ -> Left ("unexpected derivation summary line: " <> line)

    requireOutput t = maybeToRight ("invalid derivation output name: " <> t) (parseOutputName t)
    requireBasename t = maybeToRight ("invalid store path basename: " <> t) (parseBasename t)

-- | Pure decoder for the payload emitted by @cachix_resolve_derivation_bytes@.
parseResolvedDrvPayload :: Text -> Either Text (DerivationBasename, Map OutputName Basename)
parseResolvedDrvPayload raw = case T.lines raw of
  [] -> Left "empty resolved derivation payload from libnixstore"
  (drvLine : outLines) -> do
    drvBase <- maybeToRight ("invalid resolved derivation basename: " <> drvLine) (parseDerivationBasename drvLine)
    outs <- traverse parseOutLine (filter (not . T.null) outLines)
    pure (drvBase, Map.fromList outs)
  where
    parseOutLine line = case T.splitOn "\t" line of
      [outT, baseT] -> do
        outName <- maybeToRight ("invalid output name: " <> outT) (parseOutputName outT)
        base <- maybeToRight ("invalid output basename: " <> baseT) (parseBasename baseT)
        pure (outName, base)
      _ -> Left ("malformed resolved output line: " <> line)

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
