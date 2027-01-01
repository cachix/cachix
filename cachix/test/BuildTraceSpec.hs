{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TemplateHaskell #-}

module BuildTraceSpec (spec) where

import Cachix.API.V3.Codes (OrUnknown (..), RawError (..))
import Cachix.API.V3Alpha.BuildTraces
  ( BuildTraceOutcome (..),
    DependencyEntry (..),
    DependencySource (..),
    DependencyTargets (..),
    Trace (..),
    TraceKey (..),
    TraceSignature (..),
    TraceValue (..),
    dependencyTargetKeys,
    maxSignaturesPerBuildTrace,
  )
import Cachix.API.V3Alpha.BuildTraces.Codes (BuildTraceError (..))
import Cachix.Client.BuildTrace
  ( CaRelevance (..),
    CaSupport (..),
    DrvOutputKind (..),
    DrvOutputSelection (..),
    DrvResolution (..),
    DrvSummary (..),
    GraphRoot (..),
    InputRef (..),
    PublishOutcomeReport (..),
    PushArg (..),
    PushPlan (..),
    PushSpec (..),
    PushTarget (..),
    ResolveEnv (..),
    ResolveWarning (..),
    ResolvedChain (..),
    ResolvedInputDeriver (..),
    ResolvedInputSrc (..),
    ResolvedPushTarget (..),
    RootWitness (..),
    StoreDrvRef (..),
    StoreObjectRef (..),
    buildInputTree,
    classifyCaRelevantDrv,
    classifyDrv,
    emptyResolvedChain,
    encodeInputRef,
    parseInputRef,
    parsePushArg,
    parsePushTarget,
    planPublishBatches,
    planPushTargets,
    pruneChainToOutputs,
    publishResolvedChain,
    rcCaDrvInputs,
    rcOutputPaths,
    renderResolveWarning,
    renderResolvedPushSpec,
    renderResolvedPushTarget,
    resolveChain,
    resolveGraphM,
    resolveGraphPure,
    resolveGraphWithRootsM,
    resolvePushTarget,
    resolveSigningKeyName,
    splitDependencies,
  )
import Cachix.Client.BuildTrace.Client
  ( classifyBuildTraceOutcome,
    pruneDependenciesForUnstoredTraces,
    selectTraceSignatures,
  )
import Cachix.Client.CNix
  ( enableBuildTraceFeature,
    parseDrvSummaryPayload,
    parseRealisationPayload,
    parseResolvedDrvPayload,
    queryBuildTrace,
    readDerivationInfo,
    resolveDerivationWithNix,
  )
import Cachix.Client.Env qualified as ClientEnv
import Cachix.Client.Secrets (SigningKey (..))
import Cachix.Client.WatchStore (parseCaLockPath)
import Cachix.Nix.BuildTrace (BuildTrace (..), BuildTraceKey (..), BuildTraceValue (..))
import Cachix.Nix.Signature (Signature (..), makeSignatureBytes, parseKeyName, renderKeyName, renderSignature)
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
import Cachix.Types.Capabilities qualified as Capabilities
import Crypto.Sign.Ed25519 (PublicKey (..), SecretKey (..), toPublicKey)
import Data.ByteString qualified as BS
import Data.ByteString.Base64 qualified as B64
import Data.ByteString.Unsafe (unsafePackMallocCString)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Hercules.CNix qualified as CNix
import Hercules.CNix.Store (Store (..))
import Hercules.CNix.Store qualified as Store
import Hercules.CNix.Store.Context qualified as CNixContext
import Language.C.Inline.Cpp qualified as C
import Language.C.Inline.Cpp.Exception (throwBlock)
import Protolude hiding (toS)
import Protolude.Conv (toS)
import Servant.Auth.Client (Token (..))
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Posix.Files (createSymbolicLink)
import Test.Hspec

C.context (CNixContext.context <> C.bsCtx)

C.include "<hercules-ci-cnix/string.hxx>"

C.include "<nix/store/derivations.hh>"

C.include "<nix/store/derived-path.hh>"

C.include "<nix/store/downstream-placeholder.hh>"

C.include "<nix/store/path.hh>"

C.include "<nix/store/path-info.hh>"

C.include "<nix/store/realisation.hh>"

C.include "<nix/store/store-api.hh>"

C.include "<nix/util/configuration.hh>"

C.include "<nix/util/experimental-features.hh>"

C.include "<nix/util/serialise.hh>"

C.include "<nix/util/signature/signer.hh>"

C.verbatim
  "#if __has_include(<nix/store/derivation/resolution.hh>)\n\
  \#include <nix/store/derivation/aterm.hh>\n\
  \#include <nix/store/derivation/resolution.hh>\n\
  \#define CACHIX_TEST_NIX_HAS_DRV_NS 1\n\
  \#else\n\
  \#define CACHIX_TEST_NIX_HAS_DRV_NS 0\n\
  \#endif"

C.verbatim "typedef nix::ref<nix::Store> refStore;"

withTempChrootStore :: (Store -> IO a) -> IO a
withTempChrootStore action = do
  CNix.init
  enableBuildTraceFeature
  withSystemTempDirectory "cachix-bt-store" $ \dir ->
    Store.withStoreFromURI ("local?root=" <> toS dir) action

-- | Add a flat content-addressed output object to the store and optionally
-- register a build trace for it.
registerTestBuildTrace :: Store -> DerivationBasename -> OutputName -> ByteString -> Text -> IO Basename
registerTestBuildTrace (Store storePtr) drvBase outName payload sigText = do
  let drvBytes = encodeUtf8 (renderDerivationBasename drvBase)
      outNameBytes = encodeUtf8 (renderOutputName outName)
      sigBytes = encodeUtf8 sigText
  cstr <-
    [throwBlock| const char * {
      auto & store = **$(refStore* storePtr);
      nix::StringSource src(std::string_view($bs-ptr:payload, $bs-len:payload));
      auto outSp = store.addToStoreFromDump(
        src,
        "ca-out",
        nix::FileSerialisationMethod::Flat,
        nix::ContentAddressMethod::Raw::Flat
      );
      nix::DrvOutput id{
        nix::StorePath(std::string_view($bs-ptr:drvBytes, $bs-len:drvBytes)),
        std::string($bs-ptr:outNameBytes, $bs-len:outNameBytes)
      };
      std::set<nix::Signature> sigs;
      if ($bs-len:sigBytes > 0) {
        sigs.insert(nix::Signature::parse(std::string_view($bs-ptr:sigBytes, $bs-len:sigBytes)));
      }
      nix::Realisation r{{outSp, std::move(sigs)}, std::move(id)};
      store.registerDrvOutput(r);
      return hercules_ci_cnix::stringdup(std::string(outSp.to_string()));
    }|]
  outText <- decodeUtf8With lenientDecode <$> unsafePackMallocCString cstr
  pure (mustBase outText)

-- | Write a real ATerm derivation into the store using Nix's own parser and
-- store writer, returning its store path basename.
writeATermDrvToStore :: Store -> Text -> Text -> IO DerivationBasename
writeATermDrvToStore (Store storePtr) drvName atermText = do
  let nameBytes = encodeUtf8 drvName
      atermBytes = encodeUtf8 atermText
  cstr <-
    [throwBlock| const char * {
      auto & store = **$(refStore* storePtr);
      std::string aterm($bs-ptr:atermBytes, $bs-len:atermBytes);
      std::string name($bs-ptr:nameBytes, $bs-len:nameBytes);
      #if CACHIX_TEST_NIX_HAS_DRV_NS
      auto drv = nix::derivation::parse(store, std::move(aterm), name);
      #else
      auto drv = nix::parseDerivation(store, std::move(aterm), name);
      #endif
      auto drvPath = store.writeDerivation(drv);
      return hercules_ci_cnix::stringdup(std::string(drvPath.to_string()));
    }|]
  drvText <- decodeUtf8With lenientDecode <$> unsafePackMallocCString cstr
  pure (mustDrv drvText)

-- | Compute Nix's real downstream placeholder for a CA output.
nixDownstreamPlaceholder :: DerivationBasename -> OutputName -> IO Text
nixDownstreamPlaceholder drvBase outName = do
  let drvBytes = encodeUtf8 (renderDerivationBasename drvBase)
      outBytes = encodeUtf8 (renderOutputName outName)
  cstr <-
    [throwBlock| const char * {
      nix::StorePath drvSp(std::string_view($bs-ptr:drvBytes, $bs-len:drvBytes));
      auto ph = nix::DownstreamPlaceholder::unknownCaOutput(
        drvSp,
        std::string_view($bs-ptr:outBytes, $bs-len:outBytes)
      );
      return hercules_ci_cnix::stringdup(ph.render());
    }|]
  decodeUtf8With lenientDecode <$> unsafePackMallocCString cstr

-- | Compute Nix's real downstream placeholder for a dynamic derivation output
-- (using Nix's compressHash(..., 20)).
nixDynamicPlaceholder :: DerivationBasename -> OutputName -> OutputName -> IO Text
nixDynamicPlaceholder prodDrv prodOut dynOut = do
  let drvBytes = encodeUtf8 (renderDerivationBasename prodDrv)
      prodOutBytes = encodeUtf8 (renderOutputName prodOut)
      dynOutBytes = encodeUtf8 (renderOutputName dynOut)
  cstr <-
    [throwBlock| const char * {
      nix::StorePath drvSp(std::string_view($bs-ptr:drvBytes, $bs-len:drvBytes));
      auto basePh = nix::DownstreamPlaceholder::unknownCaOutput(
        drvSp,
        std::string_view($bs-ptr:prodOutBytes, $bs-len:prodOutBytes)
      );
      auto dynPh = nix::DownstreamPlaceholder::unknownDerivation(
        basePh,
        std::string_view($bs-ptr:dynOutBytes, $bs-len:dynOutBytes)
      );
      return hercules_ci_cnix::stringdup(dynPh.render());
    }|]
  decodeUtf8With lenientDecode <$> unsafePackMallocCString cstr

-- | Register an existing store path as valid with a specific deriver and
-- register a BuildTraceV3 row for (drvBase, outName) -> outBase.
registerPathWithDeriverAndTrace ::
  Store ->
  DerivationBasename ->
  OutputName ->
  Basename ->
  ByteString ->
  Bool ->
  IO ()
registerPathWithDeriverAndTrace (Store storePtr) drvBase outName outBase payload isCa = do
  let drvBytes = encodeUtf8 (renderDerivationBasename drvBase)
      outNameBytes = encodeUtf8 (renderOutputName outName)
      outBaseBytes = encodeUtf8 (renderBasename outBase)
      isCaFlag :: C.CInt
      isCaFlag = if isCa then 1 else 0
  [throwBlock| void {
    auto & store = **$(refStore* storePtr);
    nix::StorePath drvSp(std::string_view($bs-ptr:drvBytes, $bs-len:drvBytes));
    nix::StorePath outSp(std::string_view($bs-ptr:outBaseBytes, $bs-len:outBaseBytes));
    if (!store.isValidPath(outSp)) {
      std::string data($bs-ptr:payload, $bs-len:payload);
      nix::StringSource dumpSrc(data);
      auto tmpPath = store.addToStoreFromDump(
        dumpSrc,
        "test-staging",
        nix::FileSerialisationMethod::Flat,
        nix::ContentAddressMethod::Raw::Flat
      );
      auto tmpInfo = store.queryPathInfo(tmpPath);
      nix::UnkeyedValidPathInfo unkeyed(store, tmpInfo->narHash);
      unkeyed.narSize = tmpInfo->narSize;
      unkeyed.deriver = drvSp;
      if ($(int isCaFlag) != 0) {
        unkeyed.ca = tmpInfo->ca;
      }
      nix::ValidPathInfo info(outSp, std::move(unkeyed));
      nix::StringSink narSink;
      store.narFromPath(tmpPath, narSink);
      nix::StringSource narSrc(narSink.s);
      store.addToStore(info, narSrc, nix::NoRepair, nix::NoCheckSigs);
    }
    nix::DrvOutput id{drvSp, std::string($bs-ptr:outNameBytes, $bs-len:outNameBytes)};
    store.registerDrvOutput(nix::Realisation{{outSp, {}}, id});
  }|]

-- | Register a CA output path with a specific deriver and its BuildTraceV3 row.
registerCaOutputWithDeriver ::
  Store ->
  DerivationBasename ->
  OutputName ->
  ByteString ->
  IO Basename
registerCaOutputWithDeriver (Store storePtr) drvBase outName payload = do
  let drvBytes = encodeUtf8 (renderDerivationBasename drvBase)
      outNameBytes = encodeUtf8 (renderOutputName outName)
  cstr <-
    [throwBlock| const char * {
      auto & store = **$(refStore* storePtr);
      nix::StorePath drvSp(std::string_view($bs-ptr:drvBytes, $bs-len:drvBytes));
      nix::StringSource src(std::string_view($bs-ptr:payload, $bs-len:payload));
      auto tmpPath = store.addToStoreFromDump(
        src,
        "ca-staging",
        nix::FileSerialisationMethod::Flat,
        nix::ContentAddressMethod::Raw::Flat
      );
      auto tmpInfo = store.queryPathInfo(tmpPath);
      auto outSp = store.makeFixedOutputPathFromCA("ca-output", nix::ContentAddressWithReferences::withoutRefs(*tmpInfo->ca));
      if (!store.isValidPath(outSp)) {
        nix::UnkeyedValidPathInfo unkeyed(store, tmpInfo->narHash);
        unkeyed.narSize = tmpInfo->narSize;
        unkeyed.deriver = drvSp;
        unkeyed.ca = tmpInfo->ca;
        nix::ValidPathInfo info(outSp, std::move(unkeyed));
        nix::StringSink narSink;
        store.narFromPath(tmpPath, narSink);
        nix::StringSource narSrc(narSink.s);
        store.addToStore(info, narSrc, nix::NoRepair, nix::NoCheckSigs);
      }
      nix::DrvOutput id{drvSp, std::string($bs-ptr:outNameBytes, $bs-len:outNameBytes)};
      store.registerDrvOutput(nix::Realisation{{outSp, {}}, id});
      return hercules_ci_cnix::stringdup(std::string(outSp.to_string()));
    }|]
  outText <- decodeUtf8With lenientDecode <$> unsafePackMallocCString cstr
  pure (mustBase outText)

-- | Write a resolved BasicDerivation (empty inputDrvs) for a given drvPath
-- after resolving it in Nix.
writeResolvedDrvToStore :: Store -> DerivationBasename -> IO DerivationBasename
writeResolvedDrvToStore (Store storePtr) drvBase = do
  let drvBytes = encodeUtf8 (renderDerivationBasename drvBase)
  cstr <-
    [throwBlock| const char * {
      auto & store = **$(refStore* storePtr);
      nix::StorePath drvSp(std::string_view($bs-ptr:drvBytes, $bs-len:drvBytes));
      auto drv = store.readInvalidDerivation(drvSp);
      #if CACHIX_TEST_NIX_HAS_DRV_NS
      auto resolved = nix::derivation::tryResolve(drv, store);
      if (!resolved) throw nix::Error("failed to resolve test derivation");
      auto full = nix::derivation::unresolve(*resolved);
      #else
      auto resolved = drv.tryResolve(store);
      if (!resolved) throw nix::Error("failed to resolve test derivation");
      nix::Derivation full{*resolved};
      #endif
      auto written = store.writeDerivation(full);
      return hercules_ci_cnix::stringdup(std::string(written.to_string()));
    }|]
  drvText <- decodeUtf8With lenientDecode <$> unsafePackMallocCString cstr
  pure (mustDrv drvText)

spec :: Spec
spec = describe "Cachix.Client.BuildTrace" $ do
  describe "parsePushTarget (^ output specs)" $ do
    it "parses drv^*, drv^out, and drv^out,dev" $ do
      let drv = "/nix/store/00000000000000000000000000000001-app.drv"
      parsePushTarget (drv <> "^*") `shouldBe` Right (TargetDrvOutputs drv SelectAllOutputs)
      parsePushTarget (drv <> "^out") `shouldBe` Right (TargetDrvOutputs drv (SelectNamedOutputs (mustOut "out" :| [])))
      parsePushTarget (drv <> "^out,dev")
        `shouldBe` Right (TargetDrvOutputs drv (SelectNamedOutputs (mustOut "dev" :| [mustOut "out"])))

    it "rejects empty or malformed output specs on .drv paths" $ do
      let drv = "/nix/store/00000000000000000000000000000001-app.drv"
      parsePushTarget (drv <> "^") `shouldSatisfy` isLeft
      parsePushTarget (drv <> "^out,") `shouldSatisfy` isLeft

    it "classifies bare .drv paths explicitly and preserves non-.drv paths containing '^'" $ do
      let drv = "/nix/store/00000000000000000000000000000001-app.drv"
      parsePushTarget drv `shouldBe` Right (TargetBareDrv drv)
      parsePushTarget "/nix/store/11111111111111111111111111111111-app"
        `shouldBe` Right (TargetOutputPath "/nix/store/11111111111111111111111111111111-app")
      parsePushTarget "./link^with^caret" `shouldBe` Right (TargetOutputPath "./link^with^caret")
      parsePushTarget "/tmp/dir^1/00000000000000000000000000000001-app.drv"
        `shouldBe` Right (TargetBareDrv "/tmp/dir^1/00000000000000000000000000000001-app.drv")

    it "threads typed PushArg and PushSpec values across the parse/render boundary" $ do
      let drv = "/nix/store/00000000000000000000000000000001-app.drv"
          arg = PushArg (drv <> "^out")
          rendered = renderResolvedPushSpec (ResolvedDrvOutputs drv (mustDrv "00000000000000000000000000000001-app.drv") SelectAllOutputs)
      parsePushArg arg `shouldBe` parsePushTarget (unPushArg arg)
      rendered `shouldBe` PushSpec (drv <> "^*")
      renderResolvedPushTarget (ResolvedDrvOutputs drv (mustDrv "00000000000000000000000000000001-app.drv") SelectAllOutputs)
        `shouldBe` unPushSpec rendered

  describe "classifyDrv" $ do
    it "classifies impure, needs-inputs, leaf, and static derivations" $ do
      let outName = mustOut "out"
          drvDep = mustDrv "00000000000000000000000000000002-dep.drv"
          outInput = mustBase "22222222222222222222222222222222-input"
          withInput summary =
            summary {dsInputDrvs = buildInputTree [InputRef drvDep [] outName]}
          staticDrv = DrvSummary (Map.singleton outName (OutInputAddressed outInput)) Map.empty Set.empty
      classifyDrv (DrvSummary (Map.singleton outName OutImpure) Map.empty Set.empty)
        `shouldBe` DrvResolutionImpure
      classifyDrv (withInput (floatingSummary [outName] []))
        `shouldBe` DrvResolutionNeedsInputs
      classifyDrv (withInput staticDrv)
        `shouldBe` DrvResolutionStatic
      classifyDrv (floatingSummary [outName] [])
        `shouldBe` DrvResolutionLeafFloating
      classifyDrv (DrvSummary (Map.singleton outName OutDeferred) Map.empty Set.empty)
        `shouldBe` DrvResolutionLeafDeferred
      classifyDrv staticDrv
        `shouldBe` DrvResolutionLeafStatic

  describe "CNix payload decoders" $ do
    it "parses valid outPath and signatures, and rejects malformed payloads" $ do
      let sigB64 = decodeUtf8With lenientDecode (B64.encode (BS.replicate 64 1))
          payload = "1111111111111111111111111111111a-hello\ncache.cachix.org-1:" <> sigB64
      case parseRealisationPayload payload of
        Left err -> expectationFailure (toS err)
        Right (BuildTraceValue out sigs) -> do
          out `shouldBe` mustBase "1111111111111111111111111111111a-hello"
          map renderSignature sigs `shouldBe` ["cache.cachix.org-1:" <> sigB64]
      parseRealisationPayload "" `shouldSatisfy` isLeft
      parseRealisationPayload "not-a-valid-store-path" `shouldSatisfy` isLeft
      parseRealisationPayload "1111111111111111111111111111111a-hello\nbad-signature" `shouldSatisfy` isLeft

    it "round-trips InputRef encoding and parses derivation summary payloads" $ do
      let drv = mustDrv "00000000000000000000000000000001-prod.drv"
          ref = InputRef drv [mustOut "out", mustOut "drv"] (mustOut "bin")
      parseInputRef (encodeInputRef ref) `shouldBe` Just ref
      let summaryRaw =
            T.unlines
              [ "O\tfloating\tout",
                "O\tdeferred\tdev",
                "S\t11111111111111111111111111111111-src",
                "D\t" <> encodeInputRef ref
              ]
      case parseDrvSummaryPayload summaryRaw of
        Left err -> expectationFailure (toS err)
        Right summary -> do
          dsOutputs summary `shouldBe` Map.fromList [(mustOut "out", OutCAFloating), (mustOut "dev", OutDeferred)]
          dsInputSrcs summary `shouldBe` Set.singleton (mustBase "11111111111111111111111111111111-src")
          dsInputDrvs summary `shouldBe` buildInputTree [ref]
      let resolvedRaw = "00000000000000000000000000000002-res.drv\nout\t11111111111111111111111111111112-out\n"
      parseResolvedDrvPayload resolvedRaw
        `shouldBe` Right (mustDrv "00000000000000000000000000000002-res.drv", Map.singleton (mustOut "out") (mustBase "11111111111111111111111111111112-out"))

  describe "resolveGraphPure" $ do
    it "resolves a CA chain A -> B -> C with 1-hop dependencies" $ do
      let outName = mustOut "out"
          drvA = mustDrv "0000000000000000000000000000001a-liba.drv"
          drvB = mustDrv "0000000000000000000000000000001b-libb.drv"
          drvC = mustDrv "0000000000000000000000000000001c-appc.drv"
          resB = mustDrv "1000000000000000000000000000001b-libb.drv"
          resC = mustDrv "1000000000000000000000000000001c-appc.drv"
          outA = mustBase "1111111111111111111111111111111a-liba"
          outB = mustBase "1111111111111111111111111111111b-libb"
          outC = mustBase "1111111111111111111111111111111c-appc"
          drvs =
            Map.fromList
              [ (drvA, floatingSummary [outName] []),
                (drvB, floatingSummary [outName] [(drvA, outName)]),
                (drvC, floatingSummary [outName] [(drvB, outName)])
              ]
          resolutions =
            Map.fromList
              [ ((drvB, Map.singleton (InputRef drvA [] outName) outA), (resB, Map.empty)),
                ((drvC, Map.singleton (InputRef drvB [] outName) outB), (resC, Map.empty))
              ]
          keyA = TraceKey drvA outName
          keyB = TraceKey resB outName
          keyC = TraceKey resC outName
          traces =
            Map.fromList
              [ (keyA, mkTrace drvA outName outA),
                (keyB, mkTrace resB outName outB),
                (keyC, mkTrace resC outName outC)
              ]
          chain =
            resolveGraphPure
              "/nix/store"
              (lookupSummary drvs)
              (lookupResolution resolutions)
              traces
              ["/nix/store/" <> toS (renderDerivationBasename drvC)]
      rcWarnings chain `shouldBe` []
      Map.keysSet (rcTraces chain) `shouldBe` Set.fromList [keyA, keyB, keyC]
      rcRootKeys chain `shouldBe` Set.singleton keyC
      rcOutputPaths chain `shouldBe` ["/nix/store/" <> toS (renderBasename outC)]
      Map.lookup (SourceTrace resC outName) (rcDependencies chain) `shouldBe` Just (Set.singleton keyB)
      Map.lookup (SourceTrace resB outName) (rcDependencies chain) `shouldBe` Just (Set.singleton keyA)
      Map.lookup (SourceTrace drvA outName) (rcDependencies chain) `shouldBe` Nothing

    it "collapses a deferred-IA bridge (CA -> IA -> CA) even when Nix registered a trace for the IA drv" $ do
      let outName = mustOut "out"
          drvA = mustDrv "0000000000000000000000000000002a-ca-a.drv"
          drvMid = mustDrv "0000000000000000000000000000002b-ia-mid.drv"
          resMid = mustDrv "1000000000000000000000000000002b-ia-mid.drv"
          drvTop = mustDrv "0000000000000000000000000000002c-ca-top.drv"
          resTop = mustDrv "1000000000000000000000000000002c-ca-top.drv"
          outA = mustBase "2222222222222222222222222222222a-ca-a"
          outMid = mustBase "2222222222222222222222222222222b-ia-mid"
          outTop = mustBase "2222222222222222222222222222222c-ca-top"
          drvs =
            Map.fromList
              [ (drvA, floatingSummary [outName] []),
                (drvMid, deferredSummary [outName] [(drvA, outName)]),
                (drvTop, floatingSummary [outName] [(drvMid, outName)])
              ]
          resolutions =
            Map.fromList
              [ ((drvMid, Map.singleton (InputRef drvA [] outName) outA), (resMid, Map.singleton outName outMid)),
                ((drvTop, Map.singleton (InputRef drvMid [] outName) outMid), (resTop, Map.empty))
              ]
          keyA = TraceKey drvA outName
          keyMid = TraceKey resMid outName
          keyTop = TraceKey resTop outName
          -- Real Nix registers a BuildTraceV3 row for deferred-IA derivations too!
          traces =
            Map.fromList
              [ (keyA, mkTrace drvA outName outA),
                (keyMid, mkTrace resMid outName outMid),
                (keyTop, mkTrace resTop outName outTop)
              ]
          chain =
            resolveGraphPure
              "/nix/store"
              (lookupSummary drvs)
              (lookupResolution resolutions)
              traces
              ["/nix/store/" <> toS (renderDerivationBasename drvTop)]
      rcWarnings chain `shouldBe` []
      -- resMid must NOT be uploaded as a trace; edge collapses directly to keyA.
      Map.keysSet (rcTraces chain) `shouldBe` Set.fromList [keyA, keyTop]
      Map.lookup (SourceTrace resTop outName) (rcDependencies chain) `shouldBe` Just (Set.singleton keyA)

    it "emits SourceOutput for a top-level deferred-IA output even when Nix registered a BuildTraceV3 row for it" $ do
      let outName = mustOut "out"
          drvA = mustDrv "0000000000000000000000000000003a-ca-dep.drv"
          drvRoot = mustDrv "0000000000000000000000000000003b-ia-root.drv"
          resRoot = mustDrv "1000000000000000000000000000003b-ia-root.drv"
          outA = mustBase "3333333333333333333333333333333a-ca-dep"
          outRoot = mustBase "3333333333333333333333333333333b-ia-root"
          drvs =
            Map.fromList
              [ (drvA, floatingSummary [outName] []),
                (drvRoot, deferredSummary [outName] [(drvA, outName)])
              ]
          resolutions =
            Map.fromList
              [ ((drvRoot, Map.singleton (InputRef drvA [] outName) outA), (resRoot, Map.singleton outName outRoot))
              ]
          keyA = TraceKey drvA outName
          keyRoot = TraceKey resRoot outName
          traces =
            Map.fromList
              [ (keyA, mkTrace drvA outName outA),
                (keyRoot, mkTrace resRoot outName outRoot)
              ]
          chain =
            resolveGraphPure
              "/nix/store"
              (lookupSummary drvs)
              (lookupResolution resolutions)
              traces
              ["/nix/store/" <> toS (renderDerivationBasename drvRoot)]
      rcWarnings chain `shouldBe` []
      Map.keysSet (rcTraces chain) `shouldBe` Set.singleton keyA
      Map.lookup (SourceOutput outRoot) (rcDependencies chain) `shouldBe` Just (Set.singleton keyA)

    it "stops at classic IA and FOD derivations without querying traces or recursing" $ do
      let outName = mustOut "out"
          drvBootstrap = mustDrv "0000000000000000000000000000006a-bootstrap.drv"
          drvClassic = mustDrv "0000000000000000000000000000006b-stdenv.drv"
          drvFod = mustDrv "0000000000000000000000000000006c-src.tar.gz.drv"
          drvApp = mustDrv "0000000000000000000000000000006d-app.drv"
          resApp = mustDrv "1000000000000000000000000000006d-app.drv"
          outClassic = mustBase "6666666666666666666666666666666b-stdenv"
          outFod = mustBase "6666666666666666666666666666666c-src.tar.gz"
          outApp = mustBase "6666666666666666666666666666666d-app"
          drvs =
            Map.fromList
              [ -- Intentionally omit drvBootstrap: classic IA must NOT recurse into it!
                ( drvClassic,
                  DrvSummary
                    { dsOutputs = Map.singleton outName (OutInputAddressed outClassic),
                      dsInputDrvs = buildInputTree [InputRef drvBootstrap [] outName],
                      dsInputSrcs = Set.empty
                    }
                ),
                ( drvFod,
                  DrvSummary
                    { dsOutputs = Map.singleton outName (OutCAFixed outFod),
                      dsInputDrvs = buildInputTree [InputRef drvBootstrap [] outName],
                      dsInputSrcs = Set.empty
                    }
                ),
                (drvApp, floatingSummary [outName] [(drvClassic, outName), (drvFod, outName)])
              ]
          resolutions =
            Map.fromList
              [ ( ( drvApp,
                    Map.fromList
                      [ (InputRef drvClassic [] outName, outClassic),
                        (InputRef drvFod [] outName, outFod)
                      ]
                  ),
                  (resApp, Map.empty)
                )
              ]
          -- Even if Nix registered traces for classic/FOD drvs, they must be ignored.
          traces =
            Map.fromList
              [ (TraceKey drvClassic outName, mkTrace drvClassic outName outClassic),
                (TraceKey drvFod outName, mkTrace drvFod outName outFod),
                (TraceKey resApp outName, mkTrace resApp outName outApp)
              ]
          chain =
            resolveGraphPure
              "/nix/store"
              (lookupSummary drvs)
              (lookupResolution resolutions)
              traces
              ["/nix/store/" <> toS (renderDerivationBasename drvApp)]
      rcWarnings chain `shouldBe` []
      Map.keysSet (rcTraces chain) `shouldBe` Set.singleton (TraceKey resApp outName)
      rcDependencies chain `shouldBe` Map.empty

    it "does not query or record unrequested sibling outputs of multi-output dependencies" $ do
      let outName = mustOut "out"
          devName = mustOut "dev"
          drvDep = mustDrv "0000000000000000000000000000007a-dep.drv"
          drvApp = mustDrv "0000000000000000000000000000007b-app.drv"
          resApp = mustDrv "1000000000000000000000000000007b-app.drv"
          outDep = mustBase "7777777777777777777777777777777a-dep"
          devDep = mustBase "7777777777777777777777777777777c-dep-dev"
          outApp = mustBase "7777777777777777777777777777777b-app"
          drvs =
            Map.fromList
              [ (drvDep, floatingSummary [outName, devName] []),
                (drvApp, floatingSummary [outName] [(drvDep, outName)])
              ]
          resolutions =
            Map.fromList
              [ ((drvApp, Map.singleton (InputRef drvDep [] outName) outDep), (resApp, Map.empty))
              ]
          traces =
            Map.fromList
              [ (TraceKey drvDep outName, mkTrace drvDep outName outDep),
                (TraceKey drvDep devName, mkTrace drvDep devName devDep),
                (TraceKey resApp outName, mkTrace resApp outName outApp)
              ]
          chain =
            resolveGraphPure
              "/nix/store"
              (lookupSummary drvs)
              (lookupResolution resolutions)
              traces
              ["/nix/store/" <> toS (renderDerivationBasename drvApp)]
      rcWarnings chain `shouldBe` []
      Map.keysSet (rcTraces chain) `shouldBe` Set.fromList [TraceKey drvDep outName, TraceKey resApp outName]
      Map.lookup (SourceTrace resApp outName) (rcDependencies chain)
        `shouldBe` Just (Set.singleton (TraceKey drvDep outName))

    it "aborts parent resolution cleanly when any required input trace is missing" $ do
      let outName = mustOut "out"
          drvDep1 = mustDrv "0000000000000000000000000000008a-dep1.drv"
          drvDep2 = mustDrv "0000000000000000000000000000008b-dep2.drv"
          drvApp = mustDrv "0000000000000000000000000000008c-app.drv"
          outDep1 = mustBase "8888888888888888888888888888888a-dep1"
          drvs =
            Map.fromList
              [ (drvDep1, floatingSummary [outName] []),
                (drvDep2, floatingSummary [outName] []),
                (drvApp, floatingSummary [outName] [(drvDep1, outName), (drvDep2, outName)])
              ]
          -- envResolveDrv should NEVER be invoked because dep2's trace is missing.
          failResolve _ _ = Left "resolve should not have been called with partial inputs"
          traces = Map.singleton (TraceKey drvDep1 outName) (mkTrace drvDep1 outName outDep1)
          chain =
            resolveGraphPure
              "/nix/store"
              (lookupSummary drvs)
              failResolve
              traces
              ["/nix/store/" <> toS (renderDerivationBasename drvApp)]
      rcWarnings chain `shouldBe` []
      rcRootKeys chain `shouldBe` Set.empty
      rcTraces chain `shouldBe` Map.empty

    it "prunes traces and output dependencies for unvalidated root outputs while retaining build-time deps of valid outputs" $ do
      let outName = mustOut "out"
          drvDep = mustDrv "0000000000000000000000000000008d-dep.drv"
          drvGood = mustDrv "0000000000000000000000000000008g-good.drv"
          drvBad = mustDrv "0000000000000000000000000000008f-bad.drv"
          outDep = mustBase "8888888888888888888888888888888d-dep"
          outGood = mustBase "8888888888888888888888888888888g-good"
          outBad = mustBase "8888888888888888888888888888888f-bad"
          outDeferredBad = mustBase "88888888888888888888888888888880-def-bad"
          tkDep = TraceKey drvDep outName
          tkGood = TraceKey drvGood outName
          tkBad = TraceKey drvBad outName
          chain =
            ResolvedChain
              { rcTraces =
                  Map.fromList
                    [ (tkDep, mkTrace drvDep outName outDep),
                      (tkGood, mkTrace drvGood outName outGood),
                      (tkBad, mkTrace drvBad outName outBad)
                    ],
                rcDependencies =
                  Map.fromList
                    [ (SourceTrace drvGood outName, Set.singleton tkDep),
                      (SourceTrace drvBad outName, Set.singleton tkDep),
                      (SourceOutput outDeferredBad, Set.singleton tkDep)
                    ],
                rcOutputs =
                  Set.fromList
                    [ StoreObjectRef "/nix/store" outGood,
                      StoreObjectRef "/nix/store" outBad
                    ],
                rcRootWitnesses =
                  Map.fromList
                    [ (drvGood, RootWitness (Set.singleton tkGood) Set.empty),
                      (drvBad, RootWitness (Set.singleton tkBad) Set.empty)
                    ],
                rcRootKeys = Set.fromList [tkGood, tkBad],
                rcWarnings = []
              }
          pruned = pruneChainToOutputs (Set.singleton outGood) chain
      rcCaDrvInputs chain `shouldBe` Set.fromList [drvGood, drvBad]
      rcCaDrvInputs pruned `shouldBe` Set.singleton drvGood
      Map.keysSet (rcTraces pruned) `shouldBe` Set.fromList [tkDep, tkGood]
      rcRootKeys pruned `shouldBe` Set.singleton tkGood
      rcOutputPaths pruned `shouldBe` ["/nix/store/" <> toS (renderBasename outGood)]
      rcDependencies pruned `shouldBe` Map.singleton (SourceTrace drvGood outName) (Set.singleton tkDep)

    it "resolves nested dynamic derivations (depth 2) and avoids dangling SourceTrace edges for IA dynamic drvs" $ do
      let outName = mustOut "out"
          drvProd1 = mustDrv "0000000000000000000000000000005a-prod1.drv"
          dynDrv1Base = mustBase "5555555555555555555555555555555a-dyn1.drv"
          dynDrv1 = mustDrv "5555555555555555555555555555555a-dyn1.drv"
          dynDrv2Base = mustBase "5555555555555555555555555555555b-dyn2.drv"
          dynDrv2 = mustDrv "5555555555555555555555555555555b-dyn2.drv"
          outDyn2 = mustBase "5555555555555555555555555555555c-dyn2-out"
          drvConsumer = mustDrv "0000000000000000000000000000005d-consumer.drv"
          resConsumer = mustDrv "1000000000000000000000000000005d-consumer.drv"
          outConsumer = mustBase "5555555555555555555555555555555d-consumer"
          dynInputRef = InputRef drvProd1 [outName, outName] outName
          -- dyn2 is input-addressed (no trace of its own!), while prod1 and dyn1 are floating CA.
          drvs =
            Map.fromList
              [ (drvProd1, floatingSummary [outName] []),
                (dynDrv1, floatingSummary [outName] []),
                ( dynDrv2,
                  DrvSummary
                    { dsOutputs = Map.singleton outName (OutInputAddressed outDyn2),
                      dsInputDrvs = Map.empty,
                      dsInputSrcs = Set.empty
                    }
                ),
                ( drvConsumer,
                  DrvSummary
                    { dsOutputs = Map.singleton outName OutCAFloating,
                      dsInputDrvs = buildInputTree [dynInputRef],
                      dsInputSrcs = Set.empty
                    }
                )
              ]
          resolutions =
            Map.fromList
              [ ((drvConsumer, Map.singleton dynInputRef outDyn2), (resConsumer, Map.empty))
              ]
          keyProd1 = TraceKey drvProd1 outName
          keyDyn1 = TraceKey dynDrv1 outName
          keyConsumer = TraceKey resConsumer outName
          traces =
            Map.fromList
              [ (keyProd1, mkTrace drvProd1 outName dynDrv1Base),
                (keyDyn1, mkTrace dynDrv1 outName dynDrv2Base),
                (keyConsumer, mkTrace resConsumer outName outConsumer)
              ]
          chain =
            resolveGraphPure
              "/nix/store"
              (lookupSummary drvs)
              (lookupResolution resolutions)
              traces
              ["/nix/store/" <> toS (renderDerivationBasename drvConsumer)]
      rcWarnings chain `shouldBe` []
      Map.keysSet (rcTraces chain) `shouldBe` Set.fromList [keyProd1, keyDyn1, keyConsumer]
      -- dyn1 is floating CA -> linked to prod1
      Map.lookup (SourceTrace dynDrv1 outName) (rcDependencies chain) `shouldBe` Just (Set.singleton keyProd1)
      -- dyn2 is IA -> must NOT emit a dangling SourceTrace dynDrv2 edge!
      Map.lookup (SourceTrace dynDrv2 outName) (rcDependencies chain) `shouldBe` Nothing
      -- consumer links directly to prod1 and dyn1
      Map.lookup (SourceTrace resConsumer outName) (rcDependencies chain)
        `shouldBe` Just (Set.fromList [keyProd1, keyDyn1])

    it "matches only the exact referenced output for already-resolved drvs and warns on absent CA derivers" $ do
      let outName = mustOut "out"
          devName = mustOut "dev"
          drvDep = mustDrv "0000000000000000000000000000009a-dep.drv"
          drvAbsent = mustDrv "0000000000000000000000000000009b-absent.drv"
          drvParent = mustDrv "0000000000000000000000000000009c-parent-res.drv"
          outDep = mustBase "9999999999999999999999999999999a-dep-out"
          devDep = mustBase "9999999999999999999999999999999d-dep-dev"
          outAbsent = mustBase "9999999999999999999999999999999b-absent-out"
          outParent = mustBase "9999999999999999999999999999999c-parent-out"
          drvs =
            Map.fromList
              [ (drvDep, floatingSummary [outName, devName] []),
                ( drvParent,
                  DrvSummary
                    { dsOutputs = Map.singleton outName OutCAFloating,
                      dsInputDrvs = Map.empty,
                      dsInputSrcs = Set.fromList [outDep, outAbsent]
                    }
                )
              ]
          traces =
            Map.fromList
              [ (TraceKey drvDep outName, mkTrace drvDep outName outDep),
                (TraceKey drvDep devName, mkTrace drvDep devName devDep),
                (TraceKey drvParent outName, mkTrace drvParent outName outParent)
              ]
          outFailed = mustBase "9999999999999999999999999999999f-failed-out"
          drvs' = Map.insert drvParent (DrvSummary {dsOutputs = Map.singleton outName OutCAFloating, dsInputDrvs = Map.empty, dsInputSrcs = Set.fromList [outDep, outAbsent, outFailed]}) drvs
          chain =
            runIdentity $
              resolveGraphM
                ResolveEnv
                  { envStoreDir = "/nix/store",
                    envCaSupport = CaSupported,
                    envReadDrv = Identity . lookupSummary drvs',
                    envResolveDrv = \_ _ -> Identity (Right Nothing),
                    envLookupTrace = \(BuildTraceKey d o) -> Identity (Right (value <$> Map.lookup (TraceKey d o) traces)),
                    envLookupResolvedInputDrvs = \d _ ->
                      Identity $
                        if d == drvParent
                          then
                            [ ResolvedInputSrc outDep (InputDeriverPresent drvDep),
                              ResolvedInputSrc outAbsent (InputDeriverAbsentCa drvAbsent),
                              ResolvedInputSrc outFailed (InputDeriverLookupFailed "boom")
                            ]
                          else []
                  }
                ["/nix/store/" <> toS (renderDerivationBasename drvParent)]
      -- Only drvDep^out matches outDep; drvDep^dev must NOT be recorded or depended on.
      Map.keysSet (rcTraces chain) `shouldBe` Set.fromList [TraceKey drvDep outName, TraceKey drvParent outName]
      Map.lookup (SourceTrace drvParent outName) (rcDependencies chain)
        `shouldBe` Just (Set.singleton (TraceKey drvDep outName))
      rcWarnings chain
        `shouldBe` [ AbsentLocalDeriver (StoreObjectRef "/nix/store" outAbsent) drvAbsent,
                     LocalDeriverLookupFailed (StoreObjectRef "/nix/store" outFailed) "boom"
                   ]

    it "emits CaFeatureDisabled once when envCaSupport is CaDisabled for CA drvs, and stays silent for classic IA" $ do
      let outName = mustOut "out"
          drvClassic = mustDrv "000000000000000000000000000000aa-classic.drv"
          drvCa = mustDrv "000000000000000000000000000000ab-ca.drv"
          outClassic = mustBase "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-classic"
          drvs =
            Map.fromList
              [ ( drvClassic,
                  DrvSummary (Map.singleton outName (OutInputAddressed outClassic)) Map.empty Set.empty
                ),
                (drvCa, floatingSummary [outName] [])
              ]
          mkEnv =
            ResolveEnv
              { envStoreDir = "/nix/store",
                envCaSupport = CaDisabled,
                envReadDrv = Identity . lookupSummary drvs,
                envResolveDrv = \_ _ -> Identity (Right Nothing),
                envLookupTrace = \_ -> Identity (Left "should not query trace when ca-derivations disabled"),
                envLookupResolvedInputDrvs = \_ _ -> Identity []
              }
          classicChain = runIdentity $ resolveGraphM mkEnv ["/nix/store/" <> toS (renderDerivationBasename drvClassic)]
          caChain = runIdentity $ resolveGraphM mkEnv ["/nix/store/" <> toS (renderDerivationBasename drvCa)]
      rcWarnings classicChain `shouldBe` []
      rcTraces classicChain `shouldBe` Map.empty
      let caDrvRef = StoreDrvRef "/nix/store" drvCa
      rcWarnings caChain `shouldBe` [CaFeatureDisabled caDrvRef]
      renderResolveWarning (CaFeatureDisabled caDrvRef)
        `shouldSatisfy` T.isInfixOf "extra-experimental-features = ca-derivations dynamic-derivations"
      rcTraces caChain `shouldBe` Map.empty

    it "warns on unknown output names in explicit NamedOutputs requests" $ do
      let outName = mustOut "out"
          missingOut = mustOut "nonexistent"
          drvA = mustDrv "000000000000000000000000000000ac-drv.drv"
          outA = mustBase "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaac-drv"
          drvs = Map.singleton drvA (floatingSummary [outName] [])
          traces = Map.singleton (TraceKey drvA outName) (mkTrace drvA outName outA)
          env =
            ResolveEnv
              { envStoreDir = "/nix/store",
                envCaSupport = CaSupported,
                envReadDrv = Identity . lookupSummary drvs,
                envResolveDrv = \_ _ -> Identity (Right Nothing),
                envLookupTrace = \(BuildTraceKey d o) -> Identity (Right (value <$> Map.lookup (TraceKey d o) traces)),
                envLookupResolvedInputDrvs = \_ _ -> Identity []
              }
          chain = runIdentity $ resolveGraphWithRootsM env [RootExplicitDrv drvA (SelectNamedOutputs (missingOut :| [outName]))]
      rcOutputPaths chain `shouldBe` ["/nix/store/" <> toS (renderBasename outA)]
      rcWarnings chain `shouldBe` [UnknownDerivationOutput (StoreDrvRef "/nix/store" drvA) missingOut]

    it "memoizes trace lookup failures and emits one warning per failed trace query" $ do
      let outName = mustOut "out"
          drvA = mustDrv "000000000000000000000000000000ad-fail.drv"
          summary = floatingSummary [outName] []
          env =
            ResolveEnv
              { envStoreDir = "/nix/store",
                envCaSupport = CaSupported,
                envReadDrv = \d -> Identity (if d == drvA then Right summary else Left "unexpected derivation"),
                envResolveDrv = \_ _ -> Identity (Right Nothing),
                envLookupTrace = \_ -> Identity (Left "query failed"),
                envLookupResolvedInputDrvs = \_ _ -> Identity []
              }
          root = RootExplicitDrv drvA (SelectNamedOutputs (outName :| []))
          chain = runIdentity $ resolveGraphWithRootsM env [root, root]
          queryWarnings =
            [ ()
            | BuildTraceQueryFailed (BuildTraceKey d o) "query failed" <- rcWarnings chain,
              d == drvA,
              o == outName
            ]
          unrealizedWarnings =
            [ ()
            | DerivationOutputUnrealized (StoreDrvRef "/nix/store" d) o <- rcWarnings chain,
              d == drvA,
              o == outName
            ]
      length queryWarnings `shouldBe` 1
      length unrealizedWarnings `shouldBe` 2
      rcTraces chain `shouldBe` Map.empty

  describe "real libnixstore integration (chroot local?root store)" $ do
    it "reports typed CA relevance inspection failures" $
      withTempChrootStore $ \store -> do
        classifyCaRelevantDrv store "/tmp/not-a-drv"
          `shouldReturn` CaCannotInspect (InvalidDerivationPath "/tmp/not-a-drv")
        let missingDrv = mustDrv "0000000000000000000000000000009c-missing.drv"
            missingPath = "/nix/store/" <> toS (renderDerivationBasename missingDrv)
        classifyCaRelevantDrv store missingPath >>= \case
          CaCannotInspect (DerivationLoadFailed (StoreDrvRef _ drv) _) -> drv `shouldBe` missingDrv
          other -> expectationFailure ("expected DerivationLoadFailed, got " <> show other)

    it "round-trips a registered build trace and signatures through Nix libstore" $
      withTempChrootStore $ \store -> do
        let drvBase = mustDrv "0000000000000000000000000000009a-ca-hello.drv"
            missingDrv = mustDrv "0000000000000000000000000000009b-absent.drv"
            outName = mustOut "out"
            sigB64 = decodeUtf8With lenientDecode (B64.encode (BS.replicate 64 2))
            sigText = "test.cachix.org-1:" <> sigB64
        outBase <- registerTestBuildTrace store drvBase outName "hello build trace" sigText
        res <- queryBuildTrace store (BuildTraceKey drvBase outName)
        case res of
          Left err -> expectationFailure ("queryBuildTrace failed: " <> show err)
          Right Nothing -> expectationFailure "expected Just BuildTraceValue from queryBuildTrace, got Nothing"
          Right (Just (BuildTraceValue foundOut foundSigs)) -> do
            foundOut `shouldBe` outBase
            map renderSignature foundSigs `shouldBe` [sigText]
        absentRes <- queryBuildTrace store (BuildTraceKey missingDrv outName)
        case absentRes of
          Left err -> expectationFailure ("queryBuildTrace for missing key failed: " <> show err)
          Right found -> found `shouldBe` Nothing

    it "resolves a floating-CA chain, multi-output ^out selection, deferred-IA SourceOutput, symlinked .drv targets, and classic IA legacy fallback against real libnixstore" $
      withTempChrootStore $ \store -> do
        let outName = mustOut "out"
            devName = mustOut "dev"
        -- 1. Floating-CA leaf input derivation
        let inputATerm =
              "Derive([(\"out\",\"\",\"r:sha256\",\"\")],[],[],\"x86_64-linux\",\"/bin/sh\",[\"-c\",\"echo hi > $out\"],[(\"name\",\"ca-input\"),(\"out\",\"\")])"
        inputDrv <- writeATermDrvToStore store "ca-input" inputATerm
        inputOut <- registerCaOutputWithDeriver store inputDrv outName "ca-input-bytes"

        -- 2. Multi-output floating-CA parent depending on ca-input via real DownstreamPlaceholder
        inputPh <- nixDownstreamPlaceholder inputDrv outName
        let parentATerm =
              "Derive([(\"dev\",\"\",\"r:sha256\",\"\"),(\"out\",\"\",\"r:sha256\",\"\")],[(\"/nix/store/"
                <> renderDerivationBasename inputDrv
                <> "\",[\"out\"])],[],\"x86_64-linux\",\"/bin/sh\",[\"-c\",\"cat "
                <> inputPh
                <> "\"],[(\"dev\",\"\"),(\"input\",\""
                <> inputPh
                <> "\"),(\"name\",\"ca-parent\"),(\"out\",\"\")])"
        parentDrv <- writeATermDrvToStore store "ca-parent" parentATerm
        parentResDrv <- writeResolvedDrvToStore store parentDrv
        parentOut <- registerCaOutputWithDeriver store parentResDrv outName "ca-parent-out-bytes"
        parentDev <- registerCaOutputWithDeriver store parentResDrv devName "ca-parent-dev-bytes"

        -- 3. Deferred-IA consumer depending on ca-input, WITH a Nix BuildTraceV3 row registered for it
        let consumerATerm =
              "Derive([(\"out\",\"\",\"\",\"\")],[(\"/nix/store/"
                <> renderDerivationBasename inputDrv
                <> "\",[\"out\"])],[],\"x86_64-linux\",\"/bin/sh\",[\"-c\",\"cat "
                <> inputPh
                <> "\"],[(\"input\",\""
                <> inputPh
                <> "\"),(\"name\",\"ia-consumer\"),(\"out\",\"\")])"
        consumerDrv <- writeATermDrvToStore store "ia-consumer" consumerATerm
        consumerResDrv <- writeResolvedDrvToStore store consumerDrv
        Right consumerResSummary <- readDerivationInfo store consumerResDrv
        consumerOut <- case Map.lookup outName (dsOutputs consumerResSummary) of
          Just (OutInputAddressed b) -> pure b
          other -> expectationFailure ("expected resolved deferred-IA output path, got " <> show other) >> panic "unreachable"
        registerPathWithDeriverAndTrace store consumerResDrv outName consumerOut "ia-consumer-bytes" False

        -- 4. Classic leaf IA derivation WITH a Nix BuildTraceV3 row registered for it
        let classicOutBase = mustBase "vb7xs7bmd2qkgy0qmnv0qwa4ppr90pcb-classic"
            classicOutPath = "/nix/store/" <> renderBasename classicOutBase
            classicATerm =
              "Derive([(\"out\",\""
                <> classicOutPath
                <> "\",\"\",\"\")],[],[],\"x86_64-linux\",\"/bin/sh\",[],[(\"name\",\"classic\"),(\"out\",\""
                <> classicOutPath
                <> "\")])"
        classicDrv <- writeATermDrvToStore store "classic" classicATerm
        registerPathWithDeriverAndTrace store classicDrv outName classicOutBase "classic-bytes" False

        let parentDrvFp = "/nix/store/" <> toS (renderDerivationBasename parentDrv)
            consumerDrvFp = "/nix/store/" <> toS (renderDerivationBasename consumerDrv)
            classicDrvFp = "/nix/store/" <> toS (renderDerivationBasename classicDrv)

        -- Full chain for parent.drv + consumer.drv
        chain <- resolveChain store [parentDrvFp, consumerDrvFp]
        rcWarnings chain `shouldBe` []
        Map.keysSet (rcTraces chain)
          `shouldBe` Set.fromList
            [ TraceKey inputDrv outName,
              TraceKey parentResDrv outName,
              TraceKey parentResDrv devName
            ]
        Map.lookup (SourceTrace parentResDrv outName) (rcDependencies chain)
          `shouldBe` Just (Set.singleton (TraceKey inputDrv outName))
        Map.lookup (SourceTrace parentResDrv devName) (rcDependencies chain)
          `shouldBe` Just (Set.singleton (TraceKey inputDrv outName))
        -- Deferred-IA consumer must emit SourceOutput, NOT a build trace!
        Map.lookup (SourceOutput consumerOut) (rcDependencies chain)
          `shouldBe` Just (Set.singleton (TraceKey inputDrv outName))

        -- Explicit parent.drv^out selects ONLY out (not dev)
        (outOnlyTargets, outOnlyChain) <- planTargetPaths store True [parentDrvFp <> "^out"]
        outOnlyTargets `shouldBe` ["/nix/store/" <> toS (renderBasename parentOut)]
        Map.keysSet (rcTraces outOnlyChain)
          `shouldBe` Set.fromList [TraceKey inputDrv outName, TraceKey parentResDrv outName]

        -- Concrete output path parentOut selects ONLY out (never adds parentDev!)
        (concreteTargets, concreteChain) <- planTargetPaths store True ["/nix/store/" <> toS (renderBasename parentOut)]
        concreteTargets `shouldBe` ["/nix/store/" <> toS (renderBasename parentOut)]
        Map.keysSet (rcTraces concreteChain)
          `shouldBe` Set.fromList [TraceKey inputDrv outName, TraceKey parentResDrv outName]
        Set.member (TraceKey parentResDrv devName) (Map.keysSet (rcTraces concreteChain)) `shouldBe` False
        parentDev `shouldNotBe` parentOut

        -- Bare classic IA .drv preserves legacy .drv upload and produces zero traces
        (classicTargets, classicChain) <- planTargetPaths store True [classicDrvFp]
        classicTargets `shouldBe` [classicDrvFp]
        rcTraces classicChain `shouldBe` Map.empty
        rcDependencies classicChain `shouldBe` Map.empty

        -- Explicit classic.drv^out resolves to classicOutPath (not classic.drv) and produces zero traces
        (classicOutTargets, classicOutChain) <- planTargetPaths store True [classicDrvFp <> "^out"]
        classicOutTargets `shouldBe` [toS classicOutPath]
        rcTraces classicOutChain `shouldBe` Map.empty

        -- Symlinked bare .drv, non-.drv symlink to .drv, and .drv^out targets resolve explicitly
        withSystemTempDirectory "cachix-bt-links" $ \linkDir -> do
          let drvLink = linkDir </> "result.drv"
              plainLinkToDrv = linkDir </> "my-drv-link"
          createSymbolicLink parentDrvFp drvLink
          createSymbolicLink parentDrvFp plainLinkToDrv
          resolvePushTarget store (TargetOutputPath plainLinkToDrv)
            `shouldReturn` Right (ResolvedBareDrv parentDrvFp parentDrv)
          resolvePushTarget store (TargetDrvOutputs drvLink (SelectNamedOutputs (outName :| [])))
            `shouldReturn` Right (ResolvedDrvOutputs parentDrvFp parentDrv (SelectNamedOutputs (outName :| [])))
          renderResolvedPushTarget (ResolvedDrvOutputs parentDrvFp parentDrv SelectAllOutputs)
            `shouldBe` parentDrvFp <> "^*"
          (symTargets, symChain) <- planTargetPaths store True [drvLink]
          rcWarnings symChain `shouldBe` []
          Set.fromList symTargets
            `shouldBe` Set.fromList
              [ "/nix/store/" <> toS (renderBasename parentOut),
                "/nix/store/" <> toS (renderBasename parentDev)
              ]
          Map.keysSet (rcTraces symChain)
            `shouldBe` Set.fromList
              [ TraceKey inputDrv outName,
                TraceKey parentResDrv outName,
                TraceKey parentResDrv devName
              ]
          (symOutTargets, symOutChain) <- planTargetPaths store True [drvLink <> "^out"]
          rcWarnings symOutChain `shouldBe` []
          symOutTargets `shouldBe` ["/nix/store/" <> toS (renderBasename parentOut)]
          Map.keysSet (rcTraces symOutChain)
            `shouldBe` Set.fromList [TraceKey inputDrv outName, TraceKey parentResDrv outName]

        inputOut `shouldNotBe` parentOut

    it "resolves real __structuredAttrs and env-key placeholder rewrites matching Nix byte-for-byte" $
      withTempChrootStore $ \store -> do
        let outName = mustOut "out"
            inputATerm =
              "Derive([(\"out\",\"\",\"r:sha256\",\"\")],[],[],\"x86_64-linux\",\"/bin/sh\",[],[(\"name\",\"sa-input\"),(\"out\",\"\")])"
        inputDrv <- writeATermDrvToStore store "sa-input" inputATerm
        inputOut <- registerCaOutputWithDeriver store inputDrv outName "sa-input-bytes"
        inputPh <- nixDownstreamPlaceholder inputDrv outName
        -- Put the placeholder inside BOTH an env key and __json structuredAttrs!
        let consumerATerm =
              "Derive([(\"out\",\"\",\"r:sha256\",\"\")],[(\"/nix/store/"
                <> renderDerivationBasename inputDrv
                <> "\",[\"out\"])],[],\"x86_64-linux\",\"/bin/sh\",[],[(\"__json\",\"{\\\"z\\\":1,\\\""
                <> inputPh
                <> "\\\":\\\"val\\\"}\"),(\""
                <> inputPh
                <> "_key\",\"v\"),(\"name\",\"sa-consumer\"),(\"out\",\"\")])"
        consumerDrv <- writeATermDrvToStore store "sa-consumer" consumerATerm
        expectedResolved <- writeResolvedDrvToStore store consumerDrv
        res <- resolveDerivationWithNix store consumerDrv (Map.singleton (InputRef inputDrv [] outName) inputOut)
        case res of
          Right actual -> actual `shouldBe` Just (expectedResolved, Map.empty)
          Left err -> expectationFailure ("resolveDerivationWithNix failed: " <> show err)

    it "parses and resolves a real Nix DrvWithVersion dynamic derivation matching Nix's compressHash placeholder" $
      withTempChrootStore $ \store -> do
        let outName = mustOut "out"
            -- Dynamic derivation produced at build time
            dynDrvATerm =
              "Derive([(\"out\",\"\",\"r:sha256\",\"\")],[],[],\"x86_64-linux\",\"/bin/sh\",[\"-c\",\"echo dyn > $out\"],[(\"name\",\"dyn-target\"),(\"out\",\"\")])"
        dynDrv <- writeATermDrvToStore store "dyn-target" dynDrvATerm
        dynOut <- registerCaOutputWithDeriver store dynDrv outName "dyn-target-bytes"

        -- Producer derivation whose floating-CA output IS dynDrv
        let prodATerm =
              "Derive([(\"out\",\"\",\"text:sha256\",\"\")],[],[],\"x86_64-linux\",\"/bin/sh\",[],[(\"name\",\"dyn-prod\"),(\"out\",\"\")])"
        prodDrv <- writeATermDrvToStore store "dyn-prod" prodATerm
        -- Register build trace: prodDrv^out -> dynDrv (store path of the generated .drv)
        let dynDrvAsBase = mustBase (renderDerivationBasename dynDrv)
        registerPathWithDeriverAndTrace store prodDrv outName dynDrvAsBase "placeholder" True

        -- Consumer using REAL Nix DrvWithVersion("xp-dyn-drv", ...) leaf-list syntax ["out"]
        -- AND real Nix DownstreamPlaceholder::unknownDerivation (compressHash to 20 bytes)!
        dynPh <- nixDynamicPlaceholder prodDrv outName outName
        let consumerATerm =
              "DrvWithVersion(\"xp-dyn-drv\",[(\"out\",\"\",\"r:sha256\",\"\")],[(\"/nix/store/"
                <> renderDerivationBasename prodDrv
                <> "\",([],[(\"out\",[\"out\"])]))],[],\"x86_64-linux\",\"/bin/sh\",[\"-c\",\"cat "
                <> dynPh
                <> "\"],[(\"dyn\",\""
                <> dynPh
                <> "\"),(\"name\",\"dyn-consumer\"),(\"out\",\"\")])"
        consumerDrv <- writeATermDrvToStore store "dyn-consumer" consumerATerm
        expectedResolved <- writeResolvedDrvToStore store consumerDrv
        consumerOut <- registerCaOutputWithDeriver store expectedResolved outName "dyn-consumer-bytes"

        let consumerDrvFp = "/nix/store/" <> toS (renderDerivationBasename consumerDrv)
        chain <- resolveChain store [consumerDrvFp]
        rcWarnings chain `shouldBe` []
        Map.keysSet (rcTraces chain)
          `shouldBe` Set.fromList
            [ TraceKey prodDrv outName,
              TraceKey dynDrv outName,
              TraceKey expectedResolved outName
            ]
        Map.lookup (SourceTrace dynDrv outName) (rcDependencies chain)
          `shouldBe` Just (Set.singleton (TraceKey prodDrv outName))
        Map.lookup (SourceTrace expectedResolved outName) (rcDependencies chain)
          `shouldBe` Just (Set.fromList [TraceKey prodDrv outName, TraceKey dynDrv outName])
        rcOutputPaths chain `shouldBe` ["/nix/store/" <> toS (renderBasename consumerOut)]
        dynOut `shouldNotBe` consumerOut

  describe "Client batching, signatures, and key resolution" $ do
    it "filters unrelated local signatures and caps signature count at maxSignaturesPerBuildTrace" $ do
      let mkSig name byte =
            Signature
              (mustJust (parseKeyName name))
              (mustJust (makeSignatureBytes (BS.replicate 64 byte)))
          cachePubKeys = ["mycache.cachix.org-1:AAAA", "mycache.cachix.org-2:BBBB"]
          localSig = TraceSignature (mustJust (parseKeyName "mycache.cachix.org-1")) (mustJust (makeSignatureBytes (BS.replicate 64 9)))
          existing =
            [ mkSig "cache.nixos.org-1" 1,
              mkSig "other.cachix.org-1" 2,
              mkSig "mycache.cachix.org-2" 3
            ]
          selected = selectTraceSignatures cachePubKeys (Just localSig) existing
      map (\(TraceSignature kn _) -> renderKeyName kn) selected
        `shouldBe` ["mycache.cachix.org-1", "mycache.cachix.org-2"]

      -- Cap at maxSignaturesPerBuildTrace (16) even if > 16 keys match
      let manyKeys = ["k" <> show i <> "-1:AAAA" | i <- [1 .. 20 :: Int]]
          manySigs = [mkSig ("k" <> show i <> "-1") (fromIntegral i) | i <- [1 .. 20 :: Int]]
      length (selectTraceSignatures manyKeys Nothing manySigs)
        `shouldBe` fromIntegral maxSignaturesPerBuildTrace

    it "prunes dependency edges for rejected sources and unusable targets, allowing KeyConflict as a target" $ do
      let outName = mustOut "out"
          drvBad = mustDrv "00000000000000000000000000000001-bad.drv"
          drvKeyConflict = mustDrv "00000000000000000000000000000004-kc.drv"
          drvGood = mustDrv "00000000000000000000000000000002-good.drv"
          drvParent = mustDrv "00000000000000000000000000000003-parent.drv"
          tkBad = TraceKey drvBad outName
          tkKeyConflict = TraceKey drvKeyConflict outName
          tkGood = TraceKey drvGood outName
          outRoot = mustBase "11111111111111111111111111111111-root"
          deps =
            [ DependencyEntry (SourceTrace drvBad outName) (DependencyTargets [tkGood]),
              DependencyEntry (SourceTrace drvKeyConflict outName) (DependencyTargets [tkGood]),
              DependencyEntry (SourceTrace drvParent outName) (DependencyTargets [tkBad, tkKeyConflict, tkGood]),
              DependencyEntry (SourceOutput outRoot) (DependencyTargets [tkBad, tkKeyConflict, tkGood])
            ]
          (pruned, warns) =
            pruneDependenciesForUnstoredTraces
              (Set.fromList [tkBad, tkKeyConflict])
              (Set.singleton tkBad)
              deps
      pruned
        `shouldBe` [ DependencyEntry (SourceTrace drvParent outName) (DependencyTargets [tkKeyConflict, tkGood]),
                     DependencyEntry (SourceOutput outRoot) (DependencyTargets [tkKeyConflict, tkGood])
                   ]
      warns `shouldSatisfy` (not . null)

    it "splits oversized single-source dependency entries across chunks" $ do
      let outName = mustOut "out"
          parent = SourceTrace (mustDrv "00000000000000000000000000000099-parent.drv") outName
          deps =
            [ TraceKey (mustDrv (T.justifyRight 32 '0' (T.pack (show i)) <> "-dep.drv")) outName
            | i <- [1 .. 5 :: Int]
            ]
          chunks = splitDependencies 2 [DependencyEntry parent (DependencyTargets deps)]
      map (sum . map (\DependencyEntry {dependsOn = ts} -> length (dependencyTargetKeys ts))) chunks
        `shouldBe` [2, 2, 1]

    it "orders trace batches before dependency batches when splitting across multiple requests" $ do
      let outName = mustOut "out"
          mkT i =
            let drv = mustDrv (T.justifyRight 32 '0' (T.pack (show i)) <> "-t.drv")
                out = mustBase (T.justifyRight 32 '1' (T.pack (show i)) <> "-t")
             in Trace (TraceKey drv outName) (TraceValue out [])
          traces = map mkT [1 .. 300 :: Int]
          dep = DependencyEntry (SourceTrace (mustDrv "00000000000000000000000000000002-t.drv") outName) (DependencyTargets [TraceKey (mustDrv "00000000000000000000000000000001-t.drv") outName])
          outDep = DependencyEntry (SourceOutput (mustBase "11111111111111111111111111111111-root")) (DependencyTargets [TraceKey (mustDrv "00000000000000000000000000000001-t.drv") outName])
          planned = planPublishBatches traces [dep, outDep]
      length planned `shouldBe` 3
      case planned of
        [(t1, d1), (t2, d2), (t3, d3)] -> do
          length t1 `shouldBe` 256
          d1 `shouldBe` []
          length t2 `shouldBe` 44
          d2 `shouldBe` []
          t3 `shouldBe` []
          d3 `shouldBe` [dep, outDep]
        _ -> expectationFailure "expected 3 batches"

    it "resolves authoritative signing key name from BinaryCache publicSigningKeys" $ do
      let sk = SecretKey (BS.replicate 64 7)
          pubB64 = decodeUtf8With lenientDecode (B64.encode (unPublicKey (toPublicKey sk)))
          pubKeys = ["other.cachix.org-1:AAAA", "mycache.custom.domain-2:" <> pubB64]
      fmap renderKeyName (resolveSigningKeyName "mycache" "cachix.org" pubKeys (SigningKey sk))
        `shouldBe` Just "mycache.custom.domain-2"
      fmap renderKeyName (resolveSigningKeyName "mycache" "cachix.org" [] (SigningKey sk))
        `shouldBe` Just "mycache.cachix.org-1"

    it "fails clearly when publishing build traces without an auth token" $ do
      let drv = mustDrv "000000000000000000000000000000aa-self.drv"
          outName = mustOut "out"
          out = mustBase "111111111111111111111111111111aa-self"
          chain =
            emptyResolvedChain
              { rcTraces = Map.singleton (TraceKey drv outName) (mkTrace drv outName out)
              }
          caps = Capabilities.flag Capabilities.publishBuildTraces
      opts <- ClientEnv.defaultCachixOptions
      cEnv <- ClientEnv.createClientEnv opts
      report <- publishResolvedChain cEnv (Token "") "self-cache" "cachix.org" [] Nothing caps chain
      porErrors report `shouldSatisfy` (not . null)
      T.concat (porErrors report) `shouldSatisfy` T.isInfixOf "auth token"

    it "classifies per-trace publish outcomes per the v3 contract" $ do
      let drv = mustDrv "000000000000000000000000000000ab-outcome.drv"
          tk = TraceKey drv (mustOut "out")
          existingOut = mustBase "111111111111111111111111111111ab-existing"
      classifyBuildTraceOutcome tk OutcomeStored `shouldBe` ([], [])
      let (keyConflictErrs, keyConflictWarns) =
            classifyBuildTraceOutcome tk (OutcomeRejected (Known (KeyConflict existingOut) :| []))
      keyConflictErrs `shouldSatisfy` (not . null)
      keyConflictWarns `shouldBe` []
      let (drvConflictErrs, drvConflictWarns) =
            classifyBuildTraceOutcome tk (OutcomeRejected (Known (DerivationConflict drv) :| []))
      drvConflictErrs `shouldSatisfy` (not . null)
      drvConflictWarns `shouldBe` []
      let (sigErrs, sigWarns) = classifyBuildTraceOutcome tk (OutcomeRejected (Known InvalidSignature :| []))
      sigErrs `shouldSatisfy` (not . null)
      sigWarns `shouldBe` []
      let (unkErrs, unkWarns) =
            classifyBuildTraceOutcome
              tk
              (OutcomeRejected (Unknown (RawError "future_code" "Future rejection" Map.empty) :| []))
      unkErrs `shouldBe` []
      unkWarns `shouldSatisfy` (not . null)
      let (unkOutErrs, unkOutWarns) = classifyBuildTraceOutcome tk (OutcomeUnknown "future_outcome")
      unkOutErrs `shouldBe` []
      unkOutWarns `shouldSatisfy` (not . null)

    it "parses floating-CA .drv.<output> lock paths in WatchStore, including names containing .drv." $ do
      let drv = mustDrv "8zk88lsf5n8mwgz74s52dw7g8zlcx0cq-cachix-test-watchstore-pkg.drv"
          dottedDrv = mustDrv "8zk88lsf5n8mwgz74s52dw7g8zlcx0cq-foo.drv.bar.drv"
      parseCaLockPath "/nix/store/8zk88lsf5n8mwgz74s52dw7g8zlcx0cq-cachix-test-watchstore-pkg.drv.out"
        `shouldBe` Just (drv, mustOut "out")
      parseCaLockPath "/nix/store/8zk88lsf5n8mwgz74s52dw7g8zlcx0cq-cachix-test-watchstore-pkg.drv.dev"
        `shouldBe` Just (drv, mustOut "dev")
      parseCaLockPath "/nix/store/8zk88lsf5n8mwgz74s52dw7g8zlcx0cq-foo.drv.bar.drv.out"
        `shouldBe` Just (dottedDrv, mustOut "out")
      parseCaLockPath "/nix/store/8zk88lsf5n8mwgz74s52dw7g8zlcx0cq-cachix-test-watchstore-pkg.drv"
        `shouldBe` Nothing
      parseCaLockPath "/nix/store/ysyd7q9hcinj1vwmyijpplfnzvwc7ra7-cachix-test-watchstore-input"
        `shouldBe` Nothing

-- * Helpers

planTargetPaths :: Store -> Bool -> [FilePath] -> IO ([FilePath], ResolvedChain)
planTargetPaths store supportsTraces rawPaths = do
  PushPlan {..} <- planPushTargets store supportsTraces rawPaths
  ppInvalidPaths `shouldBe` []
  targets <- mapM (fmap (toS . decodeUtf8With lenientDecode) . Store.storePathToPath store) ppValidPaths
  pure (targets, ppChain)

mustJust :: Maybe a -> a
mustJust = fromMaybe (panic "expected Just")

mustDrv :: Text -> DerivationBasename
mustDrv t = fromMaybe (panic ("bad drv: " <> t)) (parseDerivationBasename t)

mustOut :: Text -> OutputName
mustOut t = fromMaybe (panic ("bad out: " <> t)) (parseOutputName t)

mustBase :: Text -> Basename
mustBase t = fromMaybe (panic ("bad base: " <> t)) (parseBasename t)

mkTrace :: DerivationBasename -> OutputName -> Basename -> BuildTrace
mkTrace d o out = BuildTrace (BuildTraceKey d o) (BuildTraceValue out [])

lookupSummary :: Map DerivationBasename DrvSummary -> DerivationBasename -> Either Text DrvSummary
lookupSummary m d = maybe (Left ("missing drv " <> renderDerivationBasename d)) Right (Map.lookup d m)

lookupResolution ::
  Map (DerivationBasename, Map InputRef Basename) (DerivationBasename, Map OutputName Basename) ->
  DerivationBasename ->
  Map InputRef Basename ->
  Either Text (Maybe (DerivationBasename, Map OutputName Basename))
lookupResolution m d inputs = Right (Map.lookup (d, inputs) m)

floatingSummary :: [OutputName] -> [(DerivationBasename, OutputName)] -> DrvSummary
floatingSummary outs deps =
  DrvSummary
    { dsOutputs = Map.fromList [(o, OutCAFloating) | o <- outs],
      dsInputDrvs = buildInputTree [InputRef d [] o | (d, o) <- deps],
      dsInputSrcs = Set.empty
    }

deferredSummary :: [OutputName] -> [(DerivationBasename, OutputName)] -> DrvSummary
deferredSummary outs deps =
  DrvSummary
    { dsOutputs = Map.fromList [(o, OutDeferred) | o <- outs],
      dsInputDrvs = buildInputTree [InputRef d [] o | (d, o) <- deps],
      dsInputSrcs = Set.empty
    }
