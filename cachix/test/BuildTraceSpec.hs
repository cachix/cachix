{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TemplateHaskell #-}

module BuildTraceSpec (spec) where

import Cachix.API.V3.BuildTraces (BuildTraceOutcome (..), DependencyEntry (..), DependencySource (..), DependencyTargets (..), Trace (..), TraceKey (..), TraceValue (..))
import Cachix.API.V3.BuildTraces.Codes (BuildTraceError (..))
import Cachix.API.V3.Codes (OrUnknown (..), RawError (..))
import Cachix.Client.BuildTrace
  ( DrvOutput (..),
    InputDrvNode (..),
    ParsedDrv (..),
    PublishOutcomeReport (..),
    ResolvedChain (..),
    computedPlaceholder,
    downstreamPlaceholder,
    emptyResolvedChain,
    parseATermDrv,
    parseATermDrvBytes,
    planPublishBatches,
    publishResolvedChain,
    renderATermDrv,
    renderATermDrvBytes,
    resolveDerivationInMemory,
    resolveGraphPure,
    resolveSigningKeyName,
    splitDependencies,
  )
import Cachix.Client.BuildTrace.Client (classifyBuildTraceOutcome)
import Cachix.Client.CNix (enableBuildTraceFeature, parseRealisationPayload, queryBuildTrace)
import Cachix.Client.Env qualified as ClientEnv
import Cachix.Client.Secrets (SigningKey (..))
import Cachix.Client.WatchStore (parseCaLockPath)
import Cachix.Nix.BuildTrace (BuildTrace (..), BuildTraceKey (..), BuildTraceValue (..))
import Cachix.Nix.Signature (renderKeyName, renderSignature)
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
import Data.List.NonEmpty (NonEmpty (..))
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
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

C.context (CNixContext.context <> C.bsCtx)

C.include "<hercules-ci-cnix/string.hxx>"

C.include "<nix/store/path.hh>"

C.include "<nix/store/realisation.hh>"

C.include "<nix/store/store-api.hh>"

C.include "<nix/util/configuration.hh>"

C.include "<nix/util/experimental-features.hh>"

C.include "<nix/util/serialise.hh>"

C.include "<nix/util/signature/signer.hh>"

C.verbatim "typedef nix::ref<nix::Store> refStore;"

registerTestBuildTrace :: Store -> DerivationBasename -> OutputName -> Text -> IO Basename
registerTestBuildTrace (Store storePtr) drvBase outName sigText = do
  let drvBytes = encodeUtf8 (renderDerivationBasename drvBase)
      outNameBytes = encodeUtf8 (renderOutputName outName)
      sigBytes = encodeUtf8 sigText
  cstr <-
    [throwBlock| const char * {
      auto & store = **$(refStore* storePtr);
      nix::StringSource src(std::string_view("hello build trace"));
      auto outSp = store.addToStoreFromDump(
        src,
        "ca-hello",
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

spec :: Spec
spec = describe "Cachix.Client.BuildTrace" $ do
  describe "ATerm parsing and rendering" $ do
    it "round-trips a classic Derive(...) ATerm" $ do
      let aterm =
            "Derive([(\"out\",\"/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-hello\",\"\",\"\")],[(\"/nix/store/bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb-dep.drv\",[\"out\"])],[\"/nix/store/cccccccccccccccccccccccccccccccc-src\"],\"x86_64-linux\",\"/bin/sh\",[\"-c\",\"echo \\\"hi\\\"\\n\"],[(\"name\",\"hello\"),(\"out\",\"/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-hello\")])"
      case parseATermDrv aterm of
        Left err -> expectationFailure (toS err)
        Right parsed -> do
          renderATermDrv parsed `shouldBe` aterm

    it "round-trips a fixed-output derivation (FOD) preserving path, hashAlgo, and hash" $ do
      let aterm =
            "Derive([(\"out\",\"/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-src.tar.gz\",\"r:sha256\",\"deadbeef0123456789\")],[],[],\"x86_64-linux\",\"builtin:fetchurl\",[],[(\"name\",\"src.tar.gz\"),(\"out\",\"/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-src.tar.gz\")])"
      case parseATermDrv aterm of
        Left err -> expectationFailure (toS err)
        Right parsed -> do
          Map.lookup (mustOut "out") (drvOutputs parsed)
            `shouldBe` Just (DrvOutCAFixed "/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-src.tar.gz" "r:sha256" "deadbeef0123456789")
          renderATermDrv parsed `shouldBe` aterm

    it "preserves non-UTF-8 bytes in ATerm environment values" $ do
      let rawBytes =
            "Derive([(\"out\",\"\",\"r:sha256\",\"\")],[],[],\"x86_64-linux\",\"/bin/sh\",[],[(\"raw\",\""
              <> BS.pack [0xff, 0xfe, 0x80]
              <> "\")])"
      case parseATermDrvBytes rawBytes of
        Left err -> expectationFailure (toS err)
        Right parsed ->
          renderATermDrvBytes parsed `shouldBe` rawBytes

    it "round-trips a DrvWithVersion dynamic derivation ATerm" $ do
      let aterm =
            "DrvWithVersion(\"xp-dyn-drv\",[(\"out\",\"\",\"r:sha256\",\"\")],[(\"/nix/store/bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb-prod.drv\",([],[(\"out\",([\"out\"],[]))]))],[],\"x86_64-linux\",\"/bin/sh\",[],[(\"name\",\"consumer\")])"
      case parseATermDrv aterm of
        Left err -> expectationFailure (toS err)
        Right parsed -> do
          renderATermDrv parsed `shouldBe` aterm
          parseATermDrv (renderATermDrv parsed) `shouldBe` Right parsed

  describe "CNix queryBuildTrace (real Nix store)" $ do
    it "parses outPath and signatures returned from C++ queryBuildTrace" $ do
      let sigB64 = decodeUtf8With lenientDecode (B64.encode (BS.replicate 64 1))
          payload = "1111111111111111111111111111111a-hello\ncache.cachix.org-1:" <> sigB64
      case parseRealisationPayload payload of
        Nothing -> expectationFailure "expected Just BuildTraceValue"
        Just (BuildTraceValue out sigs) -> do
          out `shouldBe` mustBase "1111111111111111111111111111111a-hello"
          map renderSignature sigs `shouldBe` ["cache.cachix.org-1:" <> sigB64]

    it "round-trips a registered build trace and signatures through Nix libstore" $ do
      CNix.init
      enableBuildTraceFeature
      withSystemTempDirectory "cachix-bt-store" $ \dir ->
        Store.withStoreFromURI (toS dir) $ \store -> do
          let drvBase = mustDrv "0000000000000000000000000000009a-ca-hello.drv"
              missingDrv = mustDrv "0000000000000000000000000000009b-absent.drv"
              outName = mustOut "out"
              sigB64 = decodeUtf8With lenientDecode (B64.encode (BS.replicate 64 2))
              sigText = "test.cachix.org-1:" <> sigB64
          outBase <- registerTestBuildTrace store drvBase outName sigText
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

  describe "placeholders and in-memory resolution" $ do
    it "generates 53-char Nix downstream and computed placeholders starting with '/'" $ do
      let drv = mustDrv "00000000000000000000000000000001-dep.drv"
          outName = mustOut "out"
          ph = downstreamPlaceholder drv outName
          cph = computedPlaceholder ph outName
      T.take 1 ph `shouldBe` "/"
      T.length ph `shouldBe` 53
      T.take 1 cph `shouldBe` "/"
      T.length cph `shouldBe` 53
      cph `shouldNotBe` ph

    it "resolves a floating-CA derivation by substituting upstream placeholders" $ do
      let depDrv = mustDrv "00000000000000000000000000000001-dep.drv"
          appDrv = mustDrv "00000000000000000000000000000002-app.drv"
          outName = mustOut "out"
          ph = downstreamPlaceholder depDrv outName
          depOutPath = "/nix/store/11111111111111111111111111111111-dep"
          parsed =
            ParsedDrv
              { drvOutputs = Map.singleton outName (DrvOutCAFloating "r:sha256"),
                drvInputDrvs = Map.singleton ("/nix/store/" <> toS (renderDerivationBasename depDrv)) (InputDrvNode (Set.singleton outName) Map.empty),
                drvInputSrcs = Set.empty,
                drvPlatform = "x86_64-linux",
                drvBuilder = "/bin/sh",
                drvArgs = ["-c", encodeUtf8 ("cat " <> ph)],
                drvEnv = Map.fromList [("dep", encodeUtf8 ph), ("name", "app"), ("out", "")]
              }
      case resolveDerivationInMemory "/nix/store" appDrv parsed (Map.singleton ph depOutPath) (Set.singleton (toS depOutPath)) of
        Left err -> expectationFailure (toS err)
        Right (resolvedDrv, detOuts) -> do
          resolvedDrv `shouldNotBe` appDrv
          detOuts `shouldBe` Map.empty
          resolveDerivationInMemory "/nix/store" appDrv parsed (Map.singleton ph depOutPath) (Set.singleton (toS depOutPath))
            `shouldBe` Right (resolvedDrv, Map.empty)

  describe "resolveGraphPure" $ do
    it "resolves a CA chain A -> B -> C with 1-hop dependencies" $ do
      let outName = mustOut "out"
          drvA = mustDrv "0000000000000000000000000000001a-liba.drv"
          drvB = mustDrv "0000000000000000000000000000001b-libb.drv"
          drvC = mustDrv "0000000000000000000000000000001c-appc.drv"
          outA = mustBase "1111111111111111111111111111111a-liba"
          outB = mustBase "1111111111111111111111111111111b-libb"
          outC = mustBase "1111111111111111111111111111111c-appc"
          parsedA = caDrv "liba" []
          parsedB = caDrv "libb" [drvA]
          parsedC = caDrv "appc" [drvB]
          (resA, _) = mustRight $ resolveDerivationInMemory "/nix/store" drvA parsedA Map.empty Set.empty
          phA = downstreamPlaceholder drvA outName
          fullOutA = "/nix/store/" <> renderBasename outA
          (resB, _) = mustRight $ resolveDerivationInMemory "/nix/store" drvB parsedB (Map.singleton phA fullOutA) (Set.singleton (toS fullOutA))
          phB = downstreamPlaceholder drvB outName
          fullOutB = "/nix/store/" <> renderBasename outB
          (resC, _) = mustRight $ resolveDerivationInMemory "/nix/store" drvC parsedC (Map.singleton phB fullOutB) (Set.singleton (toS fullOutB))
          keyA = TraceKey resA outName
          keyB = TraceKey resB outName
          keyC = TraceKey resC outName
          drvs =
            Map.fromList
              [ ("/nix/store/" <> toS (renderDerivationBasename drvA), parsedA),
                ("/nix/store/" <> toS (renderDerivationBasename drvB), parsedB),
                ("/nix/store/" <> toS (renderDerivationBasename drvC), parsedC)
              ]
          traces =
            Map.fromList
              [ (keyA, mkTrace resA outName outA),
                (keyB, mkTrace resB outName outB),
                (keyC, mkTrace resC outName outC)
              ]
          chain = resolveGraphPure "/nix/store" (lookupDrv drvs) traces ["/nix/store/" <> toS (renderDerivationBasename drvC)]
      rcWarnings chain `shouldBe` []
      Map.keysSet (rcTraces chain) `shouldBe` Set.fromList [keyA, keyB, keyC]
      rcRootKeys chain `shouldBe` [keyC]
      rcOutputPaths chain `shouldBe` ["/nix/store/" <> toS (renderBasename outC)]
      Map.lookup (SourceTrace resC outName) (rcDependencies chain) `shouldBe` Just (Set.singleton keyB)
      Map.lookup (SourceTrace resB outName) (rcDependencies chain) `shouldBe` Just (Set.singleton keyA)
      Map.lookup (SourceTrace resA outName) (rcDependencies chain) `shouldBe` Nothing

    it "collapses an intermediate IA bridge (CA -> IA -> CA) into a direct edge" $ do
      let outName = mustOut "out"
          drvA = mustDrv "0000000000000000000000000000002a-ca-a.drv"
          drvMid = mustDrv "0000000000000000000000000000002b-ia-mid.drv"
          drvTop = mustDrv "0000000000000000000000000000002c-ca-top.drv"
          outA = mustBase "2222222222222222222222222222222a-ca-a"
          outTop = mustBase "2222222222222222222222222222222c-ca-top"
          parsedA = caDrv "ca-a" []
          parsedMid = deferredIaDrv "ia-mid" [drvA]
          parsedTop = caDrv "ca-top" [drvMid]
          (resA, _) = mustRight $ resolveDerivationInMemory "/nix/store" drvA parsedA Map.empty Set.empty
          phA = downstreamPlaceholder drvA outName
          fullOutA = "/nix/store/" <> renderBasename outA
          (_resMid, detMid) = mustRight $ resolveDerivationInMemory "/nix/store" drvMid parsedMid (Map.singleton phA fullOutA) (Set.singleton (toS fullOutA))
          midOutBase = mustJust $ Map.lookup outName detMid
          phMid = downstreamPlaceholder drvMid outName
          fullOutMid = "/nix/store/" <> renderBasename midOutBase
          (resTop, _) = mustRight $ resolveDerivationInMemory "/nix/store" drvTop parsedTop (Map.singleton phMid fullOutMid) (Set.singleton (toS fullOutMid))
          keyA = TraceKey resA outName
          keyTop = TraceKey resTop outName
          drvs =
            Map.fromList
              [ ("/nix/store/" <> toS (renderDerivationBasename drvA), parsedA),
                ("/nix/store/" <> toS (renderDerivationBasename drvMid), parsedMid),
                ("/nix/store/" <> toS (renderDerivationBasename drvTop), parsedTop)
              ]
          traces =
            Map.fromList
              [ (keyA, mkTrace resA outName outA),
                (keyTop, mkTrace resTop outName outTop)
              ]
          chain = resolveGraphPure "/nix/store" (lookupDrv drvs) traces ["/nix/store/" <> toS (renderDerivationBasename drvTop)]
      rcWarnings chain `shouldBe` []
      Map.keysSet (rcTraces chain) `shouldBe` Set.fromList [keyA, keyTop]
      Map.lookup (SourceTrace resTop outName) (rcDependencies chain) `shouldBe` Just (Set.singleton keyA)

    it "collapses a multi-dependency intermediate IA bridge directly into its CA consumers" $ do
      let outName = mustOut "out"
          caDrvs =
            [ mustDrv (T.justifyRight 32 '0' (T.pack (show (40 + i))) <> "-ca-" <> T.pack (show i) <> ".drv")
            | i <- [1 .. 4 :: Int]
            ]
          caOuts =
            [ mustBase (T.justifyRight 32 '4' (T.pack (show (40 + i))) <> "-ca-" <> T.pack (show i))
            | i <- [1 .. 4 :: Int]
            ]
          drvHub = mustDrv "0000000000000000000000000000004a-ia-hub.drv"
          drvTop1 = mustDrv "0000000000000000000000000000004b-ca-top1.drv"
          drvTop2 = mustDrv "0000000000000000000000000000004c-ca-top2.drv"
          outTop1 = mustBase "4444444444444444444444444444444b-ca-top1"
          outTop2 = mustBase "4444444444444444444444444444444c-ca-top2"
          parsedCas = [caDrv ("ca-" <> T.pack (show i)) [] | i <- [1 .. 4 :: Int]]
          parsedHub = deferredIaDrv "ia-hub" caDrvs
          parsedTop1 = caDrv "ca-top1" [drvHub]
          parsedTop2 = caDrv "ca-top2" [drvHub]
          resCas =
            [ fst . mustRight $ resolveDerivationInMemory "/nix/store" d p Map.empty Set.empty
            | (d, p) <- zip caDrvs parsedCas
            ]
          caPhs =
            Map.fromList
              [ (downstreamPlaceholder d outName, "/nix/store/" <> renderBasename o)
              | (d, o) <- zip caDrvs caOuts
              ]
          caSrcs = Set.fromList ["/nix/store/" <> toS (renderBasename o) | o <- caOuts]
          (_resHub, detHub) = mustRight $ resolveDerivationInMemory "/nix/store" drvHub parsedHub caPhs caSrcs
          hubOutBase = mustJust $ Map.lookup outName detHub
          phHub = downstreamPlaceholder drvHub outName
          fullOutHub = "/nix/store/" <> renderBasename hubOutBase
          (resTop1, _) = mustRight $ resolveDerivationInMemory "/nix/store" drvTop1 parsedTop1 (Map.singleton phHub fullOutHub) (Set.singleton (toS fullOutHub))
          (resTop2, _) = mustRight $ resolveDerivationInMemory "/nix/store" drvTop2 parsedTop2 (Map.singleton phHub fullOutHub) (Set.singleton (toS fullOutHub))
          caKeys = [TraceKey r outName | r <- resCas]
          drvs =
            Map.fromList $
              [("/nix/store/" <> toS (renderDerivationBasename d), p) | (d, p) <- zip caDrvs parsedCas]
                <> [ ("/nix/store/" <> toS (renderDerivationBasename drvHub), parsedHub),
                     ("/nix/store/" <> toS (renderDerivationBasename drvTop1), parsedTop1),
                     ("/nix/store/" <> toS (renderDerivationBasename drvTop2), parsedTop2)
                   ]
          traces =
            Map.fromList $
              [(TraceKey r outName, mkTrace r outName o) | (r, o) <- zip resCas caOuts]
                <> [ (TraceKey resTop1 outName, mkTrace resTop1 outName outTop1),
                     (TraceKey resTop2 outName, mkTrace resTop2 outName outTop2)
                   ]
          chain =
            resolveGraphPure
              "/nix/store"
              (lookupDrv drvs)
              traces
              [ "/nix/store/" <> toS (renderDerivationBasename drvTop1),
                "/nix/store/" <> toS (renderDerivationBasename drvTop2)
              ]
      rcWarnings chain `shouldBe` []
      Map.lookup (SourceTrace resTop1 outName) (rcDependencies chain) `shouldBe` Just (Set.fromList caKeys)
      Map.lookup (SourceTrace resTop2 outName) (rcDependencies chain) `shouldBe` Just (Set.fromList caKeys)

    it "resolves nested dynamic derivations (depth 2) on demand" $ do
      let outName = mustOut "out"
          drvProd1 = mustDrv "0000000000000000000000000000005a-prod1.drv"
          dynDrv1Base = mustBase "5555555555555555555555555555555a-dyn1.drv"
          dynDrv1 = mustDrv "5555555555555555555555555555555a-dyn1.drv"
          dynDrv2Base = mustBase "5555555555555555555555555555555b-dyn2.drv"
          dynDrv2 = mustDrv "5555555555555555555555555555555b-dyn2.drv"
          outDyn2 = mustBase "5555555555555555555555555555555c-dyn2-out"
          drvConsumer = mustDrv "0000000000000000000000000000005d-consumer.drv"
          outConsumer = mustBase "5555555555555555555555555555555d-consumer"
          parsedProd1 = caDrv "prod1" []
          parsedDyn1 = caDrv "dyn1" []
          parsedDyn2 = caDrv "dyn2" []
          (resProd1, _) = mustRight $ resolveDerivationInMemory "/nix/store" drvProd1 parsedProd1 Map.empty Set.empty
          (resDyn1, _) = mustRight $ resolveDerivationInMemory "/nix/store" dynDrv1 parsedDyn1 Map.empty Set.empty
          (resDyn2, _) = mustRight $ resolveDerivationInMemory "/nix/store" dynDrv2 parsedDyn2 Map.empty Set.empty
          ph1 = downstreamPlaceholder drvProd1 outName
          ph2 = computedPlaceholder ph1 outName
          ph3 = computedPlaceholder ph2 outName
          parsedConsumer =
            ParsedDrv
              { drvOutputs = Map.singleton outName (DrvOutCAFloating "r:sha256"),
                drvInputDrvs =
                  Map.singleton
                    ("/nix/store/" <> toS (renderDerivationBasename drvProd1))
                    ( InputDrvNode
                        Set.empty
                        ( Map.singleton
                            outName
                            ( InputDrvNode
                                Set.empty
                                (Map.singleton outName (InputDrvNode (Set.singleton outName) Map.empty))
                            )
                        )
                    ),
                drvInputSrcs = Set.empty,
                drvPlatform = "x86_64-linux",
                drvBuilder = "/bin/sh",
                drvArgs = [],
                drvEnv = Map.fromList [("name", "consumer"), ("out", ""), ("dyn", encodeUtf8 ph3)]
              }
          fullOutDyn2 = "/nix/store/" <> renderBasename outDyn2
          (resConsumer, _) = mustRight $ resolveDerivationInMemory "/nix/store" drvConsumer parsedConsumer (Map.singleton ph3 fullOutDyn2) (Set.singleton (toS fullOutDyn2))
          keyProd1 = TraceKey resProd1 outName
          keyDyn1 = TraceKey resDyn1 outName
          keyDyn2 = TraceKey resDyn2 outName
          keyConsumer = TraceKey resConsumer outName
          drvs =
            Map.fromList
              [ ("/nix/store/" <> toS (renderDerivationBasename drvProd1), parsedProd1),
                ("/nix/store/" <> toS (renderDerivationBasename dynDrv1), parsedDyn1),
                ("/nix/store/" <> toS (renderDerivationBasename dynDrv2), parsedDyn2),
                ("/nix/store/" <> toS (renderDerivationBasename drvConsumer), parsedConsumer)
              ]
          traces =
            Map.fromList
              [ (keyProd1, mkTrace resProd1 outName dynDrv1Base),
                (keyDyn1, mkTrace resDyn1 outName dynDrv2Base),
                (keyDyn2, mkTrace resDyn2 outName outDyn2),
                (keyConsumer, mkTrace resConsumer outName outConsumer)
              ]
          chain = resolveGraphPure "/nix/store" (lookupDrv drvs) traces ["/nix/store/" <> toS (renderDerivationBasename drvConsumer)]
      rcWarnings chain `shouldBe` []
      Map.keysSet (rcTraces chain) `shouldBe` Set.fromList [keyProd1, keyDyn1, keyDyn2, keyConsumer]
      Map.lookup (SourceTrace resDyn2 outName) (rcDependencies chain) `shouldBe` Just (Set.fromList [keyProd1, keyDyn1])
      Map.lookup (SourceTrace resConsumer outName) (rcDependencies chain) `shouldBe` Just (Set.fromList [keyProd1, keyDyn1, keyDyn2])

    it "emits output dependencies for a top-level deferred-IA output depending on CA traces" $ do
      let outName = mustOut "out"
          drvA = mustDrv "0000000000000000000000000000003a-ca-dep.drv"
          drvRoot = mustDrv "0000000000000000000000000000003b-ia-root.drv"
          outA = mustBase "3333333333333333333333333333333a-ca-dep"
          parsedA = caDrv "ca-dep" []
          parsedRoot = deferredIaDrv "ia-root" [drvA]
          (resA, _) = mustRight $ resolveDerivationInMemory "/nix/store" drvA parsedA Map.empty Set.empty
          phA = downstreamPlaceholder drvA outName
          fullOutA = "/nix/store/" <> renderBasename outA
          (_resRoot, detRoot) = mustRight $ resolveDerivationInMemory "/nix/store" drvRoot parsedRoot (Map.singleton phA fullOutA) (Set.singleton (toS fullOutA))
          rootOutBase = mustJust $ Map.lookup outName detRoot
          keyA = TraceKey resA outName
          drvs =
            Map.fromList
              [ ("/nix/store/" <> toS (renderDerivationBasename drvA), parsedA),
                ("/nix/store/" <> toS (renderDerivationBasename drvRoot), parsedRoot)
              ]
          traces = Map.singleton keyA (mkTrace resA outName outA)
          chain = resolveGraphPure "/nix/store" (lookupDrv drvs) traces ["/nix/store/" <> toS (renderDerivationBasename drvRoot)]
      rcWarnings chain `shouldBe` []
      Map.keysSet (rcTraces chain) `shouldBe` Set.singleton keyA
      Map.lookup (SourceOutput rootOutBase) (rcDependencies chain) `shouldBe` Just (Set.singleton keyA)

  describe "Client batching and key resolution" $ do
    it "splits oversized single-source dependency entries across chunks" $ do
      let outName = mustOut "out"
          parent = SourceTrace (mustDrv "00000000000000000000000000000099-parent.drv") outName
          deps =
            [ TraceKey (mustDrv (T.justifyRight 32 '0' (T.pack (show i)) <> "-dep.drv")) outName
            | i <- [1 .. 5 :: Int]
            ]
          chunks = splitDependencies 2 [DependencyEntry parent (DependencyTargets (Just deps))]
      map (sum . map (\DependencyEntry {dependsOn = DependencyTargets {traces = ts}} -> length (fromMaybe [] ts))) chunks
        `shouldBe` [2, 2, 1]

    it "orders trace batches before dependency batches when splitting across multiple requests" $ do
      let outName = mustOut "out"
          mkT i =
            let drv = mustDrv (T.justifyRight 32 '0' (T.pack (show i)) <> "-t.drv")
                out = mustBase (T.justifyRight 32 '1' (T.pack (show i)) <> "-t")
             in Trace (TraceKey drv outName) (TraceValue out [])
          traces = map mkT [1 .. 300 :: Int]
          dep = DependencyEntry (SourceTrace (mustDrv "00000000000000000000000000000002-t.drv") outName) (DependencyTargets (Just [TraceKey (mustDrv "00000000000000000000000000000001-t.drv") outName]))
          outDep = DependencyEntry (SourceOutput (mustBase "11111111111111111111111111111111-root")) (DependencyTargets (Just [TraceKey (mustDrv "00000000000000000000000000000001-t.drv") outName]))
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
      classifyBuildTraceOutcome tk (OutcomeRejected (Known (KeyConflict existingOut) :| [])) `shouldBe` ([], [])
      classifyBuildTraceOutcome tk (OutcomeRejected (Known (DerivationConflict drv) :| [])) `shouldBe` ([], [])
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

    it "parses floating-CA .drv.<output> lock paths in WatchStore" $ do
      let drv = mustDrv "8zk88lsf5n8mwgz74s52dw7g8zlcx0cq-cachix-test-watchstore-pkg.drv"
      parseCaLockPath "/nix/store/8zk88lsf5n8mwgz74s52dw7g8zlcx0cq-cachix-test-watchstore-pkg.drv.out"
        `shouldBe` Just (drv, mustOut "out")
      parseCaLockPath "/nix/store/8zk88lsf5n8mwgz74s52dw7g8zlcx0cq-cachix-test-watchstore-pkg.drv.dev"
        `shouldBe` Just (drv, mustOut "dev")
      parseCaLockPath "/nix/store/8zk88lsf5n8mwgz74s52dw7g8zlcx0cq-cachix-test-watchstore-pkg.drv"
        `shouldBe` Nothing
      parseCaLockPath "/nix/store/ysyd7q9hcinj1vwmyijpplfnzvwc7ra7-cachix-test-watchstore-input"
        `shouldBe` Nothing

-- * Helpers

mustRight :: Either Text a -> a
mustRight = either panic identity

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

lookupDrv :: Map FilePath ParsedDrv -> FilePath -> Either Text ParsedDrv
lookupDrv m p = maybe (Left ("missing drv " <> toS p)) Right (Map.lookup p m)

caDrv :: Text -> [DerivationBasename] -> ParsedDrv
caDrv name deps =
  let outName = mustOut "out"
      inputMap =
        Map.fromList
          [ ("/nix/store/" <> toS (renderDerivationBasename d), InputDrvNode (Set.singleton outName) Map.empty)
          | d <- deps
          ]
      depEnv =
        Map.fromList
          [ (encodeUtf8 ("dep" <> T.pack (show i)), encodeUtf8 (downstreamPlaceholder d outName))
          | (i, d) <- zip [0 :: Int ..] deps
          ]
   in ParsedDrv
        { drvOutputs = Map.singleton outName (DrvOutCAFloating "r:sha256"),
          drvInputDrvs = inputMap,
          drvInputSrcs = Set.empty,
          drvPlatform = "x86_64-linux",
          drvBuilder = "/bin/sh",
          drvArgs = [],
          drvEnv = Map.fromList [("name", encodeUtf8 name), ("out", "")] <> depEnv
        }

deferredIaDrv :: Text -> [DerivationBasename] -> ParsedDrv
deferredIaDrv name deps =
  let base = caDrv name deps
      outName = mustOut "out"
   in base {drvOutputs = Map.singleton outName DrvOutDeferred}
