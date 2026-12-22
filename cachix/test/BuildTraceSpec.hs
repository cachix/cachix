module BuildTraceSpec (spec) where

import Cachix.API.V3.BuildTraces (DependencyEntry (..), DependencySource (..), DependencyTarget (..), DependencyTargets (..), Trace (..), TraceKey (..), TraceValue (..))
import Cachix.Client.BuildTrace
  ( DrvOutput (..),
    InputDrvNode (..),
    ParsedDrv (..),
    ResolvedChain (..),
    computedPlaceholder,
    downstreamPlaceholder,
    iaHubMinDeps,
    parseATermDrv,
    parseATermDrvBytes,
    planPublishBatches,
    renderATermDrv,
    renderATermDrvBytes,
    resolveDerivationInMemory,
    resolveGraphPure,
    resolveSigningKeyName,
    splitDependencies,
  )
import Cachix.Client.CNix (parseRealisationPayload)
import Cachix.Client.Secrets (SigningKey (..))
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
  )
import Crypto.Sign.Ed25519 (PublicKey (..), SecretKey (..), toPublicKey)
import Data.ByteString qualified as BS
import Data.ByteString.Base64 qualified as B64
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Protolude hiding (toS)
import Protolude.Conv (toS)
import Test.Hspec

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

  describe "CNix realisation payload parsing" $ do
    it "parses outPath and signatures returned from C++ queryBuildTrace" $ do
      let sigB64 = decodeUtf8With lenientDecode (B64.encode (BS.replicate 64 1))
          payload = "1111111111111111111111111111111a-hello\ncache.cachix.org-1:" <> sigB64
      case parseRealisationPayload payload of
        Nothing -> expectationFailure "expected Just BuildTraceValue"
        Just (BuildTraceValue out sigs) -> do
          out `shouldBe` mustBase "1111111111111111111111111111111a-hello"
          map renderSignature sigs `shouldBe` ["cache.cachix.org-1:" <> sigB64]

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
      Map.lookup (SourceTrace resC outName) (rcDependencies chain) `shouldBe` Just (Set.singleton (TargetTrace keyB))
      Map.lookup (SourceTrace resB outName) (rcDependencies chain) `shouldBe` Just (Set.singleton (TargetTrace keyA))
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
      Map.lookup (SourceTrace resTop outName) (rcDependencies chain) `shouldBe` Just (Set.singleton (TargetTrace keyA))

    it "factors an intermediate IA hub with >= iaHubMinDeps CA deps into a derivation node" $ do
      let outName = mustOut "out"
          caDrvs =
            [ mustDrv (T.justifyRight 32 '0' (T.pack (show (40 + i))) <> "-ca-" <> T.pack (show i) <> ".drv")
            | i <- [1 .. iaHubMinDeps]
            ]
          caOuts =
            [ mustBase (T.justifyRight 32 '4' (T.pack (show (40 + i))) <> "-ca-" <> T.pack (show i))
            | i <- [1 .. iaHubMinDeps]
            ]
          drvHub = mustDrv "0000000000000000000000000000004a-ia-hub.drv"
          drvTop1 = mustDrv "0000000000000000000000000000004b-ca-top1.drv"
          drvTop2 = mustDrv "0000000000000000000000000000004c-ca-top2.drv"
          outTop1 = mustBase "4444444444444444444444444444444b-ca-top1"
          outTop2 = mustBase "4444444444444444444444444444444c-ca-top2"
          parsedCas = [caDrv ("ca-" <> T.pack (show i)) [] | i <- [1 .. iaHubMinDeps]]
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
          (resHub, detHub) = mustRight $ resolveDerivationInMemory "/nix/store" drvHub parsedHub caPhs caSrcs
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
      Map.lookup (SourceTrace resTop1 outName) (rcDependencies chain) `shouldBe` Just (Set.singleton (TargetDerivation resHub))
      Map.lookup (SourceTrace resTop2 outName) (rcDependencies chain) `shouldBe` Just (Set.singleton (TargetDerivation resHub))
      Map.lookup (SourceDerivation resHub) (rcDependencies chain) `shouldBe` Just (Set.fromList (map TargetTrace caKeys))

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
      Map.lookup (SourceTrace resDyn2 outName) (rcDependencies chain) `shouldBe` Just (Set.fromList [TargetTrace keyProd1, TargetTrace keyDyn1])
      Map.lookup (SourceTrace resConsumer outName) (rcDependencies chain) `shouldBe` Just (Set.fromList [TargetTrace keyProd1, TargetTrace keyDyn1, TargetTrace keyDyn2])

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
      Map.lookup (SourceOutput rootOutBase) (rcDependencies chain) `shouldBe` Just (Set.singleton (TargetTrace keyA))

  describe "Client batching and key resolution" $ do
    it "splits oversized single-source dependency entries across chunks" $ do
      let outName = mustOut "out"
          parent = SourceTrace (mustDrv "00000000000000000000000000000099-parent.drv") outName
          deps =
            [ TraceKey (mustDrv (T.justifyRight 32 '0' (T.pack (show i)) <> "-dep.drv")) outName
            | i <- [1 .. 5 :: Int]
            ]
          chunks = splitDependencies 2 [DependencyEntry parent (DependencyTargets (Just deps) Nothing)]
      map (sum . map (\DependencyEntry {dependsOn = DependencyTargets {traces = ts, derivations = ds}} -> length (fromMaybe [] ts) + length (fromMaybe [] ds))) chunks
        `shouldBe` [2, 2, 1]

    it "orders trace batches before dependency batches when splitting across multiple requests" $ do
      let outName = mustOut "out"
          mkT i =
            let drv = mustDrv (T.justifyRight 32 '0' (T.pack (show i)) <> "-t.drv")
                out = mustBase (T.justifyRight 32 '1' (T.pack (show i)) <> "-t")
             in Trace (TraceKey drv outName) (TraceValue out [])
          traces = map mkT [1 .. 300 :: Int]
          dep = DependencyEntry (SourceTrace (mustDrv "00000000000000000000000000000002-t.drv") outName) (DependencyTargets (Just [TraceKey (mustDrv "00000000000000000000000000000001-t.drv") outName]) Nothing)
          outDep = DependencyEntry (SourceOutput (mustBase "11111111111111111111111111111111-root")) (DependencyTargets (Just [TraceKey (mustDrv "00000000000000000000000000000001-t.drv") outName]) Nothing)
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
