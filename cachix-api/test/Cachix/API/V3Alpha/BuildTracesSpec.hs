{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE TypeApplications #-}

module Cachix.API.V3Alpha.BuildTracesSpec where

import Cachix.API.V3.Response
import Cachix.API.V3Alpha.BuildTraces
import qualified Cachix.Nix.Signature as Signature
import qualified Cachix.Nix.StorePath as StorePath
import Data.Aeson (Value (..), eitherDecode, encode)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BSL
import qualified Data.Map.Strict as Map
import Numeric.Natural (Natural)
import Protolude hiding (Location, trace)
import Test.Hspec

spec :: Spec
spec = do
  -- The value of a build trace has the fields of the build-trace-entry-v3 JSON
  -- schema of Nix, in snake case. Nix requires both fields.
  describe "PublishRequest" $ do
    let request :: BSL.ByteString -> BSL.ByteString
        request traceValue = "{\"build_traces\":[{\"key\":{\"drv_basename\":\"g1w7hy3qg1w7hy3qg1w7hy3qg1w7hy3q-bar.drv\",\"output_name\":\"out\"},\"value\":" <> traceValue <> "}]}"
        decodeRequest = eitherDecode @PublishRequest

    it "defaults omitted signatures to an empty list" $
      (maybe [] (map (signaturesOf . (\Trace {value} -> value))) . (\PublishRequest {buildTraces} -> buildTraces) <$> decodeRequest (request "{\"out_basename\":\"g1w7hy3qg1w7hy3qg1w7hy3qg1w7hy3q-foo\"}"))
        `shouldBe` Right [[]]

    it "accepts an empty list of signatures" $
      (maybe [] (map (signaturesOf . (\Trace {value} -> value))) . (\PublishRequest {buildTraces} -> buildTraces) <$> decodeRequest (request "{\"out_basename\":\"g1w7hy3qg1w7hy3qg1w7hy3qg1w7hy3q-foo\",\"signatures\":[]}"))
        `shouldBe` Right [[]]

    it "allows omitting build_traces for dependency-only requests" $
      (decodeRequest "{\"dependencies\":[]}" <&> (\PublishRequest {buildTraces, dependencies} -> (buildTraces, dependencies)))
        `shouldBe` Right (Nothing, Just [])

  describe "DependencyTargets" $ do
    it "normalizes a missing traces field to an empty list" $ do
      eitherDecode @DependencyTargets "{}" `shouldBe` Right (DependencyTargets [])
      eitherDecode @DependencyTargets "{\"traces\":[]}" `shouldBe` Right (DependencyTargets [])
      encode (DependencyTargets []) `shouldBe` "{\"traces\":[]}"
      dependencyTargetKeys (DependencyTargets []) `shouldBe` []

  describe "BuildTraceBatch" $ do
    let sample output out = Trace <$> (TraceKey <$> StorePath.parseDerivationBasename "g1w7hy3qg1w7hy3qg1w7hy3qg1w7hy3q-bar.drv" <*> StorePath.parseOutputName output) <*> (TraceValue <$> StorePath.parseBasename ("g1w7hy3qg1w7hy3qg1w7hy3qg1w7hy3q-" <> out) <*> pure [])
        samples = mapMaybe (uncurry sample)
        signedBy name (Trace key (TraceValue out _)) = Trace key (TraceValue out (maybeToList (TraceSignature <$> Signature.parseKeyName name <*> Signature.makeSignatureBytes (BS.replicate 64 0))))
        size = fmap (length . buildTraceBatchEntries) . makeBuildTraceBatch

    it "rejects a key with two outputs and names the key" $
      first (fmap renderBatchError) (makeBuildTraceBatch (samples [("out", "a"), ("out", "b")]))
        `shouldBe` Left (pure "Build trace g1w7hy3qg1w7hy3qg1w7hy3qg1w7hy3q-bar.drv^out has two different output paths in the request")

    it "renders a trace key in Nix syntax" $
      for_ (samples [("out", "a")]) $ \(Trace key _) ->
        renderTraceKey key `shouldBe` "g1w7hy3qg1w7hy3qg1w7hy3qg1w7hy3q-bar.drv^out"

    it "joins the signatures of equal traces" $ do
      let batch = makeBuildTraceBatch [signedBy name trace | name <- ["b", "a", "b"], trace <- samples [("out", "a")]]
      (map (map (\(TraceSignature name _) -> Signature.renderKeyName name) . signaturesOf . (\(Trace _ traceValue) -> traceValue)) . buildTraceBatchEntries <$> batch) `shouldBe` Right [["a", "b"]]

    it "enforces the limits" $ do
      let keys count = samples [("out" <> show n, "a") | n <- [1 .. count :: Natural]]
          signed count = [signedBy (show n) trace | n <- [1 .. count :: Natural], trace <- samples [("out", "a")]]
      size (keys maxBuildTracesPerBatch) `shouldBe` Right (fromIntegral maxBuildTracesPerBatch)
      size (keys (maxBuildTracesPerBatch + 1)) `shouldSatisfy` isLeft
      size (signed maxSignaturesPerBuildTrace) `shouldBe` Right 1
      size (signed (maxSignaturesPerBuildTrace + 1)) `shouldSatisfy` isLeft

    it "omits the default conflict policy from requests" $ do
      defaultOnConflict `shouldBe` Reject
      onConflictToOptional Reject `shouldBe` Nothing
      onConflictToOptional Replace `shouldBe` Just Replace

    it "encodes the v3 request body in snake case" $
      (encode <$> makeBuildTraceBatch (samples [("out", "a")]))
        `shouldBe` Right "{\"build_traces\":[{\"key\":{\"drv_basename\":\"g1w7hy3qg1w7hy3qg1w7hy3qg1w7hy3q-bar.drv\",\"output_name\":\"out\"},\"value\":{\"out_basename\":\"g1w7hy3qg1w7hy3qg1w7hy3qg1w7hy3q-a\",\"signatures\":[]}}]}"

    it "encodes a signature with its key name" $
      (encode <$> makeBuildTraceBatch [signedBy "cache-1" trace | trace <- samples [("out", "a")]])
        `shouldBe` Right ("{\"build_traces\":[{\"key\":{\"drv_basename\":\"g1w7hy3qg1w7hy3qg1w7hy3qg1w7hy3q-bar.drv\",\"output_name\":\"out\"},\"value\":{\"out_basename\":\"g1w7hy3qg1w7hy3qg1w7hy3qg1w7hy3q-a\",\"signatures\":[{\"key_name\":\"cache-1\",\"sig\":\"" <> BSL.replicate 86 65 <> "==\"}]}}]}")

    it "validates and encodes trace and output dependencies" $ do
      let drvA = fromMaybe (panic "bad drvA") $ StorePath.parseDerivationBasename "00000000000000000000000000000001-a.drv"
          drvB = fromMaybe (panic "bad drvB") $ StorePath.parseDerivationBasename "00000000000000000000000000000002-b.drv"
          outName = fromMaybe (panic "bad out") $ StorePath.parseOutputName "out"
          keyA = TraceKey drvA outName
          keyB = TraceKey drvB outName
          outI = fromMaybe (panic "bad outI") $ StorePath.parseBasename "00000000000000000000000000000003-ia-app"
          srcA = SourceTrace drvA outName
          srcB = SourceTrace drvB outName
          srcI = SourceOutput outI
          entryB = DependencyEntry srcB (DependencyTargets [keyA])
          entryI = DependencyEntry srcI (DependencyTargets [keyB])
      -- Valid DAG edges for trace and output sources
      case makeBuildTraceBatchWithDeps [] [entryB, entryI] of
        Left errs -> expectationFailure (show errs)
        Right batch -> do
          buildTraceBatchDependencies batch `shouldBe` [entryB, entryI]
          (eitherDecode @PublishRequest (encode batch) <&> (\PublishRequest {dependencies} -> dependencies))
            `shouldBe` Right (Just [entryB, entryI])
      -- Self-loops rejected
      makeBuildTraceBatchWithDeps [] [DependencyEntry srcA (DependencyTargets [keyA])]
        `shouldBe` Left (pure (SelfDependency srcA 0 0))
      -- 2-node trace cycle rejected
      case makeBuildTraceBatchWithDeps [] [DependencyEntry srcA (DependencyTargets [keyB]), DependencyEntry srcB (DependencyTargets [keyA])] of
        Left (DependencyCycle _ :| []) -> pure ()
        other -> expectationFailure ("expected cycle error, got: " <> show other)
      -- Same drv_hash with different drv_basename suffix rejected as ConflictingDerivationPath
      let sameHash1 = fromMaybe (panic "bad") $ Trace <$> (TraceKey <$> StorePath.parseDerivationBasename "00000000000000000000000000000001-a.drv" <*> StorePath.parseOutputName "out") <*> (TraceValue <$> StorePath.parseBasename "00000000000000000000000000000001-out" <*> pure [])
          sameHash2 = fromMaybe (panic "bad") $ Trace <$> (TraceKey <$> StorePath.parseDerivationBasename "00000000000000000000000000000001-b.drv" <*> StorePath.parseOutputName "out") <*> (TraceValue <$> StorePath.parseBasename "00000000000000000000000000000001-out" <*> pure [])
      case makeBuildTraceBatch [sameHash1, sameHash2] of
        Left (ConflictingDerivationPath _ 0 1 :| []) -> pure ()
        other -> expectationFailure ("expected ConflictingDerivationPath, got: " <> show other)

    it "preserves distinct drv suffixes in dependencies while detecting self-loops and cycles by hash" $ do
      let drvA1 = fromMaybe (panic "bad drvA1") $ StorePath.parseDerivationBasename "00000000000000000000000000000001-a.drv"
          drvA2 = fromMaybe (panic "bad drvA2") $ StorePath.parseDerivationBasename "00000000000000000000000000000001-b.drv"
          drvB1 = fromMaybe (panic "bad drvB1") $ StorePath.parseDerivationBasename "00000000000000000000000000000002-a.drv"
          drvB2 = fromMaybe (panic "bad drvB2") $ StorePath.parseDerivationBasename "00000000000000000000000000000002-b.drv"
          outName = fromMaybe (panic "bad out") $ StorePath.parseOutputName "out"
          keyA1 = TraceKey drvA1 outName
          keyA2 = TraceKey drvA2 outName
          keyB1 = TraceKey drvB1 outName
          srcA1 = SourceTrace drvA1 outName
          srcB1 = SourceTrace drvB1 outName
          srcB2 = SourceTrace drvB2 outName
          -- Differing target suffixes and differing source suffixes sharing a drv_hash are preserved.
          entry1 = DependencyEntry srcB1 (DependencyTargets [keyA1, keyA2])
          entry2 = DependencyEntry srcB2 (DependencyTargets [keyA1])
      case makeBuildTraceBatchWithDeps [] [entry1, entry2] of
        Left errs -> expectationFailure (show errs)
        Right batch ->
          buildTraceBatchDependencies batch `shouldBe` [entry1, entry2]
      -- Self-loop across differing suffixes with the same drv_hash is rejected.
      makeBuildTraceBatchWithDeps [] [DependencyEntry srcA1 (DependencyTargets [keyA2])]
        `shouldBe` Left (pure (SelfDependency srcA1 0 0))
      -- Cycle across differing suffixes with the same drv_hash is rejected.
      case makeBuildTraceBatchWithDeps [] [DependencyEntry srcA1 (DependencyTargets [keyB1]), DependencyEntry srcB2 (DependencyTargets [keyA2])] of
        Left (DependencyCycle _ :| []) -> pure ()
        other -> expectationFailure ("expected cycle error, got: " <> show other)

  describe "mergeBuildTracesWithDeps" $ do
    it "returns validation errors without constructing a batch" $ do
      let drvA = fromMaybe (panic "bad drvA") $ StorePath.parseDerivationBasename "00000000000000000000000000000001-a.drv"
          outName = fromMaybe (panic "bad out") $ StorePath.parseOutputName "out"
          keyA = TraceKey drvA outName
          srcA = SourceTrace drvA outName
          deps = [DependencyEntry srcA (DependencyTargets [keyA])]
      mergeBuildTracesWithDeps Reject [] deps
        `shouldBe` Left (SelfDependency {sourceKey = srcA, entryIndex = 0, targetIndex = 0} :| [])

  describe "MissingTracesBatch" $ do
    it "deduplicates keys and enforces the limit" $ do
      let keyA = fromMaybe (panic "bad keyA") $ TraceKey <$> StorePath.parseDerivationBasename "00000000000000000000000000000001-a.drv" <*> StorePath.parseOutputName "out"
      (missingTracesBatchKeys <$> makeMissingTracesBatch [keyA, keyA]) `shouldBe` Right [keyA]
      let manyKeys n =
            catMaybes
              [ TraceKey <$> StorePath.parseDerivationBasename "g1w7hy3qg1w7hy3qg1w7hy3qg1w7hy3q-bar.drv" <*> StorePath.parseOutputName ("out" <> show i)
              | i <- [1 .. n :: Natural]
              ]
      (length . missingTracesBatchKeys <$> makeMissingTracesBatch (manyKeys maxMissingKeysPerBatch)) `shouldBe` Right (fromIntegral maxMissingKeysPerBatch)
      makeMissingTracesBatch (manyKeys (maxMissingKeysPerBatch + 1)) `shouldSatisfy` isLeft

  describe "BuildTraceResults" $ do
    let decodeResults :: BSL.ByteString -> Either [Char] BuildTraceResults
        decodeResults = eitherDecode
        keyJson output = "\"key\":{\"drv_basename\":\"g1w7hy3qg1w7hy3qg1w7hy3qg1w7hy3q-bar.drv\",\"output_name\":\"" <> output <> "\"}"
        withOutcome output outcome = "{" <> keyJson output <> ",\"outcome\":\"" <> outcome <> "\"}"
        stored output = withOutcome output "stored"
        rejected errors = "{" <> keyJson "out" <> ",\"outcome\":\"rejected\",\"errors\":[" <> BSL.intercalate "," errors <> "]}"
        failure code fields = "{\"code\":\"" <> code <> "\",\"message\":\"Text.\"" <> fields <> "}"
        response results = "{\"results\":[" <> BSL.intercalate "," results <> "]}"
        batchOf outputs = makeBuildTraceBatch $ catMaybes [Trace <$> (TraceKey <$> StorePath.parseDerivationBasename "g1w7hy3qg1w7hy3qg1w7hy3qg1w7hy3q-bar.drv" <*> StorePath.parseOutputName output) <*> (TraceValue <$> StorePath.parseBasename "g1w7hy3qg1w7hy3qg1w7hy3qg1w7hy3q-foo" <*> pure []) | output <- outputs]
        outcomes outputs json = do
          batch <- first (\(problem :| _) -> renderBatchError problem) (batchOf outputs)
          results <- first toS (decodeResults json)
          first (\(mismatch :| _) -> renderResultsMismatch mismatch) (Map.elems <$> matchBuildTraceResults batch results)

    it "decodes and encodes each outcome" $ do
      let conflictField = ",\"existing_out_basename\":\"g1w7hy3qg1w7hy3qg1w7hy3qg1w7hy3q-foo\""
          conflict = maybeToList ((\existing -> KeyConflict {existingOutBasename = existing}) <$> StorePath.parseBasename "g1w7hy3qg1w7hy3qg1w7hy3qg1w7hy3q-foo")
          roundTrips json expected = do
            outcomes ["out"] json `shouldBe` Right expected
            (decodeResults . encode =<< decodeResults json) `shouldBe` decodeResults json
      response [stored "out"] `roundTrips` [OutcomeStored]
      response [withOutcome "out" "deferred"] `roundTrips` [OutcomeUnknown "deferred"]
      response [rejected [failure "invalid_signature" ""]] `roundTrips` [OutcomeRejected (pure (Known InvalidSignature))]
      response [rejected [failure "key_conflict" conflictField, failure "invalid_signature" ""]]
        `roundTrips` [OutcomeRejected (Known <$> errors) | Just errors <- [nonEmpty (conflict <> [InvalidSignature])]]

    it "encodes each outcome" $ do
      let make outcome = encode <$> (makeBuildTraceResults (const (Just outcome)) =<< either (const Nothing) Just (batchOf ["out"]))
          message code = encode (codeMessage code)
      make OutcomeStored `shouldBe` Just (response [stored "out"])
      make (OutcomeUnknown "deferred") `shouldBe` Just (response [withOutcome "out" "deferred"])
      make (OutcomeRejected (Known InvalidSignature :| [Unknown RawError {code = "other", message = "Text.", fields = Map.singleton "since" (Number 3)}]))
        `shouldBe` Just ("{\"results\":[{\"errors\":[{\"code\":\"invalid_signature\",\"message\":" <> message InvalidSignature <> "},{\"code\":\"other\",\"message\":\"Text.\",\"since\":3}]," <> keyJson "out" <> ",\"outcome\":\"rejected\"}]}")

    it "treats only stored as stored" $
      map isStored [OutcomeStored, OutcomeRejected (pure (Known InvalidSignature)), OutcomeUnknown "deferred"] `shouldBe` [True, False, False]

    it "keeps an unknown code, and distinguishes a known code that failed to decode" $ do
      let errorsOf json = concatMap (\case OutcomeRejected errors -> toList errors; _ -> []) <$> outcomes ["out"] (response [rejected [json]])
      errorsOf (failure "other" ",\"since\":3") `shouldBe` Right [Unknown RawError {code = "other", message = "Text.", fields = Map.singleton "since" (Number 3)}]
      errorsOf (failure "key_conflict" "") `shouldBe` Right [DecodeFailed RawError {code = "key_conflict", message = "Text.", fields = mempty} (MissingField "key_conflict" "existing_out_basename")]
      case errorsOf (failure "key_conflict" ",\"existing_out_basename\":3") of
        Right [DecodeFailed RawError {code = "key_conflict", fields} (InvalidField "key_conflict" "existing_out_basename" _)] ->
          fields `shouldBe` Map.singleton "existing_out_basename" (Number 3)
        other -> expectationFailure ("expected a decode failure for existing_out_basename, got: " <> show other)

    it "rejects a rejection without errors, and two results for one key" $
      for_ [["{" <> keyJson "out" <> ",\"outcome\":\"rejected\"}"], [rejected []], [stored "out", stored "out"]] $ \results ->
        decodeResults (response results) `shouldSatisfy` isLeft

    it "rejects impossible combinations of outcome and errors" $ do
      for_ [["{" <> keyJson "out" <> ",\"outcome\":\"stored\",\"errors\":[]}"], ["{" <> keyJson "out" <> ",\"outcome\":\"stored\",\"errors\":[" <> failure "invalid_signature" "" <> "]}"], ["{" <> keyJson "out" <> ",\"outcome\":\"deferred\",\"errors\":[]}"], ["{" <> keyJson "out" <> ",\"outcome\":5}"]] $ \results ->
        decodeResults (response results) `shouldSatisfy` isLeft

    it "converts between wire results and outcomes without loss" $ do
      let key = fromMaybe (panic "bad key") $ TraceKey <$> StorePath.parseDerivationBasename "g1w7hy3qg1w7hy3qg1w7hy3qg1w7hy3q-bar.drv" <*> StorePath.parseOutputName "out"
          outcomesToCheck = [OutcomeStored, OutcomeRejected (pure (Known InvalidSignature)), OutcomeUnknown "deferred"]
      for_ outcomesToCheck $ \outcome ->
        fromTraceResult (toTraceResult key outcome) `shouldBe` (key, outcome)

    it "rejects an absent result and a result that the batch did not ask for" $ do
      outcomes ["dev", "out"] (response [stored "out"])
        `shouldBe` Left "The response has no result for build trace g1w7hy3qg1w7hy3qg1w7hy3qg1w7hy3q-bar.drv^dev"
      outcomes ["out"] (response [stored "dev", stored "out"])
        `shouldBe` Left "The response has a result for build trace g1w7hy3qg1w7hy3qg1w7hy3qg1w7hy3q-bar.drv^dev, which was not in the request"

    it "has an outcome for each trace of the batch, or no results" $ do
      let make outcome = encode <$> (makeBuildTraceResults outcome =<< either (const Nothing) Just (batchOf ["dev", "out"]))
      make (const (Just OutcomeStored)) `shouldSatisfy` isJust
      make (\(TraceKey _ output) -> if StorePath.renderOutputName output == "dev" then Just OutcomeStored else Nothing) `shouldBe` Nothing

    it "is the data of a success, with warnings" $ do
      let json = "{\"data\":" <> response [stored "out"] <> ",\"warnings\":[{\"code\":\"signature_ignored\",\"message\":\"Text.\",\"location\":{\"in\":\"body\",\"pointer\":\"/build_traces/0/value/signatures/1\"},\"key_name\":\"other-1\"}]}"
          decoded = eitherDecode json :: Either [Char] (Success PublishWarning BuildTraceResults)
      (successWarnings <$> decoded)
        `shouldBe` Right (toWarnings [Known (Specific SignatureIgnored {location = InBody (Pointer [Member "build_traces", Member "0", Member "value", Member "signatures", Member "1"]), keyName = name}) | Just name <- [Signature.parseKeyName "other-1"]])
      (eitherDecode . encode =<< decoded) `shouldBe` decoded
