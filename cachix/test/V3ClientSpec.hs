{-# LANGUAGE DuplicateRecordFields #-}

module V3ClientSpec (spec) where

import Cachix.API.V3.CacheName (CacheName (..))
import Cachix.API.V3.Codes
  ( AuthenticationError (..),
    Code (..),
    CommonWarning (..),
    Location (..),
    OrUnknown (..),
    PayloadLimit (..),
    Permission (..),
    PermissionError (..),
    Pointer (..),
    Problem (..),
    RawError (..),
    Resource (..),
    ResourceKind (..),
    RouteNotFound (..),
    Segment (..),
    Violation (..),
    Warning (..),
    single,
  )
import Cachix.API.V3.Response
  ( Failure (..),
    FailureResponse (..),
    RequestId (..),
    RetryAfter (..),
    Success (..),
    unchecked,
  )
import Cachix.API.V3Alpha qualified as V3Alpha
import Cachix.API.V3Alpha.BuildTraces
  ( BuildTraceOutcome (..),
    DependencyEntry (..),
    DependencySource (..),
    DependencyTargets (..),
    MissingTracesResponse (..),
    Trace (..),
    TraceKey (..),
    TraceSignature (..),
    TraceValue (..),
    buildTraceBatchDependencies,
    makeMissingTracesBatch,
  )
import Cachix.API.V3Alpha.BuildTraces.Codes (BuildTraceError (..))
import Cachix.Client.BuildTrace.Client
  ( OutcomeDisposition (..),
    OutcomeReport (..),
    PublicKeyEntry (..),
    PublishOutcomeReport (..),
    PublishProgress (..),
    classifyBuildTraceOutcomeReport,
    emptyPublishProgress,
    mkBatchOutcome,
    mkPublishOutcomeReport,
    outcomeDispositionIsStored,
    outcomeDispositionIsUsableDependencyTarget,
    packByWeight,
    parsePublicKeyEntry,
    pruneDependenciesForUnstoredTraces,
    publishSequentially,
    resolveSigningKeyName,
    selectTraceSignatures,
  )
import Cachix.Client.Secrets (SigningKey (..))
import Cachix.Client.V3 (renderCode, renderFailure, renderWarning, runV3, v3FailureToRetryAction)
import Cachix.Client.V3Alpha (v3AlphaClient)
import Cachix.Nix.Signature (KeyName, Signature (..), makeSignatureBytes, parseKeyName, renderKeyName)
import Cachix.Nix.StorePath
  ( Basename,
    DerivationBasename,
    OutputName,
    parseBasename,
    parseDerivationBasename,
    parseOutputName,
  )
import Control.Retry (RetryAction (..))
import Crypto.Sign.Ed25519 (PublicKey (..), SecretKey (..), toPublicKey)
import Data.ByteString qualified as BS
import Data.ByteString.Base64 qualified as B64
import Data.IORef (atomicModifyIORef', modifyIORef', newIORef, readIORef)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.UUID qualified as UUID
import Network.HTTP.Client (defaultManagerSettings, newManager)
import Network.Socket (Socket)
import Network.Socket.ByteString qualified as Socket
import Protolude hiding (Location)
import Servant.Auth.Client (Token (..))
import Servant.Client.Streaming (BaseUrl (..), Scheme (..), mkClientEnv)
import StalledServer (withServer)
import Test.Hspec

spec :: Spec
spec = describe "Cachix.Client.V3Alpha" $ do
  let reqId = RequestId UUID.nil

  describe "renderCode" $ do
    it "uses codeMessage for known codes" $
      renderCode (Known CredentialExpired) `shouldBe` codeMessage CredentialExpired

    it "uses the wire message for unknown codes" $
      renderCode (Unknown RawError {code = "future_code", message = "Future error.", fields = mempty} :: OrUnknown RouteNotFound)
        `shouldBe` "Future error."

  describe "renderWarning" $ do
    it "renders common warnings" $ do
      let warn = Known (Common UnknownField {location = InBody (Pointer [Member "extra"])}) :: OrUnknown (Warning Void)
      renderWarning warn `shouldSatisfy` T.isInfixOf "extra"

  describe "renderFailure" $ do
    it "renders known failures with request_id" $ do
      let resp :: FailureResponse Void RouteNotFound Void
          resp =
            FailureResponse
              reqId
              (PermissionDenied (Known PermissionInsufficient {required = Write, resource = Resource {kind = Cache, name = "mycache"}}))
              mempty
      renderFailure resp
        `shouldBe` "The auth token does not have write permission for cache 'mycache'. (request_id: 00000000-0000-0000-0000-000000000000)"

    it "renders invalid request violations and rate limits" $ do
      let invalidResp :: FailureResponse Void RouteNotFound Void
          invalidResp =
            FailureResponse
              reqId
              (InvalidRequest (single (Known Violation {location = InBody (Pointer []), problem = Malformed, message = "Bad JSON."})))
              mempty
          rateResp :: FailureResponse Void RouteNotFound Void
          rateResp = FailureResponse reqId (RateLimited (RetryAfter 5)) mempty
          tooLargeResp :: FailureResponse Void RouteNotFound Void
          tooLargeResp = FailureResponse reqId (ContentTooLarge (Known PayloadTooLarge {limitBytes = 1024})) mempty
      renderFailure invalidResp `shouldBe` "Bad JSON. (request_id: 00000000-0000-0000-0000-000000000000)"
      renderFailure rateResp `shouldBe` "Rate limited; retry after 5s. (request_id: 00000000-0000-0000-0000-000000000000)"
      renderFailure tooLargeResp `shouldBe` "The request body exceeds the limit of 1024 bytes. (request_id: 00000000-0000-0000-0000-000000000000)"

  describe "v3FailureToRetryAction" $ do
    it "retries RateLimited, Unavailable, and Internal, and does not retry client errors" $ do
      v3FailureToRetryAction (RateLimited (RetryAfter 3) :: Failure RouteNotFound Void)
        `shouldReturn` ConsultPolicyOverrideDelay 3_000_000
      v3FailureToRetryAction (Unavailable (RetryAfter 0) :: Failure RouteNotFound Void)
        `shouldReturn` ConsultPolicy
      v3FailureToRetryAction (Internal :: Failure RouteNotFound Void)
        `shouldReturn` ConsultPolicy
      v3FailureToRetryAction (Unauthenticated (Known CredentialExpired) :: Failure RouteNotFound Void)
        `shouldReturn` DontRetry
      v3FailureToRetryAction
        (PermissionDenied (Known PermissionInsufficient {required = Write, resource = Resource {kind = Cache, name = "c"}}) :: Failure RouteNotFound Void)
        `shouldReturn` DontRetry

  describe "runV3 retries" $ do
    let drv = fromMaybe (panic "bad drv") (parseDerivationBasename "00000000000000000000000000000001-a.drv")
        out = fromMaybe (panic "bad out") (parseOutputName "out")
        batch = either (panic . show) identity (makeMissingTracesBatch [TraceKey drv out])

    it "retries v3 503 Unavailable responses and succeeds on retry" $ do
      attemptsRef <- newIORef (0 :: Int)
      let respond conn = do
            _ <- readHttpRequest conn
            attempt <- atomicModifyIORef' attemptsRef (\n -> (n + 1, n + 1))
            if attempt == 1
              then
                sendJsonResponse
                  conn
                  "503 Service Unavailable"
                  [("Retry-After", "0")]
                  "{\"type\":\"unavailable\",\"message\":\"Busy.\",\"request_id\":\"00000000-0000-0000-0000-000000000000\",\"errors\":[{\"code\":\"unavailable\",\"message\":\"Busy.\"}]}"
              else
                sendJsonResponse
                  conn
                  "200 OK"
                  []
                  "{\"data\":{\"missing\":[]}}"
      withServer respond $ \port _ -> do
        mgr <- newManager defaultManagerSettings
        let env = mkClientEnv mgr (BaseUrl Http "127.0.0.1" (fromIntegral port) "")
        res <- runV3 env (V3Alpha.missingBuildTraces v3AlphaClient (Token "tok") (CacheName "mycache") (unchecked batch))
        readIORef attemptsRef `shouldReturn` 2
        case res of
          Right (Right (Success (MissingTracesResponse missing) _ _)) -> missing `shouldBe` []
          other -> expectationFailure ("expected retried Success, got: " <> show other)

    it "does not retry non-retryable v3 401 Unauthenticated responses" $ do
      attemptsRef <- newIORef (0 :: Int)
      let respond conn = do
            _ <- readHttpRequest conn
            void $ atomicModifyIORef' attemptsRef (\n -> (n + 1, n + 1))
            sendJsonResponse
              conn
              "401 Unauthorized"
              [("WWW-Authenticate", "Bearer realm=\"cachix\", error=\"invalid_token\"")]
              "{\"type\":\"unauthenticated\",\"message\":\"Expired.\",\"request_id\":\"00000000-0000-0000-0000-000000000000\",\"errors\":[{\"code\":\"credential_expired\",\"message\":\"Expired.\"}]}"
      withServer respond $ \port _ -> do
        mgr <- newManager defaultManagerSettings
        let env = mkClientEnv mgr (BaseUrl Http "127.0.0.1" (fromIntegral port) "")
        res <- runV3 env (V3Alpha.missingBuildTraces v3AlphaClient (Token "tok") (CacheName "mycache") (unchecked batch))
        readIORef attemptsRef `shouldReturn` 1
        case res of
          Right (Left FailureResponse {failureReason = Unauthenticated _}) -> pass
          other -> expectationFailure ("expected Unauthenticated failure, got: " <> show other)

  describe "BuildTrace public signing keys" $ do
    it "parses public key entries and rejects malformed entries" $ do
      fmap (\entry -> (renderKeyName (pkeKeyName entry), pkePublicKey entry)) (parsePublicKeyEntry "mycache.cachix.org-1:AAAA")
        `shouldBe` Just ("mycache.cachix.org-1", "AAAA")
      parsePublicKeyEntry "missing-colon" `shouldBe` Nothing
      parsePublicKeyEntry ":AAAA" `shouldBe` Nothing
      parsePublicKeyEntry "cache-1:" `shouldBe` Nothing

    it "resolves a fallback key name without crashing on empty or nonmatching keys" $ do
      let sk = SecretKey (BS.replicate 64 7)
      fmap renderKeyName (resolveSigningKeyName "mycache" "cachix.org" [] (SigningKey sk))
        `shouldBe` Just "mycache.cachix.org-1"
      fmap renderKeyName (resolveSigningKeyName "mycache" "cachix.org" ["other.cachix.org-1:AAAA"] (SigningKey sk))
        `shouldBe` Just "mycache.cachix.org-1"

    it "resolves the matching key from parsed entries and ignores malformed options" $ do
      let sk = SecretKey (BS.replicate 64 7)
          pubB64 = decodeUtf8With lenientDecode (B64.encode (unPublicKey (toPublicKey sk)))
          pubKeys = ["malformed", "other.cachix.org-1:AAAA", "mycache.custom-2:" <> pubB64]
      fmap renderKeyName (resolveSigningKeyName "mycache" "cachix.org" pubKeys (SigningKey sk))
        `shouldBe` Just "mycache.custom-2"

    it "filters existing signatures using parsed advertised key names" $ do
      let mkSig name byte =
            Signature
              (mustKeyName name)
              (mustJust (makeSignatureBytes (BS.replicate 64 byte)))
          existing =
            [ mkSig "mycache.cachix.org-1" 1,
              mkSig "other.cachix.org-1" 2
            ]
          selected =
            selectTraceSignatures
              ["malformed", ":AAAA", "mycache.cachix.org-1:AAAA"]
              Nothing
              existing
      map (\(TraceSignature kn _) -> renderKeyName kn) selected
        `shouldBe` ["mycache.cachix.org-1"]

  describe "BuildTrace outcome classification" $ do
    let drv = mustDrv "000000000000000000000000000000ab-outcome.drv"
        tk = TraceKey drv (mustOut "out")
        existingOut = mustBase "111111111111111111111111111111ab-existing"

    it "derives stored and dependency-usability dispositions" $ do
      let stored = classifyBuildTraceOutcomeReport tk OutcomeStored
      orDisposition stored `shouldBe` DispositionStored
      outcomeDispositionIsStored (orDisposition stored) `shouldBe` True
      outcomeDispositionIsUsableDependencyTarget (orDisposition stored) `shouldBe` True
      orErrors stored `shouldBe` []
      orWarnings stored `shouldBe` []

      let keyConflict = classifyBuildTraceOutcomeReport tk (OutcomeRejected (Known (KeyConflict existingOut) :| []))
      orDisposition keyConflict `shouldBe` DispositionKeyConflict
      outcomeDispositionIsStored (orDisposition keyConflict) `shouldBe` False
      outcomeDispositionIsUsableDependencyTarget (orDisposition keyConflict) `shouldBe` True
      orErrors keyConflict `shouldSatisfy` (not . null)
      orWarnings keyConflict `shouldBe` []

      let drvConflict = classifyBuildTraceOutcomeReport tk (OutcomeRejected (Known (DerivationConflict drv) :| []))
      orDisposition drvConflict `shouldBe` DispositionDerivationConflict
      outcomeDispositionIsStored (orDisposition drvConflict) `shouldBe` False
      outcomeDispositionIsUsableDependencyTarget (orDisposition drvConflict) `shouldBe` False
      orErrors drvConflict `shouldSatisfy` (not . null)
      orWarnings drvConflict `shouldBe` []

    it "gives conflicts precedence over invalid signatures and warns on unknown outcomes" $ do
      let mixed = classifyBuildTraceOutcomeReport tk (OutcomeRejected (Known (KeyConflict existingOut) :| [Known InvalidSignature]))
      orDisposition mixed `shouldBe` DispositionKeyConflict
      orErrors mixed `shouldSatisfy` (not . null)
      orWarnings mixed `shouldBe` []

      let drvMixed = classifyBuildTraceOutcomeReport tk (OutcomeRejected (Known InvalidSignature :| [Known (DerivationConflict drv)]))
      orDisposition drvMixed `shouldBe` DispositionDerivationConflict
      orErrors drvMixed `shouldSatisfy` (not . null)

      let badSig = classifyBuildTraceOutcomeReport tk (OutcomeRejected (Known InvalidSignature :| []))
      orDisposition badSig `shouldBe` DispositionInvalidSignature
      orErrors badSig `shouldSatisfy` (not . null)
      orWarnings badSig `shouldBe` []

      let unknownRejected =
            classifyBuildTraceOutcomeReport
              tk
              (OutcomeRejected (Unknown (RawError "future_code" "Future rejection" Map.empty) :| []))
      orDisposition unknownRejected `shouldBe` DispositionRejectedUnknown
      orErrors unknownRejected `shouldBe` []
      orWarnings unknownRejected `shouldSatisfy` (not . null)

      let unknownOutcome = classifyBuildTraceOutcomeReport tk (OutcomeUnknown "future_outcome")
      orDisposition unknownOutcome `shouldBe` DispositionUnknownOutcome
      orErrors unknownOutcome `shouldBe` []
      orWarnings unknownOutcome `shouldSatisfy` (not . null)

  describe "BuildTrace dependency pruning and packing" $ do
    it "prunes rejected sources and unusable targets while keeping key-conflict targets" $ do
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

    it "packs weighted items greedily without exceeding the batch weight" $
      packByWeight identity 2 [1 :: Int, 2, 1, 1] `shouldBe` [[1], [2], [1, 1]]

  describe "BuildTrace sequential publishing" $ do
    let outName = mustOut "out"
        outBase = mustBase "111111111111111111111111111111aa-out"
        mkTestTrace d = Trace (TraceKey (mustDrv d) outName) (TraceValue outBase [])

    it "halts early after a batch reports errors" $ do
      callsRef <- newIORef (0 :: Int)
      let batches =
            [ ([mkTestTrace "000000000000000000000000000000a1-first.drv"], []),
              ([mkTestTrace "000000000000000000000000000000a2-second.drv"], [])
            ]
          failingOutcome =
            mkBatchOutcome
              PublishProgress
                { ppReport = mkPublishOutcomeReport ["first batch failed"] [] [],
                  ppRejectedSources = Set.empty,
                  ppUnusableTargets = Set.empty
                }
      finalProgress <-
        publishSequentially
          ( \_ -> do
              modifyIORef' callsRef (+ 1)
              pure failingOutcome
          )
          emptyPublishProgress
          batches
      readIORef callsRef `shouldReturn` 1
      porErrors (ppReport finalProgress) `shouldBe` ["first batch failed"]

    it "prunes dependencies from accumulated rejected sources and skips empty batches" $ do
      let drvRejected = mustDrv "000000000000000000000000000000b1-rejected.drv"
          drvGood = mustDrv "000000000000000000000000000000b2-good.drv"
          tkRejected = TraceKey drvRejected outName
          tkGood = TraceKey drvGood outName
          source = SourceOutput (mustBase "111111111111111111111111111111bb-root")
          dep = DependencyEntry source (DependencyTargets [tkRejected, tkGood])
          batches =
            [ ([mkTestTrace "000000000000000000000000000000b3-batch1.drv"], [dep]),
              ([mkTestTrace "000000000000000000000000000000b4-batch2.drv"], [dep]),
              ([], [DependencyEntry source (DependencyTargets [tkRejected])])
            ]
          firstOutcome =
            mkBatchOutcome
              emptyPublishProgress
                { ppReport = mkPublishOutcomeReport [] [] ["first batch warning"],
                  ppRejectedSources = Set.singleton tkRejected,
                  ppUnusableTargets = Set.singleton tkRejected
                }
      seenDepsRef <- newIORef []
      callsRef <- newIORef (0 :: Int)
      finalProgress <-
        publishSequentially
          ( \batch -> do
              modifyIORef' callsRef (+ 1)
              modifyIORef' seenDepsRef (++ [buildTraceBatchDependencies batch])
              pure firstOutcome
          )
          emptyPublishProgress
          batches
      readIORef callsRef `shouldReturn` 2
      readIORef seenDepsRef
        `shouldReturn` [ [dep],
                         [DependencyEntry source (DependencyTargets [tkGood])]
                       ]
      porWarnings (ppReport finalProgress)
        `shouldSatisfy` any (T.isInfixOf "Skipped 1")

readHttpRequest :: Socket -> IO ByteString
readHttpRequest conn = go ""
  where
    go acc
      | "\r\n\r\n" `BS.isInfixOf` acc = pure acc
      | otherwise = do
          chunk <- Socket.recv conn 4096
          if BS.null chunk then pure acc else go (acc <> chunk)

sendJsonResponse :: Socket -> ByteString -> [(ByteString, ByteString)] -> ByteString -> IO ()
sendJsonResponse conn status extraHeaders body =
  Socket.sendAll conn $
    "HTTP/1.1 "
      <> status
      <> "\r\nContent-Type: application/json\r\nConnection: close\r\nContent-Length: "
      <> show (BS.length body)
      <> "\r\n"
      <> mconcat [k <> ": " <> v <> "\r\n" | (k, v) <- extraHeaders]
      <> "\r\n"
      <> body

mustJust :: Maybe a -> a
mustJust = fromMaybe (panic "expected Just")

mustDrv :: Text -> DerivationBasename
mustDrv t = fromMaybe (panic ("bad drv: " <> t)) (parseDerivationBasename t)

mustOut :: Text -> OutputName
mustOut t = fromMaybe (panic ("bad out: " <> t)) (parseOutputName t)

mustBase :: Text -> Basename
mustBase t = fromMaybe (panic ("bad base: " <> t)) (parseBasename t)

mustKeyName :: Text -> KeyName
mustKeyName t = fromMaybe (panic ("bad key name: " <> t)) (parseKeyName t)
