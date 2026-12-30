{-# LANGUAGE DuplicateRecordFields #-}

module V3ClientSpec (spec) where

import Cachix.API.V3 qualified as V3
import Cachix.API.V3.BuildTraces (MissingTracesResponse (..), TraceKey (..), makeMissingTracesBatch)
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
import Cachix.Client.V3 (renderCode, renderFailure, renderWarning, runV3, v3Client, v3FailureToRetryAction)
import Cachix.Nix.StorePath (parseDerivationBasename, parseOutputName)
import Control.Retry (RetryAction (..))
import Data.ByteString qualified as BS
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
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
spec = describe "Cachix.Client.V3" $ do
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
        res <- runV3 env (V3.missingBuildTraces v3Client (Token "tok") (CacheName "mycache") (unchecked batch))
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
        res <- runV3 env (V3.missingBuildTraces v3Client (Token "tok") (CacheName "mycache") (unchecked batch))
        readIORef attemptsRef `shouldReturn` 1
        case res of
          Right (Left FailureResponse {failureReason = Unauthenticated _}) -> pass
          other -> expectationFailure ("expected Unauthenticated failure, got: " <> show other)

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
