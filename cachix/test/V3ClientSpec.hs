{-# LANGUAGE DuplicateRecordFields #-}

module V3ClientSpec (spec) where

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
  )
import Cachix.Client.V3 (renderCode, renderFailure, renderWarning)
import Data.Text qualified as T
import Data.UUID qualified as UUID
import Protolude hiding (Location)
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
