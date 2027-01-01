{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}

module Cachix.API.V3.ResponseSpec where

import Cachix.API.V3.CacheName (CacheName (..))
import Cachix.API.V3.Response
import Cachix.API.V3Alpha.BuildTraces (BuildTraceError (..), PublishNotFound (..), PublishPrecondition (..), PublishWarning (..))
import qualified Cachix.Nix.Signature as Signature
import qualified Cachix.Nix.StorePath as StorePath
import qualified Cachix.Types.Permission as Types
import Data.Aeson (FromJSON, ToJSON (..), Value (..), eitherDecode, encode, object, (.=))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Aeson.Types (parseEither, parseJSON)
import qualified Data.ByteString.Lazy as BSL
import qualified Data.Map.Strict as Map
import Data.SOP (NS (..))
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..))
import qualified Data.UUID as UUID
import Protolude hiding (Location)
import Servant.API.MultiVerb (AsUnion (..))
import Test.Hspec

type PublishFailure = FailureResponse PublishWarning PublishNotFound PublishPrecondition

type PublishResponses = Responses 200 PublishWarning PublishNotFound PublishPrecondition Int

type Result = Either PublishFailure (Success PublishWarning Int)

requestId :: RequestId
requestId = RequestId UUID.nil

respond :: Failure PublishNotFound PublishPrecondition -> Result
respond reason = Left (FailureResponse requestId reason mempty)

-- | The position of a value in the list of responses.
position :: NS f xs -> Int
position = \case
  Z _ -> 0
  S rest -> 1 + position rest

body :: [Segment] -> Location
body = InBody . Pointer

mycache :: CacheName
mycache = CacheName "mycache"

-- | The fields of the JSON object, other than code and message.
fieldsOf :: Value -> [Text]
fieldsOf = \case
  Object obj -> sort [name | name <- Key.toText <$> KeyMap.keys obj, name `notElem` ["code", "message"]]
  _ -> []

-- | Encodes the value, checks its fields, and decodes it again.
roundTrips :: (ToJSON a, FromJSON a, Eq a, Show a) => a -> [Text] -> Expectation
roundTrips found fields = do
  fieldsOf (toJSON found) `shouldBe` sort fields
  parseEither parseJSON (toJSON found) `shouldBe` Right found

-- | Replaces one field of the encoded code by a value of a different type.
withWrongField :: (Code code) => code -> Text -> Value -> Either [Char] (OrUnknown code)
withWrongField found name wrong = parseEither parseJSON (toJSON raw {fields = Map.insert name wrong fields})
  where
    raw@RawError {fields} = toRawError found

isDecodeFailedField :: Text -> Text -> OrUnknown code -> Bool
isDecodeFailedField code field = \case
  DecodeFailed RawError {code = foundCode} (InvalidField invalidCode invalidField _) ->
    foundCode == code && invalidCode == code && invalidField == field
  _ -> False

nilId :: BSL.ByteString
nilId = "\"00000000-0000-0000-0000-000000000000\""

spec :: Spec
spec = do
  let notFound = NotFound (Known CacheNotFound {cache = mycache})
      keyName = fromMaybe (panic "key name") (Signature.parseKeyName "mycache-1")
      existing = fromMaybe (panic "basename") (StorePath.parseBasename "g1w7hy3qg1w7hy3qg1w7hy3qg1w7hy3q-foo")
      existingDrv = fromMaybe (panic "derivation basename") (StorePath.parseDerivationBasename "g1w7hy3qg1w7hy3qg1w7hy3qg1w7hy3q-bar.drv")
      writeCache = PermissionInsufficient {required = Write, resource = Resource {kind = Cache, name = "mycache"}}
      violation location problem = Known Violation {location, problem, message = "M."}

  describe "ErrorBody" $ do
    it "encodes a failure with one error" $
      encode (ErrorBody @"not_found" @Void requestId (Known CacheNotFound {cache = mycache}) mempty)
        `shouldBe` "{\"errors\":[{\"cache\":\"mycache\",\"code\":\"cache_not_found\",\"message\":\"Cache 'mycache' does not exist, or the auth token does not have access to it.\"}],\"message\":\"Cache 'mycache' does not exist, or the auth token does not have access to it.\",\"request_id\":"
          <> nilId
          <> ",\"type\":\"not_found\"}"

    it "summarizes several errors" $
      case toJSON (ErrorBody @"invalid_request" @Void requestId (violation (body [Member "a"]) Missing :| [violation (InQuery "limit") Invalid]) mempty) of
        Object obj -> KeyMap.lookup "message" obj `shouldBe` Just (String "The request has 2 errors. See 'errors' for details.")
        _ -> expectationFailure "Expected an object"

    it "does not decode a failure without errors or with another type" $ do
      (eitherDecode ("{\"type\":\"not_found\",\"message\":\"M.\",\"request_id\":" <> nilId <> ",\"errors\":[]}") :: Either [Char] (ErrorBody "not_found" Void (OrUnknown PublishNotFound))) `shouldSatisfy` isLeft
      (eitherDecode ("{\"type\":\"teapot\",\"message\":\"M.\",\"request_id\":" <> nilId <> ",\"errors\":[{\"code\":\"x\",\"message\":\"M.\"}]}") :: Either [Char] (ErrorBody "not_found" Void (OrUnknown PublishNotFound))) `shouldSatisfy` isLeft

    it "rejects more than one error for a single-error payload" $ do
      (eitherDecode ("{\"type\":\"not_found\",\"message\":\"M.\",\"request_id\":" <> nilId <> ",\"errors\":[{\"code\":\"x\",\"message\":\"M.\"},{\"code\":\"y\",\"message\":\"M.\"}]}") :: Either [Char] (ErrorBody "not_found" Void (OrUnknown PublishNotFound))) `shouldSatisfy` isLeft
      (eitherDecode ("{\"type\":\"internal\",\"message\":\"M.\",\"request_id\":" <> nilId <> ",\"errors\":[{\"code\":\"internal\",\"message\":\"M.\"},{\"code\":\"internal\",\"message\":\"M.\"}]}") :: Either [Char] (ErrorBody "internal" Void ())) `shouldSatisfy` isLeft

  describe "Responses" $ do
    it "gives each failure the response of its status, and back" $ do
      let samples =
            [ (respond (InvalidRequest (violation (body [Member "x", Member "1"]) Conflict {conflictsWith = body [Member "x", Member "0"]} :| [violation (InHeader "Accept") Invalid])), 1),
              (respond (Unauthenticated (Known CredentialExpired)), 2),
              (respond (PaymentRequired (Unknown RawError {code = "plan_limit_reached", message = "M.", fields = mempty})), 3),
              (respond (PermissionDenied (Known writeCache)), 4),
              (respond notFound, 5),
              (respond (NotFound (Known (PublishRouteNotFound RouteNotFound))), 5),
              (respond MethodNotAllowed, 6),
              (respond NotAcceptable, 7),
              (respond (ContentTooLarge (Known PayloadTooLarge {limitBytes = 1048576})), 8),
              (respond UnsupportedMediaType, 9),
              (respond (RateLimited (RetryAfter 2)), 10),
              (respond Internal, 11),
              (respond (Unavailable (RetryAfter 5)), 12),
              (respond (FailedPrecondition (single (Known SigningKeyMissing {cache = mycache}))), 13),
              (Right (success 3), 0)
            ]
      for_ samples $ \(sample, expected) -> do
        position (toUnion @PublishResponses sample) `shouldBe` expected
        fromUnion @PublishResponses (toUnion @PublishResponses sample) `shouldBe` sample
      -- Without state errors, the last response is 503.
      let withoutState = Left (FailureResponse requestId (Unavailable (RetryAfter 5)) mempty) :: Either (FailureResponse Void PublishNotFound Void) (Success Void Int)
      position (toUnion @(Responses 200 Void PublishNotFound Void Int) withoutState) `shouldBe` 12

  describe "challenge" $ do
    it "derives WWW-Authenticate from the code" $
      map challenge [Known CredentialMissing, Known CredentialInvalid, Unknown RawError {code = "credential_stolen", message = "M.", fields = mempty}]
        `shouldBe` [BearerChallenge, InvalidTokenChallenge, InvalidTokenChallenge]

  describe "Code" $ do
    it "gives each known code exactly its fields" $ do
      for_ [minBound .. maxBound :: AuthenticationError] $ \found -> Known found `roundTrips` []
      Known writeCache `roundTrips` ["required", "resource"]
      Known PermissionInsufficient {required = Admin, resource = Resource {kind = Organization, name = "acme"}} `roundTrips` ["required", "resource"]
      Known PermissionInsufficient {required = Read, resource = Resource {kind = Workspace, name = "prod"}} `roundTrips` ["required", "resource"]
      toJSON (codeFields writeCache)
        `shouldBe` object ["required" .= ("write" :: Text), "resource" .= object ["kind" .= ("cache" :: Text), "name" .= ("mycache" :: Text)]]
      codeMessage writeCache `shouldBe` "The auth token does not have write permission for cache 'mycache'."
      map permissionText [Read, Write, Admin] `shouldBe` ["read", "write", "admin"]
      map resourceKindText [Cache, Organization, Workspace] `shouldBe` ["cache", "organization", "workspace"]
      toPermission Write `shouldBe` Types.Write
      map (fromPermission . toPermission) [Read, Write, Admin] `shouldBe` [Read, Write, Admin]
      Known RouteNotFound `roundTrips` []
      Known (PublishRouteNotFound RouteNotFound) `roundTrips` []
      Known CacheNotFound {cache = mycache} `roundTrips` ["cache"]
      Known SigningKeyMissing {cache = mycache} `roundTrips` ["cache"]
      Known KeyConflict {existingOutBasename = existing} `roundTrips` ["existing_out_basename"]
      Known DerivationConflict {existingDrvBasename = existingDrv} `roundTrips` ["existing_drv_basename"]
      Known InvalidSignature `roundTrips` []
      Known UnknownField {location = body [Member "dry_run"]} `roundTrips` ["location"]
      Known UnknownParameter {location = InQuery "limit"} `roundTrips` ["location"]
      Known EndpointDeprecated {sunset = Just (UTCTime (fromGregorian 2026 9 1) 0), replacement = Just "/api/v3/", docsUrl = Just "https://docs.cachix.org"} `roundTrips` ["sunset", "replacement", "docs_url"]
      Known EndpointDeprecated {sunset = Nothing, replacement = Nothing, docsUrl = Nothing} `roundTrips` []
      Known SignatureIgnored {location = body [Member "build_traces", Member "0"], keyName} `roundTrips` ["location", "key_name"]
      (Known (Common UnknownField {location = body [Member "dry_run"]}) :: OrUnknown (Warning PublishWarning)) `roundTrips` ["location"]
      (Known (Specific SignatureIgnored {location = body [], keyName}) :: OrUnknown (Warning PublishWarning)) `roundTrips` ["location", "key_name"]
      violation (body []) Malformed `roundTrips` ["location"]
      violation (body [Member "a"]) Missing `roundTrips` ["location"]
      violation (InPath "cache") Invalid `roundTrips` ["location"]
      violation (body [Member "a"]) TooMany {limit = 2, actual = 3} `roundTrips` ["location", "limit", "actual"]
      violation (body [Member "a", Member "1"]) Conflict {conflictsWith = body [Member "a", Member "0"]} `roundTrips` ["location", "conflicts_with"]
      Known PayloadTooLarge {limitBytes = 10} `roundTrips` ["limit_bytes"]
      let fixed :: forall t. (ToJSON (ErrorBody t Void ())) => Value
          fixed = toJSON (ErrorBody @t @Void requestId () mempty)
      for_
        [ (fixed @"method_not_allowed", "method_not_allowed"),
          (fixed @"not_acceptable", "not_acceptable"),
          (fixed @"unsupported_media_type", "unsupported_media_type"),
          (fixed @"rate_limited", "rate_limited"),
          (fixed @"internal", "internal"),
          (fixed @"unavailable", "unavailable")
        ]
        $ \(json, name) -> case json of
          Object obj -> do
            KeyMap.lookup "type" obj `shouldBe` Just (String name)
            (map fieldsOf <$> (KeyMap.lookup "errors" obj >>= \case Array errors -> Just (toList errors); _ -> Nothing)) `shouldBe` Just [[]]
          _ -> expectationFailure "Expected an object"

    it "derives the name of each code from its constructor" $ do
      map codeName [minBound .. maxBound :: AuthenticationError] `shouldBe` ["credential_missing", "credential_invalid", "credential_expired", "credential_revoked"]
      codeName writeCache `shouldBe` "permission_insufficient"
      codeName PayloadTooLarge {limitBytes = 10} `shouldBe` "payload_too_large"
      codeName RouteNotFound `shouldBe` "route_not_found"
      map codeName [PublishRouteNotFound RouteNotFound, CacheNotFound {cache = mycache}] `shouldBe` ["route_not_found", "cache_not_found"]
      codeName SigningKeyMissing {cache = mycache} `shouldBe` "signing_key_missing"
      map codeName [KeyConflict {existingOutBasename = existing}, DerivationConflict {existingDrvBasename = existingDrv}, InvalidSignature] `shouldBe` ["key_conflict", "derivation_conflict", "invalid_signature"]
      map codeName [UnknownField {location = body []}, UnknownParameter {location = InQuery "limit"}] `shouldBe` ["unknown_field", "unknown_parameter"]
      codeName SignatureIgnored {location = body [], keyName} `shouldBe` "signature_ignored"
      map (\problem -> codeName Violation {location = body [], problem, message = "M."}) [Malformed, Missing, Invalid, TooMany {limit = 2, actual = 3}, Conflict {conflictsWith = body []}]
        `shouldBe` ["malformed", "missing", "invalid", "too_many", "conflict"]
      toJSON (toRawError KeyConflict {existingOutBasename = existing})
        `shouldBe` object ["code" .= ("key_conflict" :: Text), "message" .= codeMessage KeyConflict {existingOutBasename = existing}, "existing_out_basename" .= ("g1w7hy3qg1w7hy3qg1w7hy3qg1w7hy3q-foo" :: Text)]
      toJSON (toRawError SignatureIgnored {location = body [Member "build_traces", Member "0"], keyName})
        `shouldBe` object ["code" .= ("signature_ignored" :: Text), "message" .= codeMessage SignatureIgnored {location = body [], keyName}, "location" .= object ["in" .= ("body" :: Text), "pointer" .= ("/build_traces/0" :: Text)], "key_name" .= ("mycache-1" :: Text)]
      toJSON (toRawError PayloadTooLarge {limitBytes = 10}) `shouldBe` object ["code" .= ("payload_too_large" :: Text), "message" .= ("The request body exceeds the limit of 10 bytes." :: Text), "limit_bytes" .= (10 :: Int)]
      toJSON (toRawError Violation {location = body [Member "a", Member "1"], problem = Conflict {conflictsWith = body [Member "a", Member "0"]}, message = "M."})
        `shouldBe` object ["code" .= ("conflict" :: Text), "message" .= ("M." :: Text), "location" .= object ["in" .= ("body" :: Text), "pointer" .= ("/a/1" :: Text)], "conflicts_with" .= object ["in" .= ("body" :: Text), "pointer" .= ("/a/0" :: Text)]]

    it "decodes a known code with a field of a different type as a decode failure" $ do
      withWrongField writeCache "required" (String "owner") `shouldSatisfy` either (const False) (isDecodeFailedField "permission_insufficient" "required")
      withWrongField writeCache "resource" (object ["kind" .= ("team" :: Text), "name" .= ("x" :: Text)]) `shouldSatisfy` either (const False) (isDecodeFailedField "permission_insufficient" "resource")
      withWrongField CacheNotFound {cache = mycache} "cache" (Number 3) `shouldSatisfy` either (const False) (isDecodeFailedField "cache_not_found" "cache")
      withWrongField SigningKeyMissing {cache = mycache} "cache" (Bool True) `shouldSatisfy` either (const False) (isDecodeFailedField "signing_key_missing" "cache")
      withWrongField KeyConflict {existingOutBasename = existing} "existing_out_basename" (String "/nix/store/x") `shouldSatisfy` either (const False) (isDecodeFailedField "key_conflict" "existing_out_basename")
      withWrongField UnknownField {location = body []} "location" (String "/x") `shouldSatisfy` either (const False) (isDecodeFailedField "unknown_field" "location")
      withWrongField SignatureIgnored {location = body [], keyName} "key_name" (String "a:b") `shouldSatisfy` either (const False) (isDecodeFailedField "signature_ignored" "key_name")

    it "keeps a code that it does not know, with its fields" $ do
      (eitherDecode ("{\"type\":\"failed_precondition\",\"message\":\"M.\",\"request_id\":" <> nilId <> ",\"errors\":[{\"code\":\"cache_archived\",\"message\":\"M.\",\"archived_at\":\"2027-03-01T00:00:00Z\"}]}") :: Either [Char] (ErrorBody "failed_precondition" Void (NonEmpty (OrUnknown PublishPrecondition))))
        `shouldBe` Right (ErrorBody requestId (single (Unknown RawError {code = "cache_archived", message = "M.", fields = Map.singleton "archived_at" (String "2027-03-01T00:00:00Z")})) mempty)
      -- An endpoint knows the common warnings and its own warnings, and no other warnings.
      let ignored = toJSON (toRawError SignatureIgnored {location = body [], keyName})
          ignoredMember = toJSON (toRawError UnknownField {location = body [Member "dry_run"]})
      parseEither parseJSON ignored `shouldBe` Right (Known (Specific SignatureIgnored {location = body [], keyName}) :: OrUnknown (Warning PublishWarning))
      parseEither parseJSON ignoredMember `shouldBe` Right (Known (Common UnknownField {location = body [Member "dry_run"]}) :: OrUnknown (Warning PublishWarning))
      parseEither parseJSON ignored `shouldBe` Right (Unknown (toRawError SignatureIgnored {location = body [], keyName}) :: OrUnknown (Warning Void))
      parseEither parseJSON ignoredMember `shouldBe` Right (Known (Common UnknownField {location = body [Member "dry_run"]}) :: OrUnknown (Warning Void))

    it "decodes a known code without its fields as a decode failure" $
      (eitherDecode ("{\"type\":\"not_found\",\"message\":\"M.\",\"request_id\":" <> nilId <> ",\"errors\":[{\"code\":\"cache_not_found\",\"message\":\"M.\"}]}") :: Either [Char] (ErrorBody "not_found" Void (OrUnknown PublishNotFound)))
        `shouldBe` Right (ErrorBody requestId (DecodeFailed RawError {code = "cache_not_found", message = "M.", fields = mempty} (MissingField "cache_not_found" "cache")) mempty)

    it "decodes a violation with an unknown code, and a 413 without limit_bytes as a decode failure" $ do
      let location = object ["in" .= ("body" :: Text), "pointer" .= ("/a" :: Text)]
      (eitherDecode ("{\"type\":\"invalid_request\",\"message\":\"M.\",\"request_id\":" <> nilId <> ",\"errors\":[{\"code\":\"too_long\",\"message\":\"M.\",\"location\":{\"in\":\"body\",\"pointer\":\"/a\"}}]}") :: Either [Char] (ErrorBody "invalid_request" Void (NonEmpty (OrUnknown Violation))))
        `shouldBe` Right (ErrorBody requestId (single (Unknown RawError {code = "too_long", message = "M.", fields = Map.singleton "location" location})) mempty)
      (eitherDecode ("{\"type\":\"payload_too_large\",\"message\":\"M.\",\"request_id\":" <> nilId <> ",\"errors\":[{\"code\":\"payload_too_large\",\"message\":\"M.\"}]}") :: Either [Char] (ErrorBody "payload_too_large" Void (OrUnknown PayloadLimit)))
        `shouldBe` Right (ErrorBody requestId (DecodeFailed RawError {code = "payload_too_large", message = "M.", fields = mempty} (MissingField "payload_too_large" "limit_bytes")) mempty)

  describe "Lists" $ do
    it "does not truncate errors or warnings" $ do
      length (toList (0 :| [1 .. 200 :: Int])) `shouldBe` 201
      length (warningList (toWarnings (replicate 150 (Known (Common UnknownField {location = body []}))))) `shouldBe` 150

  describe "Success" $ do
    it "encodes a success without empty fields" $ do
      encode (success [] :: Success Void [Int]) `shouldBe` "{\"data\":[]}"
      (eitherDecode "{\"data\":{},\"next_cursor\":\"c\"}" :: Either [Char] (Success Void Value)) `shouldSatisfy` either (const False) ((== Just (Cursor "c")) . paginationCursor . successPagination)
      (eitherDecode "{\"data\":{}}" :: Either [Char] (Success Void Value)) `shouldSatisfy` either (const False) ((== FinalPage) . successPagination)
      encode (success [] :: Success Void [Int]) `shouldBe` encode (Success [] FinalPage mempty :: Success Void [Int])
      encode (Success [] (NextPage (Cursor "c")) mempty :: Success Void [Int]) `shouldBe` "{\"data\":[],\"next_cursor\":\"c\"}"
      (eitherDecode "{\"data\":[],\"next_cursor\":3}" :: Either [Char] (Success Void [Int])) `shouldSatisfy` isLeft

  describe "Pointer" $ do
    it "escapes a member name as RFC 6901 requires" $ do
      renderPointer (Pointer [Member "a/b~c", Member "2"]) `shouldBe` "/a~1b~0c/2"
      parsePointer "/a~1b~0c/2" `shouldBe` Just (Pointer [Member "a/b~c", Member "2"])
      renderPointer (Pointer [Member "0"]) `shouldBe` "/0"
      parsePointer "/0" `shouldBe` Just (Pointer [Member "0"])
      parsePointer "a" `shouldBe` Nothing
      parsePointer "/a~2b" `shouldBe` Nothing
