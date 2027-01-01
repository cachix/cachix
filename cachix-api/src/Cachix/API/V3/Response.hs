{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveFunctor #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE EmptyCase #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}

-- | The response format of the v3 HTTP API.
--
-- A successful response has the result in @data@:
--
-- > {"data": ..., "next_cursor": "...", "warnings": [...]}
--
-- A failure has a @type@, which depends on the HTTP status, and one or more
-- errors. See "Cachix.API.V3.Codes" for the format of an error.
--
-- > {
-- >   "type": "not_found",
-- >   "message": "The requested path does not exist.",
-- >   "request_id": "<uuid>",
-- >   "errors": [{"code": "route_not_found", "message": "The requested path does not exist."}]
-- > }
--
-- The fields @next_cursor@ and @warnings@ are optional.
--
-- Each endpoint uses the type 'Endpoint'. A handler returns a 'Success' or a
-- 'FailureResponse', and this module selects the HTTP status, the headers and
-- the body.
--
-- The types in this module use these parameters for the codes that only one
-- endpoint gives. Use 'Void' if the endpoint has none.
--
-- [@w@] The warnings.
-- [@nf@] The errors for status 404.
-- [@e@] The errors for status 409: the request is valid, but the current state
-- of the resource does not permit it.
module Cachix.API.V3.Response
  ( -- * Endpoints
    Endpoint,
    Responses,
    FailureResponses,
    Unchecked,
    unchecked,
    uncheckedValue,

    -- * Success
    Success (..),
    Cursor (..),
    Pagination (..),
    paginationCursor,
    success,

    -- * Failure
    FailureResponse (..),
    Failure (..),
    Preconditions,
    ErrorBody (..),
    RequestId (..),
    Challenge (..),
    challenge,
    RetryAfter (..),

    -- * Codes
    module Cachix.API.V3.Codes,
  )
where

import Cachix.API.V3.Codes
import Data.Aeson
  ( FromJSON (..),
    ToJSON (..),
    Value (..),
    object,
    withObject,
    withText,
    (.:),
    (.:?),
    (.=),
  )
import Data.SOP (I (..), NP (..), NS (..), SOP (..))
import Data.Type.Equality (type (~))
import Data.UUID (UUID)
import qualified Generics.SOP as GSOP
import Numeric.Natural (Natural)
import Protolude hiding (Location)
import Servant.API
  ( FromHttpApiData (..),
    Header,
    JSON,
    StdMethod,
    ToHttpApiData (..),
  )
import Servant.API.MultiVerb (AsHeaders (..), AsUnion (..), MultiVerb, Respond, ResponseType, ResponseTypes, WithHeaders)
import Servant.API.UVerb.Union (Union)
import qualified Prelude

-- * Endpoints

-- | The last part of the Servant type of an endpoint. @status@ is the HTTP status
-- of a success, and @a@ is the type of @data@.
type Endpoint (method :: StdMethod) status w nf e a =
  MultiVerb method '[JSON] (Responses status w nf e a) (Either (FailureResponse w nf e) (Success w a))

-- | All responses that an endpoint can give. The success is first.
type Responses status w nf e a = Respond status "Success" (Success w a) ': FailureResponses w nf e

-- | The failure responses of an endpoint. If @e@ is 'Void', the endpoint has no 409
-- response.
--
-- The order must be the same as the order of the constructors of 'Failure',
-- because 'FailureConstructors' matches them by position.
type family FailureResponses (w :: Type) (nf :: Type) (e :: Type) :: [Type] where
  FailureResponses w nf Void = BaseResponses w nf '[]
  FailureResponses w nf e =
    BaseResponses w nf '[Respond 409 "The request conflicts with the current state of the resource" (ErrorBody "failed_precondition" w (NonEmpty (OrUnknown e)))]

-- | The failure responses that all endpoints have, followed by @rest@.
type BaseResponses w nf rest =
  Respond 400 "Invalid request" (ErrorBody "invalid_request" w (NonEmpty (OrUnknown Violation)))
    ': WithHeaders
         '[Header "WWW-Authenticate" Challenge]
         (ErrorBody "unauthenticated" w (OrUnknown AuthenticationError))
         (Respond 401 "Missing or invalid auth token" (ErrorBody "unauthenticated" w (OrUnknown AuthenticationError)))
    ': Respond 402 "The current plan does not include this operation" (ErrorBody "payment_required" w (OrUnknown PaymentError))
    ': Respond 403 "Insufficient permissions" (ErrorBody "permission_denied" w (OrUnknown PermissionError))
    ': Respond 404 "Resource not found" (ErrorBody "not_found" w (OrUnknown nf))
    ': Respond 405 "Method not allowed for this path" (ErrorBody "method_not_allowed" w ())
    ': Respond 406 "No acceptable media type is available" (ErrorBody "not_acceptable" w ())
    ': Respond 413 "Request body too large" (ErrorBody "payload_too_large" w (OrUnknown PayloadLimit))
    ': Respond 415 "Unsupported media type or content encoding" (ErrorBody "unsupported_media_type" w ())
    ': WithHeaders
         '[Header "Retry-After" RetryAfter]
         (ErrorBody "rate_limited" w (), RetryAfter)
         (Respond 429 "Too many requests" (ErrorBody "rate_limited" w ()))
    ': Respond 500 "Internal server error" (ErrorBody "internal" w ())
    ': WithHeaders
         '[Header "Retry-After" RetryAfter]
         (ErrorBody "unavailable" w (), RetryAfter)
         (Respond 503 "Service temporarily unavailable" (ErrorBody "unavailable" w ()))
    ': rest

-- | A request body that the server did not decode yet. @a@ is the type that the
-- client sends.
--
-- Servant decodes a request body before it calls the handler. With this type, the
-- handler can first check the access, and then decode the body. Thus a client
-- without access does not get errors about the body.
newtype Unchecked a = Unchecked Value
  deriving stock (Eq, Show)

-- | Make a request body in a client.
unchecked :: (ToJSON a) => a -> Unchecked a
unchecked = Unchecked . toJSON

-- | The JSON that the client sent.
uncheckedValue :: Unchecked a -> Value
uncheckedValue (Unchecked found) = found

instance ToJSON (Unchecked a) where
  toJSON = uncheckedValue

instance FromJSON (Unchecked a) where
  parseJSON = pure . Unchecked

-- * Success

-- | A cursor that continues a paginated list.
newtype Cursor = Cursor Text
  deriving stock (Eq, Ord, Show, Generic)
  deriving anyclass (NFData)

instance ToJSON Cursor where
  toJSON (Cursor text) = String text

instance FromJSON Cursor where
  parseJSON = withText "Cursor" (pure . Cursor)

-- | Whether a successful response has another page.
data Pagination
  = -- | There are no more pages, or the endpoint does not return a list.
    FinalPage
  | -- | Use this cursor to get the next page.
    NextPage Cursor
  deriving stock (Eq, Show, Generic)
  deriving anyclass (NFData)

-- | The cursor of a pagination value, if there is another page.
paginationCursor :: Pagination -> Maybe Cursor
paginationCursor = \case
  FinalPage -> Nothing
  NextPage cursor -> Just cursor

-- | A successful response.
data Success w a = Success
  { successData :: a,
    successPagination :: Pagination,
    successWarnings :: Warnings w
  }
  deriving stock (Eq, Show, Functor, Generic)
  deriving anyclass (NFData)

-- | A success without a cursor and without warnings.
success :: a -> Success w a
success result = Success result FinalPage mempty

instance (Code w, ToJSON a) => ToJSON (Success w a) where
  toJSON (Success result pagination warnings) =
    object $
      ["data" .= result]
        <> ["next_cursor" .= cursor | cursor <- maybeToList (paginationCursor pagination)]
        <> ["warnings" .= warnings | not (null (warningList warnings))]

instance (Code w, FromJSON a) => FromJSON (Success w a) where
  parseJSON = withObject "Success" $ \obj ->
    Success
      <$> obj
      .: "data"
      <*> (maybe FinalPage NextPage <$> obj .:? "next_cursor")
      <*> (fromMaybe mempty <$> obj .:? "warnings")

-- * Failure

-- | Identifies one request. Support can use it to find the request in the logs.
newtype RequestId = RequestId UUID
  deriving newtype (Eq, Ord, Show, NFData, ToJSON, FromJSON, ToHttpApiData, FromHttpApiData)

-- | The value of the @Retry-After@ header: the number of seconds to wait.
newtype RetryAfter = RetryAfter Natural
  deriving newtype (Eq, Ord, Show, NFData, ToHttpApiData, FromHttpApiData)

-- | The value of the @WWW-Authenticate@ header in a 401 response (RFC 6750,
-- section 3).
data Challenge
  = -- | The request has no credential.
    BearerChallenge
  | -- | The request has a credential, but the server does not accept it.
    InvalidTokenChallenge
  deriving stock (Eq, Show, Enum, Bounded)

instance ToHttpApiData Challenge where
  toUrlPiece = \case
    BearerChallenge -> "Bearer realm=\"cachix\""
    InvalidTokenChallenge -> "Bearer realm=\"cachix\", error=\"invalid_token\""

instance FromHttpApiData Challenge where
  parseUrlPiece found =
    maybeToRight ("Unknown challenge: " <> found) $
      find ((== found) . toUrlPiece) [minBound .. maxBound :: Challenge]

-- | The @WWW-Authenticate@ header for an authentication error.
challenge :: OrUnknown AuthenticationError -> Challenge
challenge = \case
  Known CredentialMissing -> BearerChallenge
  Known CredentialInvalid -> InvalidTokenChallenge
  Known CredentialExpired -> InvalidTokenChallenge
  Known CredentialRevoked -> InvalidTokenChallenge
  Unknown _ -> InvalidTokenChallenge
  DecodeFailed _ _ -> InvalidTokenChallenge

-- | A failed response: the reason, and the fields that all failures have.
data FailureResponse w nf e = FailureResponse
  { failureRequestId :: RequestId,
    failureReason :: Failure nf e,
    failureWarnings :: Warnings w
  }

deriving stock instance (Eq w, Eq nf, Eq (Preconditions e)) => Eq (FailureResponse w nf e)

deriving stock instance (Show w, Show nf, Show (Preconditions e)) => Show (FailureResponse w nf e)

-- | The contents of 'FailedPrecondition'. If an endpoint has no state errors (@e@
-- is 'Void'), this is also 'Void', so that no one can make that failure.
type family Preconditions e where
  Preconditions Void = Void
  Preconditions e = NonEmpty (OrUnknown e)

-- | Why a request failed. Each constructor is one HTTP status.
--
-- The order of the constructors must be the same as the order of
-- 'FailureResponses'.
data Failure nf e
  = InvalidRequest (NonEmpty (OrUnknown Violation))
  | Unauthenticated (OrUnknown AuthenticationError)
  | PaymentRequired (OrUnknown PaymentError)
  | PermissionDenied (OrUnknown PermissionError)
  | NotFound (OrUnknown nf)
  | MethodNotAllowed
  | NotAcceptable
  | ContentTooLarge (OrUnknown PayloadLimit)
  | UnsupportedMediaType
  | RateLimited RetryAfter
  | Internal
  | Unavailable RetryAfter
  | -- | Must be last, because 'FailureResponses' omits the last response if @e@ is
    -- 'Void'.
    FailedPrecondition (Preconditions e)
  deriving stock (Generic)

deriving stock instance (Eq nf, Eq (Preconditions e)) => Eq (Failure nf e)

deriving stock instance (Show nf, Show (Preconditions e)) => Show (Failure nf e)

instance GSOP.Generic (Failure nf e)

-- | The JSON body of a failure. @t@ is the value of the @type@ field, such as
-- @"not_found"@. @x@ is the Haskell type of the errors, or @()@ if the only error
-- has no details.
data ErrorBody (t :: Symbol) w x = ErrorBody RequestId x (Warnings w)
  deriving stock (Eq, Show)

-- | Converts the errors of a failure to and from the @errors@ field. @t@ and @x@ are
-- the same as in 'ErrorBody'.
class (KnownSymbol t) => ErrorPayload (t :: Symbol) x where
  toErrors :: x -> NonEmpty RawError

  -- | Rejects a response whose @errors@ list has the wrong length, or whose
  -- error cannot be decoded. An error with a code that this version does not
  -- have becomes 'Unknown'; a known code with malformed fields becomes
  -- 'DecodeFailed'.
  fromErrors :: NonEmpty RawError -> Either Text x

instance (KnownSymbol t, Code code) => ErrorPayload t (OrUnknown code) where
  toErrors = pure . orUnknownError
  fromErrors errors = case errors of
    raw :| [] -> Right (fromRawError raw)
    _ -> Left (cardinalityError @t 1 (length errors))

instance (KnownSymbol t, Code code) => ErrorPayload t (NonEmpty (OrUnknown code)) where
  toErrors = fmap orUnknownError
  fromErrors = Right . fmap fromRawError

-- | A failure with one error that has no details. The @code@ of the error is the same
-- as the @type@ of the failure.
instance (FixedMessage t) => ErrorPayload t () where
  toErrors () = pure RawError {code = typeName @t, message = fixedMessage @t, fields = mempty}
  fromErrors errors = case errors of
    _ :| [] -> Right ()
    _ -> Left (cardinalityError @t 1 (length errors))

cardinalityError :: forall t. (KnownSymbol t) => Int -> Int -> Text
cardinalityError expected actual =
  "Expected exactly "
    <> show expected
    <> " error for "
    <> typeName @t
    <> ", got "
    <> show actual

-- | The message of a failure that has no details.
class (KnownSymbol t) => FixedMessage (t :: Symbol) where
  fixedMessage :: Text

instance FixedMessage "method_not_allowed" where
  fixedMessage = "This method is not allowed for this path. See the Allow header for the supported methods."

instance FixedMessage "not_acceptable" where
  fixedMessage = "Responses are only available as application/json. Set the Accept header to application/json or omit it."

instance FixedMessage "unsupported_media_type" where
  fixedMessage = "The request body must be application/json, without a Content-Encoding."

instance FixedMessage "rate_limited" where
  fixedMessage = "Too many requests. Retry after the number of seconds in the Retry-After header."

instance FixedMessage "internal" where
  fixedMessage = "Internal server error. Retry the request. If the problem persists, contact support and include the request ID."

instance FixedMessage "unavailable" where
  fixedMessage = "The service is temporarily unavailable. Retry after the number of seconds in the Retry-After header."

typeName :: forall t. (KnownSymbol t) => Text
typeName = toS (symbolVal (Proxy :: Proxy t))

instance (Code w, ErrorPayload t x) => ToJSON (ErrorBody t w x) where
  toJSON (ErrorBody requestId payload warnings) =
    object $
      [ "type" .= typeName @t,
        "message" .= summary errors,
        "request_id" .= requestId,
        "errors" .= errors
      ]
        <> ["warnings" .= warnings | not (null (warningList warnings))]
    where
      errors = toErrors @t payload
      summary = \case
        RawError {message} :| [] -> message
        several -> "The request has " <> show (length several) <> " errors. See 'errors' for details."

instance (Code w, ErrorPayload t x) => FromJSON (ErrorBody t w x) where
  parseJSON = withObject "Failure" $ \obj -> do
    kind <- obj .: "type"
    unless (kind == typeName @t) $
      Prelude.fail ("Expected the type " <> toS (typeName @t) <> ", got " <> toS kind)
    errors <- maybe (Prelude.fail "Expected at least one error") pure . nonEmpty =<< obj .: "errors"
    payload <- either (Prelude.fail . toS) pure (fromErrors @t errors)
    ErrorBody
      <$> obj
      .: "request_id"
      <*> pure payload
      <*> (fromMaybe mempty <$> obj .:? "warnings")

-- | Adds the @WWW-Authenticate@ header to a 401 response. The header depends on the
-- error. See 'challenge'.
instance AsHeaders '[Challenge] (ErrorBody t w (OrUnknown AuthenticationError)) (ErrorBody t w (OrUnknown AuthenticationError)) where
  toHeaders body@(ErrorBody _ found _) = (I (challenge found) :* Nil, body)
  fromHeaders (_, body) = body

-- * From a failure to its response

-- | Converts one constructor of 'Failure' to and from its response. @xs@ has the types
-- of the constructor fields, and @r@ is the response.
class FailureConstructor w (xs :: [Type]) (r :: Type) where
  toResponse :: RequestId -> Warnings w -> NP I xs -> ResponseType r
  fromResponse :: ResponseType r -> (RequestId, Warnings w, NP I xs)

instance FailureConstructor w '[x] (Respond status description (ErrorBody t w x)) where
  toResponse requestId warnings (I payload :* Nil) = ErrorBody requestId payload warnings
  fromResponse (ErrorBody requestId payload warnings) = (requestId, warnings, I payload :* Nil)

instance FailureConstructor w '[] (Respond status description (ErrorBody t w ())) where
  toResponse requestId warnings Nil = ErrorBody requestId () warnings
  fromResponse (ErrorBody requestId () warnings) = (requestId, warnings, Nil)

instance FailureConstructor w '[x] (WithHeaders headers (ErrorBody t w x) response) where
  toResponse requestId warnings (I payload :* Nil) = ErrorBody requestId payload warnings
  fromResponse (ErrorBody requestId payload warnings) = (requestId, warnings, I payload :* Nil)

instance FailureConstructor w '[h] (WithHeaders headers (ErrorBody t w (), h) response) where
  toResponse requestId warnings (I header :* Nil) = (ErrorBody requestId () warnings, header)
  fromResponse (ErrorBody requestId () warnings, header) = (requestId, warnings, I header :* Nil)

-- | Converts all constructors of 'Failure' to and from the list of responses. The first
-- constructor gets the first response, and so on.
--
-- 'Servant.API.MultiVerb.GenericAsUnion' does the same, but it cannot add the request
-- id and the warnings to each response.
class FailureConstructors w (xss :: [[Type]]) (rs :: [Type]) where
  toFailureUnion :: RequestId -> Warnings w -> SOP I xss -> Union (ResponseTypes rs)
  fromFailureUnion :: Union (ResponseTypes rs) -> (RequestId, Warnings w, SOP I xss)

instance FailureConstructors w '[] '[] where
  toFailureUnion _ _ (SOP found) = case found of {}
  fromFailureUnion found = case found of {}

-- | For an endpoint without state errors: the last constructor, 'FailedPrecondition',
-- has no response.
instance FailureConstructors w '[ '[Void]] '[] where
  toFailureUnion _ _ = \case
    SOP (Z (I impossible :* Nil)) -> absurd impossible
    SOP (S found) -> case found of {}
  fromFailureUnion found = case found of {}

instance (FailureConstructor w xs r, FailureConstructors w xss rs) => FailureConstructors w (xs ': xss) (r ': rs) where
  toFailureUnion requestId warnings = \case
    SOP (Z fields) -> Z (I (toResponse @w @xs @r requestId warnings fields))
    SOP (S rest) -> S (toFailureUnion @w @xss @rs requestId warnings (SOP rest))
  fromFailureUnion = \case
    Z (I found) -> case fromResponse @w @xs @r found of
      (requestId, warnings, fields) -> (requestId, warnings, SOP (Z fields))
    S rest -> case fromFailureUnion @w @xss @rs rest of
      (requestId, warnings, SOP fields) -> (requestId, warnings, SOP (S fields))

instance
  (GSOP.Generic (Failure nf e), FailureConstructors w (GSOP.Code (Failure nf e)) rs) =>
  AsUnion rs (FailureResponse w nf e)
  where
  toUnion (FailureResponse requestId reason warnings) =
    toFailureUnion @w @(GSOP.Code (Failure nf e)) @rs requestId warnings (GSOP.from reason)
  fromUnion found = case fromFailureUnion @w @(GSOP.Code (Failure nf e)) @rs found of
    (requestId, warnings, reason) -> FailureResponse requestId (GSOP.to reason) warnings

instance
  (ResponseType r ~ Success w a, AsUnion rs (FailureResponse w nf e)) =>
  AsUnion (r ': rs) (Either (FailureResponse w nf e) (Success w a))
  where
  toUnion = either (S . toUnion @rs) (Z . I)
  fromUnion = \case
    Z (I ok) -> Right ok
    S rest -> Left (fromUnion @rs rest)
