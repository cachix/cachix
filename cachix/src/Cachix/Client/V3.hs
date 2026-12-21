{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}

-- | Typed client and error rendering helpers for the v3 HTTP API.
module Cachix.Client.V3
  ( PublicAPIV3,
    v3Client,
    runV3,
    renderCode,
    renderWarning,
    renderFailure,
    RenderPreconditions (..),
  )
where

import Cachix.API.V3 qualified as V3
import Cachix.API.V3.Codes
  ( Capped,
    Code (..),
    OrUnknown (..),
    RawError (..),
    Warning,
    cappedList,
  )
import Cachix.API.V3.Response
  ( Failure (..),
    FailureResponse (..),
    Preconditions,
    RequestId (..),
    RetryAfter (..),
    Success,
  )
import Cachix.Client.Retry (retryHttp)
import Data.Text qualified as T
import Data.Type.Equality (type (~))
import Data.UUID qualified as UUID
import Protolude
import Servant.API ((:>))
import Servant.API.Generic (ToServantApi, fromServant)
import Servant.Auth.Client ()
import Servant.Client.Streaming (AsClientT, ClientEnv, ClientError, ClientM, client, withClientM)

-- | The mounted v3 HTTP API.
--
-- For now, v3 routes live below @/api/v1@ beside the v1 routes.
type PublicAPIV3 = "api" :> "v1" :> ToServantApi V3.API

-- | Servant client record for all v3 HTTP API endpoints.
v3Client :: V3.API (AsClientT ClientM)
v3Client = fromServant $ client (Proxy @PublicAPIV3)

-- | Execute a v3 API request with the standard HTTP retry policy.
runV3 ::
  ClientEnv ->
  ClientM (Either (FailureResponse w nf e) (Success w a)) ->
  IO (Either ClientError (Either (FailureResponse w nf e) (Success w a)))
runV3 clientEnv req =
  retryHttp $ withClientM req clientEnv pure

-- | Render a known or unknown v3 error or warning code as human-readable text.
renderCode :: (Code c) => OrUnknown c -> Text
renderCode = \case
  Known err -> codeMessage err
  Unknown RawError {message} -> message

-- | Render a common or endpoint-specific v3 warning.
renderWarning :: (Code w) => OrUnknown (Warning w) -> Text
renderWarning = renderCode

-- | Render precondition error payloads for a v3 endpoint.
class RenderPreconditions e where
  renderPreconditions :: Preconditions e -> Text

instance RenderPreconditions Void where
  renderPreconditions = absurd

instance {-# OVERLAPPABLE #-} (Code e, Preconditions e ~ Capped (OrUnknown e)) => RenderPreconditions e where
  renderPreconditions = T.intercalate "; " . map renderCode . toList . cappedList

-- | Render a v3 'FailureResponse' as a human-readable message including its
-- @request_id@.
renderFailure :: forall w nf e. (Code nf, RenderPreconditions e) => FailureResponse w nf e -> Text
renderFailure FailureResponse {failureRequestId = RequestId reqId, failureReason} =
  summary <> " (request_id: " <> UUID.toText reqId <> ")"
  where
    summary = case failureReason of
      InvalidRequest errs ->
        T.intercalate "; " (map renderCode (toList (cappedList errs)))
      Unauthenticated err -> renderCode err
      PaymentRequired err -> renderCode err
      PermissionDenied err -> renderCode err
      NotFound err -> renderCode err
      MethodNotAllowed -> "Method not allowed."
      NotAcceptable -> "Not acceptable."
      ContentTooLarge err -> renderCode err
      UnsupportedMediaType -> "Unsupported media type."
      RateLimited (RetryAfter secs) -> "Rate limited; retry after " <> show secs <> "s."
      Internal -> "Internal server error."
      Unavailable (RetryAfter secs) -> "Service temporarily unavailable; retry after " <> show secs <> "s."
      FailedPrecondition errs -> renderPreconditions @e errs
