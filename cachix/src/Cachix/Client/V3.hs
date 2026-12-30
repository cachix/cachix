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
    v3FailureToRetryAction,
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
import Cachix.Client.Retry
  ( clientErrorToRetryAction,
    httpRetryPolicy,
    overrideDelayWithRetryAfterSeconds,
  )
import Control.Retry (RetryAction (..), retryingDynamic)
import Data.Text qualified as T
import Data.Type.Equality (type (~))
import Data.UUID qualified as UUID
import Protolude
import Servant.API ((:>))
import Servant.API.Generic (ToServantApi, fromServant)
import Servant.Auth.Client ()
import Servant.Client.Streaming (AsClientT, ClientEnv, ClientError, ClientM, client, withClientM)

-- | The mounted v3-alpha HTTP API.
type PublicAPIV3 = "api" :> "v3-alpha" :> ToServantApi V3.API

-- | Servant client record for all v3 HTTP API endpoints.
v3Client :: V3.API (AsClientT ClientM)
v3Client = fromServant $ client (Proxy @PublicAPIV3)

-- | Execute a v3 API request with the standard HTTP retry policy.
--
-- Retries transient transport/HTTP 'ClientError's (via
-- 'clientErrorToRetryAction') as well as retryable v3 'FailureResponse's
-- ('RateLimited', 'Unavailable', and 'Internal'), honoring server
-- @Retry-After@ delays.
runV3 ::
  ClientEnv ->
  ClientM (Either (FailureResponse w nf e) (Success w a)) ->
  IO (Either ClientError (Either (FailureResponse w nf e) (Success w a)))
runV3 clientEnv req =
  retryingDynamic httpRetryPolicy checkResult $ const $ withClientM req clientEnv pure
  where
    checkResult _ (Left err) = clientErrorToRetryAction err
    checkResult _ (Right (Left FailureResponse {failureReason})) = v3FailureToRetryAction failureReason
    checkResult _ (Right (Right _)) = pure DontRetry

-- | Decide whether a decoded v3 'Failure' should be retried.
v3FailureToRetryAction :: (MonadIO m) => Failure nf e -> m RetryAction
v3FailureToRetryAction = \case
  RateLimited (RetryAfter secs) -> overrideDelayWithRetryAfterSeconds (fromIntegral secs)
  Unavailable (RetryAfter secs) -> overrideDelayWithRetryAfterSeconds (fromIntegral secs)
  Internal -> pure ConsultPolicy
  _ -> pure DontRetry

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
