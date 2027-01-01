{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors #-}

-- | The errors and warnings that only the build trace endpoints give. See
-- "Cachix.API.V3.Codes" for the format and for the shared codes.
module Cachix.API.V3Alpha.BuildTraces.Codes
  ( PublishWarning (..),
    PublishNotFound (..),
    PublishPrecondition (..),
    BuildTraceError (..),
  )
where

import Cachix.API.V3.CacheName (CacheName, renderCacheName)
import Cachix.API.V3.Codes (Code (..), Location, RouteNotFound)
import Cachix.Nix.Signature (KeyName, renderKeyName)
import Cachix.Nix.StorePath (Basename, DerivationBasename, renderBasename, renderDerivationBasename)
import Protolude hiding (Location)

-- | A warning about a request to publish build traces.
data PublishWarning
  = -- | The server did not use this signature, because it is not a valid
    -- signature from the signing key of the cache.
    SignatureIgnored {location :: Location, keyName :: KeyName}
  deriving stock (Eq, Show, Generic)
  deriving anyclass (NFData)

instance Code PublishWarning where
  codeMessage SignatureIgnored {keyName} =
    "The signature from '" <> renderKeyName keyName <> "' was ignored because it is not a valid signature from the cache's signing key."

-- | Why a request to publish build traces gets status 404.
data PublishNotFound
  = PublishRouteNotFound RouteNotFound
  | -- | The cache does not exist, or the credential has no access to it. The
    -- server does not tell the client which one is true.
    CacheNotFound {cache :: CacheName}
  deriving stock (Eq, Show, Generic)
  deriving anyclass (NFData)

instance Code PublishNotFound where
  codeMessage = \case
    PublishRouteNotFound route -> codeMessage route
    CacheNotFound {cache} -> "Cache '" <> renderCacheName cache <> "' does not exist, or the auth token does not have access to it."

-- | Why the cache cannot accept build traces now (status 409).
data PublishPrecondition
  = -- | The cache has no signing key.
    SigningKeyMissing {cache :: CacheName}
  deriving stock (Eq, Show, Generic)
  deriving anyclass (NFData)

instance Code PublishPrecondition where
  codeMessage SigningKeyMissing {cache} = "Cache '" <> renderCacheName cache <> "' has no signing key. Add a signing key, then publish the build traces again."

-- | Why the server rejected one build trace of a request. The server can still
-- store the other build traces.
data BuildTraceError
  = -- | The cache already has a build trace for this key, with a different output
    -- path. The field has the output basename that the cache keeps.
    KeyConflict {existingOutBasename :: Basename}
  | -- | The cache already has a build trace for the same derivation hash and
    -- output name, with a different derivation basename.
    DerivationConflict {existingDrvBasename :: DerivationBasename}
  | -- | The build trace has no valid signature from the signing key of the cache.
    InvalidSignature
  deriving stock (Eq, Show, Generic)
  deriving anyclass (NFData)

instance Code BuildTraceError where
  codeMessage = \case
    KeyConflict {existingOutBasename} -> "The cache already has a build trace for this key with a different output path: '" <> renderBasename existingOutBasename <> "'."
    DerivationConflict {existingDrvBasename} -> "The cache already has a build trace for this derivation hash and output with a different derivation basename: '" <> renderDerivationBasename existingDrvBasename <> "'."
    InvalidSignature -> "The build trace has no valid signature from the cache's signing key."
