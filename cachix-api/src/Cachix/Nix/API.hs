{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE TypeOperators #-}

-- | The routes that Nix itself calls on a binary cache.
--
-- This module has only the build trace route. The older routes, such as the one for
-- narinfo files, are in "Cachix.API".
module Cachix.Nix.API
  ( API (..),
    IfNoneMatch (..),
    ETag (..),
    CacheControl (..),
  )
where

import Cachix.API (CachixAuth)
import Cachix.API.V3.CacheName (CacheName)
import Cachix.Nix.BuildTrace (BuildTraceFile, BuildTraceValue)
import Cachix.Nix.StorePath (DerivationBasename)
import Cachix.Types.Servant (Head)
import Protolude
import Servant.API (Capture, FromHttpApiData, Get, Header, Headers, JSON, ToHttpApiData, (:-), (:>))

-- | The raw @If-None-Match@ header value. The value may be @*@ or a list of
-- entity tags, so it is kept as text rather than parsed here.
newtype IfNoneMatch = IfNoneMatch Text
  deriving newtype (Eq, Ord, Show, NFData, FromHttpApiData, ToHttpApiData)

-- | The raw @ETag@ header value, including any weak-validator prefix or quotes.
newtype ETag = ETag Text
  deriving newtype (Eq, Ord, Show, NFData, FromHttpApiData, ToHttpApiData)

-- | The raw @Cache-Control@ header value.
newtype CacheControl = CacheControl Text
  deriving newtype (Eq, Ord, Show, NFData, FromHttpApiData, ToHttpApiData)

data API route = API
  { -- | Check whether a build trace exists without transferring the response body.
    -- Listed before 'getBuildTrace' so servant-server dispatches HEAD requests
    -- here instead of matching GET's automatic GET/HEAD fallback.
    headBuildTrace ::
      route
        :- CachixAuth
          :> "cache"
          :> Capture "name" CacheName
          :> "build-trace-v2"
          :> Capture "drvBasename" DerivationBasename
          :> Capture "outputFile" BuildTraceFile
          :> Head,
    -- | Get the build trace of one derivation output. Nix 2.35 and later request the
    -- path @build-trace-v2\/\<drv\>\/\<output\>.doi@.
    getBuildTrace ::
      route
        :- CachixAuth
          :> "cache"
          :> Capture "name" CacheName
          :> "build-trace-v2"
          :> Capture "drvBasename" DerivationBasename
          :> Capture "outputFile" BuildTraceFile
          :> Header "If-None-Match" IfNoneMatch
          :> Get '[JSON] (Headers '[Header "ETag" ETag, Header "Cache-Control" CacheControl] BuildTraceValue)
  }
  deriving (Generic)
