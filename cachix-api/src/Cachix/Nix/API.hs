{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeOperators #-}

-- | The routes that Nix itself calls on a binary cache.
--
-- This module has only the build trace route. The older routes, such as the one for
-- narinfo files, are in "Cachix.API".
module Cachix.Nix.API (API (..)) where

import Cachix.API (CachixAuth)
import Cachix.Nix.BuildTrace (BuildTraceFile, BuildTraceValue)
import Cachix.Nix.StorePath (DerivationBasename)
import Cachix.Types.Servant (Head)
import Protolude
import Servant.API (Capture, Get, Header, Headers, JSON, (:-), (:>))

data API route = API
  { -- | Get the build trace of one derivation output. Nix 2.35 and later request the
    -- path @build-trace-v2\/\<drv\>\/\<output\>.doi@.
    getBuildTrace ::
      route
        :- CachixAuth
          :> "cache"
          :> Capture "name" Text
          :> "build-trace-v2"
          :> Capture "drvPath" DerivationBasename
          :> Capture "outputFile" BuildTraceFile
          :> Header "If-None-Match" Text
          :> Get '[JSON] (Headers '[Header "ETag" Text, Header "Cache-Control" Text] BuildTraceValue),
    -- | Check whether a build trace exists without transferring the response body.
    headBuildTrace ::
      route
        :- CachixAuth
          :> "cache"
          :> Capture "name" Text
          :> "build-trace-v2"
          :> Capture "drvPath" DerivationBasename
          :> Capture "outputFile" BuildTraceFile
          :> Head
  }
  deriving (Generic)
