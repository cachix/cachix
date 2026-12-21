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
          :> Get '[JSON] (Headers '[Header "Cache-Control" Text] BuildTraceValue)
  }
  deriving (Generic)
