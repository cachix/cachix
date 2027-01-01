{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeApplications #-}

-- | Servant client for the mounted v3-alpha HTTP API.
module Cachix.Client.V3Alpha
  ( PublicAPIV3Alpha,
    v3AlphaClient,
  )
where

import Cachix.API.V3Alpha qualified as V3Alpha
import Protolude
import Servant.API ((:>))
import Servant.API.Generic (ToServantApi, fromServant)
import Servant.Auth.Client ()
import Servant.Client.Streaming (AsClientT, ClientM, client)

-- | The mounted v3-alpha HTTP API.
type PublicAPIV3Alpha = "api" :> "v3-alpha" :> ToServantApi V3Alpha.API

-- | Servant client record for all v3-alpha HTTP API endpoints.
v3AlphaClient :: V3Alpha.API (AsClientT ClientM)
v3AlphaClient = fromServant $ client (Proxy @PublicAPIV3Alpha)
