{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE TypeOperators #-}

-- | The alpha version of the v3 HTTP API.
--
-- This module contains the HTTP API that is mounted under @/api\/v3-alpha@
-- while the v3 format is under evaluation. The generic response format is in
-- "Cachix.API.V3".
module Cachix.API.V3Alpha
  ( API (..),
    module Cachix.API.V3,
    module Cachix.API.V3Alpha.BuildTraces,
  )
where

import Cachix.API.V3
import Cachix.API.V3Alpha.BuildTraces
import Protolude
import Servant.API ((:-))

data API route = API
  { publishBuildTraces :: route :- PublishBuildTraces,
    missingBuildTraces :: route :- MissingBuildTraces
  }
  deriving (Generic)
