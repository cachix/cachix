{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE TypeOperators #-}

-- | Version 3 of the Cachix HTTP API.
--
-- "Cachix.API.V3.Response" describes the format of all responses. Each resource has
-- its own module with its endpoints, such as "Cachix.API.V3.BuildTraces".
module Cachix.API.V3
  ( API (..),
    module Cachix.API.V3.BuildTraces,
    module Cachix.API.V3.CacheName,
    module Cachix.API.V3.Json,
    module Cachix.API.V3.Response,
  )
where

import Cachix.API.V3.BuildTraces
import Cachix.API.V3.CacheName
import Cachix.API.V3.Json
import Cachix.API.V3.Response
import Protolude
import Servant.API ((:-))

data API route = API
  { publishBuildTraces :: route :- PublishBuildTraces,
    missingBuildTraces :: route :- MissingBuildTraces
  }
  deriving (Generic)
