-- | Generic types and response format of the v3 HTTP API.
--
-- "Cachix.API.V3.Response" describes the format of all responses. Each HTTP API
-- version has its own module with its endpoints, such as "Cachix.API.V3Alpha".
module Cachix.API.V3
  ( module Cachix.API.V3.CacheName,
    module Cachix.API.V3.Json,
    module Cachix.API.V3.Response,
  )
where

import Cachix.API.V3.CacheName
import Cachix.API.V3.Json
import Cachix.API.V3.Response
