{-# LANGUAGE GeneralizedNewtypeDeriving #-}

-- | The name of a binary cache, such as @mycache@.
--
-- The type does not validate the name. The server answers a name that is not
-- valid in the same way as the name of a cache that does not exist.
module Cachix.API.V3.CacheName
  ( CacheName (..),
    renderCacheName,
  )
where

import Data.Aeson (FromJSON, ToJSON)
import Protolude
import Servant.API (FromHttpApiData, ToHttpApiData)

newtype CacheName = CacheName Text
  deriving newtype (Eq, Ord, Show, NFData, FromJSON, ToJSON, FromHttpApiData, ToHttpApiData)

renderCacheName :: CacheName -> Text
renderCacheName (CacheName name) = name
