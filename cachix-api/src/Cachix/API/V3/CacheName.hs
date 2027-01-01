{-# LANGUAGE GeneralizedNewtypeDeriving #-}

-- | The name of a binary cache, such as @mycache@.
--
-- A valid cache name is non-empty, contains no path separators (@/@ or @\\@),
-- and contains no whitespace. 'mkCacheName' validates those rules, and the
-- 'FromJSON' and 'FromHttpApiData' instances use it when decoding wire values.
--
-- The raw 'CacheName' constructor remains exported for compatibility. Prefer
-- 'mkCacheName' in new code.
module Cachix.API.V3.CacheName
  ( CacheName (..),
    CacheNameError (..),
    mkCacheName,
    renderCacheName,
    renderCacheNameError,
  )
where

import Data.Aeson (FromJSON (..), ToJSON, withText)
import qualified Data.Text as T
import Protolude
import Servant.API (FromHttpApiData (..), ToHttpApiData)
import qualified Prelude

newtype CacheName = CacheName Text
  deriving newtype (Eq, Ord, Show, NFData, ToJSON, ToHttpApiData)

data CacheNameError
  = CacheNameEmpty
  | CacheNameContainsPathSeparator Char
  | CacheNameContainsWhitespace Char
  deriving (Eq, Show)

-- | Validate a cache name.
mkCacheName :: Text -> Either CacheNameError CacheName
mkCacheName name
  | T.null name = Left CacheNameEmpty
  | Just separator <- T.find (\c -> c == '/' || c == '\\') name =
      Left (CacheNameContainsPathSeparator separator)
  | Just whitespace <- T.find isSpace name =
      Left (CacheNameContainsWhitespace whitespace)
  | otherwise = Right (CacheName name)

renderCacheName :: CacheName -> Text
renderCacheName (CacheName name) = name

renderCacheNameError :: CacheNameError -> Text
renderCacheNameError = \case
  CacheNameEmpty -> "Cache name must not be empty"
  CacheNameContainsPathSeparator separator ->
    "Cache name must not contain path separator " <> T.pack (show (separator :: Char))
  CacheNameContainsWhitespace whitespace ->
    "Cache name must not contain whitespace " <> T.pack (show (whitespace :: Char))

instance FromJSON CacheName where
  parseJSON =
    withText "CacheName" $
      either (Prelude.fail . toS . renderCacheNameError) pure . mkCacheName

instance FromHttpApiData CacheName where
  parseUrlPiece =
    either (Left . renderCacheNameError) Right . mkCacheName
