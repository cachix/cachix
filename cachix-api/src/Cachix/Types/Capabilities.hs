{-# LANGUAGE GeneralizedNewtypeDeriving #-}

-- | The optional features that the server offers for a resource, such as a binary
-- cache. A client must check for a capability before it uses the feature.
--
-- The JSON is an object. Each key is the name of a capability, and each value is an
-- object with its parameters. The object is empty if there are no parameters:
--
-- > { "publish-build-traces": {} }
module Cachix.Types.Capabilities
  ( -- * Names
    CapabilityName (..),
    publishBuildTraces,
    buildTraceDependencies,

    -- * Capabilities
    Capabilities,
    capability,
    flag,
    hasCapability,
    capabilityParams,
    capabilityNames,
    toList,

    -- * Deprecation metadata
    CapabilityDeprecation (..),
    capabilityDeprecation,
  )
where

import Data.Aeson
  ( FromJSON (..),
    FromJSONKey,
    Object,
    ToJSON (..),
    ToJSONKey,
    Value (..),
    object,
    withObject,
    (.:?),
    (.=),
  )
import Data.Aeson.Types (Parser, parseEither)
import qualified Data.Map.Strict as Map
import qualified Data.OpenApi as OpenApi
import qualified Data.Swagger as Swagger
import Data.Time.Clock (UTCTime)
import Protolude hiding (toList)

-- | The name of a feature, such as @publish-build-traces@.
newtype CapabilityName = CapabilityName {renderCapabilityName :: Text}
  deriving stock (Eq, Ord, Show)
  deriving newtype (NFData, FromJSON, ToJSON, FromJSONKey, ToJSONKey)

-- | The cache accepts build traces at @POST \/api\/v3-alpha\/cache\/{cache}\/build-traces@.
publishBuildTraces :: CapabilityName
publishBuildTraces = CapabilityName "publish-build-traces-alpha"

-- | The cache accepts build trace dependency edges, missing-trace queries at
-- @POST \/api\/v3-alpha\/cache\/{cache}\/build-traces\/missing@, and @buildTraceRoots@ on pin.
buildTraceDependencies :: CapabilityName
buildTraceDependencies = CapabilityName "build-trace-dependencies-alpha"

-- | A set of capabilities with their parameters.
newtype Capabilities = Capabilities (Map CapabilityName Object)
  deriving stock (Eq, Show)
  deriving newtype (NFData)

-- | If both sides have a capability, the result has the parameters of the left side.
instance Semigroup Capabilities where
  Capabilities a <> Capabilities b = Capabilities (Map.union a b)

instance Monoid Capabilities where
  mempty = Capabilities Map.empty

-- | One capability with parameters.
capability :: CapabilityName -> Object -> Capabilities
capability name = Capabilities . Map.singleton name

-- | One capability without parameters.
flag :: CapabilityName -> Capabilities
flag name = capability name mempty

hasCapability :: CapabilityName -> Capabilities -> Bool
hasCapability name (Capabilities capabilities) = Map.member name capabilities

-- | Decode the parameters of a capability. 'Nothing' if the server does not offer the
-- capability, and 'Left' if the parameters do not decode.
capabilityParams :: (FromJSON a) => CapabilityName -> Capabilities -> Maybe (Either Text a)
capabilityParams name (Capabilities capabilities) =
  first toS . parseEither parseJSON . Object <$> Map.lookup name capabilities

capabilityNames :: Capabilities -> [CapabilityName]
capabilityNames (Capabilities capabilities) = Map.keys capabilities

toList :: Capabilities -> [(CapabilityName, Object)]
toList (Capabilities capabilities) = Map.toList capabilities

-- | Optional deprecation metadata attached to an advertised capability object,
-- e.g. @{"publish-build-traces-alpha": {"deprecated": true, "sunset": "2026-07-01T00:00:00Z"}}@.
data CapabilityDeprecation = CapabilityDeprecation
  { deprecated :: Bool,
    sunset :: Maybe UTCTime,
    message :: Maybe Text,
    docsUrl :: Maybe Text
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (NFData)

instance FromJSON CapabilityDeprecation where
  parseJSON = withObject "CapabilityDeprecation" $ \obj ->
    CapabilityDeprecation
      <$> (fromMaybe False <$> obj .:? "deprecated")
      <*> obj .:? "sunset"
      <*> obj .:? "message"
      <*> obj .:? "docs_url"

instance ToJSON CapabilityDeprecation where
  toJSON CapabilityDeprecation {deprecated, sunset, message, docsUrl} =
    object $
      ["deprecated" .= deprecated]
        <> ["sunset" .= s | Just s <- [sunset]]
        <> ["message" .= m | Just m <- [message]]
        <> ["docs_url" .= u | Just u <- [docsUrl]]

-- | Return deprecation metadata for a capability when it is advertised with
-- @"deprecated": true@.
capabilityDeprecation :: CapabilityName -> Capabilities -> Maybe CapabilityDeprecation
capabilityDeprecation name caps =
  case capabilityParams name caps of
    Just (Right dep) | deprecated dep -> Just dep
    _ -> Nothing

-- | Never fails, so that a capability with an unexpected format cannot break the
-- response that contains it. The decoder ignores such a capability.
instance FromJSON Capabilities where
  parseJSON value@(Object _) = do
    capabilities <- parseJSON value :: Parser (Map CapabilityName Value)
    pure $ Capabilities $ Map.mapMaybe (\case Object parameters -> Just parameters; _ -> Nothing) capabilities
  parseJSON _ = pure mempty

  -- A server that predates capabilities omits the field.
  omittedField = Just mempty

instance ToJSON Capabilities where
  toJSON (Capabilities capabilities) = toJSON capabilities
  toEncoding (Capabilities capabilities) = toEncoding capabilities

-- | An object of objects.
instance Swagger.ToSchema Capabilities where
  declareNamedSchema _ = do
    parameters <- Swagger.declareSchemaRef (Proxy :: Proxy Object)
    pure $
      Swagger.NamedSchema (Just "Capabilities") $
        mempty
          { Swagger._schemaParamSchema = mempty {Swagger._paramSchemaType = Just Swagger.SwaggerObject},
            Swagger._schemaAdditionalProperties = Just (Swagger.AdditionalPropertiesSchema parameters)
          }

-- | An object of objects.
instance OpenApi.ToSchema Capabilities where
  declareNamedSchema _ = do
    parameters <- OpenApi.declareSchemaRef (Proxy :: Proxy Object)
    pure $
      OpenApi.NamedSchema (Just "Capabilities") $
        mempty
          { OpenApi._schemaType = Just OpenApi.OpenApiObject,
            OpenApi._schemaAdditionalProperties = Just (OpenApi.AdditionalPropertiesSchema parameters)
          }
