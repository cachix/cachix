{-# LANGUAGE GeneralizedNewtypeDeriving #-}

-- | Features that the server offers for a resource, such as a binary cache.
--
-- On the wire, capabilities are a JSON object from capability name to an
-- object of parameters:
--
-- > { "build-trace-v2": {} }
--
-- The rules:
--
-- * A capability is offered if and only if its name is present.
--   A missing @capabilities@ member means that nothing is offered.
-- * The parameters are always a JSON object.
--   A capability without parameters has @{}@.
--   A capability gains parameters by adding members, so the shape never changes.
-- * Names are lowercase kebab-case and end in a version, as in @<feature>-v<N>@.
--   A breaking change to a feature gets a new name.
--   The server can offer several versions of a feature at the same time.
-- * Clients ignore names that they do not know.
-- * A capability does not promise that a request succeeds.
--   Clients still handle the errors of each endpoint, and never fail an
--   operation because an optional feature failed.
-- * A resource reports its own effective capabilities.
--   The server computes them from the deployment, the account and the resource.
--   Clients never merge capabilities across resources.
module Cachix.Types.Capabilities
  ( -- * Names
    CapabilityName (..),
    buildTraceV2,

    -- * Capabilities
    Capabilities,
    capability,
    flag,
    hasCapability,
    capabilityParams,
    capabilityNames,
    toList,
  )
where

import Data.Aeson
  ( FromJSON (..),
    FromJSONKey,
    Object,
    ToJSON (..),
    ToJSONKey,
    Value (..),
    withObject,
  )
import Data.Aeson.Types (Parser, parseEither)
import qualified Data.Map.Strict as Map
import qualified Data.OpenApi as OpenApi
import qualified Data.Swagger as Swagger
import Protolude hiding (toList)

-- | The name of a capability.
-- The set of names is open: a client keeps the names that it does not know.
newtype CapabilityName = CapabilityName {renderCapabilityName :: Text}
  deriving stock (Eq, Ord, Show)
  deriving newtype (NFData, FromJSON, ToJSON, FromJSONKey, ToJSONKey)

-- | The binary cache serves and accepts build traces at
-- @build-trace-v2/<drv>/<output>.doi@, in the format of Nix 2.36 and later.
--
-- Publishing a trace still requires a signature by the signing key of the
-- cache: the client signs for a cache with a user-held key, and the server
-- signs for a managed cache.
buildTraceV2 :: CapabilityName
buildTraceV2 = CapabilityName "build-trace-v2"

-- | A set of capabilities, each with its parameters.
-- The constructor is hidden, so that the parameters are always an object.
newtype Capabilities = Capabilities (Map CapabilityName Object)
  deriving stock (Eq, Show)
  deriving newtype (NFData)

-- | Left-biased: the parameters of the left side win.
instance Semigroup Capabilities where
  Capabilities a <> Capabilities b = Capabilities (Map.union a b)

instance Monoid Capabilities where
  mempty = Capabilities Map.empty

-- | A single capability with parameters.
capability :: CapabilityName -> Object -> Capabilities
capability name = Capabilities . Map.singleton name

-- | A single capability without parameters.
flag :: CapabilityName -> Capabilities
flag name = capability name mempty

hasCapability :: CapabilityName -> Capabilities -> Bool
hasCapability name (Capabilities capabilities) = Map.member name capabilities

-- | Decode the parameters of a capability.
-- 'Nothing' if the capability is not offered.
capabilityParams :: (FromJSON a) => CapabilityName -> Capabilities -> Maybe (Either Text a)
capabilityParams name (Capabilities capabilities) =
  first toS . parseEither parseJSON . Object <$> Map.lookup name capabilities

capabilityNames :: Capabilities -> [CapabilityName]
capabilityNames (Capabilities capabilities) = Map.keys capabilities

toList :: Capabilities -> [(CapabilityName, Object)]
toList (Capabilities capabilities) = Map.toList capabilities

instance FromJSON Capabilities where
  parseJSON value = do
    capabilities <- parseJSON value :: Parser (Map CapabilityName Value)
    Capabilities <$> traverse (withObject "capability parameters" pure) capabilities

  -- A server that predates capabilities omits the member.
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
