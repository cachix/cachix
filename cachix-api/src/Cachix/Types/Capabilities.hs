{-# LANGUAGE DeriveTraversable #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}

-- | The optional features that the server offers for a resource, such as a binary
-- cache. A client must check for a capability before it uses the feature.
--
-- The JSON is an object. Each key is the name of a capability, and each value is an
-- object with its parameters. The object is empty if there are no parameters:
--
-- > { "publish-build-traces-alpha": {} }
module Cachix.Types.Capabilities
  ( -- * Names
    CapabilityName (..),
    publishBuildTraces,

    -- * Capabilities
    Capabilities,
    CapabilityLookup (..),
    capability,
    flag,
    hasCapability,
    capabilityParams,
    capabilityNames,
    toList,
    malformedCapabilities,
    partitionCapabilities,
    foldCapabilities,
    foldCapabilityParams,

    -- * Deprecation metadata
    CapabilityDeprecation (..),
    capabilityDeprecation,
    capabilityDeprecationLookup,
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
import qualified Prelude

-- | The name of a feature, such as @publish-build-traces-alpha@.
newtype CapabilityName = CapabilityName {renderCapabilityName :: Text}
  deriving stock (Eq, Ord, Show)
  deriving newtype (NFData, FromJSON, ToJSON, FromJSONKey, ToJSONKey)

-- | The cache accepts build traces, dependency edges, and missing-trace queries at
-- @POST \/api\/v3-alpha\/cache\/{cache}\/build-traces@ and
-- @POST \/api\/v3-alpha\/cache\/{cache}\/build-traces\/missing@.
publishBuildTraces :: CapabilityName
publishBuildTraces = CapabilityName "publish-build-traces-alpha"

-- | The result of looking up and decoding a capability.
data CapabilityLookup a
  = -- | The server does not advertise this capability.
    NotOffered
  | -- | The capability is advertised, but its value or parameters are invalid.
    InvalidParams Text
  | -- | The capability is advertised and its parameters decoded successfully.
    Offered a
  deriving stock (Eq, Ord, Show, Functor, Foldable, Traversable)

-- | A set of capabilities with their parameters.
--
-- Values are stored as received so malformed entries are not silently dropped.
-- Use 'capabilityParams' to decode a capability, or 'partitionCapabilities' /
-- 'malformedCapabilities' to inspect entries whose parameters are not objects.
newtype Capabilities = Capabilities (Map CapabilityName Value)
  deriving stock (Eq, Show)
  deriving newtype (NFData)

-- | If both sides have a capability, the result has the parameters of the left side.
instance Semigroup Capabilities where
  Capabilities a <> Capabilities b = Capabilities (Map.union a b)

instance Monoid Capabilities where
  mempty = Capabilities Map.empty

-- | One capability with parameters.
capability :: CapabilityName -> Object -> Capabilities
capability name = Capabilities . Map.singleton name . Object

-- | One capability without parameters.
flag :: CapabilityName -> Capabilities
flag name = capability name mempty

-- | Whether the server advertises the capability with object parameters.
-- A malformed non-object entry is not considered offered.
hasCapability :: CapabilityName -> Capabilities -> Bool
hasCapability name (Capabilities capabilities) =
  case Map.lookup name capabilities of
    Just (Object _) -> True
    _ -> False

-- | Decode the parameters of a capability.
--
-- 'NotOffered' if the server does not advertise the capability,
-- 'InvalidParams' if its entry is malformed or its parameters do not decode,
-- and 'Offered' with the decoded value otherwise.
capabilityParams :: (FromJSON a) => CapabilityName -> Capabilities -> CapabilityLookup a
capabilityParams name (Capabilities capabilities) =
  maybe NotOffered (capabilityLookupFromValue name) (Map.lookup name capabilities)

capabilityLookupFromValue :: (FromJSON a) => CapabilityName -> Value -> CapabilityLookup a
capabilityLookupFromValue name = \case
  Object parameters ->
    case parseEither parseJSON (Object parameters) of
      Left err -> InvalidParams (toS err)
      Right a -> Offered a
  value ->
    InvalidParams $
      "Capability '"
        <> renderCapabilityName name
        <> "' expects an object of parameters, got "
        <> valueKind value

valueKind :: Value -> Text
valueKind = \case
  Null -> "null"
  Bool _ -> "a boolean"
  Number _ -> "a number"
  String _ -> "a string"
  Array _ -> "an array"
  Object _ -> "an object"

-- | All advertised capability names, including entries with malformed values.
capabilityNames :: Capabilities -> [CapabilityName]
capabilityNames (Capabilities capabilities) = Map.keys capabilities

-- | Raw capability entries, preserving malformed values.
toList :: Capabilities -> [(CapabilityName, Value)]
toList (Capabilities capabilities) = Map.toList capabilities

-- | Partition entries into well-formed parameter objects and malformed values.
partitionCapabilities :: Capabilities -> ([(CapabilityName, Object)], [(CapabilityName, Value)])
partitionCapabilities (Capabilities capabilities) =
  Map.foldrWithKey step ([], []) capabilities
  where
    step name value (wellFormed, malformed) =
      case value of
        Object parameters -> ((name, parameters) : wellFormed, malformed)
        _ -> (wellFormed, (name, value) : malformed)

-- | Entries whose parameters are not a JSON object.
malformedCapabilities :: Capabilities -> [(CapabilityName, Value)]
malformedCapabilities = snd . partitionCapabilities

-- | Fold over all advertised entries, including malformed values.
foldCapabilities :: (CapabilityName -> Value -> r -> r) -> r -> Capabilities -> r
foldCapabilities step initial (Capabilities capabilities) =
  Map.foldrWithKey step initial capabilities

-- | Fold over all advertised entries with their typed lookup results.
foldCapabilityParams :: (FromJSON a) => (CapabilityName -> CapabilityLookup a -> r -> r) -> r -> Capabilities -> r
foldCapabilityParams step initial (Capabilities capabilities) =
  Map.foldrWithKey
    (\name value acc -> step name (capabilityLookupFromValue name value) acc)
    initial
    capabilities

-- | Optional deprecation metadata attached to an advertised capability object,
-- e.g. @{"publish-build-traces-alpha": {"deprecated": true, "sunset": "2026-07-01T00:00:00Z"}}@.
--
-- This type only represents deprecated capabilities; the wire @deprecated@ flag
-- is required to be @true@ when parsing and is always rendered as @true@.
data CapabilityDeprecation = CapabilityDeprecation
  { sunset :: Maybe UTCTime,
    message :: Maybe Text,
    docsUrl :: Maybe Text
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (NFData)

instance FromJSON CapabilityDeprecation where
  parseJSON = withObject "CapabilityDeprecation" $ \obj -> do
    status <- parseDeprecationStatus obj
    case status of
      Just dep -> pure dep
      Nothing -> Prelude.fail "Expected capability deprecation metadata with deprecated = true"

instance ToJSON CapabilityDeprecation where
  toJSON CapabilityDeprecation {sunset, message, docsUrl} =
    object $
      ["deprecated" .= True]
        <> ["sunset" .= s | Just s <- [sunset]]
        <> ["message" .= m | Just m <- [message]]
        <> ["docs_url" .= u | Just u <- [docsUrl]]

parseDeprecationStatus :: Object -> Parser (Maybe CapabilityDeprecation)
parseDeprecationStatus obj = do
  isDeprecated <- fromMaybe False <$> obj .:? "deprecated"
  if isDeprecated
    then Just <$> parseDeprecationFields obj
    else pure Nothing

parseDeprecationFields :: Object -> Parser CapabilityDeprecation
parseDeprecationFields obj =
  CapabilityDeprecation
    <$> obj
    .:? "sunset"
    <*> obj .:? "message"
    <*> obj .:? "docs_url"

-- | Return deprecation metadata for a capability when it is advertised with
-- @"deprecated": true@. Malformed deprecation metadata returns 'Nothing'.
capabilityDeprecation :: CapabilityName -> Capabilities -> Maybe CapabilityDeprecation
capabilityDeprecation name caps =
  case capabilityDeprecationLookup name caps of
    Offered dep -> Just dep
    NotOffered -> Nothing
    InvalidParams _ -> Nothing

-- | Typed lookup of a capability's deprecation metadata.
--
-- An advertised capability without @"deprecated": true@ yields 'NotOffered',
-- while malformed deprecation fields or a non-object value yield 'InvalidParams'.
capabilityDeprecationLookup :: CapabilityName -> Capabilities -> CapabilityLookup CapabilityDeprecation
capabilityDeprecationLookup name (Capabilities capabilities) =
  case Map.lookup name capabilities of
    Nothing -> NotOffered
    Just (Object obj) ->
      case parseEither parseDeprecationStatus obj of
        Left err -> InvalidParams (toS err)
        Right Nothing -> NotOffered
        Right (Just dep) -> Offered dep
    Just value ->
      InvalidParams $
        "Capability '"
          <> renderCapabilityName name
          <> "' expects an object of parameters, got "
          <> valueKind value

-- | Never fails, so that a capability with an unexpected format cannot break the
-- response that contains it. Malformed entries are retained and reported through
-- 'capabilityParams', 'malformedCapabilities', and 'partitionCapabilities'.
instance FromJSON Capabilities where
  parseJSON value@(Object _) = do
    capabilities <- parseJSON value :: Parser (Map CapabilityName Value)
    pure (Capabilities capabilities)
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
          { Swagger._schemaDescription = Just "Optional server capabilities and their parameters.",
            Swagger._schemaParamSchema = mempty {Swagger._paramSchemaType = Just Swagger.SwaggerObject},
            Swagger._schemaAdditionalProperties = Just (Swagger.AdditionalPropertiesSchema parameters)
          }

-- | An object of objects.
instance OpenApi.ToSchema Capabilities where
  declareNamedSchema _ = do
    parameters <- OpenApi.declareSchemaRef (Proxy :: Proxy Object)
    pure $
      OpenApi.NamedSchema (Just "Capabilities") $
        mempty
          { OpenApi._schemaDescription = Just "Optional server capabilities and their parameters.",
            OpenApi._schemaType = Just OpenApi.OpenApiObject,
            OpenApi._schemaAdditionalProperties = Just (OpenApi.AdditionalPropertiesSchema parameters)
          }
