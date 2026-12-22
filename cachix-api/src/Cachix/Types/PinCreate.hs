module Cachix.Types.PinCreate where

import Cachix.Nix.BuildTrace (BuildTraceKey)
import Data.Aeson (FromJSON (..), Options (..), ToJSON (..), defaultOptions, genericParseJSON, genericToJSON)
import qualified Data.OpenApi as OpenApi
import qualified Data.Swagger as Swagger
import Protolude

data Keep = Days Int | Revisions Int | Forever
  deriving (Show, Eq, Generic, NFData, ToJSON, FromJSON, OpenApi.ToSchema)

-- to support Keep with data constructor with arguments
instance Swagger.ToSchema Keep where
  declareNamedSchema = Swagger.genericDeclareNamedSchemaUnrestricted Swagger.defaultSchemaOptions

data PinCreate = PinCreate
  { name :: Text,
    storePath :: Text,
    artifacts :: [Text],
    keep :: Maybe Keep,
    buildTraceRoots :: Maybe [BuildTraceKey]
  }
  deriving (Show, Eq, Generic, Swagger.ToSchema, OpenApi.ToSchema)

pinCreateJsonOptions :: Options
pinCreateJsonOptions = defaultOptions {omitNothingFields = True}

instance ToJSON PinCreate where
  toJSON = genericToJSON pinCreateJsonOptions

instance FromJSON PinCreate where
  parseJSON = genericParseJSON pinCreateJsonOptions
