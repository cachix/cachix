{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DefaultSignatures #-}
{-# LANGUAGE DeriveTraversable #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE EmptyCase #-}
{-# LANGUAGE EmptyDataDeriving #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE NoFieldSelectors #-}

-- | The errors and warnings of the v3 HTTP API.
--
-- The API reports each error and each warning as a JSON object. The @code@
-- tells a program what happened, and the @message@ tells a person. Some codes
-- have more fields with details:
--
-- > {
-- >   "code": "payload_too_large",
-- >   "message": "The request body exceeds the limit of 1024 bytes.",
-- >   "limit_bytes": 1024
-- > }
--
-- This module has the 'Code' class, which converts Haskell types to and from
-- this format, and the errors and warnings that all endpoints share. An
-- endpoint defines its own codes in its own module, such as
-- "Cachix.API.V3Alpha.BuildTraces.Codes".
module Cachix.API.V3.Codes
  ( -- * Codes
    Code (..),
    CodeParseError (..),
    OrUnknown (..),
    RawError (..),
    toRawError,
    fromRawError,
    orUnknownError,
    GCode,

    -- * Lists of errors and warnings
    single,
    Warnings,
    toWarnings,
    commonWarnings,
    warningList,

    -- * Codes of each endpoint
    AuthenticationError (..),
    PermissionError (..),
    Permission (..),
    fromPermission,
    toPermission,
    permissionText,
    resourceKindText,
    Resource (..),
    ResourceKind (..),
    PaymentError,
    PayloadLimit (..),
    RouteNotFound (..),
    Violation (..),
    Problem (..),
    CommonWarning (..),
    Warning (..),

    -- * Locations
    Location (..),
    Pointer (..),
    Segment (..),
    renderPointer,
    parsePointer,
  )
where

import Cachix.API.V3.Json (Wire (..), codeOptions)
import qualified Cachix.Types.Permission as Types
import Data.Aeson
  ( FromJSON (..),
    Options (..),
    ToJSON (..),
    Value (..),
    object,
    withObject,
    withText,
    (.:),
    (.=),
  )
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Aeson.Types (Parser, parseEither)
import qualified Data.Map.Strict as Map
import qualified Data.Text as Text
import Data.Time.Clock (UTCTime)
import Data.Time.Format (defaultTimeLocale, formatTime)
import GHC.Generics (C, D, S, from, to)
import Numeric.Natural (Natural)
import Protolude hiding (Location, from, to)
import qualified Prelude

-- | A type whose values are errors or warnings of the API.
--
-- Usually, each constructor is one error. For example, this type defines the
-- error @payload_too_large@ with the field @limit_bytes@:
--
-- > data PayloadLimit = PayloadTooLarge {limitBytes :: Natural}
-- >   deriving stock (Generic)
-- >
-- > instance Code PayloadLimit where
-- >   codeMessage PayloadTooLarge {limitBytes} = "The request body exceeds the limit of ..."
--
-- An instance must define only 'codeMessage'. The other methods have defaults
-- that convert the constructor name and the field names to snake case.
--
-- To include all errors of another type, add a constructor with one unnamed
-- field of that type. The constructor itself does not appear in the JSON. For
-- example, @PublishRouteNotFound RouteNotFound@ has the code
-- @route_not_found@.
class Code code where
  -- | The @code@ field, such as @payload_too_large@.
  codeName :: code -> Text
  default codeName :: (Generic code, GCode (Rep code)) => code -> Text
  codeName = fst . gEncodeCode . from

  -- | The fields other than @code@ and @message@.
  codeFields :: code -> Map Text Value
  default codeFields :: (Generic code, GCode (Rep code)) => code -> Map Text Value
  codeFields = snd . gEncodeCode . from

  -- | The @message@ field: an explanation for a person.
  codeMessage :: code -> Text

  -- | Convert an error from a response to this type. 'Nothing' if the type does
  -- not have the code, or if a required field is missing or has the wrong type.
  parseCode :: RawError -> Maybe code
  default parseCode :: RawError -> Maybe code
  parseCode = either (const Nothing) Just . parseCodeError

  -- | Like 'parseCode', but says whether the code is unknown or whether a known
  -- code could not be decoded.
  parseCodeError :: RawError -> Either CodeParseError code
  default parseCodeError :: (Generic code, GCode (Rep code)) => RawError -> Either CodeParseError code
  parseCodeError = fmap to . gParseCode

-- | Why a 'RawError' could not be converted to a known code.
data CodeParseError
  = -- | This library does not know the code.
    UnknownCode Text
  | -- | The code is known, but a required field is absent. The fields are the
    -- code name and the field name.
    MissingField Text Text
  | -- | The code is known, but a field has the wrong type or format. The fields
    -- are the code name, the field name, and the decoder error.
    InvalidField Text Text Text
  deriving stock (Eq, Show, Generic)
  deriving anyclass (NFData)

-- | The generic implementation of the default methods of 'Code'. The encoder
-- returns the code name and the fields.
class GCode f where
  gEncodeCode :: f p -> (Text, Map Text Value)
  gParseCode :: RawError -> Either CodeParseError (f p)

instance (GCode f) => GCode (M1 D meta f) where
  gEncodeCode (M1 found) = gEncodeCode found
  gParseCode = fmap M1 . gParseCode

instance GCode V1 where
  gEncodeCode found = case found of {}
  gParseCode RawError {code} = Left (UnknownCode code)

instance (GCode f, GCode g) => GCode (f :+: g) where
  gEncodeCode = \case
    L1 found -> gEncodeCode found
    R1 found -> gEncodeCode found
  gParseCode raw =
    case gParseCode raw of
      Right found -> Right (L1 found)
      Left err@(UnknownCode _) ->
        case gParseCode raw of
          Right found -> Right (R1 found)
          Left (UnknownCode _) -> Left err
          Left nextErr -> Left nextErr
      Left err -> Left err

instance (Constructor meta, GCodeFields f) => GCode (M1 C meta f) where
  gEncodeCode (M1 found) = gEncodeFields (constructorCode @meta) found
  gParseCode raw = fmap M1 (gParseFields (constructorCode @meta) raw)

-- | The code name of a constructor: @PayloadTooLarge@ becomes @payload_too_large@.
constructorCode :: forall (meta :: Meta). (Constructor meta) => Text
constructorCode = toS (constructorTagModifier codeOptions (conName (M1 Proxy :: M1 C meta Proxy ())))

-- | Converts the fields of one constructor. The 'Text' argument is the code
-- name of that constructor.
class GCodeFields f where
  gEncodeFields :: Text -> f p -> (Text, Map Text Value)
  gParseFields :: Text -> RawError -> Either CodeParseError (f p)

instance GCodeFields U1 where
  gEncodeFields name U1 = (name, mempty)
  gParseFields name RawError {code}
    | code == name = Right U1
    | otherwise = Left (UnknownCode code)

instance (Code inner) => GCodeFields (M1 S ('MetaSel 'Nothing unpackedness strictness laziness) (K1 tag inner)) where
  gEncodeFields _ (M1 (K1 inner)) = (codeName inner, codeFields inner)
  gParseFields _ = fmap (M1 . K1) . parseCodeError

instance (KnownSymbol field, ToJSON a, FromJSON a) => GCodeFields (M1 S ('MetaSel ('Just field) unpackedness strictness laziness) (K1 tag a)) where
  gEncodeFields name found = (name, gToFields found)
  gParseFields name RawError {code, fields}
    | code == name = gFromFields name fields
    | otherwise = Left (UnknownCode code)

instance (GFields f, GFields g) => GCodeFields (f :*: g) where
  gEncodeFields name found = (name, gToFields found)
  gParseFields name RawError {code, fields}
    | code == name = gFromFields name fields
    | otherwise = Left (UnknownCode code)

-- | Converts the named fields of a constructor to and from JSON fields.
class GFields f where
  gToFields :: f p -> Map Text Value
  gFromFields :: Text -> Map Text Value -> Either CodeParseError (f p)

instance (GFields f, GFields g) => GFields (f :*: g) where
  gToFields (left :*: right) = gToFields left <> gToFields right
  gFromFields codeName' fields = (:*:) <$> gFromFields codeName' fields <*> gFromFields codeName' fields

instance (KnownSymbol field, ToJSON a, FromJSON a) => GFields (M1 S ('MetaSel ('Just field) unpackedness strictness laziness) (K1 tag a)) where
  gToFields (M1 (K1 found))
    | omitNothingFields codeOptions && omitField found = mempty
    | otherwise = Map.singleton (fieldName @field) (toJSON found)
  gFromFields codeName' fields =
    case Map.lookup (fieldName @field) fields of
      Nothing ->
        maybe
          (Left (MissingField codeName' (fieldName @field)))
          (Right . M1 . K1)
          omittedField
      Just value ->
        case parseEither parseJSON value of
          Left detail -> Left (InvalidField codeName' (fieldName @field) (toS detail))
          Right found -> Right (M1 (K1 found))

fieldName :: forall field. (KnownSymbol field) => Text
fieldName = toS (fieldLabelModifier codeOptions (symbolVal (Proxy :: Proxy field)))

-- | An error or warning from a response. A newer server can send codes that this
-- version of the library does not have. 'Unknown' keeps such an error unchanged,
-- so that the client can still show its message.
data OrUnknown code
  = Known code
  | Unknown RawError
  | -- | The code is known, but its value could not be decoded.
    DecodeFailed RawError CodeParseError
  deriving stock (Eq, Show, Functor, Generic)
  deriving anyclass (NFData)

-- | An error or warning with any code, before conversion to a specific type.
data RawError = RawError
  { code :: Text,
    message :: Text,
    -- | The fields other than @code@ and @message@.
    fields :: Map Text Value
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (NFData)

instance ToJSON RawError where
  toJSON RawError {code, message, fields} =
    Object $
      KeyMap.fromList ["code" .= code, "message" .= message]
        <> KeyMap.fromMapText (Map.filterWithKey (\name _ -> name `notElem` ["code", "message"]) fields)

instance FromJSON RawError where
  parseJSON = withObject "Error" $ \obj -> do
    code <- obj .: "code"
    message <- obj .: "message"
    pure RawError {code, message, fields = Map.filterWithKey (\name _ -> name `notElem` ["code", "message"]) (KeyMap.toMapText obj)}

toRawError :: (Code code) => code -> RawError
toRawError found = RawError {code = codeName found, message = codeMessage found, fields = codeFields found}

fromRawError :: (Code code) => RawError -> OrUnknown code
fromRawError raw =
  case parseCodeError raw of
    Right found -> Known found
    Left (UnknownCode _) -> Unknown raw
    Left err -> DecodeFailed raw err

orUnknownError :: (Code code) => OrUnknown code -> RawError
orUnknownError = \case
  Known found -> toRawError found
  Unknown raw -> raw
  DecodeFailed raw _ -> raw

instance (Code code) => ToJSON (OrUnknown code) where
  toJSON = toJSON . orUnknownError

instance (Code code) => FromJSON (OrUnknown code) where
  parseJSON = fmap fromRawError . parseJSON

-- | A list with one entry.
single :: a -> NonEmpty a
single entry = entry :| []

-- | The warnings in a response. @w@ is the type of the warnings that only this
-- endpoint gives. See 'Warning'.
newtype Warnings w = Warnings [OrUnknown (Warning w)]
  deriving stock (Eq, Show, Generic)
  deriving anyclass (NFData)

-- | Convert a list of warnings to a 'Warnings' value.
toWarnings :: [OrUnknown (Warning w)] -> Warnings w
toWarnings = Warnings

commonWarnings :: [CommonWarning] -> Warnings w
commonWarnings = toWarnings . map (Known . Common)

warningList :: Warnings w -> [OrUnknown (Warning w)]
warningList (Warnings found) = found

instance Semigroup (Warnings w) where
  Warnings earlier <> Warnings later = Warnings (earlier <> later)

instance Monoid (Warnings w) where
  mempty = Warnings []

instance (Code w) => ToJSON (Warnings w) where
  toJSON = toJSON . warningList

instance (Code w) => FromJSON (Warnings w) where
  parseJSON = fmap toWarnings . parseJSON

-- | For an endpoint that has no codes of its own.
instance Code Void where
  codeName = absurd
  codeFields = absurd
  codeMessage = absurd
  parseCode _ = Nothing
  parseCodeError RawError {code} = Left (UnknownCode code)

-- * Codes of each endpoint

-- | Why the server did not accept the credential of a request (status 401).
data AuthenticationError
  = CredentialMissing
  | CredentialInvalid
  | CredentialExpired
  | CredentialRevoked
  deriving stock (Eq, Show, Enum, Bounded, Generic)
  deriving anyclass (NFData)

instance Code AuthenticationError where
  codeMessage = \case
    CredentialMissing -> "Authentication is required. Provide an auth token in the Authorization header."
    CredentialInvalid -> "The auth token is invalid. Check the token, or create a new one."
    CredentialExpired -> "The auth token has expired. Create a new one."
    CredentialRevoked -> "The auth token has been revoked. Create a new one."

-- | The credential is valid, but does not permit the operation (status 403).
data PermissionError = PermissionInsufficient {required :: Permission, resource :: Resource}
  deriving stock (Eq, Show, Generic)
  deriving anyclass (NFData)

instance Code PermissionError where
  codeMessage PermissionInsufficient {required, resource = Resource {kind, name}} =
    "The auth token does not have " <> permissionText required <> " permission for " <> resourceKindText kind <> " '" <> name <> "'."

-- | The same permissions as 'Types.Permission', but with the JSON format of the
-- v3 HTTP API, such as @"read"@.
data Permission = Read | Write | Admin
  deriving stock (Eq, Show, Enum, Bounded, Generic)
  deriving anyclass (NFData)

instance ToJSON Permission where
  toJSON = String . permissionText

instance FromJSON Permission where
  parseJSON = withText "Permission" $ \text -> case parsePermissionText text of
    Just found -> pure found
    Nothing -> Prelude.fail ("Unknown permission: " <> toS text)

fromPermission :: Types.Permission -> Permission
fromPermission = \case
  Types.Read -> Read
  Types.Write -> Write
  Types.Admin -> Admin

toPermission :: Permission -> Types.Permission
toPermission = \case
  Read -> Types.Read
  Write -> Types.Write
  Admin -> Types.Admin

permissionText :: Permission -> Text
permissionText = \case
  Read -> "read"
  Write -> "write"
  Admin -> "admin"

parsePermissionText :: Text -> Maybe Permission
parsePermissionText = \case
  "read" -> Just Read
  "write" -> Just Write
  "admin" -> Just Admin
  _ -> Nothing

-- | The resource that a permission applies to:
-- @{"kind": "cache", "name": "mycache"}@.
--
-- If a newer server sends a kind that this version does not have, the whole
-- error decodes as 'DecodeFailed' with the raw payload preserved.
data Resource = Resource {kind :: ResourceKind, name :: Text}
  deriving stock (Eq, Show, Generic)
  deriving anyclass (NFData)
  deriving (ToJSON, FromJSON) via Wire Resource

data ResourceKind = Cache | Organization | Workspace
  deriving stock (Eq, Show, Enum, Bounded, Generic)
  deriving anyclass (NFData)

instance ToJSON ResourceKind where
  toJSON = String . resourceKindText

instance FromJSON ResourceKind where
  parseJSON = withText "ResourceKind" $ \text -> case parseResourceKindText text of
    Just found -> pure found
    Nothing -> Prelude.fail ("Unknown resource kind: " <> toS text)

resourceKindText :: ResourceKind -> Text
resourceKindText = \case
  Cache -> "cache"
  Organization -> "organization"
  Workspace -> "workspace"

parseResourceKindText :: Text -> Maybe ResourceKind
parseResourceKindText = \case
  "cache" -> Just Cache
  "organization" -> Just Organization
  "workspace" -> Just Workspace
  _ -> Nothing

-- | Why the plan of the account does not permit the operation (status 402). No
-- endpoint gives such an error yet, so the type has no constructors.
data PaymentError
  deriving stock (Eq, Show, Generic)

instance NFData PaymentError where
  rnf = \case {}

instance Code PaymentError where
  codeMessage = \case {}

-- | The request body is too large (status 413).
data PayloadLimit = PayloadTooLarge {limitBytes :: Natural}
  deriving stock (Eq, Show, Generic)
  deriving anyclass (NFData)

instance Code PayloadLimit where
  codeMessage PayloadTooLarge {limitBytes} = "The request body exceeds the limit of " <> show limitBytes <> " bytes."

-- | No endpoint has the path of the request (status 404).
--
-- A client can get this error from any endpoint, for example from a server that
-- is too old to have it. Thus the 404 errors of each endpoint must include this
-- type.
data RouteNotFound = RouteNotFound
  deriving stock (Eq, Show, Generic)
  deriving anyclass (NFData)

instance Code RouteNotFound where
  codeMessage RouteNotFound = "The requested path does not exist."

-- | One thing that is wrong with a request, and where it is (status 400):
--
-- > {
-- >   "code": "missing",
-- >   "message": "Missing required field 'out_path'.",
-- >   "location": {"in": "body", "pointer": "/build_traces/0/value/out_path"}
-- > }
--
-- Other codes compute the message from the code. A violation stores its message,
-- because the text depends on the field, such as the format that it expects.
data Violation = Violation
  { location :: Location,
    problem :: Problem,
    message :: Text
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (NFData)

-- | What is wrong at the location of a 'Violation'. The constructor gives the
-- code of the violation.
data Problem
  = -- | The server cannot parse the request body as JSON.
    Malformed
  | -- | A required field is absent.
    Missing
  | -- | The value has the wrong type or format.
    Invalid
  | -- | A list has more entries than the limit.
    TooMany {limit :: Natural, actual :: Natural}
  | -- | The value contradicts the value at another location in the request.
    Conflict {conflictsWith :: Location}
  deriving stock (Eq, Show, Generic)
  deriving anyclass (NFData)

instance Code Problem where
  codeMessage = \case
    Malformed -> "The request body is not valid JSON."
    Missing -> "A required value is missing."
    Invalid -> "The value has an invalid type or format."
    TooMany {limit, actual} -> "Expected at most " <> show limit <> " entries, but found " <> show actual <> "."
    Conflict {conflictsWith} -> "The value conflicts with the value at " <> locationName conflictsWith <> "."

-- | The code name and its fields come from the 'Problem'. The instance adds the
-- @location@ field.
instance Code Violation where
  codeName Violation {problem} = codeName problem
  codeFields Violation {location, problem} = Map.insert "location" (toJSON location) (codeFields problem)
  codeMessage Violation {message} = message
  parseCode raw = either (const Nothing) Just (parseCodeError raw)
  parseCodeError raw@RawError {message, fields} = do
    problem <- (parseCodeError raw :: Either CodeParseError Problem)
    location <- parseField (codeName problem) "location" fields
    pure Violation {location, problem, message}

-- | Decode one field, reporting whether it is absent or malformed.
parseField :: (FromJSON a) => Text -> Text -> Map Text Value -> Either CodeParseError a
parseField codeName' name fields =
  case Map.lookup name fields of
    Nothing -> Left (MissingField codeName' name)
    Just value ->
      case parseEither parseJSON value of
        Left detail -> Left (InvalidField codeName' name (toS detail))
        Right found -> Right found

-- | The warnings that every endpoint can give.
data CommonWarning
  = -- | The request body has a field that the server does not know.
    UnknownField {location :: Location}
  | -- | The request has a parameter that the server does not know.
    UnknownParameter {location :: Location}
  | -- | The endpoint is deprecated and scheduled for removal.
    EndpointDeprecated
      { sunset :: Maybe UTCTime,
        replacement :: Maybe Text,
        docsUrl :: Maybe Text
      }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (NFData)

instance Code CommonWarning where
  codeMessage = \case
    UnknownField {location} -> "Unknown field '" <> locationName location <> "' was ignored."
    UnknownParameter {location} -> "Unknown parameter '" <> locationName location <> "' was ignored."
    EndpointDeprecated {sunset, replacement, docsUrl} ->
      "This endpoint is deprecated"
        <> maybe "" (\t -> " and will be removed on " <> Text.pack (formatTime defaultTimeLocale "%Y-%m-%d" t)) sunset
        <> "."
        <> maybe "" (\r -> " Use " <> r <> " instead.") replacement
        <> maybe "" (\u -> " See " <> u <> ".") docsUrl

-- | A warning from an endpoint: either a warning that every endpoint can give, or
-- one that only this endpoint gives. @w@ is the type of the second kind. Use
-- 'Void' if the endpoint has none. The JSON does not show the difference.
data Warning w = Common CommonWarning | Specific w
  deriving stock (Eq, Show, Functor, Generic)
  deriving anyclass (NFData)

instance (Code w) => Code (Warning w) where
  codeName = \case
    Common found -> codeName found
    Specific found -> codeName found
  codeFields = \case
    Common found -> codeFields found
    Specific found -> codeFields found
  codeMessage = \case
    Common found -> codeMessage found
    Specific found -> codeMessage found
  parseCode raw = either (const Nothing) Just (parseCodeError raw)
  parseCodeError raw =
    case (parseCodeError raw :: Either CodeParseError CommonWarning) of
      Right found -> Right (Common found)
      Left err@(UnknownCode _) ->
        case parseCodeError raw of
          Right found -> Right (Specific found)
          Left (UnknownCode _) -> Left err
          Left specificErr -> Left specificErr
      Left err -> Left err

-- | A short name for a location, for use in messages: the name of the parameter,
-- or the last field name of the pointer.
locationName :: Location -> Text
locationName = \case
  InBody (Pointer segments) -> case lastMay segments of
    Just (Member name) -> name
    Nothing -> renderPointer (Pointer segments)
  InQuery name -> name
  InHeader name -> name
  InPath name -> name

-- * Locations

-- | The part of a request that an error or warning refers to. A location in the
-- body is a pointer, and any other location is the name of a parameter:
--
-- > {"in": "body", "pointer": "/build_traces/0/key"}
-- > {"in": "query", "name": "limit"}
data Location
  = InBody Pointer
  | InQuery Text
  | InHeader Text
  | InPath Text
  deriving stock (Eq, Ord, Show, Generic)
  deriving anyclass (NFData)

-- | A JSON Pointer (RFC 6901): the path to a value in a JSON document, such as
-- @\/build_traces\/0\/key@.
--
-- RFC 6901 does not distinguish a field named @0@ from an array index @0@. Every
-- reference token is therefore a 'Member'; 'renderPointer' and 'parsePointer'
-- escape and unescape the tokens.
newtype Pointer = Pointer [Segment]
  deriving stock (Eq, Ord, Show, Generic)
  deriving newtype (Semigroup, Monoid)
  deriving anyclass (NFData)

-- | One reference token of a pointer. Array indices are just member names, such
-- as @"0"@.
newtype Segment = Member Text
  deriving stock (Eq, Ord, Show, Generic)
  deriving anyclass (NFData)

renderPointer :: Pointer -> Text
renderPointer (Pointer segments) = foldMap (("/" <>) . segment) segments
  where
    segment (Member name) = Text.replace "/" "~1" (Text.replace "~" "~0" name)

-- | Parse a JSON Pointer. Every non-empty pointer must begin with @/@, and each
-- @~@ must be followed by @0@ or @1@.
parsePointer :: Text -> Maybe Pointer
parsePointer "" = Just (Pointer [])
parsePointer text = do
  rest <- Text.stripPrefix "/" text
  Pointer <$> traverse parseSegment (Text.splitOn "/" rest)
  where
    parseSegment raw = Member <$> unescapeToken raw

    unescapeToken raw = go (Text.unpack raw) []
      where
        go [] acc = Just (Text.pack (reverse acc))
        go ('~' : '0' : rest) acc = go rest ('~' : acc)
        go ('~' : '1' : rest) acc = go rest ('/' : acc)
        go ('~' : _) _ = Nothing
        go (char : rest) acc = go rest (char : acc)

instance ToJSON Location where
  toJSON = \case
    InBody pointer -> object ["in" .= ("body" :: Text), "pointer" .= renderPointer pointer]
    InQuery name -> named "query" name
    InHeader name -> named "header" name
    InPath name -> named "path" name
    where
      named :: Text -> Text -> Value
      named place name = object ["in" .= place, "name" .= name]

instance FromJSON Location where
  parseJSON = withObject "Location" $ \obj ->
    (obj .: "in" :: Parser Text) >>= \case
      "body" -> maybe (Prelude.fail "Expected a JSON Pointer") (pure . InBody) . parsePointer =<< obj .: "pointer"
      "query" -> InQuery <$> obj .: "name"
      "header" -> InHeader <$> obj .: "name"
      "path" -> InPath <$> obj .: "name"
      other -> Prelude.fail ("Unknown location: " <> toS other)
