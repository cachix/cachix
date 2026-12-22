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
-- "Cachix.API.V3.BuildTraces.Codes".
module Cachix.API.V3.Codes
  ( -- * Codes
    Code (..),
    OrUnknown (..),
    RawError (..),
    toRawError,
    fromRawError,
    orUnknownError,
    GCode,

    -- * Lists of errors and warnings
    Capped,
    capped,
    single,
    cappedList,
    Warnings,
    toWarnings,
    commonWarnings,
    warningList,

    -- * Codes of each endpoint
    AuthenticationError (..),
    PermissionError (..),
    Permission (..),
    fromPermission,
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
    (.:),
    (.=),
  )
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Aeson.Types (Parser, parseMaybe)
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
  default parseCode :: (Generic code, GCode (Rep code)) => RawError -> Maybe code
  parseCode = fmap to . gParseCode

-- | The generic implementation of the default methods of 'Code'. The encoder
-- returns the code name and the fields.
class GCode f where
  gEncodeCode :: f p -> (Text, Map Text Value)
  gParseCode :: RawError -> Maybe (f p)

instance (GCode f) => GCode (M1 D meta f) where
  gEncodeCode (M1 found) = gEncodeCode found
  gParseCode = fmap M1 . gParseCode

instance GCode V1 where
  gEncodeCode found = case found of {}
  gParseCode _ = Nothing

instance (GCode f, GCode g) => GCode (f :+: g) where
  gEncodeCode = \case
    L1 found -> gEncodeCode found
    R1 found -> gEncodeCode found
  gParseCode raw = (L1 <$> gParseCode raw) <|> (R1 <$> gParseCode raw)

instance (Constructor meta, GCodeFields f) => GCode (M1 C meta f) where
  gEncodeCode (M1 found) = gEncodeFields (constructorCode @meta) found
  gParseCode = fmap M1 . gParseFields (constructorCode @meta)

-- | The code name of a constructor: @PayloadTooLarge@ becomes @payload_too_large@.
constructorCode :: forall (meta :: Meta). (Constructor meta) => Text
constructorCode = toS (constructorTagModifier codeOptions (conName (M1 Proxy :: M1 C meta Proxy ())))

-- | Converts the fields of one constructor. The 'Text' argument is the code
-- name of that constructor.
class GCodeFields f where
  gEncodeFields :: Text -> f p -> (Text, Map Text Value)
  gParseFields :: Text -> RawError -> Maybe (f p)

instance GCodeFields U1 where
  gEncodeFields name U1 = (name, mempty)
  gParseFields name RawError {code} = U1 <$ guard (code == name)

instance (Code inner) => GCodeFields (M1 S ('MetaSel 'Nothing unpackedness strictness laziness) (K1 tag inner)) where
  gEncodeFields _ (M1 (K1 inner)) = (codeName inner, codeFields inner)
  gParseFields _ = fmap (M1 . K1) . parseCode

instance (KnownSymbol field, ToJSON a, FromJSON a) => GCodeFields (M1 S ('MetaSel ('Just field) unpackedness strictness laziness) (K1 tag a)) where
  gEncodeFields name found = (name, gToFields found)
  gParseFields name RawError {code, fields} = guard (code == name) *> gFromFields fields

instance (GFields f, GFields g) => GCodeFields (f :*: g) where
  gEncodeFields name found = (name, gToFields found)
  gParseFields name RawError {code, fields} = guard (code == name) *> gFromFields fields

-- | Converts the named fields of a constructor to and from JSON fields.
class GFields f where
  gToFields :: f p -> Map Text Value
  gFromFields :: Map Text Value -> Maybe (f p)

instance (GFields f, GFields g) => GFields (f :*: g) where
  gToFields (left :*: right) = gToFields left <> gToFields right
  gFromFields fields = (:*:) <$> gFromFields fields <*> gFromFields fields

instance (KnownSymbol field, ToJSON a, FromJSON a) => GFields (M1 S ('MetaSel ('Just field) unpackedness strictness laziness) (K1 tag a)) where
  gToFields (M1 (K1 found))
    | omitNothingFields codeOptions && omitField found = mempty
    | otherwise = Map.singleton (fieldName @field) (toJSON found)
  gFromFields fields = M1 . K1 <$> maybe omittedField (parseMaybe parseJSON) (Map.lookup (fieldName @field) fields)

fieldName :: forall field. (KnownSymbol field) => Text
fieldName = toS (fieldLabelModifier codeOptions (symbolVal (Proxy :: Proxy field)))

-- | An error or warning from a response. A newer server can send codes that this
-- version of the library does not have. 'Unknown' keeps such an error unchanged,
-- so that the client can still show its message.
data OrUnknown code = Known code | Unknown RawError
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
fromRawError raw = maybe (Unknown raw) Known (parseCode raw)

orUnknownError :: (Code code) => OrUnknown code -> RawError
orUnknownError = \case
  Known found -> toRawError found
  Unknown raw -> raw

instance (Code code) => ToJSON (OrUnknown code) where
  toJSON = toJSON . orUnknownError

instance (Code code) => FromJSON (OrUnknown code) where
  parseJSON = fmap fromRawError . parseJSON

-- | A list with 1 to 100 entries. The limit keeps error responses small.
newtype Capped a = Capped (NonEmpty a)
  deriving stock (Eq, Show, Functor, Foldable, Traversable, Generic)
  deriving anyclass (NFData)

-- | Keep the first 100 entries and drop the rest.
capped :: NonEmpty a -> Capped a
capped (first' :| rest) = Capped (first' :| take 99 rest)

single :: a -> Capped a
single entry = Capped (entry :| [])

cappedList :: Capped a -> NonEmpty a
cappedList (Capped entries) = entries

instance (ToJSON a) => ToJSON (Capped a) where
  toJSON = toJSON . cappedList

instance (FromJSON a) => FromJSON (Capped a) where
  parseJSON = fmap capped . parseJSON

-- | The warnings in a response: at most 100. @w@ is the type of the warnings
-- that only this endpoint gives. See 'Warning'.
newtype Warnings w = Warnings [OrUnknown (Warning w)]
  deriving stock (Eq, Show, Generic)
  deriving anyclass (NFData)

-- | Keep the first 100 warnings and drop the rest.
toWarnings :: [OrUnknown (Warning w)] -> Warnings w
toWarnings = Warnings . take 100

commonWarnings :: [CommonWarning] -> Warnings w
commonWarnings = toWarnings . map (Known . Common)

warningList :: Warnings w -> [OrUnknown (Warning w)]
warningList (Warnings found) = found

instance Semigroup (Warnings w) where
  Warnings earlier <> Warnings later = toWarnings (earlier <> later)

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
    "The auth token does not have " <> permissionName required <> " permission for " <> kindName kind <> " '" <> name <> "'."
    where
      permissionName = \case
        Read -> "read"
        Write -> "write"
        Admin -> "admin"
      kindName = \case
        Cache -> "cache"
        Organization -> "organization"
        Workspace -> "workspace"

-- | The same permissions as 'Types.Permission', but with the JSON format of the
-- v3 HTTP API, such as @"read"@.
data Permission = Read | Write | Admin
  deriving stock (Eq, Show, Enum, Bounded, Generic)
  deriving anyclass (NFData)
  deriving (ToJSON, FromJSON) via Wire Permission

fromPermission :: Types.Permission -> Permission
fromPermission = \case
  Types.Read -> Read
  Types.Write -> Write
  Types.Admin -> Admin

-- | The resource that a permission applies to:
-- @{"kind": "cache", "name": "mycache"}@.
--
-- If a newer server sends a kind that this version does not have, the whole
-- error decodes as 'Unknown'.
data Resource = Resource {kind :: ResourceKind, name :: Text}
  deriving stock (Eq, Show, Generic)
  deriving anyclass (NFData)
  deriving (ToJSON, FromJSON) via Wire Resource

data ResourceKind = Cache | Organization | Workspace
  deriving stock (Eq, Show, Enum, Bounded, Generic)
  deriving anyclass (NFData)
  deriving (ToJSON, FromJSON) via Wire ResourceKind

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

-- | The code name and its fields come from the 'Problem'. The instance adds the
-- @location@ field.
instance Code Violation where
  codeName Violation {problem} = fst (gEncodeCode (from problem))
  codeFields Violation {location, problem} = Map.insert "location" (toJSON location) (snd (gEncodeCode (from problem)))
  codeMessage Violation {message} = message
  parseCode raw@RawError {message, fields} =
    Violation <$> fieldOf "location" fields <*> (to <$> gParseCode raw) <*> pure message

-- | Decode one field. 'Nothing' if the field is absent or has the wrong type.
fieldOf :: (FromJSON a) => Text -> Map Text Value -> Maybe a
fieldOf name fields = parseMaybe parseJSON =<< Map.lookup name fields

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
  parseCode raw = (Common <$> parseCode raw) <|> (Specific <$> parseCode raw)

-- | A short name for a location, for use in messages: the name of the parameter,
-- or the last field name of the pointer.
locationName :: Location -> Text
locationName = \case
  InBody (Pointer segments) -> case lastMay segments of
    Just (Member name) -> name
    Just (Index _) -> renderPointer (Pointer segments)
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
-- The segments contain unescaped text. 'renderPointer' and 'parsePointer' do the
-- escaping.
newtype Pointer = Pointer [Segment]
  deriving stock (Eq, Ord, Show, Generic)
  deriving newtype (Semigroup, Monoid)
  deriving anyclass (NFData)

-- | One step of a pointer: a field of an object, or an index in an array.
data Segment = Member Text | Index Natural
  deriving stock (Eq, Ord, Show, Generic)
  deriving anyclass (NFData)

renderPointer :: Pointer -> Text
renderPointer (Pointer segments) = foldMap (("/" <>) . segment) segments
  where
    segment = \case
      Member name -> Text.replace "/" "~1" (Text.replace "~" "~0" name)
      Index position -> show position

-- | Parse a JSON Pointer. A number becomes an 'Index', because the text does not
-- show if the number is an array index or the name of a field.
parsePointer :: Text -> Maybe Pointer
parsePointer "" = Just (Pointer [])
parsePointer text = do
  rest <- Text.stripPrefix "/" text
  pure (Pointer (segment <$> Text.splitOn "/" rest))
  where
    segment raw
      | not (Text.null raw),
        Text.all isDigit raw,
        raw == "0" || not ("0" `Text.isPrefixOf` raw),
        Just position <- readMaybe raw =
          Index position
      | otherwise = Member (Text.replace "~0" "~" (Text.replace "~1" "/" raw))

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
