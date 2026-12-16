-- | A private, sequential SecretSpec resolver session for UTF-8 credentials.
-- Transport and protocol failures throw 'ResolverError'. No request is retried.
module SecretSpec.IPC
  ( Options (..),
    Manifest (..),
    Access (..),
    Purpose (..),
    ResolverError (..),
    Resolver,
    withResolver,
    get,
    set,
  )
where

import Control.Exception (finally, throwIO)
import Control.Monad (guard, unless, when)
import Data.Aeson (Object, Value, object, (.:), (.=))
import Data.Aeson.Types (Parser, parseMaybe)
import Data.Text (Text)
import SecretSpec.IPC.Wire
import System.FilePath (isAbsolute, normalise, splitDirectories)

-- | A manifest file or inline TOML with a base directory for relative paths.
data Manifest = Path FilePath | Inline Text FilePath

-- | Executable, manifest paths and inline base directories must be absolute.
-- These options can contain sensitive data, so they have no Show instance.
data Options = Options
  { executable :: FilePath,
    clientName :: Text,
    clientVersion :: Text,
    manifest :: Manifest,
    provider :: Maybe Text,
    profile :: Maybe Text,
    scope :: Maybe Text,
    reason :: Maybe Text
  }

-- | Consumer and operation for the resolver audit log.
data Purpose = Purpose {consumer :: Text, operation :: Text}

-- | Read-only sessions use @serve --read-only@ to prevent implicit writes.
data Access = ReadOnly | ReadWrite deriving (Eq)

-- | A session valid only inside the callback passed to @withResolver@.
data Resolver = Resolver Connection Int Access

protocol :: Text
protocol = "secretspec.resolver"

-- | Run an action after checking the requested access. In particular a
-- 'ReadWrite' action can safely defer preparing a value until this point.
withResolver :: Options -> Access -> (Resolver -> IO a) -> IO a
withResolver options access action = do
  let (kind, path, source) = case manifest options of
        Path file -> ("path" :: Text, file, ["path" .= file])
        Inline toml base -> ("inline", base, ["toml" .= toml, "base_dir" .= base])
      args = "serve" : ["--read-only" | access == ReadOnly]
      offer =
        object
          [ "protocol" .= protocol,
            "versions" .= [1 :: Int],
            "client" .= object ["name" .= clientName options, "version" .= clientVersion options],
            "limits" .= object ["max_frame_bytes" .= frameLimit, "max_in_flight" .= (1 :: Int)],
            "application"
              .= object
                [ "manifest" .= object (("kind" .= kind) : source),
                  "profile" .= profile options,
                  "provider" .= provider options,
                  "scope" .= scope options,
                  "reason" .= reason options
                ]
          ]
  unless (isAbsolute (executable options) && isAbsolute path && normalise path == path && ".." `notElem` splitDirectories path) $
    throwIO ProtocolError
  withConnection (executable options) args $ \conn -> do
    reply <- request conn frameLimit 5000 "rpc.initialize" offer
    (limit, writable) <- parse (negotiate kind) reply
    let run = do
          when (access == ReadWrite && not writable) $ throwIO ReadOnlySession
          action (Resolver conn limit access)
    run `finally` shutdown conn limit

negotiate :: Text -> Object -> Parser (Int, Bool)
negotiate kind info = do
  name <- info .: "protocol"
  version <- info .: "version"
  guard (name == protocol && version == (1 :: Int))
  server <- info .: "server"
  _ <- server .: "name" :: Parser Text
  _ <- server .: "version" :: Parser Text
  _ <- info .: "capabilities" :: Parser Object
  limits <- info .: "limits"
  size <- limits .: "max_frame_bytes"
  count <- limits .: "max_in_flight"
  guard (size >= 4096 && size <= frameLimit && count == (1 :: Int))
  app <- info .: "application"
  actual <- app .: "manifest_kind"
  inline <- app .: "supports_inline_manifest"
  guard (actual == kind && (kind /= "inline" || inline))
  methods <- info .: "methods" :: Parser [Text]
  guard (all (`elem` methods) ["resolver.get", "resolver.release"])
  pure (size, "resolver.set" `elem` methods)

parse :: (Object -> Parser a) -> Object -> IO a
parse f = maybe (throwIO ProtocolError) pure . parseMaybe f

purpose :: Purpose -> Value
purpose p = object ["consumer" .= consumer p, "operation" .= operation p]

-- | Fetch a single name. Missing and undeclared names return 'Nothing'.
get :: Resolver -> Purpose -> Text -> IO (Maybe Text)
get (Resolver conn limit _) why name = do
  result <-
    request conn limit 120000 "resolver.get" $
      object
        ["name" .= name, "representation" .= ("value" :: Text), "purpose" .= purpose why]
  parse readValue result
  where
    readValue obj = do
      status <- obj .: "status" :: Parser Text
      case status of
        "undeclared" -> pure Nothing
        "missing" -> pure Nothing
        "resolved" -> do
          representation <- obj .: "representation"
          guard (representation == ("value" :: Text))
          Just <$> obj .: "value"
        _ -> fail "unknown status"

-- | Only a confirmed write returns normally. A timeout may happen after a
-- provider has committed a value, so callers should check before retrying.
set :: Resolver -> Purpose -> Text -> Text -> IO ()
set (Resolver conn limit access) why name value = do
  when (access == ReadOnly) $ throwIO ReadOnlySession
  result <-
    request conn limit 120000 "resolver.set" $
      object
        ["name" .= name, "value" .= value, "purpose" .= purpose why]
  status <- parse (.: "status") result
  unless (status == ("stored" :: Text)) $ throwIO RequestFailed
