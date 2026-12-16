module Cachix.Client.OptionsParser
  ( CachixCommand (..),
    DaemonCommand (..),
    DaemonOptions (..),
    DaemonPushOptions (..),
    PushArguments (..),

    -- * Push options
    PushOptions (..),
    defaultPushOptions,
    defaultCompressionMethod,
    defaultCompressionLevel,
    defaultNumConcurrentChunks,
    defaultChunkSize,
    defaultNumJobs,
    defaultOmitDeriver,
    defaultKeepAliveInterval,
    defaultKeepAliveTimeout,

    -- * Watch exec
    WatchExecMode (..),

    -- * Pin options
    PinOptions (..),
    PinGetOptions (..),

    -- * Doctor options
    DoctorOptions (..),

    -- * List options
    ListOptions (..),

    -- * Global options
    Flags (..),

    -- * Daemon options

    -- * Misc
    BinaryCacheName,
    AuthTokenSource (..),
    SecretStore (..),
    getOpts,
  )
where

import Cachix.Client.Config qualified as Config
import Cachix.Client.InstallationMode qualified as InstallationMode
import Cachix.Client.URI (URI)
import Cachix.Client.URI qualified as URI
import Cachix.Daemon.NarinfoQuery (NarinfoQueryOptions (..))
import Cachix.Daemon.NarinfoQuery qualified as NarinfoQuery
import Cachix.Deploy.OptionsParser qualified as DeployOptions
import Cachix.Types.BinaryCache (BinaryCacheName)
import Cachix.Types.BinaryCache qualified as BinaryCache
import Cachix.Types.PinCreate (Keep (..))
import Data.Conduit.ByteString (ChunkSize)
import Data.Text qualified as T
import Options.Applicative
import Protolude hiding (toS)
import Protolude.Conv
import Prelude qualified

-- | Create enable/disable flags with --[no-] syntax
enableDisableFlag ::
  -- | Default value when no flag is provided
  Bool ->
  -- | Flag name (without -- prefix)
  Prelude.String ->
  -- | Help text describing what the flag does
  Prelude.String ->
  Parser Bool
enableDisableFlag defaultValue flagName helpText =
  Prelude.last
    <$> some
      ( flag' True (hidden <> internal <> long flagName <> help ("Enable " <> helpText))
          <|> flag' False (hidden <> internal <> long ("no-" <> flagName) <> help ("Disable " <> helpText))
          <|> flag' True (long ("[no-]" <> flagName) <> help ("Enable/disable " <> helpText <> " (default: " <> defaultText <> ")"))
      )
    <|> pure defaultValue
  where
    defaultText = if defaultValue then "enabled" else "disabled"

data Flags = Flags
  { configPath :: Config.ConfigPath,
    hostname :: Maybe URI,
    verbose :: Bool
  }

data CachixCommand
  = AuthToken AuthTokenSource SecretStore
  | Config Config.Command
  | Daemon DaemonCommand
  | Doctor DoctorOptions
  | GenerateKeypair BinaryCacheName SecretStore
  | Push PushArguments
  | Import PushOptions Text URI
  | Pin PinOptions
  | PinGet PinGetOptions
  | WatchStore PushOptions Text
  | WatchExec WatchExecMode PushOptions NarinfoQueryOptions Text Text [Text]
  | Use BinaryCacheName InstallationMode.UseOptions
  | List ListOptions
  | Remove BinaryCacheName InstallationMode.UseOptions
  | DeployCommand DeployOptions.DeployCommand
  | Version
  deriving (Show)

data PushArguments
  = PushPaths PushOptions Text [Text]
  | PushWatchStore PushOptions Text
  deriving (Show)

data PinOptions = PinOptions
  { pinCacheName :: BinaryCacheName,
    pinName :: Text,
    pinStorePath :: Text,
    pinArtifacts :: [Text],
    pinKeep :: Maybe Keep
  }
  deriving (Show)

data PinGetOptions = PinGetOptions
  { pinGetCacheName :: BinaryCacheName,
    pinGetName :: Text,
    pinGetJson :: Bool
  }
  deriving (Show)

data PushOptions = PushOptions
  { -- | The compression level to use.
    compressionLevel :: Int,
    -- | The compression method to use.
    -- The default value is read from the remote binary cache settings.
    compressionMethod :: Maybe BinaryCache.CompressionMethod,
    -- | The size of each uploaded part.
    --
    -- Common values for S3 are powers of 2 (8MiB, 16MiB, and so on), but this doesn't appear to be a requirement for S3 (unlike Glacier).
    -- The range is from 5MiB to 5GiB.
    --
    -- Lower values will increase HTTP overhead, higher values require more memory to preload each part.
    chunkSize :: Int,
    -- | The number of chunks to upload concurrently.
    -- The total memory usage is numJobs * numConcurrentChunks * chunkSize
    numConcurrentChunks :: Int,
    -- | The number of store paths to process concurrently.
    numJobs :: Int,
    -- | Omit the derivation from the store path metadata.
    omitDeriver :: Bool
  }
  deriving (Show)

defaultCompressionLevel :: Int
defaultCompressionLevel = 2

defaultCompressionMethod :: BinaryCache.CompressionMethod
defaultCompressionMethod = BinaryCache.ZSTD

defaultNumConcurrentChunks :: Int
defaultNumConcurrentChunks = 4

defaultChunkSize :: ChunkSize
defaultChunkSize = 32 * 1024 * 1024 -- 32MiB

minChunkSize :: ChunkSize
minChunkSize = 5 * 1024 * 1024 -- 5MiB

maxChunkSize :: ChunkSize
maxChunkSize = 5 * 1024 * 1024 * 1024 -- 5GiB

defaultNumJobs :: Int
defaultNumJobs = 8

defaultOmitDeriver :: Bool
defaultOmitDeriver = False

defaultKeepAliveInterval :: Int
defaultKeepAliveInterval = 30

defaultKeepAliveTimeout :: Int
defaultKeepAliveTimeout = 180

defaultPushOptions :: PushOptions
defaultPushOptions =
  PushOptions
    { compressionLevel = defaultCompressionLevel,
      compressionMethod = Nothing,
      chunkSize = defaultChunkSize,
      numConcurrentChunks = defaultNumConcurrentChunks,
      numJobs = defaultNumJobs,
      omitDeriver = defaultOmitDeriver
    }

data DaemonCommand
  = DaemonPushPaths DaemonOptions DaemonPushOptions [FilePath]
  | DaemonRun DaemonOptions PushOptions BinaryCacheName
  | DaemonStop DaemonOptions
  | DaemonWatchExec DaemonOptions PushOptions BinaryCacheName Text [Text]
  | DaemonDoctor DaemonOptions
  deriving (Show)

data DaemonOptions = DaemonOptions
  { daemonAllowRemoteStop :: Bool,
    daemonNarinfoQueryOptions :: NarinfoQueryOptions,
    daemonSocketPath :: Maybe FilePath,
    daemonKeepAliveInterval :: Int,
    daemonKeepAliveTimeout :: Int
  }
  deriving (Show)

data DaemonPushOptions = DaemonPushOptions
  { shouldWait :: Bool
  }
  deriving (Show)

data DoctorOptions = DoctorOptions
  { doctorCacheName :: Maybe BinaryCacheName,
    doctorStorePath :: Maybe Text
  }
  deriving (Show)

data ListOptions = ListOptions
  { listAll :: Bool
  }
  deriving (Show)

-- | CLI parser entry point
getOpts :: IO (Flags, CachixCommand)
getOpts = do
  configpath <- Config.getDefaultFilename
  let preferences = showHelpOnError <> showHelpOnEmpty <> helpShowGlobals <> subparserInline
  customExecParser (prefs preferences) (optsInfo configpath)

optsInfo :: Config.ConfigPath -> ParserInfo (Flags, CachixCommand)
optsInfo configpath =
  infoH parser $
    fullDesc
      <> progDesc "To get started, log in to https://app.cachix.org"
      <> header "https://cachix.org command line interface"
  where
    parser = (,) <$> flagParser configpath <*> (commandParser <|> versionParser)

commandParser :: Parser CachixCommand
commandParser =
  configCommands
    <|> cacheCommands
    <|> pushCommands
    <|> storePathCommands
    <|> daemonCommands
    <|> deployCommands
    <|> diagnosticCommands
  where
    configCommands =
      subparser $
        fold
          [ commandGroup "Config commands:",
            hidden,
            command "authtoken" $ infoH authTokenCommand $ progDesc "Configure an authentication token for Cachix",
            command "config" configCommand
          ]

    cacheCommands =
      subparser $
        fold
          [ commandGroup "Cache commands:",
            hidden,
            command "generate-keypair" $ infoH generateKeypairCommand $ progDesc "Generate a signing key pair for a binary cache",
            command "use" $ infoH useCommand $ progDesc "Configure a binary cache in the cachix.conf fragment included by nix.conf",
            command "list" $ infoH listCommand $ progDesc "List Cachix caches configured in nix.conf",
            command "remove" $ infoH removeCommand $ progDesc "Remove a binary cache from the cachix.conf fragment included by nix.conf"
          ]

    pushCommands =
      subparser $
        fold
          [ commandGroup "Push commands:",
            command "push" $ infoH pushCommand $ progDesc "Upload Nix store paths to a binary cache",
            command "watch-exec" $ infoH watchExecCommand $ progDesc "Run a command while watching /nix/store for newly added store paths and upload them to a binary cache",
            command "watch-store" $ infoH watchStoreCommand $ progDesc "Watch /nix/store for newly added store paths and upload them to a binary cache",
            command "import" $ infoH importCommand $ progDesc "Import the contents of a binary cache from an S3-compatible object storage service into Cachix"
          ]

    storePathCommands =
      subparser $
        fold
          [ commandGroup "Store path commands:",
            hidden,
            command "pin" (infoH pinCommand $ progDesc "Pin a store path to prevent it from being garbage collected"),
            command "pins" (infoH pinsCommand $ progDesc "Manage pins")
          ]

    daemonCommands =
      subparser $
        fold
          [ commandGroup "Daemon commands:",
            hidden,
            command "daemon" $ infoH daemonCommand $ progDesc "Run a daemon that listens to push requests over a unix socket"
          ]

    deployCommands =
      subparser $
        fold
          [ commandGroup "Cachix Deploy commands:",
            hidden,
            command "deploy" $ infoH deployCommand $ progDesc "Manage remote Nix-based systems with Cachix Deploy"
          ]

    diagnosticCommands =
      subparser $
        fold
          [ commandGroup "Diagnostic commands:",
            hidden,
            command "doctor" $ infoH doctorCommand $ progDesc "Check Cachix configuration and connectivity"
          ]

flagParser :: Config.ConfigPath -> Parser Flags
flagParser defaultConfigPath =
  Flags <$> configPath <*> (host <|> hostname) <*> verbose
  where
    defaultHostname = URI.serialize URI.defaultCachixURI

    hostOpts =
      [ metavar "URI",
        help $ "Host to connect to (default: " <> defaultHostname <> ")"
      ]

    -- Accept both hostname and host.
    -- TODO: switch to host.
    hostname =
      optional . option uriOption $
        long "hostname" <> mconcat hostOpts

    host =
      optional . option uriOption $
        long "host" <> metavar "URI"

    configPath =
      strOption $
        mconcat
          [ long "config",
            short 'c',
            value defaultConfigPath,
            metavar "CONFIGPATH",
            showDefault,
            help "Cachix configuration file"
          ]

    verbose =
      switch $
        long "verbose"
          <> short 'v'
          <> help "Verbose mode"

uriOption :: ReadM URI
uriOption = eitherReader (first show . URI.parseURI . toS)

cacheNameParser :: Parser BinaryCacheName
cacheNameParser = strArgument (metavar "CACHE-NAME")

authTokenCommand :: Parser CachixCommand
authTokenCommand = AuthToken <$> sourceParser <*> secretStoreParser
  where
    sourceParser =
      flag' TokenStdin (long "stdin" <> help "Read the auth token from stdin")
        <|> (TokenArg <$> strArgument (metavar "AUTH-TOKEN"))
        <|> pure TokenPrompt

configCommand :: ParserInfo CachixCommand
configCommand = Config <$> Config.parser

generateKeypairCommand :: Parser CachixCommand
generateKeypairCommand = GenerateKeypair <$> cacheNameParser <*> secretStoreParser

-- | Where the auth token comes from. 'TokenPrompt' uses hidden input
-- after the SecretSpec IPC session is ready.
data AuthTokenSource
  = TokenArg Text
  | TokenStdin
  | TokenPrompt
  deriving (Show, Eq)

-- | Where authtoken and generate-keypair store the secret. The default
-- 'StoreAuto' picks secretspec (https://secretspec.dev) when it is configured
-- and the cachix configuration file otherwise.
data SecretStore
  = StoreAuto
  | StoreSecretSpec
  | StoreConfigFile
  deriving (Show, Eq)

secretStoreParser :: Parser SecretStore
secretStoreParser =
  flag'
    StoreSecretSpec
    ( long "secretspec"
        <> help "Store the secret via SecretSpec IPC (requires secretspec 0.21+) in your default provider, under the \"cachix\" project namespace (the default when secretspec is configured)"
    )
    <|> flag'
      StoreConfigFile
      ( long "no-secretspec"
          <> help "Store the secret in the cachix configuration file even when secretspec is configured"
      )
    <|> pure StoreAuto

pushOptionsParser :: Parser PushOptions
pushOptionsParser =
  PushOptions
    <$> compressionLevel
    <*> compressionMethod
    <*> chunkSize
    <*> numConcurrentChunks
    <*> numJobs
    <*> omitDeriver
  where
    compressionLevel =
      option (auto >>= validateCompressionLevel) $
        long "compression-level"
          <> short 'l'
          <> metavar "[0..16]"
          <> help
            "The compression level to use. Supported range: [0-9] for xz and [0-16] for zstd."
          <> showDefault
          <> value defaultCompressionLevel

    validateCompressionLevel l =
      l
        <$ unless
          (l `elem` [0 .. 16])
          (readerError $ "value " <> show l <> " not in expected range: [0..16]")

    compressionMethod =
      option (eitherReader validateCompressionMethod) $
        long "compression-method"
          <> short 'm'
          <> metavar "xz | zstd"
          <> help
            "The compression method to use. Overrides the preferred compression method advertised by the cache. Supported methods: xz | zstd. Defaults to zstd."
          <> value Nothing

    validateCompressionMethod :: Prelude.String -> Either Prelude.String (Maybe BinaryCache.CompressionMethod)
    validateCompressionMethod method =
      if method `elem` ["xz", "zstd"]
        then case readEither (T.toUpper (toS method)) of
          Right a -> Right $ Just a
          Left b -> Left $ toS b
        else Left $ "Compression method " <> show method <> " not expected. Use xz or zstd."

    chunkSize =
      option (auto >>= validateChunkSize) $
        long "chunk-size"
          <> short 's'
          <> metavar prettyChunkRange
          <> help "The size of each uploaded part in bytes. The supported range is from 5MiB to 5GiB."
          <> showDefault
          <> value defaultChunkSize

    validateChunkSize c =
      c
        <$ unless
          (c >= minChunkSize && c <= maxChunkSize)
          (readerError $ "value " <> show c <> " not in expected range: " <> prettyChunkRange)

    prettyChunkRange = "[" <> show minChunkSize <> ".." <> show maxChunkSize <> "]"

    numConcurrentChunks =
      option auto $
        long "num-concurrent-chunks"
          <> short 'n'
          <> metavar "INT"
          <> help "The number of chunks to upload concurrently. The total memory usage is jobs * num-concurrent-chunks * chunk-size."
          <> showDefault
          <> value defaultNumConcurrentChunks

    numJobs =
      option auto $
        long "jobs"
          <> short 'j'
          <> metavar "INT"
          <> help "The number of threads to use when pushing store paths."
          <> showDefault
          <> value defaultNumJobs

    omitDeriver =
      switch $
        long "omit-deriver"
          <> help "Do not publish which derivations built the store paths."

pushCommand :: Parser CachixCommand
pushCommand = toPushCommand <$> pushOptionsParser <*> cacheNameParser <*> pushArgumentsParser
  where
    -- Figure out which subcommand we're in at the end and pass it the previous options.
    -- We can't do that beforehand because the paths argument parser needs to come after the cache name argument parser.
    toPushCommand pushOptions cacheName pushArguments =
      Push $ pushArguments pushOptions cacheName

pushArgumentsParser :: Parser (PushOptions -> BinaryCacheName -> PushArguments)
pushArgumentsParser = pushPathsParser <|> deprecatedPushWatchStoreParser

pushPathsParser :: Parser (PushOptions -> BinaryCacheName -> PushArguments)
pushPathsParser = toPushPaths <$> pathArgs
  where
    -- Move the path arguments to the end
    toPushPaths paths pushOptions cacheName =
      PushPaths pushOptions cacheName paths

    pathArgs =
      many $ strArgument (metavar "PATHS...")

deprecatedPushWatchStoreParser :: Parser (PushOptions -> BinaryCacheName -> PushArguments)
deprecatedPushWatchStoreParser =
  flag' PushWatchStore $
    long "watch-store"
      <> short 'w'
      <> help "DEPRECATED: use watch-store command instead."

importCommand :: Parser CachixCommand
importCommand =
  Import
    <$> pushOptionsParser
    <*> cacheNameParser
    <*> s3UriOption
  where
    s3UriOption =
      strArgument $
        metavar "S3-URI"
          <> help "e.g. s3://mybucket?endpoint=https://myexample.com&region=eu-central-1"

pinCommand :: Parser CachixCommand
pinCommand = Pin <$> pinOptionsParser

pinsCommand :: Parser CachixCommand
pinsCommand =
  subparser $
    command "get" (infoH (PinGet <$> pinGetOptionsParser) $ progDesc "Get pin metadata and its latest revision")

pinGetOptionsParser :: Parser PinGetOptions
pinGetOptionsParser =
  PinGetOptions
    <$> cacheNameParser
    <*> strArgument (metavar "PIN-NAME")
    <*> switch (long "json" <> help "Output pin metadata as JSON")

pinOptionsParser :: Parser PinOptions
pinOptionsParser =
  PinOptions
    <$> cacheNameParser
    <*> pinName
    <*> storePath
    <*> artifacts
    <*> keepParser
  where
    pinName = strArgument $ metavar "PIN-NAME"

    storePath = strArgument $ metavar "STORE-PATH"

    artifacts =
      many . strOption $
        metavar "ARTIFACTS..."
          <> long "artifact"
          <> short 'a'

keepParser :: Parser (Maybe Keep)
keepParser =
  daysParser
    <|> revisionsParser
    <|> foreverParser
    <|> pure Nothing
  where
    -- these three flag are mutually exclusive
    daysParser =
      Just . Days <$> keepDays

    keepDays =
      option auto $
        long "keep-days"
          <> metavar "INT"

    revisionsParser =
      Just . Revisions <$> keepRevisions

    keepRevisions =
      option auto $
        long "keep-revisions"
          <> metavar "INT"

    foreverParser =
      flag' (Just Forever) $
        long "keep-forever"

daemonCommand :: Parser CachixCommand
daemonCommand = Daemon <$> daemonSubCommand

daemonSubCommand :: Parser DaemonCommand
daemonSubCommand =
  subparser $
    fold
      [ command "doctor" $ infoH daemonDoctorParser $ progDesc "Check daemon health and connectivity",
        command "push" $ infoH daemonPush $ progDesc "Push store paths to the daemon",
        command "run" $ infoH daemonRun $ progDesc "Launch the daemon",
        command "stop" $ infoH daemonStop $ progDesc "Stop the daemon and wait for any queued paths to be pushed",
        command "watch-exec" $ infoH daemonWatchExec $ progDesc "Run a command and upload any store paths built during its execution"
      ]

daemonDoctorParser :: Parser DaemonCommand
daemonDoctorParser = DaemonDoctor <$> daemonOptionsParser

daemonPush :: Parser DaemonCommand
daemonPush =
  DaemonPushPaths
    <$> daemonOptionsParser
    <*> daemonPushOptionsParser
    <*> many (strArgument (metavar "PATHS..."))

daemonRun :: Parser DaemonCommand
daemonRun =
  DaemonRun
    <$> daemonOptionsParser
    <*> pushOptionsParser
    <*> cacheNameParser

daemonStop :: Parser DaemonCommand
daemonStop = DaemonStop <$> daemonOptionsParser

daemonWatchExec :: Parser DaemonCommand
daemonWatchExec =
  DaemonWatchExec
    <$> daemonOptionsParser
    <*> pushOptionsParser
    <*> cacheNameParser
    <*> strArgument (metavar "CMD")
    <*> many (strArgument (metavar "-- ARGS"))

daemonOptionsParser :: Parser DaemonOptions
daemonOptionsParser =
  DaemonOptions
    <$> remoteStopOption
    <*> batchConfigParser
    <*> socketOption
    <*> keepAliveIntervalOption
    <*> keepAliveTimeoutOption
  where
    socketOption =
      optional . strOption $
        long "socket"
          <> short 's'
          <> metavar "SOCKET"
          <> help "Path to the daemon socket"

    remoteStopOption =
      enableDisableFlag True "remote-stop" "the remote stop command which allows clients to remotely shut down the daemon. Remote stop should be disabled in environments where the lifecycle of the daemon is handled by a service manager, like systemd."

    keepAliveIntervalOption =
      option auto $
        long "keep-alive-interval"
          <> metavar "SECONDS"
          <> help "Keep-alive ping interval in seconds (0 to disable)"
          <> value defaultKeepAliveInterval
          <> showDefault

    keepAliveTimeoutOption =
      option auto $
        long "keep-alive-timeout"
          <> metavar "SECONDS"
          <> help "Keep-alive timeout in seconds before considering the daemon stalled"
          <> value defaultKeepAliveTimeout
          <> showDefault

batchConfigParser :: Parser NarinfoQueryOptions
batchConfigParser =
  NarinfoQueryOptions
    <$> narinfoBatchSizeOption
    <*> narinfoBatchTimeoutOption
    <*> narinfoCacheTTLOption
    <*> narinfoMaxCacheSizeOption
  where
    narinfoBatchSizeOption =
      option auto $
        long "narinfo-batch-size"
          <> metavar "INT"
          <> help "Maximum number of paths to batch together (default: 100)"
          <> value (NarinfoQuery.nqoMaxBatchSize NarinfoQuery.defaultNarinfoQueryOptions)
          <> showDefault

    narinfoBatchTimeoutOption =
      option auto $
        long "narinfo-batch-timeout"
          <> metavar "SECONDS"
          <> help "Maximum time to wait before processing a batch in seconds. Use 0 for immediate processing (no batching). (default: 0.5)"
          <> value (realToFrac (NarinfoQuery.nqoMaxWaitTime NarinfoQuery.defaultNarinfoQueryOptions))

    narinfoCacheTTLOption =
      option auto $
        long "narinfo-cache-ttl"
          <> metavar "SECONDS"
          <> help "Time-to-live for cached narinfo results in seconds. Use 0 to disable caching (default: 300.0)"
          <> value (realToFrac (NarinfoQuery.nqoCacheTTL NarinfoQuery.defaultNarinfoQueryOptions))
          <> showDefault

    narinfoMaxCacheSizeOption =
      option auto $
        long "narinfo-max-cache-size"
          <> metavar "INT"
          <> help "Maximum number of entries in the narinfo cache. Use 0 for unlimited (default: 0)"
          <> value (NarinfoQuery.nqoMaxCacheSize NarinfoQuery.defaultNarinfoQueryOptions)
          <> showDefault

daemonPushOptionsParser :: Parser DaemonPushOptions
daemonPushOptionsParser =
  DaemonPushOptions
    <$> switch
      ( long "wait"
          <> help "Wait for the push operation to complete"
      )

deployCommand :: Parser CachixCommand
deployCommand = DeployCommand <$> DeployOptions.parser

doctorCommand :: Parser CachixCommand
doctorCommand =
  Doctor
    <$> ( DoctorOptions
            <$> cacheOption
            <*> storePathArg
        )
  where
    cacheOption =
      optional . strOption $
        long "cache"
          <> metavar "CACHE-NAME"
          <> help "Binary cache to check"

    storePathArg =
      optional . strArgument $
        metavar "STORE-PATH"
          <> help "Check if a specific store path or hash exists in the cache"

watchExecCommand :: Parser CachixCommand
watchExecCommand =
  WatchExec
    <$> watchExecModeParser
    <*> pushOptionsParser
    <*> batchConfigParser
    <*> cacheNameParser
    <*> strArgument (metavar "CMD")
    <*> many (strArgument (metavar "-- ARGS"))

data WatchExecMode = Auto | Store | PostBuildHook deriving (Enum, Bounded)

instance Show WatchExecMode where
  show Auto = "auto"
  show Store = "store"
  show PostBuildHook = "post-build-hook"

watchExecModes :: [WatchExecMode]
watchExecModes = [minBound .. maxBound]

prettyWatchExecModes :: Prelude.String
prettyWatchExecModes = intercalate " | " (fmap show watchExecModes)

watchExecModeParser :: Parser WatchExecMode
watchExecModeParser =
  option (eitherReader parseWatchExecMode) $
    long "watch-mode"
      <> value Auto
      <> showDefault
      <> metavar prettyWatchExecModes
      <> help
        "Mode in which to watch for store paths.\
        \ \"auto\" attempts to register a post-build hook.\
        \ This pushes just the store paths built during the execution of CMD.\
        \ If that fails, it falls back to watching the entire store."

parseWatchExecMode :: Prelude.String -> Either Prelude.String WatchExecMode
parseWatchExecMode "store" = Right Store
parseWatchExecMode "post-build-hook" = Right PostBuildHook
parseWatchExecMode mode = Left $ "Unsupported mode: " <> mode <> ". Supported values: " <> prettyWatchExecModes

watchStoreCommand :: Parser CachixCommand
watchStoreCommand = WatchStore <$> pushOptionsParser <*> cacheNameParser

removeCommand :: Parser CachixCommand
removeCommand = Remove <$> cacheNameParser <*> installationMode

listCommand :: Parser CachixCommand
listCommand = List <$> listOptionsParser

listOptionsParser :: Parser ListOptions
listOptionsParser =
  ListOptions
    <$> switch
      ( long "all"
          <> help "Also show non-Cachix substituters"
      )

useCommand :: Parser CachixCommand
useCommand = Use <$> cacheNameParser <*> installationMode

installationMode :: Parser InstallationMode.UseOptions
installationMode =
  InstallationMode.UseOptions <$> useMode <*> nixosFolderPath <*> outputDir
  where
    useMode =
      optional . option (maybeReader InstallationMode.fromString) $
        long "mode"
          <> short 'm'
          <> metavar "nixos | root-nixconf | user-nixconf"
          <> help "Mode in which to configure binary caches for Nix. Supported values: nixos | root-nixconf | user-nixconf"

    nixosFolderPath =
      strOption $
        long "nixos-folder"
          <> short 'd'
          <> help "Base directory for NixOS configuration generation"
          <> value "/etc/nixos/"
          <> showDefault

    outputDir =
      optional . strOption $
        long "output-directory"
          <> short 'O'
          <> help "Output directory where a self-contained nix.conf and netrc will be updated."

versionParser :: Parser CachixCommand
versionParser =
  flag' Version $
    long "version"
      <> short 'V'
      <> help "Show cachix version"

-- TODO: usage footer
infoH :: Parser a -> InfoMod a -> ParserInfo a
infoH a = info (helper <*> a)
