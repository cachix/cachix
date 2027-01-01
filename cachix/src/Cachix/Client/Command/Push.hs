{-# LANGUAGE QuasiQuotes #-}

module Cachix.Client.Command.Push
  ( push,
    pushStrategy,
    PushCacheInfo (..),
    TraceFailurePolicy (..),
    traceFailureExitCode,
    withPushParams,
    withPushParams',
    withPushParamsWithCacheInfo,
    publishTracesForPaths,
    publishTracesForChain,
    publishTracesForChainWith,
    publishChainAndReport,
    handleCacheResponse,
    getConfigSigningKey,
    getPushSecret,
    getPushSecretRequired,
  )
where

import Cachix.API qualified as API
import Cachix.Client.BuildTrace qualified as BuildTrace
import Cachix.Client.CNix (logStorePathWarning)
import Cachix.Client.Config qualified as Config
import Cachix.Client.Deprecation qualified as Deprecation
import Cachix.Client.Env (Env (..), effectiveHost)
import Cachix.Client.Exception (CachixException (..))
import Cachix.Client.HumanSize (humanSize)
import Cachix.Client.OptionsParser as Options (PushOptions (..))
import Cachix.Client.Progress qualified as Progress
import Cachix.Client.Push as Push
import Cachix.Client.Retry (retryClientM)
import Cachix.Client.SecretSpec qualified as SecretSpec
import Cachix.Client.Secrets
import Cachix.Client.Servant
import Cachix.Client.Terminal (useInteractiveProgressForHandles)
import Cachix.Client.URI (getBaseUrl)
import Cachix.Types.BinaryCache (BinaryCacheName)
import Cachix.Types.BinaryCache qualified as BinaryCache
import Cachix.Types.Capabilities (Capabilities)
import Cachix.Types.Capabilities qualified as Capabilities
import Control.Exception.Safe (throwM)
import Control.Retry (RetryStatus (rsIterNumber))
import Data.ByteString qualified as BS
import Data.Conduit qualified as Conduit
import Data.String.Here
import Data.Text qualified as T
import Hercules.CNix (StorePath)
import Hercules.CNix.Store (Store, storePathToPath, withStore)
import Network.HTTP.Types (status401, status404)
import Protolude hiding (toS)
import Protolude.Conv
import Servant.Auth ()
import Servant.Auth.Client
import Servant.Client.Streaming
import Servant.Conduit ()
import System.Console.Pretty
import System.Environment (lookupEnv)
import System.IO (hIsTerminalDevice)

-- | Server metadata needed for build-trace publishing alongside a push.
data PushCacheInfo = PushCacheInfo
  { pciCapabilities :: Capabilities,
    pciPublicSigningKeys :: [Text]
  }
  deriving stock (Eq, Show)

-- | Whether trace-publishing errors should fail the command.
data TraceFailurePolicy = FailOnTraceErrors | IgnoreTraceErrors
  deriving stock (Eq, Show)

-- | Exit code required by a trace failure policy for a publish report.
traceFailureExitCode :: TraceFailurePolicy -> BuildTrace.PublishOutcomeReport -> Maybe ExitCode
traceFailureExitCode policy BuildTrace.PublishOutcomeReport {porErrors} =
  case policy of
    FailOnTraceErrors | not (null porErrors) -> Just (ExitFailure 3)
    _ -> Nothing

-- | Capability decision and server metadata for build-trace handling.
data TraceHandling = TraceHandling
  { thCacheInfo :: PushCacheInfo,
    thSupportsTraces :: Bool
  }

traceHandlingFor :: PushCacheInfo -> TraceHandling
traceHandlingFor cacheInfo =
  TraceHandling
    { thCacheInfo = cacheInfo,
      thSupportsTraces = Capabilities.hasCapability Capabilities.publishBuildTraces (pciCapabilities cacheInfo)
    }

push :: Env -> PushOptions -> BinaryCacheName -> [Text] -> IO ()
push env opts name cliPaths = do
  hasStdin <- not <$> hIsTerminalDevice stdin
  inputStorePaths <-
    case (hasStdin, cliPaths) of
      (False, []) -> throwIO $ NoInput "You need to specify store paths either as stdin or as an command argument"
      (True, []) -> T.words <$> getContents
      -- If we get both stdin and cli args, prefer cli args.
      -- This avoids hangs in cases where stdin is non-interactive but unused by caller
      -- some programming environments always create a (non-interactive) stdin
      -- that may or may not be written to by the caller.
      -- This is somewhat like the behavior of `cat` for example.
      (_, paths) -> return paths
  Progress.withConsoleRegions $
    withPushParamsWithCacheInfo env opts name $ \pushParams cacheInfo -> do
      let traceHandling = traceHandlingFor cacheInfo
          store = pushParamsStore pushParams
          supportsTraces = thSupportsTraces traceHandling
          rawFilePaths = map toS inputStorePaths
      BuildTrace.PushPlan {..} <- BuildTrace.planPushTargets store supportsTraces rawFilePaths
      forM_ (BuildTrace.rcWarnings ppChain) $ \w ->
        putErrText $ color Yellow $ "Warning: " <> BuildTrace.renderResolveWarning w
      liftIO $ forM_ ppInvalidPaths $ uncurry logStorePathWarning
      pushedPaths <-
        pushClosure
          (mapConcurrentlyBounded (numJobs opts))
          pushParams
          ppValidPaths
      report <-
        if thSupportsTraces traceHandling
          then publishTracesForChain env pushParams (thCacheInfo traceHandling) ppChain
          else pure BuildTrace.emptyPublishOutcomeReport
      reportBuildTraceOutcome env FailOnTraceErrors report
      let noTraces = not (BuildTrace.resolvedChainHasWork ppChain)
      if null inputStorePaths
        then putErrText "Nothing to push."
        else
          if null pushedPaths && noTraces
            then putErrText "Nothing to push - all store paths are already on Cachix."
            else putErrText "\nAll done."

publishTracesForPaths :: Env -> PushParams IO () -> PushCacheInfo -> [FilePath] -> IO ()
publishTracesForPaths env pushParams cacheInfo paths =
  let traceHandling = traceHandlingFor cacheInfo
   in when (thSupportsTraces traceHandling && not (null paths)) $ do
        chain <- BuildTrace.resolveChain (pushParamsStore pushParams) paths
        publishChainAndReportWith env pushParams traceHandling chain

publishChainAndReport :: Env -> PushParams IO () -> PushCacheInfo -> BuildTrace.ResolvedChain -> IO ()
publishChainAndReport env pushParams cacheInfo chain =
  let traceHandling = traceHandlingFor cacheInfo
   in when (thSupportsTraces traceHandling) $
        publishChainAndReportWith env pushParams traceHandling chain

publishChainAndReportWith :: Env -> PushParams IO () -> TraceHandling -> BuildTrace.ResolvedChain -> IO ()
publishChainAndReportWith env pushParams traceHandling chain = do
  forM_ (BuildTrace.rcWarnings chain) $ \w ->
    putErrText $ color Yellow $ "Warning: " <> BuildTrace.renderResolveWarning w
  report <- publishTracesForChain env pushParams (thCacheInfo traceHandling) chain
  reportBuildTraceOutcome env IgnoreTraceErrors report

publishTracesForChain :: Env -> PushParams m r -> PushCacheInfo -> BuildTrace.ResolvedChain -> IO BuildTrace.PublishOutcomeReport
publishTracesForChain env pushParams cacheInfo chain =
  publishTracesForChainWith
    pushParams
    (toS (baseUrlHost (getBaseUrl (effectiveHost env))))
    (pciPublicSigningKeys cacheInfo)
    (pciCapabilities cacheInfo)
    chain

publishTracesForChainWith ::
  PushParams m r ->
  Text ->
  [Text] ->
  Capabilities ->
  BuildTrace.ResolvedChain ->
  IO BuildTrace.PublishOutcomeReport
publishTracesForChainWith pushParams domain publicSigningKeys caps chain = do
  let (token, mSigningKey) = case pushParamsSecret pushParams of
        PushToken t -> (t, Nothing)
        PushSigningKey t sk -> (t, Just sk)
  BuildTrace.publishResolvedChain
    (pushParamsClientEnv pushParams)
    token
    (pushParamsName pushParams)
    domain
    publicSigningKeys
    mSigningKey
    caps
    chain

reportBuildTraceOutcome :: Env -> TraceFailurePolicy -> BuildTrace.PublishOutcomeReport -> IO ()
reportBuildTraceOutcome env policy report@BuildTrace.PublishOutcomeReport {porErrors} = do
  BuildTrace.emitPublishReportWarnings (noticeTracker env) report
  forM_ porErrors $ \err ->
    putErrText $ color Red $ "Error: failed to publish build traces: " <> err
  for_ (traceFailureExitCode policy report) exitWith

pushStrategy :: Store -> Maybe Token -> PushOptions -> Text -> BinaryCache.CompressionMethod -> StorePath -> PushStrategy IO ()
pushStrategy store authToken opts name compressionMethod storePath =
  PushStrategy
    { onAlreadyPresent = pass,
      on401 = handleCacheResponse name authToken,
      onError = throwM,
      onAttempt = \_ _ -> pass,
      onUncompressedNARStream = showUploadProgress,
      onDone = pass,
      Push.compressionMethod = compressionMethod,
      Push.compressionLevel = Options.compressionLevel opts,
      Push.chunkSize = Options.chunkSize opts,
      Push.numConcurrentChunks = Options.numConcurrentChunks opts,
      Push.omitDeriver = Options.omitDeriver opts
    }
  where
    retryText :: RetryStatus -> Text
    retryText retryStatus =
      if rsIterNumber retryStatus == 0
        then ""
        else color Yellow $ "retry #" <> show (rsIterNumber retryStatus) <> " "

    showUploadProgress retryStatus size = do
      let hSize = humanSize $ fromIntegral size
      path <- liftIO $ decodeUtf8With lenientDecode <$> storePathToPath store storePath

      interactiveProgress <- liftIO $ useInteractiveProgressForHandles [stdout, stderr]
      if interactiveProgress
        then do
          let acquire = Progress.newUploadProgressBar (toS path) size (toS (retryText retryStatus))
          Conduit.bracketP acquire Progress.cancelProgressBar $ \progressBar -> do
            Conduit.awaitForever $ \chunk -> do
              Conduit.yield chunk
              liftIO $ Progress.tickProgressBar progressBar (BS.length chunk)
            liftIO $ Progress.completeProgressBar progressBar
        else do
          -- we append newline instead of putStrLn due to https://github.com/haskell/text/issues/242
          appendErrText $ retryText retryStatus <> "Pushing " <> path <> " (" <> hSize <> ")\n"
          Conduit.awaitForever Conduit.yield

withPushParams :: Env -> PushOptions -> BinaryCacheName -> (PushParams IO () -> IO ()) -> IO ()
withPushParams env pushOpts name m =
  withPushParamsWithCacheInfo env pushOpts name (\params _ -> m params)

withPushParamsWithCacheInfo :: Env -> PushOptions -> BinaryCacheName -> (PushParams IO () -> PushCacheInfo -> IO ()) -> IO ()
withPushParamsWithCacheInfo env pushOpts name m = do
  pushSecret <- getPushSecretRequired (config env) name
  withPushParamsWithCacheInfo' env pushOpts name pushSecret m

withPushParams' :: Env -> PushOptions -> BinaryCacheName -> PushSecret -> (PushParams IO () -> IO ()) -> IO ()
withPushParams' env pushOpts name pushSecret m =
  withPushParamsWithCacheInfo' env pushOpts name pushSecret (\params _ -> m params)

withPushParamsWithCacheInfo' :: Env -> PushOptions -> BinaryCacheName -> PushSecret -> (PushParams IO () -> PushCacheInfo -> IO ()) -> IO ()
withPushParamsWithCacheInfo' env pushOpts name pushSecret m = do
  let authToken = getAuthTokenFromPushSecret pushSecret

  mBinaryCache <- case pushSecret of
    PushSigningKey tok _ -> do
      res <- retryClientM (clientenv env) $ API.getCache cachixClient tok name
      pure $ rightToMaybe res
    PushToken token -> do
      res <- retryClientM (clientenv env) $ API.getCache cachixClient token name
      case res of
        Left err -> handleCacheResponse name authToken err
        Right binaryCache -> pure (Just binaryCache)
  let compressionMethodBackend = BinaryCache.preferredCompressionMethod <$> mBinaryCache
      cacheInfo =
        PushCacheInfo
          { pciCapabilities = maybe mempty BinaryCache.capabilities mBinaryCache,
            pciPublicSigningKeys = maybe [] BinaryCache.publicSigningKeys mBinaryCache
          }
      compressionMethod =
        fromMaybe BinaryCache.ZSTD (head $ catMaybes [Options.compressionMethod pushOpts, compressionMethodBackend])
  Deprecation.emitCapabilityDeprecations
    (noticeTracker env)
    [Capabilities.publishBuildTraces]
    (pciCapabilities cacheInfo)

  withStore $ \store ->
    m
      PushParams
        { pushParamsName = name,
          pushParamsSecret = pushSecret,
          pushParamsClientEnv = clientenv env,
          pushOnClosureAttempt = \full missing -> do
            unless (null missing) $ do
              let numMissing = length missing
                  numCached = length full - numMissing
              putErrText $ "Pushing " <> show numMissing <> " paths (" <> show numCached <> " are already present) using " <> T.toLower (show compressionMethod) <> " to cache " <> name <> " ⏳\n"
            return missing,
          pushParamsStrategy = pushStrategy store authToken pushOpts name compressionMethod,
          pushParamsStore = store
        }
      cacheInfo

handleCacheResponse :: Text -> Maybe Token -> ClientError -> IO a
handleCacheResponse name optionalAuthToken err
  | isErr err status401 && isJust optionalAuthToken = throwM $ accessDeniedBinaryCache name (failureResponseBody err)
  | isErr err status401 = throwM $ notAuthenticatedBinaryCache name
  | isErr err status404 = throwM $ BinaryCacheNotFound $ "Binary cache " <> name <> " does not exist."
  | otherwise = throwM err

failureResponseBody :: ClientError -> Maybe ByteString
failureResponseBody (FailureResponse _ response) = Just $ toS $ responseBody response
failureResponseBody _ = Nothing

notAuthenticatedBinaryCache :: Text -> CachixException
notAuthenticatedBinaryCache name =
  AccessDeniedBinaryCache $
    "Binary cache " <> name <> " doesn't exist or it's private and you need a token: " <> Config.noAuthTokenError

accessDeniedBinaryCache :: Text -> Maybe ByteString -> CachixException
accessDeniedBinaryCache name maybeBody =
  AccessDeniedBinaryCache $ "Binary cache " <> name <> " doesn't exist or you don't have access." <> context maybeBody
  where
    context Nothing = ""
    context (Just body) = " Error: " <> toS body

-- | Fetch the push credentials from the environment or config.
getPushSecret ::
  Config.Config ->
  -- | Cache name
  Text ->
  IO (Either Text PushSecret)
getPushSecret config name = do
  token <- Config.getLocalAuthToken config
  key <- toS <<$>> lookupEnv "CACHIX_SIGNING_KEY"
  case key <|> getConfigSigningKey config name of
    Just signingKey -> return $ signed token signingKey
    -- An empty cache entry records a signing key stored via secretspec.
    Nothing | Just auth <- token, not hasStoredKey -> return $ Right $ PushToken auth
    Nothing -> do
      auth <- case token of
        Just t -> return $ Just t
        Nothing -> fmap (Token . toS) <$> SecretSpec.getAuthToken
      signingKey <- SecretSpec.getSigningKey name
      return $ case signingKey of
        Just value -> signed auth value
        Nothing -> maybe (Left msg) (Right . PushToken) auth
  where
    signed token value = PushSigningKey (fromMaybe (Token "") token) <$> parseSigningKeyLenient value
    hasStoredKey = any (\bc -> Config.name bc == name && T.null (Config.secretKey bc)) (Config.binaryCaches config)

    msg :: Text
    msg =
      [iTrim|
Neither auth token nor signing key are present.

They are looked up via $CACHIX_AUTH_TOKEN and $CACHIX_SIGNING_KEY,
and if missing also looked up from ~/.config/cachix/cachix.dhall
    |]
        <> secretspecHint
        <> "\n\nRead https://mycache.cachix.org for instructions how to push to your binary cache."

    secretspecHint :: Text
    secretspecHint
      | SecretSpec.supported =
          "\n\nWith secretspec (https://secretspec.dev) they can also be declared in your project's secretspec.toml, or stored once for all projects: cachix authtoken and cachix generate-keypair store credentials via secretspec by default when it is configured."
      | otherwise = ""

getConfigSigningKey :: Config.Config -> Text -> Maybe Text
getConfigSigningKey config name =
  -- Prioritize keys added last for compatibility with existing config
  -- files that contain duplicate cache entries.
  foldl' selectKey Nothing (Config.binaryCaches config)
  where
    selectKey current bc
      | Config.name bc == name && not (T.null (Config.secretKey bc)) = Just (Config.secretKey bc)
      | otherwise = current

-- | Like 'getPushSecret', but throws a fatal error if the secret is not found.
getPushSecretRequired ::
  Config.Config ->
  -- | Cache name
  Text ->
  -- | Secret key or exception
  IO PushSecret
getPushSecretRequired config name = do
  epushSecret <- getPushSecret config name
  case epushSecret of
    -- TODO: technically, we're missing any credentials, not just the signing key
    Left err -> throwIO $ NoSigningKey err
    Right pushSecret -> return pushSecret

-- | Put text to stderr without a new line.
--
-- This is safe to use when printing from multiple threads, unlike hPutStrLn which may fail to insert the newline at the right place.
appendErrText :: (MonadIO m) => Text -> m ()
appendErrText = hPutStr stderr
