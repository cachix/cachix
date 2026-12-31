{-# LANGUAGE DuplicateRecordFields #-}

module DeprecationSpec (spec) where

import Cachix.API.Deprecation (DeprecationInfo (..))
import Cachix.API.V3.Codes
  ( CommonWarning (..),
    OrUnknown (..),
    RawError (..),
    Warning (..),
  )
import Cachix.Client.Config qualified as Config
import Cachix.Client.Deprecation
import Cachix.Client.Env (createClientEnvWithNotices)
import Cachix.Client.URI (parseURI)
import Cachix.Types.Capabilities (Capabilities, buildTraceDependencies, publishBuildTraces)
import Data.Aeson (eitherDecode)
import Data.ByteString qualified as BS
import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..), addUTCTime)
import Network.HTTP.Client (httpLbs, parseRequest)
import Network.Socket.ByteString qualified as Socket
import Protolude hiding (toS)
import Protolude.Conv (toS)
import Servant.Client.Streaming (ClientEnv (manager))
import StalledServer (withServer)
import Test.Hspec

spec :: Spec
spec = describe "Cachix.Client.Deprecation" $ do
  let t0 = UTCTime (fromGregorian 2026 6 1) 0
      sunTime = UTCTime (fromGregorian 2026 9 1) 0

  it "renders a concise human-readable notice" $ do
    let info =
          DeprecationInfo
            { deprecatedAt = Just t0,
              sunsetAt = Just sunTime,
              deprecationUrl = Just "https://docs.cachix.org/api/v3",
              successorUrl = Just "/api/v3/"
            }
    renderDeprecationNotice (Just "The /api/v3-alpha/ API") info
      `shouldBe` "The /api/v3-alpha/ API is deprecated and will be removed on 2026-09-01. Upgrade cachix to use /api/v3/. See https://docs.cachix.org/api/v3."

  it "deduplicates identical notices within the cooldown window and re-emits after expiry" $ do
    nowRef <- newIORef t0
    emittedRef <- newIORef ([] :: [Text])
    tracker <-
      newNoticeTrackerWith
        defaultNoticeCooldown
        (readIORef nowRef)
        (\msg -> modifyIORef' emittedRef (<> [msg]))
    replicateM_ 5 $ emitNotice tracker "k1" "API v3-alpha is deprecated."
    emitNotice tracker "k2" "Another notice."
    readIORef emittedRef `shouldReturn` ["API v3-alpha is deprecated.", "Another notice."]
    -- Advance clock past 24h cooldown
    writeIORef nowRef (addUTCTime (defaultNoticeCooldown + 1) t0)
    emitNotice tracker "k1" "API v3-alpha is deprecated."
    readIORef emittedRef `shouldReturn` ["API v3-alpha is deprecated.", "Another notice.", "API v3-alpha is deprecated."]

  it "intercepts RFC 9745 Deprecation, RFC 8594 Sunset, and Link headers once across multiple HTTP requests" $ do
    emittedRef <- newIORef ([] :: [Text])
    tracker <-
      newNoticeTrackerWith
        defaultNoticeCooldown
        (pure t0)
        (\msg -> modifyIORef' emittedRef (<> [msg]))
    withServer respondDeprecated $ \port _ -> do
      let hostUri = either (panic . show) identity (parseURI ("http://127.0.0.1:" <> show port))
          opts = Config.CachixOptions {Config.configPath = "/dev/null", Config.host = hostUri, Config.verbose = False}
      cenv <- createClientEnvWithNotices tracker opts
      req <- parseRequest ("http://127.0.0.1:" <> show port <> "/api/v3-alpha/cache/demo/build-traces")
      replicateM_ 3 $ void $ httpLbs req (manager cenv)
    msgs <- readIORef emittedRef
    length msgs `shouldBe` 1
    case msgs of
      [msg] -> do
        toS msg `shouldContain` "2026-09-01"
        toS msg `shouldContain` "/api/v3/cache/demo/build-traces"
        toS msg `shouldContain` "https://docs.cachix.org/api/v3"
      _ -> expectationFailure ("Expected 1 notice, got: " <> show msgs)

  it "deduplicates HTTP Deprecation headers against V3 JSON EndpointDeprecated warnings" $ do
    emittedRef <- newIORef ([] :: [Text])
    tracker <-
      newNoticeTrackerWith
        defaultNoticeCooldown
        (pure t0)
        (\msg -> modifyIORef' emittedRef (<> [msg]))
    withServer respondDeprecated $ \port _ -> do
      let hostUri = either (panic . show) identity (parseURI ("http://127.0.0.1:" <> show port))
          opts = Config.CachixOptions {Config.configPath = "/dev/null", Config.host = hostUri, Config.verbose = False}
      cenv <- createClientEnvWithNotices tracker opts
      req <- parseRequest ("http://127.0.0.1:" <> show port <> "/api/v3-alpha/cache/demo/build-traces")
      void $ httpLbs req (manager cenv)
    let jsonWarnings :: [OrUnknown (Warning Void)]
        jsonWarnings =
          [ Known
              ( Common
                  EndpointDeprecated
                    { sunset = Just sunTime,
                      replacement = Just "/api/v3/cache/demo/build-traces",
                      docsUrl = Just "https://docs.cachix.org/api/v3"
                    }
              )
          ]
    emitV3Warnings tracker jsonWarnings
    msgs <- readIORef emittedRef
    length msgs `shouldBe` 1

  it "deduplicates V3 EndpointDeprecated and unknown warnings across batches" $ do
    emittedRef <- newIORef ([] :: [Text])
    tracker <-
      newNoticeTrackerWith
        defaultNoticeCooldown
        (pure t0)
        (\msg -> modifyIORef' emittedRef (<> [msg]))
    let warnings :: [OrUnknown (Warning Void)]
        warnings =
          [ Known (Common EndpointDeprecated {sunset = Just sunTime, replacement = Just "/api/v3/", docsUrl = Nothing}),
            Unknown RawError {code = "future_warning", message = "Future notice.", fields = mempty}
          ]
    replicateM_ 4 $ emitV3Warnings tracker warnings
    msgs <- readIORef emittedRef
    length msgs `shouldBe` 2

  it "emits capability deprecation warnings once per deprecated capability" $ do
    emittedRef <- newIORef ([] :: [Text])
    tracker <-
      newNoticeTrackerWith
        defaultNoticeCooldown
        (pure t0)
        (\msg -> modifyIORef' emittedRef (<> [msg]))
    let caps :: Capabilities
        caps =
          either (panic . toS) identity $
            eitherDecode "{\"publish-build-traces-alpha\":{\"deprecated\":true,\"message\":\"Upgrade cachix.\"},\"build-trace-dependencies-alpha\":{}}"
    replicateM_ 3 $ emitCapabilityDeprecations tracker [publishBuildTraces, buildTraceDependencies] caps
    readIORef emittedRef `shouldReturn` ["Upgrade cachix."]
  where
    respondDeprecated connection = do
      _ <- readHeaders connection ""
      let body = "{\"data\":{\"results\":[]}}" :: ByteString
      Socket.sendAll connection $
        "HTTP/1.1 200 OK\r\n"
          <> "Content-Type: application/json\r\n"
          <> "Deprecation: @1780272000\r\n"
          <> "Sunset: Tue, 01 Sep 2026 00:00:00 GMT\r\n"
          <> "Link: <https://docs.cachix.org/api/v3>; rel=\"deprecation\"\r\n"
          <> "Link: </api/v3/cache/demo/build-traces>; rel=\"successor-version\"\r\n"
          <> "Connection: close\r\n"
          <> "Content-Length: "
          <> show (BS.length body)
          <> "\r\n\r\n"
          <> body

    readHeaders connection received
      | "\r\n\r\n" `BS.isInfixOf` received = pure received
      | otherwise = do
          chunk <- Socket.recv connection 4096
          if BS.null chunk then pure received else readHeaders connection (received <> chunk)
