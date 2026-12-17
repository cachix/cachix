module Main where

import Control.Concurrent (threadDelay)
import Control.Monad (unless, when)
import Data.Aeson (Object, Value, decodeStrict, encode, object, (.:), (.=))
import Data.Aeson.Types (parseMaybe)
import Data.ByteString.Char8 qualified as BS
import Data.ByteString.Lazy.Char8 qualified as LBS
import Data.Text (Text)
import Data.Text qualified as T
import SecretSpec.IPC
import System.Environment (getArgs, getExecutablePath)
import System.IO (hFlush, stdout)
import System.Timeout (timeout)
import Test.Hspec

main :: IO ()
main = do
  args <- getArgs
  case args of
    "serve" : _ -> serve args
    _ -> getExecutablePath >>= hspec . spec

spec :: FilePath -> Spec
spec binary = describe "resolver IPC" $ do
  let options mode = Options binary "test" "1" (Inline "manifest" "/") Nothing (Just mode) Nothing Nothing
      readOne mode = withResolver (options mode) ReadOnly fetch
      fetch resolver = get resolver attribution "TOKEN"
      store resolver = set resolver attribution "TOKEN"
      attribution = Purpose "test" "example"
  it "matches consecutive requests and accepts a split value after a notification" $
    withResolver (options "normal") ReadWrite $ \resolver -> do
      fetch resolver `shouldReturn` Just "one\ntwo"
      store resolver "one\ntwo"
      fetch resolver `shouldReturn` Nothing
  it "keeps a read-only session read-only even when offered writes" $
    withResolver (options "normal") ReadOnly $ \resolver ->
      store resolver "value" `shouldThrow` (== ReadOnlySession)
  it "rejects a mismatched protocol version before calling the application" $
    withResolver (options "version") ReadOnly (\_ -> expectationFailure "unexpected application call")
      `shouldThrow` (== ProtocolError)
  it "rejects inconsistent response envelopes and truncated frames" $
    mapM_ (\mode -> readOne mode `shouldThrow` (== ProtocolError)) ["id", "duplicate", "both", "truncated", "crlf"]
  it "enforces negotiated response and request sizes" $ do
    readOne "oversize" `shouldThrow` (== ProtocolError)
    withResolver (options "normal") ReadWrite (\resolver -> store resolver (T.replicate 4096 "x"))
      `shouldThrow` (== ProtocolError)
  it "discards remote error details" $
    readOne "error" `shouldThrow` (== RequestFailed)
  it "does not reuse a session after an interrupted request" $
    withResolver (options "stall") ReadOnly $ \resolver -> do
      timeout 100000 (fetch resolver) `shouldReturn` Nothing
      fetch resolver `shouldThrow` (== Unavailable)
  it "keeps a confirmed write successful if shutdown loses its reply" $
    withResolver (options "disconnect") ReadWrite (`store` "one\ntwo")
  it "bounds startup time even if the resolver never answers" $
    readOne "stall-init" `shouldThrow` (== DeadlineExceeded)

-- The test executable doubles as the resolver. Use the profile as a fixture
-- selector so no process-wide environment or real credentials are involved.
serve :: [String] -> IO ()
serve args = do
  (1, "rpc.initialize", params) <- request
  Just mode <- pure $ parseMaybe (\o -> o .: "application" >>= (.: "profile")) params
  let version = if mode == ("version" :: Text) then 2 else 1 :: Int
  when (mode == "stall-init") $ threadDelay 30000000
  respond 1 $
    object
      [ "protocol" .= ("secretspec.resolver" :: Text),
        "version" .= version,
        "methods" .= (["resolver.get", "resolver.release", "resolver.set"] :: [Text]),
        "server" .= object ["name" .= ("fake" :: Text), "version" .= ("1" :: Text)],
        "capabilities" .= object [],
        "limits" .= object ["max_frame_bytes" .= (4096 :: Int), "max_in_flight" .= (1 :: Int)],
        "application" .= object ["manifest_kind" .= ("inline" :: Text), "supports_inline_manifest" .= True]
      ]
  loop mode 2
  where
    loop mode expected = do
      (ident, method, params) <- request
      unless (ident == expected) $ fail "unexpected request ID"
      let next = loop mode (expected + 1)
          raw = BS.putStrLn
      case method of
        "rpc.shutdown" -> respond ident (object [])
        "resolver.set" -> do
          unless (args == ["serve"] && parseMaybe (.: "value") params == Just ("one\ntwo" :: Text)) $ fail "bad write"
          respond ident (object ["status" .= ("stored" :: Text)])
          unless (mode == "disconnect") next
        "resolver.get" -> case mode of
          "id" -> respond 9 (object ["status" .= ("missing" :: Text)])
          "duplicate" -> raw "{\"jsonrpc\":\"2.0\",\"id\":2,\"id\":2,\"result\":{\"status\":\"missing\"}}"
          "both" -> raw "{\"jsonrpc\":\"2.0\",\"id\":2,\"result\":{\"status\":\"missing\"},\"error\":{}}"
          "truncated" -> BS.putStr "{\"jsonrpc\":\"2.0\",\"id\":2,\"result\":{\"status\":\"missing\"}}"
          "crlf" -> raw "{\"jsonrpc\":\"2.0\",\"id\":2,\"result\":{\"status\":\"missing\"}}\r"
          "oversize" -> BS.putStr (BS.replicate 4097 ' ') >> hFlush stdout >> threadDelay 30000000
          "error" -> raw "{\"jsonrpc\":\"2.0\",\"id\":2,\"error\":{\"message\":\"private\",\"code\":-32008,\"data\":{\"kind\":\"operation_failed\",\"retryable\":false}}}" >> hFlush stdout >> next
          "stall" -> threadDelay 30000000
          _
            | ident == 2 -> do
                raw "{\"jsonrpc\":\"2.0\",\"method\":\"unknown\",\"params\":{}}"
                BS.putStr "{\"jsonrpc\":\"2.0\","
                hFlush stdout
                threadDelay 10000
                raw "\"id\":2,\"result\":{\"status\":\"resolved\",\"representation\":\"value\",\"value\":\"one\\ntwo\"}}"
                hFlush stdout
                next
            | otherwise -> respond ident (object ["status" .= ("undeclared" :: Text)]) >> next
        _ -> fail "unexpected method"

request :: IO (Int, Text, Object)
request = do
  Just obj <- decodeStrict <$> BS.getLine
  Just result <- pure $ parseMaybe (\o -> (,,) <$> o .: "id" <*> o .: "method" <*> o .: "params") obj
  pure result

respond :: Int -> Value -> IO ()
respond ident result = do
  LBS.putStrLn $ encode $ object ["jsonrpc" .= ("2.0" :: Text), "id" .= ident, "result" .= result]
  hFlush stdout
