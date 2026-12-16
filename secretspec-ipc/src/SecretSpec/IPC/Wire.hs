{-# LANGUAGE LambdaCase #-}

module SecretSpec.IPC.Wire
  ( ResolverError (..),
    Connection,
    withConnection,
    request,
    shutdown,
    frameLimit,
  )
where

import Control.Concurrent (threadDelay)
import Control.Concurrent.MVar
import Control.Exception
import Control.Monad (guard, unless, void, when)
import Data.Aeson (Object, Value (..), encode, object, (.:), (.=))
import Data.Aeson.KeyMap qualified as KM
import Data.Aeson.Parser (jsonNoDup')
import Data.Aeson.Types (parseMaybe)
import Data.Attoparsec.ByteString qualified as A
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.IORef
import Data.Text (Text)
import Data.Time.Clock.POSIX (getPOSIXTime)
import System.IO
import System.IO.Error (catchIOError)
import System.Posix.Signals (sigKILL, signalProcessGroup)
import System.Process
import System.Timeout (timeout)

-- | Failures omit raw frames, provider diagnostics and sensitive metadata.
data ResolverError = Unavailable | ProtocolError | RequestFailed | DeadlineExceeded | ReadOnlySession
  deriving (Eq, Show)

instance Exception ResolverError

frameLimit :: Int
frameLimit = 1048576

data Connection = Connection
  { input :: Handle,
    output :: Handle,
    remaining :: IORef BS.ByteString,
    nextId :: MVar (Maybe Int)
  }

withConnection :: FilePath -> [String] -> (Connection -> IO a) -> IO a
withConnection executable args action =
  withFile "/dev/null" WriteMode $ \sink -> do
    let command =
          (proc executable args)
            { std_in = CreatePipe,
              std_out = CreatePipe,
              std_err = UseHandle sink,
              close_fds = True,
              create_group = True
            }
        start = catchIOError (createProcess command) (const $ throwIO Unavailable)
    bracket start stop $ \case
      (Just writer, Just reader, _, _) -> do
        hSetBinaryMode writer True
        hSetBinaryMode reader True
        hSetBuffering writer NoBuffering
        connection <- Connection writer reader <$> newIORef BS.empty <*> newMVar (Just 1)
        action connection
      _ -> throwIO Unavailable
  where
    -- Closing stdin also lets a failed session clean up on EOF. Bound the
    -- grace period in case a resolver or provider keeps the pipes open.
    stop handles@(writer, _, _, child) = do
      let wait = getProcessExitCode child >>= maybe (threadDelay 10000 >> wait) (const $ pure ())
          finish = do
            mapM_ (\h -> catchIOError (hClose h) (const $ pure ())) writer
            void $ timeout 1000000 wait
          kill = do
            pid <- getPid child
            mapM_ (\p -> catchIOError (signalProcessGroup sigKILL p) (const $ pure ())) pid
            cleanupProcess handles
      finish `finally` kill

-- Cleanup failure must not invalidate an acknowledged write.
shutdown :: Connection -> Int -> IO ()
shutdown conn limit = do
  let close = void $ request conn limit 4000 "rpc.shutdown" (object [])
  void $ timeout 4000000 (catch close ignore)
  where
    ignore :: ResolverError -> IO ()
    ignore _ = pure ()

-- Serialize requests. A cancelled or broken exchange poisons the connection,
-- so a late reply can never acknowledge a subsequent write.
request :: Connection -> Int -> Int -> Text -> Value -> IO Object
request conn limit milliseconds method params = mask $ \restore -> do
  let counter = nextId conn
  current <- takeMVar counter
  case current of
    Nothing -> putMVar counter Nothing >> throwIO Unavailable
    Just ident -> do
      reply <- restore (timed ident) `onException` putMVar counter Nothing
      putMVar counter (if method == "rpc.shutdown" then Nothing else Just (ident + 1))
      maybe (throwIO RequestFailed) pure reply
  where
    timed ident = do
      result <- catchIOError (timeout (milliseconds * 1000) (exchange ident)) (const $ throwIO Unavailable)
      maybe (throwIO DeadlineExceeded) pure result
    exchange ident = do
      now <- getPOSIXTime
      let end = floor (now * 1000) + toInteger milliseconds
          frame =
            LBS.toStrict $
              encode $
                object
                  [ "jsonrpc" .= ("2.0" :: Text),
                    "id" .= ident,
                    "method" .= method,
                    "_meta" .= object ["deadline_unix_ms" .= end],
                    "params" .= params
                  ]
      when (BS.length frame > limit) $ throwIO ProtocolError
      BS.hPut (input conn) (BS.snoc frame 10)
      receive ident
    receive ident = do
      message <- readFrame conn limit
      unless (KM.lookup "jsonrpc" message == Just (String "2.0")) $ throwIO ProtocolError
      case KM.lookup "method" message of
        Just (String _) | all (`elem` ["jsonrpc", "method", "params"]) (KM.keys message) -> receive ident
        Just _ -> throwIO ProtocolError
        Nothing -> do
          let response obj = do
                actual <- obj .: "id"
                guard (actual == ident)
                case (KM.lookup "result" obj, KM.lookup "error" obj) of
                  (Just (Object result), Nothing) -> pure (Just result)
                  (Nothing, Just (Object _)) -> pure Nothing
                  _ -> fail "invalid response"
          maybe (throwIO ProtocolError) pure (parseMaybe response message)

-- Bound accumulation before parsing, including when a peer never sends LF.
readFrame :: Connection -> Int -> IO Object
readFrame conn limit = readIORef (remaining conn) >>= collect [] limit
  where
    collect chunks room bytes = do
      let (part, suffix) = BS.break (== 10) bytes
          left = room - BS.length part
      when (left < 0 || BS.elem 13 part) $ throwIO ProtocolError
      case BS.uncons suffix of
        Nothing -> do
          more <- BS.hGetSome (output conn) (min 8192 (left + 1))
          when (BS.null more) $ throwIO ProtocolError
          collect (part : chunks) left more
        Just (_, rest) -> do
          writeIORef (remaining conn) rest
          let payload = BS.concat (reverse (part : chunks))
          case A.parseOnly (jsonNoDup' <* A.skipWhile (\c -> c == 32 || c == 9) <* A.endOfInput) payload of
            Right (Object obj) -> pure obj
            _ -> throwIO ProtocolError
