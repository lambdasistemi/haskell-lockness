{- |
Module      : Lockness.Koios.Loopback
Description : A listener on the loopback interface that answers with a fixed reply
Copyright   : (c) lambdasistemi, 2026
License     : Apache-2.0

A stand-in for a service, for the tests of the live transport: it listens
on 127.0.0.1, keeps every request it receives (request line, headers and
body) and answers each with the same bytes. A test reads from it how many
times, and with what, the transport sent.
-}
module Lockness.Koios.Loopback
    ( Received (..)
    , withLoopback
    , withDroppingLoopback
    , closedPort
    ) where

import Control.Concurrent (forkIO, killThread)
import Control.Exception (SomeException, bracket, finally, try)
import Control.Monad (forever, void)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
import Data.Text (Text)
import Data.Text qualified as T
import Network.Socket
    ( AddrInfo (..)
    , Socket
    , SocketOption (..)
    , SocketType (..)
    , accept
    , bind
    , close
    , defaultHints
    , defaultProtocol
    , getAddrInfo
    , getSocketName
    , listen
    , setSocketOption
    , socket
    , socketPort
    )
import Network.Socket.ByteString (recv, sendAll)

-- | One request the listener received.
data Received = Received
    { receivedLine :: ByteString
    -- ^ the request line
    , receivedHeaders :: [(ByteString, ByteString)]
    -- ^ the headers, names in lower case
    , receivedBody :: ByteString
    -- ^ the body
    }
    deriving stock (Eq, Show)

{- | Run an action with a listener that answers every request with the given
bytes. The action gets the base URL of the listener and the action that
reads the requests received so far, in order. The reply is given the port,
so that it can name the listener in a @Location@ header.
-}
withLoopback
    :: (Int -> ByteString)
    -> (Text -> IO [Received] -> IO a)
    -> IO a
withLoopback reply action =
    bracket listening close $ \listener -> do
        port <- fromIntegral <$> socketPort listener
        seen <- newIORef []
        thread <- forkIO (forever (serve listener port seen))
        let base = "http://127.0.0.1:" <> T.pack (show (port :: Int))
        action base (reverse <$> readIORef seen) `finally` killThread thread
  where
    serve listener port seen = do
        (conn, _) <- accept listener
        ( do
                received <- readRequest conn
                atomicModifyIORef' seen (\xs -> (received : xs, ()))
                sendAll conn (reply port)
            )
            `finally` close conn

{- | A port on the loopback interface that nothing listens on: one that was
bound and then released.
-}
closedPort :: IO Int
closedPort =
    bracket listening close (fmap fromIntegral . socketPort)

listening :: IO Socket
listening = do
    addr : _ <-
        getAddrInfo
            (Just defaultHints{addrSocketType = Stream})
            (Just "127.0.0.1")
            (Just "0")
    s <- socket (addrFamily addr) Stream defaultProtocol
    setSocketOption s ReuseAddr 1
    bind s (addrAddress addr)
    listen s 16
    void (getSocketName s)
    pure s

readRequest :: Socket -> IO Received
readRequest conn = go BS.empty
  where
    go acc = case BS.breakSubstring "\r\n\r\n" acc of
        (headBytes, rest)
            | not (BS.null rest) ->
                let body0 = BS.drop 4 rest
                    (line, headers) = parseHead headBytes
                    wanted = maybe 0 (read . BC.unpack) (lookup "content-length" headers)
                in  complete line headers wanted body0
        _ -> more acc >>= go
    complete line headers wanted body
        | BS.length body >= wanted =
            pure (Received line headers (BS.take wanted body))
        | otherwise = more body >>= complete line headers wanted
    more acc = do
        chunk <- try (recv conn 65536) :: IO (Either SomeException ByteString)
        case chunk of
            Right c | not (BS.null c) -> pure (acc <> c)
            _ -> ioError (userError "loopback: connection ended early")
    parseHead headBytes =
        let (line, headerLines) = case BC.lines (BC.filter (/= '\r') headBytes) of
                (l : ls) -> (l, ls)
                [] -> ("", [])
        in  ( line
            , [ (BC.map lower k, BC.dropWhile (== ' ') (BS.drop 1 v))
              | l <- headerLines
              , let (k, v) = BC.break (== ':') l
              ]
            )
    lower c = if c >= 'A' && c <= 'Z' then toEnum (fromEnum c + 32) else c

{- | Run an action with a listener that keeps its connections alive: on each
connection it answers the first request with the given bytes (which must not
close the connection) and receives the second without answering, closing the
connection instead. A client that reuses a pooled connection for its second
request finds it closed before any answer, and a client that resends then
reaches the listener on a fresh connection, where the request is answered
again and is counted again.
-}
withDroppingLoopback
    :: ByteString
    -> (Text -> IO [Received] -> IO a)
    -> IO a
withDroppingLoopback reply action =
    bracket listening close $ \listener -> do
        port <- fromIntegral <$> socketPort listener
        seen <- newIORef []
        let keep received =
                atomicModifyIORef' seen (\xs -> (received : xs, ()))
            connection conn =
                ( do
                    readRequest conn >>= keep
                    sendAll conn reply
                    readRequest conn >>= keep
                )
                    `finally` close conn
            acceptLoop = forever $ do
                (conn, _) <- accept listener
                void
                    (forkIO (void (try (connection conn) :: IO (Either SomeException ()))))
        thread <- forkIO acceptLoop
        let base = "http://127.0.0.1:" <> T.pack (show (port :: Int))
        action base (reverse <$> readIORef seen) `finally` killThread thread
