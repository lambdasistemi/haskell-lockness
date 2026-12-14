{- |
Module      : Lockness.Koios.Scripted
Description : A transport that answers from recorded Koios answers
Copyright   : (c) lambdasistemi, 2026
License     : Apache-2.0

The recordings of @test/fixtures/koios/preprod@ and a transport that serves
them. A request is answered by the recording whose method, path, query and
body it equals; a request with no recording is not answered, so a test never
reaches Koios and never receives an answer nobody recorded. The one
exception is a @tx_cbor@ request naming several transactions: Koios answers
it with the rows of the transactions, so it is answered with the rows of the
recordings of each transaction, in the order asked.
-}
module Lockness.Koios.Scripted
    ( Recording (..)
    , loadRecordings
    , recordedBody
    , recordedTransaction
    , transportOver
    , cborRequest
    , unrecordedRequests
    , scriptedTransport
    , replying
    ) where

import Data.Aeson (Value (..), eitherDecodeStrict', encode)
import Data.Aeson.KeyMap qualified as KM
import Data.Aeson.Types
    ( Parser
    , parseEither
    , withArray
    , withObject
    , withText
    , (.:)
    )
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Base16 qualified as Base16
import Data.ByteString.Lazy qualified as LBS
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isSuffixOf, sort)
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Vector qualified as V
import Lockness.Koios.Transport
    ( HttpMethod (..)
    , HttpRequest (..)
    , HttpResponse (..)
    , RequestBody (..)
    , Transport (..)
    )
import System.Directory (listDirectory)
import System.FilePath ((</>))
import System.IO.Unsafe (unsafePerformIO)

-- | One recorded exchange.
data Recording = Recording
    { recordingMethod :: HttpMethod
    , recordingPath :: Text
    , recordingQuery :: [(Text, Text)]
    -- ^ in sorted order
    , recordingBody :: RequestBody
    , recordingResponse :: HttpResponse
    }
    deriving stock (Eq, Show)

-- | The recordings of a directory: every @.json@ file directly in it.
loadRecordings :: FilePath -> IO [Recording]
loadRecordings dir = do
    names <- sort . filter (".json" `isSuffixOf`) <$> listDirectory dir
    mapM (\n -> BS.readFile (dir </> n) >>= parse n) names
  where
    parse name bytes = case eitherDecodeStrict' bytes >>= parseEither recording of
        Right r -> pure r
        Left e -> fail (name <> ": " <> e)

recording :: Value -> Parser Recording
recording = withObject "recording" $ \o -> do
    request <- o .: "request"
    answer <- o .: "answer"
    (method, path, query, body) <-
        ( withObject "request" $ \r -> do
            m <- r .: "method" >>= withText "method" method'
            p <- r .: "path"
            q <- r .: "query" >>= withArray "query" (mapM pair . V.toList)
            b <- r .: "body" >>= bodyOf
            pure (m, p, sort q, b)
        )
            request
    ( withObject "answer" $ \a -> do
            status <- a .: "status"
            headers <-
                a .: "headers" >>= withArray "headers" (mapM pair . V.toList)
            body' <- a .: "body"
            pure
                Recording
                    { recordingMethod = method
                    , recordingPath = path
                    , recordingQuery = query
                    , recordingBody = body
                    , recordingResponse =
                        HttpResponse status headers (TE.encodeUtf8 body')
                    }
        )
        answer
  where
    method' = \case
        "GET" -> pure Get
        "POST" -> pure Post
        other -> fail ("method " <> T.unpack other)
    pair = withArray "pair" $ \v -> case V.toList v of
        [String k, String x] -> pure (k, x)
        _ -> fail "pair"
    bodyOf = \case
        Null -> pure NoBody
        v -> withObject "body" bodyIn v
    bodyIn o = case KM.lookup "cbor" o of
        Just (String hex) -> either fail (pure . CborBody) (Base16.decode (TE.encodeUtf8 hex))
        _ -> JsonBody <$> o .: "json"

-- | The body of the recording of a request.
recordedBody :: [Recording] -> HttpRequest -> Maybe ByteString
recordedBody rs q = httpResponseBody . recordingResponse <$> find' (matches q) rs
  where
    find' p = foldr (\x acc -> if p x then Just x else acc) Nothing

matches :: HttpRequest -> Recording -> Bool
matches q r =
    httpMethod q == recordingMethod r
        && httpPath q == recordingPath r
        && sort (httpQuery q) == recordingQuery r
        && httpBody q == recordingBody r

{- | The hexadecimal CBOR of a recorded transaction, from the @tx_cbor@ recording of its
id.
-}
recordedTransaction :: [Recording] -> Text -> Maybe Text
recordedTransaction rs txid = do
    body <- recordedBody rs (cborRequest [txid])
    rows <- either (const Nothing) Just (eitherDecodeStrict' body)
    case rows of
        Array v | [Object o] <- V.toList v -> case KM.lookup "cbor" o of
            Just (String c) -> Just c
            _ -> Nothing
        _ -> Nothing

cborRequest :: [Text] -> HttpRequest
cborRequest ids =
    HttpRequest
        { httpMethod = Post
        , httpPath = "/tx_cbor"
        , httpQuery = []
        , httpBody =
            JsonBody
                ( Object
                    (KM.fromList [("_tx_hashes", Array (V.fromList (map String ids)))])
                )
        }

{- | Every request that no recording answered. The spec fails an example that
leaves one here, whatever the provider made of the refusal.
-}
unrecordedRequests :: IORef [HttpRequest]
unrecordedRequests = unsafePerformIO (newIORef [])
{-# NOINLINE unrecordedRequests #-}

{- | The transport that answers from recordings. A request with no recording
is not answered, and is kept in 'unrecordedRequests'.
-}
transportOver :: [Recording] -> Transport
transportOver rs = Transport $ \q -> case answer q of
    Just response -> pure (Right response)
    Nothing -> do
        modifyIORef' unrecordedRequests (q :)
        pure (Left ("unrecorded request: " <> T.pack (show q)))
  where
    answer q = case [recordingResponse r | r <- rs, matches q r] of
        (response : _) -> Just response
        [] -> manyTransactions q
    -- Koios answers a request for several transactions with their rows, in
    -- no order that the request fixes: here the reverse of the order asked.
    manyTransactions q = do
        ids <- hashesOf q
        rows <- mapM single ids
        let flat = concat (reverse rows)
        pure
            HttpResponse
                { httpStatus = 200
                , httpHeaders =
                    [("content-range", "0-" <> T.pack (show (length flat - 1)) <> "/*")]
                , httpResponseBody = LBS.toStrict (encode (Array (V.fromList flat)))
                }
    single txid = do
        body <- recordedBody rs (cborRequest [txid])
        case eitherDecodeStrict' body of
            Right (Array v) -> Just (V.toList v)
            _ -> Nothing
    hashesOf q
        | httpMethod q == Post
        , httpPath q == "/tx_cbor"
        , null (httpQuery q)
        , JsonBody (Object o) <- httpBody q
        , [("_tx_hashes", Array v)] <- KM.toList o
        , ids@(_ : _ : _) <-
            mapMaybe (\case String s -> Just s; _ -> Nothing) (V.toList v)
        , length ids == V.length v =
            Just ids
        | otherwise = Nothing

{- | A transport over recordings that keeps every request it receives, and
the action that reads them in order.
-}
scriptedTransport :: [Recording] -> IO (Transport, IO [HttpRequest])
scriptedTransport rs = replying (transportSend (transportOver rs))

-- | Wrap any answering function so that its requests are kept.
replying
    :: (HttpRequest -> IO (Either Text HttpResponse))
    -> IO (Transport, IO [HttpRequest])
replying answer = do
    seen <- newIORef []
    let send q = modifyIORef' seen (q :) >> answer q
    pure (Transport send, reverse <$> readIORef seen)
