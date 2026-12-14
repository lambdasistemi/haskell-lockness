{- |
Module      : Lockness.Koios.Http
Description : The live transport: one request to one answer over HTTP
Copyright   : (c) lambdasistemi, 2026
License     : Apache-2.0

A 'Transport' over HTTP(S) at a base URL, such as
@https://preprod.koios.rest/api/v1@. Each request is issued once, with a
timeout, and is not retried by this module. The HTTP client underneath may
resend it once on a fresh connection when a pooled connection is closed
after the request was sent and before any response; every read is an
idempotent query. A submission (a body of CBOR bytes) goes through a client
of its own that never resends: a transaction that reached the service before
the connection closed would otherwise be sent a second time, and the answer
to the second could be the refusal of an already spent input. When no
answer arrives the submission is not known. A redirect is not followed, for any request:
a 3xx answer is the answer, because following one would send the request
again, to another place and, for a submission, a second time. A failure to
connect, a timeout or a cut-off body is the reason there is no answer. A
body of JSON is sent with the content type of JSON, a body of CBOR bytes
as they are with @application/cbor@. When the configuration names a token file, its token is read once, when the
transport is built, and every request carries it as
@Authorization: Bearer@; a file that cannot be read, is empty or holds a
character that is not visible ASCII is refused with a reason that names the
file and never the token. A request that carries a @limit@ (a
page of a listing) asks for the exact row total with @Prefer: count=exact@.
-}
module Lockness.Koios.Http
    ( httpTransport
    ) where

import Control.Exception (try)
import Data.Aeson (encode)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.CaseInsensitive qualified as CI
import Data.Functor ((<&>))
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Lockness.Koios.Config (Config (..))
import Lockness.Koios.Transport
    ( HttpMethod (..)
    , HttpRequest (..)
    , HttpResponse (..)
    , RequestBody (..)
    , Transport (..)
    )
import Network.HTTP.Client qualified as H
import Network.HTTP.Client.TLS
    ( newTlsManager
    , tlsManagerSettings
    )
import Network.HTTP.Types
    ( hAccept
    , hAuthorization
    , hContentType
    , statusCode
    )
import System.IO.Error (ioeGetErrorType)

-- | The transport over the Koios service of a configuration.
httpTransport :: Config -> IO (Either Text Transport)
httpTransport config = case H.parseRequest (T.unpack base) of
    Nothing -> pure (Left ("not a base URL: " <> base))
    Just _ ->
        readToken (configTokenFile config) >>= \case
            Left reason -> pure (Left reason)
            Right bearer -> do
                queries <- newTlsManager
                submissions <-
                    H.newManager
                        tlsManagerSettings{H.managerRetryableException = const False}
                pure (Right (Transport (send bearer queries submissions)))
  where
    base = configBaseUrl config
    send bearer queries submissions request = do
        let manager = case httpBody request of
                CborBody _ -> submissions
                _ -> queries
        built <- try (H.parseRequest (T.unpack (base <> httpPath request)))
        case built of
            Left e -> pure (Left (T.pack (show (e :: H.HttpException))))
            Right url -> do
                answered <-
                    try
                        ( H.httpLbs
                            (prepare bearer request url)
                            manager
                        )
                pure $ case answered of
                    Left e -> Left (T.pack (show (e :: H.HttpException)))
                    Right response ->
                        Right
                            HttpResponse
                                { httpStatus = statusCode (H.responseStatus response)
                                , httpHeaders =
                                    [ ( TE.decodeUtf8Lenient (CI.foldedCase name)
                                      , TE.decodeUtf8Lenient value
                                      )
                                    | (name, value) <- H.responseHeaders response
                                    ]
                                , httpResponseBody = LBS.toStrict (H.responseBody response)
                                }
    prepare bearer request url =
        H.setQueryString
            [ (TE.encodeUtf8 k, Just (TE.encodeUtf8 v))
            | (k, v) <- httpQuery request
            ]
            url
                { H.method = case httpMethod request of
                    Get -> "GET"
                    Post -> "POST"
                , H.requestHeaders =
                    (hAccept, "application/json")
                        : [(hAuthorization, "Bearer " <> token) | Just token <- [bearer]]
                            <> [ (hContentType, contentType)
                               | Just contentType <- [contentTypeOf (httpBody request)]
                               ]
                            <> [ ("prefer", "count=exact")
                               | Just _ <- [lookup "limit" (httpQuery request)]
                               ]
                , H.requestBody =
                    bodyOf (httpBody request)
                , H.responseTimeout = H.responseTimeoutMicro 20000000
                , H.redirectCount = 0
                }
    contentTypeOf = \case
        NoBody -> Nothing
        JsonBody _ -> Just "application/json"
        CborBody _ -> Just "application/cbor"
    bodyOf = \case
        NoBody -> mempty
        JsonBody value -> H.RequestBodyLBS (encode value)
        CborBody bytes -> H.RequestBodyBS bytes

{- | The token of a configuration, read once: the bytes of the file without
the white space around them. A file that cannot be read, that is empty after
stripping, or that holds a byte that is not a visible ASCII character is
refused with a reason that names the file and never holds the token.
-}
readToken :: Maybe FilePath -> IO (Either Text (Maybe ByteString))
readToken Nothing = pure (Right Nothing)
readToken (Just file) =
    try (BS.readFile file) <&> \case
        Left e ->
            Left
                ( "the token file "
                    <> name
                    <> " cannot be read: "
                    <> T.pack (show (ioeGetErrorType e))
                )
        Right bytes
            | BS.null token ->
                Left ("the token file " <> name <> " is empty")
            | not (BS.all visible token) ->
                Left
                    ( "the token file "
                        <> name
                        <> " holds a character that is not visible ASCII"
                    )
            | otherwise -> Right (Just token)
          where
            token = BS.dropWhileEnd white (BS.dropWhile white bytes)
  where
    name = T.pack file
    white byte = byte == 0x20 || (byte >= 0x09 && byte <= 0x0d)
    visible byte = byte >= 0x21 && byte <= 0x7e
