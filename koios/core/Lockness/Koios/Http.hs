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
as they are with @application/cbor@. A request that carries a @limit@ (a
page of a listing) asks for the exact row total with @Prefer: count=exact@.
-}
module Lockness.Koios.Http
    ( httpTransport
    ) where

import Control.Exception (try)
import Data.Aeson (encode)
import Data.ByteString.Lazy qualified as LBS
import Data.CaseInsensitive qualified as CI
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
import Network.HTTP.Types (hAccept, hContentType, statusCode)

-- | The transport over the Koios service of a configuration.
httpTransport :: Config -> IO (Either Text Transport)
httpTransport config = case H.parseRequest (T.unpack base) of
    Nothing -> pure (Left ("not a base URL: " <> base))
    Just _ -> do
        queries <- newTlsManager
        submissions <-
            H.newManager
                tlsManagerSettings{H.managerRetryableException = const False}
        pure (Right (Transport (send queries submissions)))
  where
    base = configBaseUrl config
    send queries submissions request = do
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
                            (prepare request url)
                            manager
                        )
                pure $ case answered of
                    Left e -> Left (T.pack (show (e :: H.HttpException)))
                    Right response ->
                        Right
                            HttpResponse
                                { httpStatus = statusCode (H.responseStatus response)
                                , httpHeaders =
                                    [ (TE.decodeUtf8 (CI.foldedCase name), TE.decodeUtf8 value)
                                    | (name, value) <- H.responseHeaders response
                                    ]
                                , httpResponseBody = LBS.toStrict (H.responseBody response)
                                }
    prepare request url =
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
                        : [ (hContentType, contentType)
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
