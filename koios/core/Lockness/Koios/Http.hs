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
idempotent query. A failure to connect, a timeout or a cut-off body is the
reason there is no answer. A request that carries a @limit@ (a page of a listing) asks for the
exact row total with @Prefer: count=exact@.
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
import Lockness.Koios.Transport
    ( HttpMethod (..)
    , HttpRequest (..)
    , HttpResponse (..)
    , RequestBody (..)
    , Transport (..)
    )
import Network.HTTP.Client qualified as H
import Network.HTTP.Client.TLS (newTlsManager)
import Network.HTTP.Types (hAccept, hContentType, statusCode)

-- | The transport over the Koios service at a base URL.
httpTransport :: Text -> IO (Either Text Transport)
httpTransport base = case H.parseRequest (T.unpack base) of
    Nothing -> pure (Left ("not a base URL: " <> base))
    Just _ -> Right . Transport . send <$> newTlsManager
  where
    send manager request = do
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
                        : [(hContentType, "application/json") | hasBody (httpBody request)]
                            <> [ ("prefer", "count=exact")
                               | Just _ <- [lookup "limit" (httpQuery request)]
                               ]
                , H.requestBody =
                    bodyOf (httpBody request)
                , H.responseTimeout = H.responseTimeoutMicro 20000000
                }
    hasBody = \case
        NoBody -> False
        _ -> True
    bodyOf = \case
        NoBody -> mempty
        JsonBody value -> H.RequestBodyLBS (encode value)
        CborBody bytes -> H.RequestBodyBS bytes
