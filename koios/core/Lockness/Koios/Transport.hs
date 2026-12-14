{- |
Module      : Lockness.Koios.Transport
Description : One Koios request to one raw answer
Copyright   : (c) lambdasistemi, 2026
License     : Apache-2.0

A transport carries one request to one raw answer (status, headers and
body) and nothing else. It neither pages nor decodes: the live transport
and the scripted transport of the tests hand the provider the same raw
answers.
-}
module Lockness.Koios.Transport
    ( HttpMethod (..)
    , HttpRequest (..)
    , HttpResponse (..)
    , RequestBody (..)
    , Transport (..)
    ) where

import Data.Aeson (Value)
import Data.ByteString (ByteString)
import Data.Text (Text)

-- | The HTTP method of a request.
data HttpMethod
    = -- | A get request.
      Get
    | -- | A post request, with a body.
      Post
    deriving stock (Eq, Ord, Show)

-- | What a request carries after its headers.
data RequestBody
    = -- | No body.
      NoBody
    | -- | A JSON value.
      JsonBody Value
    | -- | CBOR bytes, sent as given.
      CborBody ByteString
    deriving stock (Eq, Show)

-- | One request: the path below the base URL, its query and its body.
data HttpRequest
    = -- | The constructor of the http request type.
      HttpRequest
      { httpMethod :: HttpMethod
    -- ^ get or post
      , httpPath :: Text
    -- ^ with its leading slash
      , httpQuery :: [(Text, Text)]
    -- ^ the query parameters
      , httpBody :: RequestBody
    -- ^ the body of a post
      }
    deriving stock (Eq, Show)

-- | One raw answer: status, headers with lower-case names, and body.
data HttpResponse
    = -- | The constructor of the http response type.
      HttpResponse
      { httpStatus :: Int
    -- ^ the status code
      , httpHeaders :: [(Text, Text)]
    -- ^ the headers
      , httpResponseBody :: ByteString
    -- ^ the body, as received
      }
    deriving stock (Eq, Show)

{- | A transport: the answer to one request, or the reason there is none
(connection, timeout, a cut-off body).
-}
newtype Transport
    = -- | The constructor of the transport type.
      Transport
      { transportSend :: HttpRequest -> IO (Either Text HttpResponse)
    -- ^ the answer to one request, or why there is none
      }
