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
    , Transport (..)
    ) where

import Data.Aeson (Value)
import Data.ByteString (ByteString)
import Data.Text (Text)

-- | The HTTP method of a request.
data HttpMethod = Get | Post
    deriving stock (Eq, Ord, Show)

-- | One request: the path below the base URL, its query and its JSON body.
data HttpRequest = HttpRequest
    { httpMethod :: HttpMethod
    , httpPath :: Text
    -- ^ with its leading slash
    , httpQuery :: [(Text, Text)]
    , httpBody :: Maybe Value
    }
    deriving stock (Eq, Show)

-- | One raw answer: status, headers with lower-case names, and body.
data HttpResponse = HttpResponse
    { httpStatus :: Int
    , httpHeaders :: [(Text, Text)]
    , httpResponseBody :: ByteString
    }
    deriving stock (Eq, Show)

{- | A transport: the answer to one request, or the reason there is none
(connection, timeout, a cut-off body).
-}
newtype Transport = Transport
    { transportSend :: HttpRequest -> IO (Either Text HttpResponse)
    }
