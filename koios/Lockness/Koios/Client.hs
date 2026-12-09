{- |
Module      : Lockness.Koios.Client
Description : Koios calls over a transport: status, paging, JSON
Copyright   : (c) lambdasistemi, 2026
License     : Apache-2.0

Every call ends in its decoded JSON or in one reason it stopped. The
status is classified here (2xx is an answer, 429 is rate limited, 5xx is a
failing server, anything else is refused by the server).

Paged calls are read page after page in a stable order until the exact
total announced by the service is reached. A page larger than the limit, a
range that does not match the page asked for, a missing or changing total,
rows missing before the total and more pages than the ceiling each refuse
the whole call: a shorter list is never returned as a whole one.
-}
module Lockness.Koios.Client
    ( single
    , paged
    ) where

import Data.Aeson (Value (..), eitherDecodeStrict')
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Vector qualified as V
import Lockness.Koios.Transport
    ( HttpRequest (..)
    , HttpResponse (..)
    , Transport (..)
    )

-- | One unpaged call: the decoded body of a successful answer.
single :: Transport -> HttpRequest -> IO (Either Text Value)
single transport request = do
    sent <- transportSend transport request
    pure (sent >>= successful >>= parseBody)

-- | The answer of a call whose status is a success.
successful :: HttpResponse -> Either Text HttpResponse
successful response
    | status >= 200 && status < 300 = Right response
    | status == 429 = Left "rate limited by Koios"
    | status >= 500 = Left ("Koios failing: " <> failure)
    | otherwise = Left ("refused by Koios: " <> failure)
  where
    status = httpStatus response
    failure =
        T.pack (show status)
            <> " "
            <> T.take 200 (TE.decodeUtf8Lenient (httpResponseBody response))

parseBody :: HttpResponse -> Either Text Value
parseBody response =
    case eitherDecodeStrict' (httpResponseBody response) of
        Right value -> Right value
        Left e -> Left ("undecodable Koios answer: " <> T.pack e)

{- | A paged call: every row of the list, read in the given order, a page
of the given size at a time, at most the given number of pages.
-}
paged
    :: Transport
    -> Int
    -- ^ rows per page
    -> Int
    -- ^ most pages one call reads
    -> Text
    -- ^ the order clause: it makes the pages stable
    -> HttpRequest
    -> IO (Either Text [Value])
paged transport size ceiling' order request = go 0 0 Nothing []
  where
    go
        :: Int -> Int -> Maybe Integer -> [[Value]] -> IO (Either Text [Value])
    go pages offset total chunks
        | pages >= ceiling' =
            pure (Left ("more than " <> tshow ceiling' <> " pages"))
        | otherwise = do
            sent <- transportSend transport (pageRequest offset)
            case sent >>= successful >>= page offset of
                Left reason -> pure (Left reason)
                Right (rows, range) -> case check offset (length rows) range total of
                    Left reason -> pure (Left reason)
                    Right (here, announced)
                        | here == announced ->
                            pure (Right (concat (reverse (rows : chunks))))
                        | otherwise ->
                            go (pages + 1) (offset + size) (Just announced) (rows : chunks)
    pageRequest offset =
        request
            { httpQuery =
                httpQuery request
                    <> [ ("order", order)
                       , ("offset", tshow offset)
                       , ("limit", tshow size)
                       ]
            }
    page offset response = do
        body <- parseBody response
        rows <- case body of
            Array v -> Right (V.toList v)
            _ -> Left ("Koios page at " <> tshow offset <> " is not a list")
        Right
            ( rows
            , lookup "content-range" (httpHeaders response)
            )
    check offset n range total = do
        (span', announced) <-
            maybe
                (Left "Koios announced no exact total")
                Right
                (range >>= rangeOf)
        let here = toInteger offset + toInteger n
        if n > size
            then
                Left ("page of " <> tshow n <> " rows over the limit " <> tshow size)
            else
                if not (spanMatches offset n span') || here > announced
                    then
                        Left
                            ("range of the page at " <> tshow offset <> " does not match its rows")
                    else case total of
                        Just t
                            | t /= announced ->
                                Left ("total changed from " <> tshow t <> " to " <> tshow announced)
                        _
                            | here /= announced && n < size ->
                                Left
                                    ( "rows missing: "
                                        <> tshow announced
                                        <> " announced, "
                                        <> tshow here
                                        <> " received"
                                    )
                            | otherwise -> Right (here, announced)

{- | The span and exact total of a @content-range@ header: @a-b/T@, or @*/T@
for an empty page. Nothing when the total is not exact.
-}
rangeOf :: Text -> Maybe (Maybe (Integer, Integer), Integer)
rangeOf range = do
    let (span', rest) = T.breakOn "/" range
    total <- readInteger (T.drop 1 rest)
    case span' of
        "*" -> Just (Nothing, total)
        _ -> do
            let (from, to) = T.breakOn "-" span'
            f <- readInteger from
            t <- readInteger (T.drop 1 to)
            Just (Just (f, t), total)

readInteger :: Text -> Maybe Integer
readInteger t = case reads (T.unpack t) of
    [(n, "")] -> Just n
    _ -> Nothing

-- | Whether a span names exactly the rows at an offset.
spanMatches :: Int -> Int -> Maybe (Integer, Integer) -> Bool
spanMatches offset n = \case
    Nothing -> n == 0
    Just (from, to) ->
        n > 0
            && from == toInteger offset
            && to == toInteger offset + toInteger n - 1

tshow :: (Show a) => a -> Text
tshow = T.pack . show
