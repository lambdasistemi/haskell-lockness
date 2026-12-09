{- |
Module      : Lockness.Koios.Oracle
Description : The test's own reading of transactions, hashes and addresses
Copyright   : (c) lambdasistemi, 2026
License     : Apache-2.0

What the tests of the Koios backend expect, obtained without the code under
test: a CBOR reader that finds the byte range of each item of a transaction
(it reads item heads and never re-encodes), the blake2b-256 hash of a body,
and the bytes of a bech32 address.
-}
module Lockness.Koios.Oracle
    ( -- * Hexadecimal
      hexBytes
    , hexText

      -- * Transactions
    , TxSlices (..)
    , sliceTransaction
    , outputSlices
    , inputReferences
    , bodyHash

      -- * Addresses
    , bech32Bytes
    ) where

import Crypto.Hash (Blake2b_256, Digest, hash)
import Data.Bits (shiftL, shiftR, (.&.), (.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Base16 qualified as Base16
import Data.List (elemIndex)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Word (Word64, Word8)

-- | The bytes of a hexadecimal text.
hexBytes :: Text -> ByteString
hexBytes t = case Base16.decode (TE.encodeUtf8 t) of
    Right b -> b
    Left e -> error ("hexBytes: " <> e)

-- | The lower-case hexadecimal text of bytes.
hexText :: ByteString -> Text
hexText = TE.decodeUtf8 . Base16.encode

-- | A byte range of the input: start and end offsets.
type Span = (Int, Int)

{- | The head of the item at an offset: major type, length of the head
and the argument (absent for an indefinite length).
-}
data Head = Head
    { headMajor :: Int
    , headLength :: Int
    , headArgument :: Maybe Int
    }

headAt :: ByteString -> Int -> Head
headAt bs p = case info of
    24 -> Head major 2 (Just (be 1 1))
    25 -> Head major 3 (Just (be 1 2))
    26 -> Head major 5 (Just (be 1 4))
    27 -> Head major 9 (Just (be 1 8))
    31 -> Head major 1 Nothing
    _ -> Head major 1 (Just info)
  where
    ib = fromIntegral (BS.index bs p) :: Int
    major = ib `shiftR` 5
    info = ib .&. 31
    be from n =
        foldl
            ( \acc i -> (acc `shiftL` 8) .|. fromIntegral (BS.index bs (p + from + i))
            )
            0
            [0 .. n - 1]

-- | The end offset of the item that starts at an offset.
itemEnd :: ByteString -> Int -> Int
itemEnd bs p = case (headMajor h, headArgument h) of
    (m, Just n)
        | m == 2 || m == 3 -> p + headLength h + n
        | m == 4 -> last (p + headLength h : take n (ends (p + headLength h)))
        | m == 5 ->
            last (p + headLength h : take (2 * n) (ends (p + headLength h)))
        | m == 6 -> itemEnd bs (p + headLength h)
    (m, Nothing)
        | m == 2 || m == 3 || m == 4 || m == 5 -> untilBreak (p + 1)
    _ -> p + headLength h
  where
    h = headAt bs p
    ends q = let e = itemEnd bs q in e : ends e
    untilBreak q
        | BS.index bs q == 0xff = q + 1
        | otherwise = untilBreak (itemEnd bs q)

{- | The spans of the members of an array, or of the keys and values of a
map in turn.
-}
members :: ByteString -> Int -> [Span]
members bs p = case (headMajor h, headArgument h) of
    (m, Just n) | m == 4 -> take n (spansFrom start)
    (m, Just n) | m == 5 -> take (2 * n) (spansFrom start)
    (_, Nothing) -> indefinite start
    _ -> error "members: neither an array nor a map"
  where
    h = headAt bs p
    start = p + headLength h
    spansFrom q = let e = itemEnd bs q in (q, e) : spansFrom e
    indefinite q
        | BS.index bs q == 0xff = []
        | otherwise = let e = itemEnd bs q in (q, e) : indefinite e

slice :: ByteString -> Span -> ByteString
slice bs (s, e) = BS.take (e - s) (BS.drop s bs)

-- | The parts of a transaction, as bytes of its CBOR.
data TxSlices = TxSlices
    { sliceBody :: ByteString
    , sliceWitnesses :: ByteString
    , sliceValid :: Bool
    , sliceAuxiliary :: Maybe ByteString
    }
    deriving stock (Eq, Show)

{- | Cut a transaction (an array of body, witness set, validity flag and
auxiliary data or null) into the bytes of its parts.
-}
sliceTransaction :: ByteString -> TxSlices
sliceTransaction bs = case members bs 0 of
    [body, witnesses, valid, aux] ->
        TxSlices
            { sliceBody = slice bs body
            , sliceWitnesses = slice bs witnesses
            , sliceValid = slice bs valid == BS.pack [0xf5]
            , sliceAuxiliary =
                if slice bs aux == BS.pack [0xf6]
                    then Nothing
                    else Just (slice bs aux)
            }
    other -> error ("sliceTransaction: " <> show (length other) <> " items")

-- | The bytes of each output of a transaction body, in order.
outputSlices :: ByteString -> [ByteString]
outputSlices body = case [ value
                         | (key, value) <- pairs (members body 0)
                         , slice body key == BS.pack [0x01]
                         ] of
    [(s, _)] -> map (slice body) (members body s)
    _ -> error "outputSlices: no single outputs entry"
  where
    pairs (k : v : rest) = (k, v) : pairs rest
    pairs _ = []

-- | The blake2b-256 hash of a body, as lower-case hexadecimal.
bodyHash :: ByteString -> Text
bodyHash body = T.pack (show (hash body :: Digest Blake2b_256))

-- | The bytes an address in bech32 stands for.
bech32Bytes :: Text -> ByteString
bech32Bytes text = BS.pack (regroup 0 0 (map value payload))
  where
    (_, afterSeparator) = T.breakOnEnd "1" text
    payload = T.unpack (T.dropEnd 6 afterSeparator)
    charset = "qpzry9x8gf2tvdw0s3jn54khce6mua7l" :: String
    value c =
        fromMaybe (error "bech32Bytes: bad character") (elemIndex c charset)
    regroup :: Int -> Int -> [Int] -> [Word8]
    regroup acc bits (v : vs)
        | bits' >= 8 =
            fromIntegral ((acc' `shiftR` (bits' - 8)) .&. 255)
                : regroup (acc' .&. ((1 `shiftL` (bits' - 8)) - 1)) (bits' - 8) vs
        | otherwise = regroup acc' bits' vs
      where
        acc' = (acc `shiftL` 5) .|. v
        bits' = bits + 5
    regroup _ _ [] = []

{- | The output references a transaction body lists under a key: 0 for the
inputs, 13 for the collateral inputs, 18 for the reference inputs. Each is
a transaction id and an index; the list is in the order of the body.
-}
inputReferences :: Int -> ByteString -> [(ByteString, Word64)]
inputReferences key body = case [ value
                                | (k, value) <- pairs (members body 0)
                                , slice body k == BS.pack [fromIntegral key]
                                ] of
    [(s, _)] -> map reference (members body (untagged s))
    _ -> []
  where
    pairs (k : v : rest) = (k, v) : pairs rest
    pairs _ = []
    -- a set may be wrapped in a tag
    untagged p
        | headMajor (headAt body p) == 6 = p + headLength (headAt body p)
        | otherwise = p
    reference (s, _) = case members body s of
        [(ts, te), (is, _)] ->
            ( BS.drop (headLength (headAt body ts)) (slice body (ts, te))
            , maybe 0 fromIntegral (headArgument (headAt body is))
            )
        _ -> error "inputReferences: not a reference"
