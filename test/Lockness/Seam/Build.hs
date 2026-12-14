{- |
Module      : Lockness.Seam.Build
Description : Transaction bytes written item by item, in any of the forms CBOR allows
Copyright   : (c) lambdasistemi, 2026
License     : Apache-2.0

The tests of the reading of a transaction need bytes in forms a re-encoder
would not write back: an array of indefinite length, an integer of eight
bytes for a small value, a set under tag 258. These builders write the bytes
of an item directly, so that what a test expects of a reader is the bytes it
wrote and not a value it typed.
-}
module Lockness.Seam.Build
    ( -- * Items
      uint
    , wideUint
    , negative
    , byteString
    , array
    , arrayIndefinite
    , mapOf
    , mapIndefinite
    , tagged
    , nullItem
    , booleanItem

      -- * Parts of a transaction
    , input
    , coinValue
    , assetValue
    , legacyOutput
    , mapOutput
    , mintItem
    , body
    , transaction
    ) where

import Data.Bits (shiftL, shiftR, (.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Maybe (fromMaybe)
import Data.Word (Word64, Word8)

-- | The initial byte and argument of an item, in the shortest form.
header :: Word8 -> Word64 -> ByteString
header major n
    | n < 24 = BS.pack [m .|. fromIntegral n]
    | n < 0x100 = BS.pack [m .|. 24, fromIntegral n]
    | n < 0x10000 = BS.pack ((m .|. 25) : bigEndian 2 n)
    | n < 0x100000000 = BS.pack ((m .|. 26) : bigEndian 4 n)
    | otherwise = BS.pack ((m .|. 27) : bigEndian 8 n)
  where
    m = major `shiftL` 5

bigEndian :: Int -> Word64 -> [Word8]
bigEndian width n =
    [fromIntegral (n `shiftR` (8 * i)) | i <- [width - 1, width - 2 .. 0]]

-- | An unsigned integer in its shortest form.
uint :: Word64 -> ByteString
uint = header 0

-- | An unsigned integer written in eight bytes whatever its value.
wideUint :: Word64 -> ByteString
wideUint n = BS.pack (0x1b : bigEndian 8 n)

-- | A negative integer: the item for @-1 - n@.
negative :: Word64 -> ByteString
negative = header 1

-- | A byte string of definite length.
byteString :: ByteString -> ByteString
byteString bytes = header 2 (fromIntegral (BS.length bytes)) <> bytes

-- | An array of definite length.
array :: [ByteString] -> ByteString
array items = header 4 (fromIntegral (length items)) <> mconcat items

-- | An array of indefinite length.
arrayIndefinite :: [ByteString] -> ByteString
arrayIndefinite items = BS.pack [0x9f] <> mconcat items <> BS.pack [0xff]

-- | A map of definite length.
mapOf :: [(ByteString, ByteString)] -> ByteString
mapOf pairs =
    header 5 (fromIntegral (length pairs))
        <> mconcat [k <> v | (k, v) <- pairs]

-- | A map of indefinite length.
mapIndefinite :: [(ByteString, ByteString)] -> ByteString
mapIndefinite pairs =
    BS.pack [0xbf] <> mconcat [k <> v | (k, v) <- pairs] <> BS.pack [0xff]

-- | An item under a tag.
tagged :: Word64 -> ByteString -> ByteString
tagged = (<>) . header 6

-- | The item null.
nullItem :: ByteString
nullItem = BS.pack [0xf6]

-- | The item true or false.
booleanItem :: Bool -> ByteString
booleanItem b = BS.pack [if b then 0xf5 else 0xf4]

-- | A reference to an output: the id of its transaction and its index.
input :: ByteString -> ByteString -> ByteString
input txid index = array [byteString txid, index]

-- | A value of coin only.
coinValue :: ByteString -> ByteString
coinValue = id

{- | A value of coin and assets: the coin item, then for each policy the
assets under it, each with the item of its quantity.
-}
assetValue
    :: ByteString
    -> [(ByteString, [(ByteString, ByteString)])]
    -> ByteString
assetValue coin policies =
    array
        [ coin
        , mapOf
            [ ( byteString policy
              , mapOf [(byteString name, q) | (name, q) <- assets]
              )
            | (policy, assets) <- policies
            ]
        ]

-- | An output as an array: address, value and the further items.
legacyOutput :: ByteString -> ByteString -> [ByteString] -> ByteString
legacyOutput address value more = array (byteString address : value : more)

-- | An output as a map: address under 0, value under 1, further entries.
mapOutput
    :: ByteString -> ByteString -> [(Word64, ByteString)] -> ByteString
mapOutput address value more =
    mapOf
        ( (uint 0, byteString address)
            : (uint 1, value)
            : [(uint k, v) | (k, v) <- more]
        )

-- | The mint of a body: policies, the assets under them and the quantities.
mintItem :: [(ByteString, [(ByteString, ByteString)])] -> ByteString
mintItem policies =
    mapOf
        [ ( byteString policy
          , mapOf [(byteString name, q) | (name, q) <- assets]
          )
        | (policy, assets) <- policies
        ]

-- | A body: the entries under their keys, in the order given.
body :: [(Word64, ByteString)] -> ByteString
body entries = mapOf [(uint k, v) | (k, v) <- entries]

{- | A transaction: body, witness set, validity flag and auxiliary data (null
when absent).
-}
transaction
    :: ByteString -> ByteString -> Bool -> Maybe ByteString -> ByteString
transaction theBody witnesses valid auxiliary =
    array
        [ theBody
        , witnesses
        , booleanItem valid
        , fromMaybe nullItem auxiliary
        ]
