{- |
Module      : Lockness.Koios.Address
Description : The text Koios reads an address as
Copyright   : (c) lambdasistemi, 2026
License     : Apache-2.0

Koios names a Shelley address by its bech32 text. The text is derived from
the address bytes alone: the prefix is @addr@ or @stake@, with @_test@
appended when the header names a test network.
-}
module Lockness.Koios.Address
    ( renderAddress
    ) where

import Data.Bits (shiftL, shiftR, testBit, xor, (.&.), (.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Char (ord)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Word (Word8)

{- | The bech32 text of a Shelley address. Nothing for bytes that are not
one: a Byron address, an unknown header, an unknown network.
-}
renderAddress :: ByteString -> Maybe Text
renderAddress bytes = do
    (header, _) <- BS.uncons bytes
    let kind = header `shiftR` 4
        network = header .&. 15
    prefix <-
        if kind <= 7
            then Just "addr"
            else if kind == 14 || kind == 15 then Just "stake" else Nothing
    suffix <- case network of
        0 -> Just "_test"
        1 -> Just ""
        _ -> Nothing
    Just (bech32 (prefix <> suffix) (BS.unpack bytes))

bech32 :: Text -> [Word8] -> Text
bech32 prefix bytes =
    prefix <> "1" <> T.pack (map (charset !!) (values <> checksum))
  where
    values = fiveBits (map fromIntegral bytes)
    checksum = checksumOf (T.unpack prefix) values
    charset = "qpzry9x8gf2tvdw0s3jn54khce6mua7l"

fiveBits :: [Int] -> [Int]
fiveBits = go 0 0
  where
    go acc bits (b : bs) =
        let acc' = (acc `shiftL` 8) .|. b
            bits' = bits + 8
        in  emit acc' bits' bs
    go acc bits []
        | bits > 0 = [(acc `shiftL` (5 - bits)) .&. 31]
        | otherwise = []
    emit acc bits bs
        | bits >= 5 =
            ((acc `shiftR` (bits - 5)) .&. 31)
                : emit (acc .&. ((1 `shiftL` (bits - 5)) - 1)) (bits - 5) bs
        | otherwise = go acc bits bs

checksumOf :: String -> [Int] -> [Int]
checksumOf prefix values =
    [(modulus `shiftR` (5 * (5 - i))) .&. 31 | i <- [0 .. 5]]
  where
    modulus = polymod (expand prefix <> values <> replicate 6 0) `xor` 1
    expand p = map ((`shiftR` 5) . ord) p <> [0] <> map ((.&. 31) . ord) p

polymod :: [Int] -> Int
polymod = foldl step 1
  where
    step checksum value =
        let top = checksum `shiftR` 25
            shifted = ((checksum .&. 0x1ffffff) `shiftL` 5) `xor` value
        in  foldl
                (\c i -> if testBit top i then c `xor` generator !! i else c)
                shifted
                [0 .. 4]
    generator = [0x3b6a57b2, 0x26508e6d, 0x1ea119fa, 0x3d4233dd, 0x2a1462b3]
