{- |
Module      : Lockness.Seam.Rewrite
Description : Other valid CBOR forms of the same object
Copyright   : (c) lambdasistemi, 2026
License     : Apache-2.0

The corpus examples are encoded deterministically, but a decoder accepts
any valid CBOR of the format. 'rewrite' generates, from a generic CBOR term,
another encoding of the same data: integers and lengths in a longer form
than needed, definite containers and strings turned into indefinite ones
(a string in several chunks), and the pairs of a map in any order. The
content of every byte string and text string is untouched.
-}
module Lockness.Seam.Rewrite
    ( rewrite
    , bignumForms
    , taggedForms
    ) where

import Codec.CBOR.Term (Term (..))
import Data.Bits (shiftR, (.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.Lazy qualified as TL
import Data.Word (Word8)
import Test.QuickCheck (Gen, chooseInt, elements, shuffle)

-- | Another valid encoding of the term.
rewrite :: Term -> Gen ByteString
rewrite = fmap BS.concat . item

item :: Term -> Gen [ByteString]
item = \case
    TInt n -> integer (toInteger n)
    TInteger n -> integer n
    TBytes b -> bytesLike b
    TBytesI b -> bytesLike (LBS.toStrict b)
    TString t -> textLike t
    TStringI t -> textLike (TL.toStrict t)
    TList xs -> container 4 (map item xs)
    TListI xs -> container 4 (map item xs)
    TMap kvs -> shuffle kvs >>= mapContainer
    TMapI kvs -> shuffle kvs >>= mapContainer
    TBool b -> pure [BS.singleton (if b then 0xf5 else 0xf4)]
    TNull -> pure [BS.singleton 0xf6]
    other -> error ("the format has no CBOR value " <> show other)

integer :: Integer -> Gen [ByteString]
integer n
    | n >= 0 = (: []) <$> header 0 n
    | otherwise = (: []) <$> header 1 (-1 - n)

-- | A byte string or text string: definite in any width, or indefinite.
bytesLike :: ByteString -> Gen [ByteString]
bytesLike b = do
    indefinite <- elements [False, True]
    if indefinite
        then do
            chunks <- splitBytes b
            pure
                ( [BS.singleton (2 * 32 + 31)]
                    <> concat [[headerPure 2 (fromIntegral (BS.length c)), c] | c <- chunks]
                    <> [BS.singleton 0xff]
                )
        else do
            hd <- header 2 (fromIntegral (BS.length b))
            pure [hd, b]

textLike :: Text -> Gen [ByteString]
textLike t = do
    indefinite <- elements [False, True]
    if indefinite
        then do
            chunks <- splitText t
            pure
                ( [BS.singleton (3 * 32 + 31)]
                    <> concat
                        [ [headerPure 3 (fromIntegral (BS.length e)), e]
                        | c <- chunks
                        , let e = TE.encodeUtf8 c
                        ]
                    <> [BS.singleton 0xff]
                )
        else do
            let e = TE.encodeUtf8 t
            hd <- header 3 (fromIntegral (BS.length e))
            pure [hd, e]

splitBytes :: ByteString -> Gen [ByteString]
splitBytes b
    | BS.null b = elements [[], [b]]
    | otherwise = do
        at <- chooseInt (0, BS.length b)
        let (x, y) = BS.splitAt at b
        pure (filter (not . BS.null) [x, y])

splitText :: Text -> Gen [Text]
splitText t = do
    at <- chooseInt (0, T.length t)
    let (x, y) = T.splitAt at t
    pure (filter (not . T.null) [x, y])

container :: Word8 -> [Gen [ByteString]] -> Gen [ByteString]
container major elems = do
    indefinite <- elements [False, True]
    body <- concat <$> sequence elems
    if indefinite
        then
            pure ([BS.singleton (major * 32 + 31)] <> body <> [BS.singleton 0xff])
        else do
            hd <- header major (fromIntegral (length elems))
            pure (hd : body)

mapContainer :: [(Term, Term)] -> Gen [ByteString]
mapContainer kvs = do
    indefinite <- elements [False, True]
    body <-
        concat <$> sequence [(<>) <$> item k <*> item v | (k, v) <- kvs]
    if indefinite
        then
            pure ([BS.singleton (5 * 32 + 31)] <> body <> [BS.singleton 0xff])
        else do
            hd <- header 5 (fromIntegral (length kvs))
            pure (hd : body)

{- | The head of an item: its major type and argument, in any width that
can hold the argument.
-}
header :: Word8 -> Integer -> Gen ByteString
header major n = do
    width <- elements (widthsFor n)
    pure (encodeHead major width n)

headerPure :: Word8 -> Integer -> ByteString
headerPure major n = encodeHead major (minimum (widthsFor n)) n

-- | Number of argument bytes: 0 means inside the initial byte.
widthsFor :: Integer -> [Int]
widthsFor n =
    [0 | n < 24]
        <> [1 | n < 256]
        <> [2 | n < 65536]
        <> [4 | n < 4294967296]
        <> [8]

encodeHead :: Word8 -> Int -> Integer -> ByteString
encodeHead major width n = case width of
    0 -> BS.singleton (major * 32 .|. fromIntegral n)
    1 -> BS.pack [major * 32 .|. 24, fromIntegral n]
    2 -> BS.pack ((major * 32 .|. 25) : be 2)
    4 -> BS.pack ((major * 32 .|. 26) : be 4)
    _ -> BS.pack ((major * 32 .|. 27) : be 8)
  where
    be k = [fromIntegral (n `shiftR` (8 * i)) | i <- [k - 1, k - 2 .. 0]]

{- | Every term that is the given one with one integer written as a
bignum: tag 2 or 3 and a byte string. The CDDL integer types are the CBOR
major types 0 and 1, so none of these is an object of the format, whatever
the integer's value.
-}
bignumForms :: Term -> [Term]
bignumForms = \case
    TInt n -> [bignum (toInteger n)]
    TInteger n -> [bignum n]
    TList xs -> [TList xs' | xs' <- inEach bignumForms xs]
    TListI xs -> [TListI xs' | xs' <- inEach bignumForms xs]
    TMap kvs -> [TMap kvs' | kvs' <- pairsIn bignumForms kvs]
    TMapI kvs -> [TMapI kvs' | kvs' <- pairsIn bignumForms kvs]
    _ -> []
  where
    bignum n
        | n >= 0 = TTagged 2 (TBytes (magnitude n))
        | otherwise = TTagged 3 (TBytes (magnitude (-1 - n)))
    magnitude = BS.pack . reverse . unroll
    unroll 0 = []
    unroll n = fromIntegral (n `mod` 256) : unroll (n `div` 256)

{- | Every term that is the given one with one of its parts (itself, an
element, a key or a value) under a tag the format does not use.
-}
taggedForms :: Term -> [Term]
taggedForms term = TTagged 55799 term : inside term
  where
    inside = \case
        TList xs -> [TList xs' | xs' <- inEach taggedForms xs]
        TListI xs -> [TListI xs' | xs' <- inEach taggedForms xs]
        TMap kvs -> [TMap kvs' | kvs' <- pairsIn taggedForms kvs]
        TMapI kvs -> [TMapI kvs' | kvs' <- pairsIn taggedForms kvs]
        _ -> []

-- | The lists that differ from the given one in one element.
inEach :: (a -> [a]) -> [a] -> [[a]]
inEach change xs =
    [ before <> [x'] <> after
    | (before, x, after) <- splits xs
    , x' <- change x
    ]

-- | The lists of pairs that differ from the given one in a key or a value.
pairsIn :: (a -> [a]) -> [(a, a)] -> [[(a, a)]]
pairsIn change kvs =
    [ before <> [(k', v)] <> after
    | (before, (k, v), after) <- splits kvs
    , k' <- change k
    ]
        <> [ before <> [(k, v')] <> after
           | (before, (k, v), after) <- splits kvs
           , v' <- change v
           ]

splits :: [a] -> [([a], a, [a])]
splits xs = [(take i xs, x, drop (i + 1) xs) | (i, x) <- zip [0 ..] xs]
