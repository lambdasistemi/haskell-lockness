{-# LANGUAGE RankNTypes #-}

{- |
Module      : Lockness.Seam.Body
Description : Reading what a transaction spends, creates and mints
Copyright   : (c) lambdasistemi, 2026
License     : Apache-2.0

What a walk of the chain needs from a transaction as a provider supplies
it: the inputs it spends, the outputs it creates, whether an output holds an
asset and how much of an asset the transaction mints. Reading goes as far as
the CBOR of the Shelley to Conway eras goes and no further: no ledger
package is involved, and a shape that is not one of those is refused with the
reason, in every field that is read: the inputs, the outputs and the mint
of a body, and the value of an output (a transaction's other fields are
not decoded).

The bytes of a part or of an output are never encoded again. An item is read
to find where it starts and ends, and its bytes are cut out of the input, so
that what is returned is exactly what was received.

A transaction whose validity flag is false spends its collateral inputs
(key 13 of the body) and creates only its collateral return (key 16), at the
index that follows the regular outputs; its mint has no effect on the chain,
so it is not read and is zero.
-}
module Lockness.Seam.Body
    ( -- * The parts of a transaction
      Parts (..)
    , splitTransaction

      -- * The outputs of a body
    , Outputs (..)
    , bodyOutputs

      -- * What a walk reads
    , spentInputs
    , outputsOf
    , holdsAsset
    , mintedOf
    ) where

import Codec.CBOR.Decoding
    ( Decoder
    , TokenType (..)
    , decodeBreakOr
    , decodeListLenOf
    , decodeListLenOrIndef
    , decodeMapLenOrIndef
    , decodeWord
    , peekByteOffset
    , peekTokenType
    )
import Codec.CBOR.Read (deserialiseFromBytes)
import Codec.CBOR.Term (Term (..), decodeTerm)
import Control.Monad (replicateM, void)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Int (Int64)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Word (Word64)
import Lockness.Seam.Objects
    ( Asset (..)
    , AssetName (..)
    , Output (..)
    , PolicyId (..)
    , TransactionBody (..)
    , TxId (..)
    , TxInput (..)
    , TxMaterial (..)
    )

-- | A byte range of the input: start and end offsets.
type Span = (Int, Int)

-- | The parts of a transaction, as bytes of its CBOR.
data Parts
    = -- | The constructor of the parts type.
      Parts
      { partBody :: ByteString
    -- ^ the transaction body
      , partWitnesses :: ByteString
    -- ^ the witness set
      , partValid :: Bool
    -- ^ the validity flag
      , partAuxiliary :: Maybe ByteString
    -- ^ absent when the CBOR holds null
      }
    deriving stock (Eq, Show)

-- | The range of the next item, which is read and left behind.
item :: Decoder s Span
item = do
    start <- peekByteOffset
    void decodeTerm
    end <- peekByteOffset
    pure (fromIntegral start, fromIntegral end)

-- | The ranges of the members of an array, whatever its length form.
members :: Decoder s [Span]
members = do
    n <- decodeListLenOrIndef
    maybe (untilBreak item) (`replicateM` item) n

untilBreak :: Decoder s a -> Decoder s [a]
untilBreak one = do
    done <- decodeBreakOr
    if done
        then pure []
        else (:) <$> one <*> untilBreak one

cut :: ByteString -> Span -> ByteString
cut bytes (start, end) = BS.take (end - start) (BS.drop start bytes)

run :: (forall s. Decoder s a) -> ByteString -> Either Text a
run decoder bytes =
    case deserialiseFromBytes decoder (LBS.fromStrict bytes) of
        Left e -> Left (T.pack (show e))
        Right (rest, value)
            | LBS.null rest -> Right value
            | otherwise -> Left "bytes after the item"

{- | Cut a transaction (an array of body, witness set, validity flag and
auxiliary data or null) into the bytes of its parts.
-}
splitTransaction :: ByteString -> Either Text Parts
splitTransaction bytes = do
    spans <- run (decodeListLenOf 4 >> replicateM 4 item) bytes
    case spans of
        [body, witnesses, valid, auxiliary] -> do
            flag <- case cut bytes valid of
                v | v == BS.pack [0xf5] -> Right True
                v | v == BS.pack [0xf4] -> Right False
                _ -> Left "the validity of the transaction is not a boolean"
            Right
                Parts
                    { partBody = cut bytes body
                    , partWitnesses = cut bytes witnesses
                    , partValid = flag
                    , partAuxiliary =
                        if cut bytes auxiliary == BS.pack [0xf6]
                            then Nothing
                            else Just (cut bytes auxiliary)
                    }
        _ -> Left "not a transaction"

-- | The outputs a transaction body holds, as bytes of its CBOR.
data Outputs
    = -- | The constructor of the outputs type.
      Outputs
      { outputsRegular :: [ByteString]
    -- ^ the outputs of the body, in order (key 1)
      , outputsCollateralReturn :: Maybe ByteString
    -- ^ the collateral return, when the body has one (key 16)
      }
    deriving stock (Eq, Show)

-- | What one entry of a body's map names.
data Entry = Regular [Span] | CollateralReturn Span

{- | The regular outputs of a transaction body and its collateral return,
each as the bytes the body holds.
-}
bodyOutputs :: ByteString -> Either Text Outputs
bodyOutputs body = do
    found <- run entries body
    regular <- case [spans | Regular spans <- found] of
        [spans] -> Right (map (cut body) spans)
        [] -> Left "the body has no outputs"
        _ -> Left "the body lists its outputs twice"
    returned <- case [span' | CollateralReturn span' <- found] of
        [] -> Right Nothing
        [span'] -> Right (Just (cut body span'))
        _ -> Left "the body lists its collateral return twice"
    Right (Outputs regular returned)
  where
    entries = do
        n <- decodeMapLenOrIndef
        concat <$> maybe (untilBreak entry) (`replicateM` entry) n
    entry = do
        key <-
            peekTokenType >>= \case
                TypeUInt -> Just <$> decodeWord
                _ -> Nothing <$ void decodeTerm
        case key of
            Just 1 -> (\spans -> [Regular spans]) <$> members
            Just 16 -> (\span' -> [CollateralReturn span']) <$> item
            _ -> [] <$ void decodeTerm

-- ---------------------------------------------------------------------
-- What a walk reads

-- | The integer an item holds, in whatever width it was written.
integerOf :: Term -> Maybe Integer
integerOf = \case
    TInt n -> Just (toInteger n)
    TInteger n -> Just n
    _ -> Nothing

-- | The entries of a map, whatever its length form.
mapEntries :: Term -> Maybe [(Term, Term)]
mapEntries = \case
    TMap pairs -> Just pairs
    TMapI pairs -> Just pairs
    _ -> Nothing

-- | The elements of an array, whatever its length form.
listItems :: Term -> Maybe [Term]
listItems = \case
    TList xs -> Just xs
    TListI xs -> Just xs
    _ -> Nothing

-- | The bytes of a byte string, in one chunk or in several.
bytesOf :: Term -> Maybe ByteString
bytesOf = \case
    TBytes b -> Just b
    TBytesI b -> Just (LBS.toStrict b)
    _ -> Nothing

-- | The value under an unsigned key of a map; a key given twice is refused.
entryUnder :: Word64 -> [(Term, Term)] -> Either Text (Maybe Term)
entryUnder key pairs =
    case [v | (k, v) <- pairs, integerOf k == Just (toInteger key)] of
        [] -> Right Nothing
        [v] -> Right (Just v)
        _ -> Left ("the map holds key " <> T.pack (show key) <> " twice")

-- | The map of a body.
bodyEntries :: ByteString -> Either Text [(Term, Term)]
bodyEntries bytes = do
    term <- run decodeTerm bytes
    maybe (Left "the body is not a map") Right (mapEntries term)

{- | The inputs a transaction spends: those of key 0 of its body, or those of
key 13 when its validity flag is false, as an array or a set under tag 258.
-}
spentInputs :: TxMaterial -> Either Text [TxInput]
spentInputs material = do
    entries <- bodyEntries bytes
    found <- entryUnder key entries
    case (found, txValid material) of
        (Nothing, True) -> Left "the body has no inputs"
        (Nothing, False) -> Right []
        (Just term, _) -> inputsOf term
  where
    TransactionBody bytes = txBody material
    key = if txValid material then 0 else 13

inputsOf :: Term -> Either Text [TxInput]
inputsOf term = do
    elements <-
        maybe (Left "the inputs are not an array or a set") Right $
            listItems $ case term of
                TTagged 258 inner -> inner
                other -> other
    traverse inputOf elements
  where
    inputOf element = case listItems element of
        Just [txid, index]
            | Just bytes <- bytesOf txid
            , BS.length bytes == 32
            , Just n <- integerOf index
            , n >= 0
            , n <= toInteger (maxBound :: Word64) ->
                Right (TxInput (TxId bytes) (fromInteger n))
        _ -> Left "an input is not a transaction id and an index"

{- | The outputs a transaction creates, each with its position: the regular
outputs when it is valid, and when it is invalid its collateral return alone,
at the index that follows the regular outputs.
-}
outputsOf :: TxMaterial -> Either Text [(Word64, Output)]
outputsOf material = do
    Outputs regular returned <- bodyOutputs bytes
    Right $
        if txValid material
            then zip [0 ..] (map Output regular)
            else
                [ (fromIntegral (length regular), Output r)
                | Just r <- [returned]
                ]
  where
    TransactionBody bytes = txBody material

{- | Whether the value of an output holds a positive quantity of exactly the
policy and name of an asset. The output is an array (address, value and
more) or a map (the value under key 1); the value is a coin, or a coin and
the assets. The whole value is read as the shape the format declares, not
only the entry of the asset asked: the coin is an unsigned integer, the
assets are a map of policies (28 bytes) to a map of names (bytes, at most 32)
to a quantity that is a positive integer of at most 64 bits. Any other shape
anywhere in it is a failure to decode, never the absence of the asset.
-}
holdsAsset :: Asset -> Output -> Either Text Bool
holdsAsset asset (Output bytes) = do
    term <- run decodeTerm bytes
    value <- valueOf term
    case value of
        Nothing -> Left "the output has no value"
        Just v -> do
            held <- valueAssets v
            Right (quantityIn asset held > 0)
  where
    valueOf term = case (listItems term, mapEntries term) of
        (Just (_ : v : _), _) -> Right (Just v)
        (Just _, _) -> Left "the output is too short"
        (_, Just pairs) -> entryUnder 1 pairs
        _ -> Left "the output is not an array or a map"

-- | A quantity of an output: a positive integer of at most 64 bits.
outputQuantity :: Integer -> Bool
outputQuantity q = q > 0 && q <= toInteger (maxBound :: Word64)

-- | A quantity of a mint: a non-zero integer of 64 bits, signed.
mintQuantity :: Integer -> Bool
mintQuantity q =
    q /= 0
        && q >= toInteger (minBound :: Int64)
        && q <= toInteger (maxBound :: Int64)

{- | The assets of a value read as declared: a coin, or a coin and a map of
policies. The coin is checked too.
-}
valueAssets :: Term -> Either Text [(ByteString, ByteString, Integer)]
valueAssets v = case integerOf v of
    Just _ -> coin v >> Right []
    Nothing -> case listItems v of
        Just [c, assets] ->
            coin c >> multiasset outputQuantity "the assets of the value" assets
        _ -> Left "the value is neither a coin nor a coin and assets"
  where
    coin c = case integerOf c of
        Just n | n >= 0 && n <= toInteger (maxBound :: Word64) -> Right ()
        _ -> Left "the coin is not an unsigned integer of at most 64 bits"

{- | A map of policies to maps of names to quantities, every entry read: a
policy is 28 bytes, a name is at most 32 bytes and a quantity is an integer
the given predicate admits.
-}
multiasset
    :: (Integer -> Bool)
    -> Text
    -> Term
    -> Either Text [(ByteString, ByteString, Integer)]
multiasset admits what term = do
    policies <-
        maybe
            (Left (what <> " are not a map of policies"))
            Right
            (mapEntries term)
    concat <$> traverse policyEntry policies
  where
    policyEntry (p, names) = do
        policy <- case bytesOf p of
            Just b | BS.length b == 28 -> Right b
            _ -> Left "a policy is not 28 bytes"
        named <-
            maybe
                (Left "a policy is not mapped to a map of names")
                Right
                (mapEntries names)
        traverse (nameEntry policy) named
    nameEntry policy (n, quantity) = do
        name <- case bytesOf n of
            Just b | BS.length b <= 32 -> Right b
            _ -> Left "a name is not at most 32 bytes"
        q <- case integerOf quantity of
            Just i | admits i -> Right i
            _ -> Left "a quantity is not an integer the format admits"
        Right (policy, name, q)

-- | The quantity of an asset among the entries of a value or a mint.
quantityIn :: Asset -> [(ByteString, ByteString, Integer)] -> Integer
quantityIn (Asset (PolicyId policy) (AssetName name)) entries =
    sum [q | (p, n, q) <- entries, p == policy, n == name]

{- | The quantity of an asset a transaction mints (key 9 of the body); it is
negative when the transaction burns it, and zero when it is not named. The
whole mint is read as declared: a map of policies (28 bytes) to a map of
names (bytes, at most 32) to a non-zero integer of 64 bits, signed. Any other
shape anywhere in it is a failure to decode, never a quantity of zero. The
mint of a transaction whose validity flag is false takes no effect on the
chain: it is not read, and the quantity is zero.
-}
mintedOf :: Asset -> TxMaterial -> Either Text Integer
mintedOf asset material
    | not (txValid material) = Right 0
    | otherwise = do
        entries <- bodyEntries bytes
        found <- entryUnder 9 entries
        case found of
            Nothing -> Right 0
            Just term -> quantityIn asset <$> multiasset mintQuantity "the mint" term
  where
    TransactionBody bytes = txBody material
