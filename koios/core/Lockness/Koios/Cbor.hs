{-# LANGUAGE RankNTypes #-}

{- |
Module      : Lockness.Koios.Cbor
Description : Cutting a transaction's CBOR into the bytes of its parts
Copyright   : (c) lambdasistemi, 2026
License     : Apache-2.0

The bytes of a transaction's parts and of a body's outputs, exactly as the
received CBOR holds them. Nothing here encodes: an item is read to find
where it starts and ends, and its bytes are cut out of the input.
-}
module Lockness.Koios.Cbor
    ( Parts (..)
    , splitTransaction
    , Outputs (..)
    , bodyOutputs
    , bodyReferences
    , outputHolds
    ) where

import Codec.CBOR.Decoding
    ( Decoder
    , TokenType (..)
    , decodeBreakOr
    , decodeBytes
    , decodeListLenOf
    , decodeListLenOrIndef
    , decodeMapLenOrIndef
    , decodeTag
    , decodeWord
    , decodeWord64
    , peekByteOffset
    , peekTokenType
    )
import Codec.CBOR.Read (deserialiseFromBytes)
import Codec.CBOR.Term (Term (..), decodeTerm)
import Control.Monad (replicateM, void)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Text (Text)
import Data.Text qualified as T
import Data.Word (Word64)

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

{- | The output references a transaction body lists under a key: 0 for its
inputs, 13 for its collateral inputs, 18 for its reference inputs. Each is a
transaction id and an index, in the order the body lists them; a set may be
wrapped in a tag. A body without the key lists none.
-}
bodyReferences
    :: Int -> ByteString -> Either Text [(ByteString, Word64)]
bodyReferences key body = do
    found <- run entries body
    case found of
        [] -> Right []
        [refs] -> Right refs
        _ -> Left "the body lists the same references twice"
  where
    entries = do
        n <- decodeMapLenOrIndef
        concat <$> maybe (untilBreak entry) (`replicateM` entry) n
    entry = do
        k <-
            peekTokenType >>= \case
                TypeUInt -> Just <$> decodeWord
                _ -> Nothing <$ void decodeTerm
        if k == Just (fromIntegral key)
            then (: []) <$> references
            else [] <$ void decodeTerm
    references = do
        peekTokenType >>= \case
            TypeTag -> void decodeTag
            _ -> pure ()
        n <- decodeListLenOrIndef
        maybe (untilBreak reference) (`replicateM` reference) n
    reference = do
        decodeListLenOf 2
        (,) <$> decodeBytes <*> decodeWord64

{- | Whether an output holds a non-zero quantity of an asset. The output is
read as the ledger writes it, an array or a map whose value is a coin or a
coin with a multi-asset map; nothing is encoded.
-}
outputHolds
    :: ByteString -> ByteString -> ByteString -> Either Text Bool
outputHolds policy name output = do
    term <- run decodeTerm output
    value <- case term of
        TList (_ : v : _) -> Right v
        TListI (_ : v : _) -> Right v
        TMap pairs -> entry pairs
        TMapI pairs -> entry pairs
        _ -> Left "not an output"
    Right $ case value of
        TList [_, assets] -> inAssets assets
        TListI [_, assets] -> inAssets assets
        _ -> False
  where
    entry pairs = case [v | (k, v) <- pairs, isOne k] of
        [v] -> Right v
        _ -> Left "an output without one value"
    isOne = \case
        TInt 1 -> True
        TInteger 1 -> True
        _ -> False
    inAssets assets =
        or
            [ nonZero quantity
            | (p, names) <- pairsOf assets
            , bytesOf p == Just policy
            , (n, quantity) <- pairsOf names
            , bytesOf n == Just name
            ]
    pairsOf = \case
        TMap pairs -> pairs
        TMapI pairs -> pairs
        _ -> []
    bytesOf = \case
        TBytes b -> Just b
        TBytesI b -> Just (LBS.toStrict b)
        _ -> Nothing
    nonZero = \case
        TInt q -> q /= 0
        TInteger q -> q /= 0
        _ -> True
