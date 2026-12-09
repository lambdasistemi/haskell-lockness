{- |
Module      : Lockness.Koios.Read
Description : What every read of the Koios provider is made of
Copyright   : (c) lambdasistemi, 2026
License     : Apache-2.0

A read is a step that either gives its value or stops with the reason:
unavailable, or not covered. The helpers fetch single and paged answers,
fetch transactions and accept one only when the hash of its body is the id
it is used as, and cut an output out of the transaction that created it.
-}
module Lockness.Koios.Read
    ( Failure (..)
    , Step
    , liftEither
    , single'
    , pagedRows
    , batches
    , fetchTransactions
    , outputEntry
    , outputEntries
    , txMaterial
    , hexText
    ) where

import Control.Monad (forM, when)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Except (ExceptT, throwE)
import Crypto.Hash (Blake2b_256, Digest, digestFromByteString, hash)
import Data.Aeson (Value)
import Data.ByteString (ByteString)
import Data.ByteString.Base16 qualified as Base16
import Data.List (nub)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (listToMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Word (Word64)
import Lockness.Koios.Cbor
    ( Outputs (..)
    , Parts (..)
    , bodyOutputs
    , splitTransaction
    )
import Lockness.Koios.Client (paged, single)
import Lockness.Koios.Config (Config (..))
import Lockness.Koios.Transport (HttpRequest, Transport)
import Lockness.Koios.Wire
import Lockness.Seam.Objects

-- | Why a read stopped.
data Failure
    = -- | The read cannot be answered now, for the given reason.
      Unavailable Text
    | -- | The provider does not cover the operation.
      NotCovered OperationName

-- | A read: its value, or why it stopped.
type Step = ExceptT Failure IO

-- | The value of a decoding, or the reason it is refused as unavailable.
liftEither :: Either Text a -> Step a
liftEither = either (throwE . Unavailable) pure

-- | One unpaged call, decoded.
single' :: Transport -> HttpRequest -> Step Value
single' transport request =
    liftIO (single transport request) >>= liftEither

-- | Every row of a paged call, in the given order.
pagedRows
    :: Transport -> Config -> Text -> HttpRequest -> Step [Value]
pagedRows transport config order request =
    liftIO
        ( paged
            transport
            (configPageSize config)
            (configPageCeiling config)
            order
            request
        )
        >>= liftEither

-- | A list cut into pieces of at most the given size.
batches :: Int -> [a] -> [[a]]
batches _ [] = []
batches n xs = let (here, rest) = splitAt n xs in here : batches n rest

-- | A transaction as the format has it: the parts of its CBOR, as received.
txMaterial :: Parts -> TxMaterial
txMaterial parts =
    TxMaterial
        { txBody = TransactionBody (partBody parts)
        , txWitnesses = WitnessSet (partWitnesses parts)
        , txAuxiliary = AuxiliaryData <$> partAuxiliary parts
        , txValid = partValid parts
        }

-- | The outputs of references, each cut out of its creating transaction.
outputEntries
    :: Transport -> Config -> Set TxInput -> Step [OutputEntry]
outputEntries transport config inputs = do
    let references = Set.toAscList inputs
        creators = nub [txid | TxInput (TxId txid) _ <- references]
    rows <- fetchTransactions transport config creators
    forM references (outputEntry rows)

{- | The output a reference names, cut out of its creating transaction among
the given rows.
-}
outputEntry
    :: Map ByteString (CborRow, Parts) -> TxInput -> Step OutputEntry
outputEntry rows input@(TxInput (TxId txid) index) = do
    (_, parts) <-
        maybe
            (throwE (Unavailable "Koios has no creating transaction"))
            pure
            (Map.lookup txid rows)
    Outputs regular returned <- liftEither (bodyOutputs (partBody parts))
    case liveOutput parts regular returned index of
        Just bytes ->
            pure OutputEntry{entryInput = input, entryOutput = Output bytes}
        Nothing ->
            throwE
                (Unavailable "Koios names an output its transaction does not have")

-- | The transactions of the given ids, by id, fetched in batches.
fetchTransactions
    :: Transport
    -> Config
    -> [ByteString]
    -> Step (Map ByteString (CborRow, Parts))
fetchTransactions transport config ids = do
    found <-
        forM (batches (configPageSize config) ids) $ \batch ->
            single' transport (txCborRequest batch)
                >>= liftEither . decodeCborRows
    verified <- forM (concat found) $ \row -> do
        parts <- liftEither (splitTransaction (cborBytes row))
        let actual = hash (partBody parts) :: Digest Blake2b_256
        when
            (digestFromByteString (cborTx row) /= Just actual)
            ( throwE
                ( Unavailable
                    ( "Koios returned for transaction "
                        <> hexText (cborTx row)
                        <> " the CBOR of transaction "
                        <> T.pack (show actual)
                    )
                )
            )
        pure (cborTx row, (row, parts))
    pure (Map.fromList verified)

{- | The bytes of the live output a reference names. A valid transaction
creates its regular outputs; a transaction whose validity flag is false
creates only its collateral return, at the index that follows the regular
outputs.
-}
liveOutput
    :: Parts
    -> [ByteString]
    -> Maybe ByteString
    -> Word64
    -> Maybe ByteString
liveOutput parts regular returned index
    | partValid parts = atIndex regular
    | toInteger index == toInteger (length regular) = returned
    | otherwise = Nothing
  where
    -- compared as integers: an index past the machine integer is past the
    -- outputs, never another output
    atIndex outputs
        | toInteger index >= toInteger (length outputs) = Nothing
        | otherwise =
            listToMaybe (drop (fromInteger (toInteger index)) outputs)

-- | The lower-case hexadecimal text of bytes.
hexText :: ByteString -> Text
hexText = TE.decodeUtf8 . Base16.encode
