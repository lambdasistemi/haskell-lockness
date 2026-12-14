{- |
Module      : Lockness.UniqueToken.Written
Description : Answers written from the recorded ones, to show refusals over the recorded token
Copyright   : (c) lambdasistemi, 2026
License     : Apache-2.0

A refusal of the walk needs a transaction that does not exist on chain: one
that spends two outputs holding the token, or none, or creates two. These
are written here from the recorded transaction @c8c5be03…@ of the registry
state token: its body is read as a map, some entries are replaced or
removed, and the transaction is put back together with the witness set, the
validity flag and the auxiliary data as recorded. Its id is the hash of the
new body, as the format defines it, so the backend accepts it as the
transaction asked for.

Every written transaction and every changed answer is built here and named
by the case that uses it, so that a reader of a case sees what was written
and how. Nothing of the recorded answers is modified in place.
-}
module Lockness.UniqueToken.Written
    ( -- * Transactions written from a recorded one
      Written (..)
    , writtenFrom
    , setInputs
    , setOutputs
    , dropEntry
    , entry

      -- * The recorded answers with changes
    , Changes (..)
    , unchanged
    , answering
    , rewriteRows
    , rowsResponse
    ) where

import Codec.CBOR.Read (deserialiseFromBytes)
import Codec.CBOR.Term (Term (..), decodeTerm, encodeTerm)
import Codec.CBOR.Write (toStrictByteString)
import Data.Aeson (Value (..))
import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString (ByteString)
import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Vector qualified as V
import Lockness.Koios.Harness (cborOf, rowsOf)
import Lockness.Koios.Oracle
    ( TxSlices (..)
    , bodyHash
    , hexBytes
    , hexText
    , sliceTransaction
    )
import Lockness.Koios.Scripted
    ( Recording
    , cborRequest
    , recordedBody
    , transportOver
    )
import Lockness.Koios.Transport
    ( HttpRequest (..)
    , HttpResponse (..)
    , RequestBody (..)
    , Transport (..)
    )
import Lockness.Seam.Build (transaction)
import Lockness.Seam.Objects (TxId (..), TxInput (..))

-- | A transaction written from a recorded one, and its row as the backend serves it.
data Written = Written
    { writtenId :: TxId
    , writtenRow :: Value
    }

-- | The entries of a body read as a map, whatever its length form.
entries :: ByteString -> [(Term, Term)]
entries body = case deserialiseFromBytes decodeTerm (LBS.fromStrict body) of
    Right (_, TMap pairs) -> pairs
    Right (_, TMapI pairs) -> pairs
    _ -> error "the recorded body is not a map"

-- | The entry of a body under an unsigned key.
entry :: Int -> Term -> (Term, Term)
entry key = (,) (TInt key)

-- | Replace the inputs (key 0) with the given references.
setInputs :: [TxInput] -> [(Term, Term)] -> [(Term, Term)]
setInputs refs =
    replaceEntry
        0
        ( TList
            [ TList [TBytes txid, TInt (fromIntegral index)]
            | TxInput (TxId txid) index <- refs
            ]
        )

-- | Replace the outputs (key 1) with the given outputs, as terms.
setOutputs :: [Term] -> [(Term, Term)] -> [(Term, Term)]
setOutputs = replaceEntry 1 . TList

replaceEntry :: Int -> Term -> [(Term, Term)] -> [(Term, Term)]
replaceEntry key value pairs
    | any ((== TInt key) . fst) pairs =
        [if k == TInt key then (k, value) else (k, v) | (k, v) <- pairs]
    | otherwise = pairs <> [entry key value]

-- | Remove an entry of the body.
dropEntry :: Int -> [(Term, Term)] -> [(Term, Term)]
dropEntry key = filter ((/= TInt key) . fst)

{- | A transaction written from a recorded one: its body read as a map and
changed by the given function, put back with its witness set, validity flag
and auxiliary data as recorded. The id is the hash of the new body.
-}
writtenFrom
    :: [Recording]
    -> TxId
    -> ([(Term, Term)] -> [(Term, Term)])
    -> ([Term] -> [Term])
    -> Written
writtenFrom recordings (TxId txid) changeBody changeOutputs =
    Written
        { writtenId = TxId (hexBytes newId)
        , writtenRow = row
        }
  where
    slices = sliceTransaction (cborOf recordings txid)
    changed = changeBody (entries (sliceBody slices))
    newBody =
        toStrictByteString
            (encodeTerm (TMap (outputsChanged changed)))
    outputsChanged pairs =
        [ if k == TInt 1
            then
                (k, case v of TList os -> TList (changeOutputs os); other -> other)
            else (k, v)
        | (k, v) <- pairs
        ]
    newId = bodyHash newBody
    newTx =
        transaction
            newBody
            (sliceWitnesses slices)
            (sliceValid slices)
            (sliceAuxiliary slices)
    row = case recordedRow of
        Object o ->
            Object
                ( KM.insert
                    (Key.fromText "cbor")
                    (String (hexText newTx))
                    (KM.insert (Key.fromText "tx_hash") (String newId) o)
                )
        other -> other
    recordedRow = case recordedBody recordings (cborRequest [hexText txid]) of
        Just body | [r] <- rowsOf body -> r
        _ -> error "no recorded row"

-- | What differs from the recordings.
data Changes = Changes
    { changeWritten :: [Written]
    -- ^ transactions that exist only as written
    , changeAbsent :: [TxId]
    -- ^ transactions answered as not held, whatever the recordings say
    , changeAssetUtxos :: Maybe (HttpResponse -> HttpResponse)
    -- ^ how the recorded answer to every asset_utxos request is changed
    }

-- | No change: the recordings alone.
unchanged :: Changes
unchanged = Changes [] [] Nothing

{- | The answering function of a transport over the recordings with the given
changes. A request for transactions is answered with the rows of the ids it
names that are written or recorded and not absent, in the order asked.
-}
answering
    :: [Recording]
    -> Changes
    -> HttpRequest
    -> IO (Either Text HttpResponse)
answering recordings changes request
    | Just ids <- cborIds request =
        pure
            (Right (rowsResponse (concatMap rowsFor ids)))
    | httpPath request == "/asset_utxos"
    , Just edit <- changeAssetUtxos changes =
        fmap (fmap edit) (transportSend (transportOver recordings) request)
    | otherwise = transportSend (transportOver recordings) request
  where
    writtenRows :: Map Text Value
    writtenRows =
        Map.fromList
            [ (hexText txid, writtenRow w)
            | w <- changeWritten changes
            , let TxId txid = writtenId w
            ]
    absent = [hexText txid | TxId txid <- changeAbsent changes]
    rowsFor txid
        | txid `elem` absent = []
        | Just row <- Map.lookup txid writtenRows = [row]
        | Just body <- recordedBody recordings (cborRequest [txid]) =
            rowsOf body
        | otherwise = []
    cborIds q
        | httpPath q == "/tx_cbor"
        , JsonBody (Object o) <- httpBody q
        , Just (Array v) <- KM.lookup (Key.fromText "_tx_hashes") o =
            Just [s | String s <- V.toList v]
        | otherwise = Nothing

{- | An answer of the service holding the given rows: the body is their JSON
list and the content range says what the service says for it, @0-(n-1)/n@
for n rows and @*/0@ for none, so that every check the backend makes of a
page (the span against the rows, the exact total) agrees with the body.
-}
rowsResponse :: [Value] -> HttpResponse
rowsResponse rows =
    HttpResponse
        { httpStatus = 200
        , httpHeaders = [("content-range", range)]
        , httpResponseBody =
            LBS.toStrict (Aeson.encode (Array (V.fromList rows)))
        }
  where
    n = length rows
    range
        | n == 0 = "*/0"
        | otherwise = "0-" <> T.pack (show (n - 1)) <> "/" <> T.pack (show n)

{- | The recorded answer with its rows changed. Everything else of the answer
(status and the headers other than the content range) is as recorded; the
content range is written for the new rows.
-}
rewriteRows :: ([Value] -> [Value]) -> HttpResponse -> HttpResponse
rewriteRows edit recorded =
    (rowsResponse (edit (rowsOf (httpResponseBody recorded))))
        { httpStatus = httpStatus recorded
        , httpHeaders =
            [h | h@(name, _) <- httpHeaders recorded, name /= "content-range"]
                <> httpHeaders (rowsResponse (edit (rowsOf (httpResponseBody recorded))))
        }
