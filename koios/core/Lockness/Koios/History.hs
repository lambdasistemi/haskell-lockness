{- |
Module      : Lockness.Koios.History
Description : The history of an asset as complete blocks
Copyright   : (c) lambdasistemi, 2026
License     : Apache-2.0

The listing of an asset (@asset_txs@ with its history) names every
transaction that included it, with the height of its block. The listing is
read to its announced end, grouped by height, and a block is answered only
whole: each of its transactions is fetched and accepted by the hash of its
body, agrees with the listing on its height, and sits in the same block as
the others. Every spent and referenced input is resolved to the bytes of
the output in the transaction that created it, and the transactions of a
block are ordered so that a creator comes before the transactions that
spend or reference its outputs.
-}
module Lockness.Koios.History
    ( assetHistory
    ) where

import Control.Monad (forM, unless, when)
import Control.Monad.Trans.Except (throwE)
import Data.ByteString (ByteString)
import Data.Either (fromRight)
import Data.List (nub)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Word (Word64)
import Lockness.Koios.Cbor
    ( Outputs (..)
    , Parts (..)
    , bodyOutputs
    , bodyReferences
    , outputHolds
    )
import Lockness.Koios.Config (Config)
import Lockness.Koios.Read
import Lockness.Koios.Transport (Transport)
import Lockness.Koios.Wire
import Lockness.Seam.Objects

{- | The blocks of the history of an asset between two heights, both included
and either absent, in ascending order of height.
-}
assetHistory
    :: Transport
    -> Config
    -> Asset
    -> Maybe Word64
    -> Maybe Word64
    -> Step [HistoryBlock]
assetHistory transport config (Asset (PolicyId policy) (AssetName name)) from through = do
    listing <-
        pagedRows transport config historyOrder (assetTxsRequest policy name)
            >>= liftEither . decodeAssetTxRows
    checkListing listing
    let wanted =
            [ row
            | row <- listing
            , maybe True (<= assetTxHeight row) from
            , maybe True (assetTxHeight row <=) through
            ]
    listed <- fetchTransactions transport config (map assetTxId wanted)
    let creators =
            nub
                [ creator
                | row <- wanted
                , Just (_, parts) <- [Map.lookup (assetTxId row) listed]
                , (creator, _) <- inputsOf parts
                ]
    created <-
        fetchTransactions
            transport
            config
            [creator | creator <- creators, creator `Map.notMember` listed]
    omittedFault <- omitted transport config policy name listed created
    maybe (pure ()) (throwE . Unavailable) omittedFault
    let known = Map.union listed created
    forM (blocksOf wanted) (block known)

-- | The listing must go up in height and name a transaction once.
checkListing :: [AssetTxRow] -> Step ()
checkListing rows = do
    let heights = map assetTxHeight rows
    unless
        (and (zipWith (<=) heights (drop 1 heights)))
        ( throwE
            (Unavailable "Koios lists the transactions of the asset out of order")
        )
    unless
        (Set.size (Set.fromList (map assetTxId rows)) == length rows)
        (throwE (Unavailable "Koios lists a transaction of the asset twice"))

-- | The rows of the listing, grouped by height, in the order of the listing.
blocksOf :: [AssetTxRow] -> [(Word64, [ByteString])]
blocksOf [] = []
blocksOf rows@(first : _) =
    (height, map assetTxId here) : blocksOf rest
  where
    height = assetTxHeight first
    (here, rest) = span ((== height) . assetTxHeight) rows

-- | The references a transaction spends and refers to, in this order.
inputsOf :: Parts -> [(ByteString, Word64)]
inputsOf parts =
    fromRight [] (spentOf parts)
        <> fromRight [] (bodyReferences 18 (partBody parts))

{- | What a transaction spends: its inputs, or its collateral inputs when it
is invalid, since those are the ones that are consumed.
-}
spentOf :: Parts -> Either Text [(ByteString, Word64)]
spentOf parts =
    bodyReferences (if partValid parts then 0 else 13) (partBody parts)

block
    :: Map ByteString (CborRow, Parts)
    -> (Word64, [ByteString])
    -> Step HistoryBlock
block known (height, ids) = do
    rows <- forM ids $ \txid ->
        maybe
            ( throwE
                ( Unavailable
                    ("Koios has no transaction " <> hexText txid <> " that it lists")
                )
            )
            (pure . (,) txid)
            (Map.lookup txid known)
    point <- case rows of
        (_, (first, _)) : rest -> do
            forM_' rest $ \(_, (row, _)) ->
                when
                    (cborBlock row /= cborBlock first || cborSlot row /= cborSlot first)
                    ( throwE
                        ( Unavailable
                            "Koios puts the transactions of one block in different blocks"
                        )
                    )
            pure (ChainPoint (cborSlot first) (BlockHash (cborBlock first)))
        [] -> throwE (Unavailable "an empty block")
    forM_' rows $ \(txid, (row, _)) ->
        unless
            (cborHeight row == Just height)
            ( throwE
                ( Unavailable
                    ( "the listing and the transaction "
                        <> hexText txid
                        <> " disagree on the height of the block"
                    )
                )
            )
    resolved <- forM rows $ \(txid, (_, parts)) -> do
        spent <- liftEither (spentOf parts) >>= traverse (entry known)
        referenced <-
            liftEither (bodyReferences 18 (partBody parts))
                >>= traverse (entry known)
        pure
            ( txid
            , HistoricalTx
                { historicalMaterial = txMaterial parts
                , historicalSpent = spent
                , historicalReferences = referenced
                }
            )
    ordered <- creatorsFirst resolved
    case ordered of
        t : ts ->
            pure
                HistoryBlock
                    { blockHeight = height
                    , blockPoint = point
                    , blockTransactions = t :| ts
                    }
        [] -> throwE (Unavailable "an empty block")
  where
    forM_' xs f = mapM_ f xs
    entry rows (creator, index) =
        outputEntry rows (TxInput (TxId creator) index)

{- | The transactions of a block ordered so that none comes before a
transaction of the block that creates an output it spends or references.
Among those that may go next the order of the listing is kept.
-}
creatorsFirst
    :: [(ByteString, HistoricalTx)] -> Step [HistoricalTx]
creatorsFirst txs = go Set.empty txs
  where
    inBlock = Set.fromList (map fst txs)
    dependencies tx =
        Set.fromList
            [ creator
            | OutputEntry (TxInput (TxId creator) _) _ <-
                historicalSpent tx <> historicalReferences tx
            , creator `Set.member` inBlock
            ]
    go _ [] = pure []
    go emitted pending =
        case break (\(_, tx) -> dependencies tx `Set.isSubsetOf` emitted) pending of
            (_, []) ->
                throwE
                    (Unavailable "the transactions of a block spend each other in a cycle")
            (before, (txid, tx) : after) ->
                (tx :)
                    <$> go (Set.insert txid emitted) (before <> after)

{- | A transaction fetched only as a creator, that sits in a block the
listing answers and touches the asset, is a transaction of that block the
listing leaves out: the block would be answered incomplete. It touches the
asset when any of its outputs holds it, or any output its inputs spend does.
Which one is found is named, with its block, or nothing when none is.
-}
omitted
    :: Transport
    -> Config
    -> ByteString
    -> ByteString
    -> Map ByteString (CborRow, Parts)
    -> Map ByteString (CborRow, Parts)
    -> Step (Maybe Text)
omitted transport config policy name listed created = do
    let points =
            Set.fromList
                [(cborBlock row, cborSlot row) | (row, _) <- Map.elems listed]
        suspects =
            [ (txid, row, parts)
            | (txid, (row, parts)) <- Map.toList created
            , (cborBlock row, cborSlot row) `Set.member` points
            ]
    outputsHold <- forM suspects $ \(txid, row, parts) -> do
        Outputs regular returned <- liftEither (bodyOutputs (partBody parts))
        held <-
            liftEither
                (traverse (outputHolds policy name) (regular <> maybe [] pure returned))
        pure [reason txid row | or held]
    -- the outputs its inputs spend: their creators are fetched once more
    inputs <- forM suspects $ \(txid, row, parts) ->
        (,,) txid row <$> liftEither (spentOf parts)
    let creators =
            nub
                [ creator
                | (_, _, refs) <- inputs
                , (creator, _) <- refs
                , creator `Map.notMember` listed
                , creator `Map.notMember` created
                ]
    fetched <- fetchTransactions transport config creators
    let everything = Map.unions [listed, created, fetched]
    inputsHold <- forM inputs $ \(txid, row, refs) -> do
        held <- forM refs $ \(creator, index) -> do
            OutputEntry _ (Output bytes) <-
                outputEntry everything (TxInput (TxId creator) index)
            liftEither (outputHolds policy name bytes)
        pure [reason txid row | or held]
    pure $ case concat (outputsHold <> inputsHold) of
        found : _ -> Just found
        [] -> Nothing
  where
    reason txid row =
        "the listing of the asset omits transaction "
            <> hexText txid
            <> " of block "
            <> maybe "of the same point" (T.pack . show) (cborHeight row)
            <> ", which touches the asset"
