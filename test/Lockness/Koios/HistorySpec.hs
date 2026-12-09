{- |
Module      : Lockness.Koios.HistorySpec
Description : The history of an asset as complete blocks
Copyright   : (c) lambdasistemi, 2026
License     : Apache-2.0

The expected blocks come from @expected/history-bb41.json@ (height, point and
transactions of each block, read with @jq@ from the recordings); the bytes of
every transaction and of every spent and referenced output are cut from the
recorded transactions by the oracle. The same block of two transactions, one
spending the other, is derived from two recorded transactions; its listing
is ordered by hash, so the spender comes first, and the answer must not.
-}
module Lockness.Koios.HistorySpec (spec) where

import Control.Monad (forM_, unless)
import Data.Aeson (Value (..))
import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.List (sortOn)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Vector qualified as V
import Data.Word (Word64)
import Lockness.Koios.Harness
import Lockness.Koios.Oracle
import Lockness.Koios.Provider (Config (..))
import Lockness.Koios.Scripted
import Lockness.Koios.Transport
    ( HttpRequest (..)
    , HttpResponse (..)
    , Transport (..)
    )
import Lockness.Seam.Objects
import Lockness.Seam.Provider (Exchange (..))
import Test.Hspec
    ( Spec
    , describe
    , expectationFailure
    , it
    , shouldBe
    )

spec :: [Recording] -> Spec
spec recordings = describe "history" $ do
    it
        "answers the recorded blocks, creators before spenders, all of them"
        $ do
            Opened{openedExchange} <- openOver recordings
            expected <- expectedJson "history-bb41.json"
            answer <- historyOf openedExchange assetBb41 Nothing Nothing
            fmap answerValue answer
                `shouldBe` Right (blocksOf recordings expected)
            roundTrips (AnswerHistory <$> answer)
            fmap answerValue answer `shouldSatisfyBlocks` wellFormed recordings
    describe "a range of heights" $ do
        let ranged (name, from, through, heights) = it name $ do
                Opened{openedExchange} <- openOver recordings
                expected <- expectedJson "history-bb41.json"
                answer <- historyOf openedExchange assetBb41 from through
                fmap (map blockHeight . answerValue) answer
                    `shouldBe` Right heights
                fmap answerValue answer
                    `shouldBe` Right
                        [ b
                        | b <- blocksOf recordings expected
                        , blockHeight b `elem` heights
                        ]
        forM_
            [
                ( "keeps both bounds"
                , Just 5179881
                , Just 5179941
                , [5179881, 5179908, 5179941]
                )
            ,
                ( "is one block when both bounds are its height"
                , Just 5179908
                , Just 5179908
                , [5179908]
                )
            ,
                ( "has no lower bound when none is asked"
                , Nothing
                , Just 5179881
                , [5179801, 5179881]
                )
            ,
                ( "has no upper bound when none is asked"
                , Just 5179941
                , Nothing
                , [5179941, 5179950]
                )
            , ("between two blocks is empty", Just 5179909, Just 5179940, [])
            , ("above the last block is empty", Just 5179951, Nothing, [])
            , ("below the first block is empty", Nothing, Just 5179800, [])
            , ("whose bounds are reversed is empty", Just 5179941, Just 5179881, [])
            ]
            ranged
    it "answers an asset nobody moved with no block" $ do
        Opened{openedExchange} <- openOver recordings
        answer <-
            historyOf
                openedExchange
                ( Asset
                    ( PolicyId
                        (hexBytes "a8a5d4ad3c8a3c43c2ab28b5c36ff94a3e0bf3d0b8f2b1fd4a0f1ecb")
                    )
                    (AssetName "")
                )
                Nothing
                Nothing
        fmap answerValue answer `shouldBe` Right []
        roundTrips (AnswerHistory <$> answer)
    omittedSpec
    describe "a block of two transactions, one spending the other" $ do
        forM_ [20, 1] $ \size -> do
            let config = configured{configPageSize = size}
                inBlock = do
                    exchange <-
                        exchangeOverWith config (sameBlock recordings id)
                    historyOf exchange assetBb41 Nothing Nothing
            it ("lists the creator first, with pages of " <> show size) $ do
                answer <- inBlock
                fmap answerValue answer `shouldBe` Right [joinedBlock recordings]
                roundTrips (AnswerHistory <$> answer)
            it ("is whole at both of its bounds, with pages of " <> show size) $ do
                exchange <- exchangeOverWith config (sameBlock recordings id)
                answer <-
                    historyOf exchange assetBb41 (Just joinedHeight) (Just joinedHeight)
                fmap answerValue answer `shouldBe` Right [joinedBlock recordings]
            it
                ("is outside a range that ends below it, with pages of " <> show size)
                $ do
                    exchange <- exchangeOverWith config (sameBlock recordings id)
                    answer <-
                        historyOf exchange assetBb41 Nothing (Just (joinedHeight - 1))
                    fmap answerValue answer `shouldBe` Right []
    describe "an answer that is not complete or not true" $ do
        let refused (name, part, edit) = it ("is not answered: " <> name) $ do
                exchange <- exchangeOver (sameBlock recordings edit)
                answer <- historyOf exchange assetBb41 Nothing Nothing
                unavailableWith part answer
        forM_
            [
                ( "a transaction of the block listed at another height"
                , "disagree on the height"
                , setRow
                    "03933597c0fd71f289af95320a0215e2594e12fc56223c1fde386749d39b8ecf"
                    "block_height"
                    (Number 5179802)
                )
            ,
                ( "two transactions of one block with different blocks"
                , "different blocks"
                , setRow
                    "03933597c0fd71f289af95320a0215e2594e12fc56223c1fde386749d39b8ecf"
                    "block_hash"
                    (String (T.replicate 64 "c"))
                )
            ,
                ( "two transactions of one block at different slots"
                , "different blocks"
                , setRow
                    "03933597c0fd71f289af95320a0215e2594e12fc56223c1fde386749d39b8ecf"
                    "absolute_slot"
                    (Number 1)
                )
            ,
                ( "a transaction served with the body of another"
                , "Koios returned for transaction"
                , setRow
                    "03933597c0fd71f289af95320a0215e2594e12fc56223c1fde386749d39b8ecf"
                    "cbor"
                    (String (foreignCbor recordings))
                )
            ]
            refused
        it "a creator Koios does not know" $ do
            let withoutCreator request =
                    fmap
                        ( fmap
                            ( dropRow
                                "00541f9cbbef3cb8ad660f70d378d425d4497e4bf626af2b1bf64cb738162683"
                            )
                        )
                        (sameBlock recordings id request)
            exchange <- exchangeOver withoutCreator
            answer <- historyOf exchange assetBb41 Nothing Nothing
            unavailableWith "no creating transaction" answer
        it "a creator of the same block that the listing omits" $ do
            let omitting request
                    | httpPath request == "/asset_txs" =
                        listing
                            recordings
                            ( filter
                                ((== spenderId) . textField "tx_hash")
                                (joinedRows joinedHeight)
                            )
                            request
                    | otherwise = sameBlock recordings id request
            exchange <- exchangeOver omitting
            answer <- historyOf exchange assetBb41 Nothing Nothing
            unavailableWith "omits" answer
            unavailableWith creatorId answer
            unavailableWith (T.pack (show joinedHeight)) answer
        it "a second page that failed, never a shorter list" $ do
            let failing request
                    | httpPath request == "/asset_txs"
                    , lookup "offset" (httpQuery request) == Just "1" =
                        pure (Right (HttpResponse 500 [] "second page failed"))
                    | otherwise = sameBlock recordings id request
            exchange <- exchangeOverWith configured{configPageSize = 1} failing
            answer <- historyOf exchange assetBb41 Nothing Nothing
            unavailableWith "second page failed" answer
        it "a listing that goes down in height" $ do
            let descending =
                    reverse
                        ( zipWith
                            (setField "block_height" . Number . fromIntegral)
                            [joinedHeight, joinedHeight + 1]
                            (joinedRows joinedHeight)
                        )
            exchange <-
                exchangeOver (listing recordings descending)
            answer <- historyOf exchange assetBb41 Nothing Nothing
            unavailableWith "out of order" answer
        it "a listing that names a transaction twice" $ do
            exchange <-
                exchangeOver
                    ( listing
                        recordings
                        (joinedRows joinedHeight <> take 1 (joinedRows joinedHeight))
                    )
            answer <- historyOf exchange assetBb41 Nothing Nothing
            unavailableWith "twice" answer

-- ---------------------------------------------------------------------
-- The expected blocks

shouldSatisfyBlocks
    :: Either e [HistoryBlock] -> ([HistoryBlock] -> Bool) -> IO ()
shouldSatisfyBlocks (Right blocks) ok =
    unless
        (ok blocks)
        (expectationFailure "the blocks are not well formed")
shouldSatisfyBlocks (Left _) _ = expectationFailure "no answer"

{- | What no answer may violate: heights strictly rise, and within a block no
transaction spends or references an output a later transaction of the block
creates.
-}
wellFormed :: [Recording] -> [HistoryBlock] -> Bool
wellFormed recordings blocks =
    and (zipWith (<) heights (drop 1 heights))
        && all creatorsFirst blocks
  where
    heights = map blockHeight blocks
    creatorsFirst block =
        and
            [ creator `notElem` laterIds
            | (tx : later) <- tails' (NE.toList (blockTransactions block))
            , let laterIds = map idOf later
            , creator <- creatorsOf tx
            ]
    idOf = hash' . historicalMaterial
    hash' m = case txBody m of TransactionBody b -> hexTxId (bodyHash b)
    creatorsOf tx =
        [ i
        | OutputEntry (TxInput i _) _ <-
            historicalSpent tx <> historicalReferences tx
        ]
    tails' [] = []
    tails' xs@(_ : rest) = xs : tails' rest
    _ = recordings

blocksOf :: [Recording] -> Value -> [HistoryBlock]
blocksOf recordings (Array blocks) = blockOf recordings <$> V.toList blocks
blocksOf _ _ = error "history-bb41.json"

blockOf :: [Recording] -> Value -> HistoryBlock
blockOf recordings v@(Object o)
    | Just (Array txs) <- KM.lookup "txs" o =
        HistoryBlock
            { blockHeight = number "height" v
            , blockPoint =
                ChainPoint
                    (number "slot" v)
                    (BlockHash (hexBytes (textField "block-hash" v)))
            , blockTransactions =
                case [historicalOf recordings txid | String txid <- V.toList txs] of
                    t : ts -> t :| ts
                    [] -> error "an empty block"
            }
blockOf _ _ = error "history-bb41.json"

{- | A transaction with its spent and referenced outputs: the inputs of its
body (the collateral inputs when it is invalid), each cut out of the recorded
transaction that created it.
-}
historicalOf :: [Recording] -> Text -> HistoricalTx
historicalOf recordings txid =
    HistoricalTx
        { historicalMaterial = materialOf recordings (hexTxId txid)
        , historicalSpent = entries (if sliceValid parts then 0 else 13)
        , historicalReferences = entries 18
        }
  where
    parts = sliceTransaction (cborOf recordings (hexBytes txid))
    entries key =
        [ expectedEntry recordings (TxInput (TxId t) n)
        | (t, n) <- inputReferences key (sliceBody parts)
        ]

historyOf
    :: Exchange
    -> Asset
    -> Maybe Word64
    -> Maybe Word64
    -> IO (Either Refusal HistoryAnswer)
historyOf exchange asset from through =
    exchangeHistory exchange (HistoryRequest asset from through)

-- ---------------------------------------------------------------------
-- Two recorded transactions in one block

creatorId, spenderId :: Text
creatorId = "6222eea4cbfc7b7a4882d13caba5d12a1963c32b08a2220b81526882ab1f1920"
spenderId = "03933597c0fd71f289af95320a0215e2594e12fc56223c1fde386749d39b8ecf"

-- | The height of the block of the creator.
joinedHeight :: Word64
joinedHeight = 5179801

joinedBlock :: [Recording] -> HistoryBlock
joinedBlock recordings =
    HistoryBlock
        { blockHeight = joinedHeight
        , blockPoint =
            ChainPoint
                133791860
                ( BlockHash
                    ( hexBytes
                        (rowText "block_hash" (cborRowOf recordings creatorId))
                    )
                )
        , blockTransactions =
            historicalOf recordings creatorId
                :| [historicalOf recordings spenderId]
        }

cborRowOf :: [Recording] -> Text -> Value
cborRowOf recordings txid = case recordedBody recordings (cborRequest [txid]) of
    Just body | [row] <- rowsOf body -> row
    _ -> error "no recorded row"

rowText :: Text -> Value -> Text
rowText = textField

{- | The listing of the two transactions as one block, in the order Koios
gives it (height, then hash).
-}
joinedRows :: Word64 -> [Value]
joinedRows height =
    [ Object
        ( KM.fromList
            [ ("tx_hash", String txid)
            , ("epoch_no", Number 313)
            , ("block_height", Number (fromIntegral height))
            , ("block_time", Number 1789475060)
            ]
        )
    | txid <- sortOn id [creatorId, spenderId]
    ]

{- | Koios as if the creator and the spender were in one block: their listing,
paged as asked, and their transactions with the block of the creator, the
rows edited by a given function. Every other request is a recording.
-}
sameBlock
    :: [Recording]
    -> (Value -> Value)
    -> HttpRequest
    -> IO (Either Text HttpResponse)
sameBlock recordings edit request
    | httpPath request == "/asset_txs" =
        listing recordings (joinedRows joinedHeight) request
    | httpPath request == "/tx_cbor" = do
        answer <- transportSend (transportOver recordings) request
        pure (fmap (rewrite recordings edit) answer)
    | otherwise = transportSend (transportOver recordings) request

rewrite
    :: [Recording] -> (Value -> Value) -> HttpResponse -> HttpResponse
rewrite recordings edit response = case Aeson.decodeStrict' (httpResponseBody response) of
    Just (Array rows) ->
        jsonResponse
            (LBS.toStrict (Aeson.encode (Array (fmap (edit . joined) rows))))
    _ -> response
  where
    creatorRow = cborRowOf recordings creatorId
    joined row
        | textField "tx_hash" row == spenderId =
            foldr
                (\key -> setField key (field key creatorRow))
                row
                ["block_hash", "block_height", "absolute_slot"]
        | otherwise = row
    field key (Object o) | Just v <- KM.lookup (Key.fromText key) o = v
    field _ _ = Null

setField :: Text -> Value -> Value -> Value
setField key new = \case
    Object o -> Object (KM.insert (Key.fromText key) new o)
    other -> other

-- | Edit the rows of one transaction.
setRow :: Text -> Text -> Value -> Value -> Value
setRow txid key new row
    | textField "tx_hash" row == txid = setField key new row
    | otherwise = row

-- | A listing of the given rows, paged as the request asks.
listing
    :: [Recording]
    -> [Value]
    -> HttpRequest
    -> IO (Either Text HttpResponse)
listing recordings rows request
    | httpPath request == "/asset_txs" =
        pure
            ( Right
                HttpResponse
                    { httpStatus = 200
                    , httpHeaders = [("content-range", range)]
                    , httpResponseBody =
                        LBS.toStrict (Aeson.encode (Array (V.fromList page)))
                    }
            )
    | otherwise = transportSend (transportOver recordings) request
  where
    offset =
        maybe 0 (read . T.unpack) (lookup "offset" (httpQuery request)) :: Int
    limit =
        maybe 20 (read . T.unpack) (lookup "limit" (httpQuery request)) :: Int
    page = take limit (drop offset rows)
    range
        | null page = "*/" <> T.pack (show (length rows))
        | otherwise =
            T.pack (show offset)
                <> "-"
                <> T.pack (show (offset + length page - 1))
                <> "/"
                <> T.pack (show (length rows))

-- | A response without the rows of one transaction.
dropRow :: Text -> HttpResponse -> HttpResponse
dropRow txid response = case Aeson.decodeStrict' (httpResponseBody response) of
    Just (Array rows) ->
        response
            { httpResponseBody =
                LBS.toStrict
                    (Aeson.encode (Array (V.filter ((/= txid) . textField "tx_hash") rows)))
            }
    _ -> response

{- | The CBOR of a recorded transaction that is neither of the two: served
as the body of a transaction of the block, it must not be accepted.
-}
foreignCbor :: [Recording] -> Text
foreignCbor recordings =
    fromMaybe
        (error "no recorded transaction")
        (recordedTransaction recordings txIdC8c5Text)
  where
    txIdC8c5Text = "c8c5be03023b828cffd1dc623b345c3ef061f73b0d7ddb1b8b4d924d2a1c57a3"

-- ---------------------------------------------------------------------
-- A block of two transactions that the listing names one of

{- | An output of a derived transaction: a one-byte address and a value that
is a coin, or a coin with one token of the asset of the history.
-}
derivedOutput :: Bool -> ByteString
derivedOutput holds =
    BS.concat
        [ BS.pack [0x82, 0x41, 0xaa]
        , if holds then withAsset else BS.pack [0x01]
        ]
  where
    AssetName name = assetName assetBb41
    withAsset =
        BS.concat
            [ BS.pack [0x82, 0x01, 0xa1, 0x58, 0x1c]
            , policy8ac9
            , BS.pack [0xa1, 0x58, 0x20]
            , name
            , BS.pack [0x01]
            ]

-- | The creator: no inputs, two outputs, given whether each holds the asset.
derivedCreatorBody :: (Bool, Bool) -> ByteString
derivedCreatorBody (first, second) =
    BS.concat
        [ BS.pack [0xa2, 0x00, 0x80, 0x01, 0x82]
        , derivedOutput first
        , derivedOutput second
        ]

-- | The spender: it spends the first output of the creator.
derivedSpenderBody :: ByteString -> ByteString
derivedSpenderBody creatorHash =
    BS.concat
        [ BS.pack [0xa2, 0x00, 0x81, 0x82, 0x58, 0x20]
        , creatorHash
        , BS.pack [0x00, 0x01, 0x81]
        , derivedOutput True
        ]

derivedTransactionOf :: ByteString -> ByteString
derivedTransactionOf body = BS.concat [BS.pack [0x84], body, BS.pack [0xa0, 0xf5, 0xf6]]

{- | Koios for the derived block at the given height: the listing names the
spender only, and the transactions of the block are in one block.
-}
derivedBlockKoios
    :: (Bool, Bool) -> HttpRequest -> IO (Either Text HttpResponse)
derivedBlockKoios holds request = pure . Right $ case httpPath request of
    "/asset_txs" ->
        (jsonResponse listingBody){httpHeaders = [("content-range", "0-0/1")]}
    "/tx_cbor" ->
        jsonResponse (encodeRows [row t | t <- requested, t `elem` known])
    other -> error ("derived block Koios: " <> T.unpack other)
  where
    listingBody =
        encodeRows
            [ Object
                ( KM.fromList
                    [ ("tx_hash", String (bodyHash spenderBody))
                    , ("epoch_no", Number 1)
                    , ("block_height", Number 100)
                    ]
                )
            ]
    creatorBody = derivedCreatorBody holds
    creatorHashBytes = hexBytes (bodyHash creatorBody)
    spenderBody = derivedSpenderBody creatorHashBytes
    known = [bodyHash creatorBody, bodyHash spenderBody]
    cborOfId t
        | t == bodyHash creatorBody = derivedTransactionOf creatorBody
        | otherwise = derivedTransactionOf spenderBody
    row t =
        Object
            ( KM.fromList
                [ ("tx_hash", String t)
                , ("block_hash", String (T.replicate 64 "a"))
                , ("block_height", Number 100)
                , ("absolute_slot", Number 7)
                , ("cbor", String (hexText (cborOfId t)))
                ]
            )
    requested = case httpBody request of
        Just (Object o)
            | Just (Array v) <- KM.lookup "_tx_hashes" o ->
                [t | String t <- V.toList v]
        _ -> []
    encodeRows = LBS.toStrict . Aeson.encode . Array . V.fromList

{- | A transaction of the block that the listing leaves out is never
answered around: if it touches the asset in any output, the read refuses; a
creator of the same block that does not touch it is only funding.
-}
omittedSpec :: Spec
omittedSpec = describe "a transaction of the block that the listing does not name" $ do
    let asked holds = do
            exchange <- exchangeOver (derivedBlockKoios holds)
            historyOf exchange assetBb41 Nothing Nothing
        creatorBody = derivedCreatorBody
        spenderBody holds = derivedSpenderBody (hexBytes (bodyHash (creatorBody holds)))
    it
        "refuses it when the asset is in an output the block does not spend"
        $ do
            answer <- asked (False, True)
            unavailableWith "omits" answer
            unavailableWith (bodyHash (creatorBody (False, True))) answer
    it "refuses it when the asset is in the output the block spends" $ do
        answer <- asked (True, False)
        unavailableWith "omits" answer
    it "answers the block when the creator does not touch the asset" $ do
        answer <- asked (False, False)
        fmap (map blockHeight . answerValue) answer `shouldBe` Right [100]
        fmap
            ( map (fmap (length . historicalSpent) . blockTransactions)
                . answerValue
            )
            answer
            `shouldBe` Right [1 :| []]
        fmap
            ( \a ->
                [ [ o
                  | OutputEntry _ (Output o) <- historicalSpent tx
                  ]
                | b <- answerValue a
                , tx <- NE.toList (blockTransactions b)
                ]
            )
            answer
            `shouldBe` Right [[derivedOutput False]]
        fmap
            ( map (txBody . historicalMaterial)
                . concatMap (NE.toList . blockTransactions)
                . answerValue
            )
            answer
            `shouldBe` Right [TransactionBody (spenderBody (False, False))]
