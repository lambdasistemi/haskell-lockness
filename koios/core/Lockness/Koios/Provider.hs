{- |
Module      : Lockness.Koios.Provider
Description : The Lockness objects, answered from Koios
Copyright   : (c) lambdasistemi, 2026
License     : Apache-2.0

The provider of the Koios backend: layer zero. A session is never bound to
a point, no answer carries a witness and no lineage is walked. Koios cannot
serve a consistent snapshot, so separate reads of one session may see
different tips.

An output is served as the bytes the creating transaction holds: the
transaction is fetched with @tx_cbor@ and the output is cut out of its
body. The JSON fields of Koios name which transaction and index to cut, and
supply the values the format carries as values.
-}
module Lockness.Koios.Provider
    ( Config (..)
    , PinnedNetworkTime (..)
    , defaultConfig
    , koiosProviderVia
    ) where

import Control.Exception
    ( SomeAsyncException (..)
    , SomeException
    , displayException
    , fromException
    , throwIO
    , try
    )
import Control.Monad (forM)
import Control.Monad.Trans.Except (runExceptT, throwE)
import Data.Aeson (Value (..))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.IORef (atomicModifyIORef', newIORef)
import Data.List (nub)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Vector qualified as V
import Data.Word (Word64)
import Lockness.Koios.Address (renderAddress)
import Lockness.Koios.Config
    ( Config (..)
    , PinnedNetworkTime (..)
    , configFault
    , defaultConfig
    )
import Lockness.Koios.History (assetHistory)
import Lockness.Koios.Parameters (decodeProtocolParameters)
import Lockness.Koios.Read
import Lockness.Koios.Time (genesisFault)
import Lockness.Koios.Transport (Transport)
import Lockness.Koios.Wire
import Lockness.Seam.Codec
    ( answerCodec
    , decode
    , encode
    , receivedValue
    )
import Lockness.Seam.Objects
import Lockness.Seam.Provider (Exchange (..), Provider (..))

refusal :: Failure -> Refusal
refusal = \case
    Unavailable reason ->
        RefuseUnavailable (UnavailableRefusal reason)
    NotCovered operation ->
        RefuseNotCovered (NotCoveredRefusal operation)

{- | The provider over a given transport, or the reason the configuration
is refused: a page size and a page ceiling that are not positive.
-}
koiosProviderVia :: Transport -> Config -> IO (Either Text Provider)
koiosProviderVia transport config = case configFault config of
    Just fault -> pure (Left fault)
    Nothing -> Right <$> build transport config

build :: Transport -> Config -> IO Provider
build transport config = do
    counter <- newIORef (0 :: Int)
    let acquire Acquisition{acquireNetwork, acquireAt}
            | acquireNetwork /= configNetwork config =
                pure
                    ( Left
                        ( RefuseWrongNetwork
                            WrongNetworkRefusal
                                { wrongAsked = acquireNetwork
                                , wrongServed = configNetwork config
                                }
                        )
                    )
            | AtPoint point <- acquireAt =
                pure
                    ( Left
                        ( RefuseUnavailablePoint
                            UnavailablePointRefusal
                                { unavailableNetwork = acquireNetwork
                                , unavailablePoint = point
                                }
                        )
                    )
            | otherwise = do
                n <- atomicModifyIORef' counter (\i -> (i + 1, i + 1))
                let session = "koios-" <> T.pack (show n)
                pure
                    ( Right
                        ( Session
                            { sessionId = session
                            , sessionNetwork = configNetwork config
                            , sessionBinding = Unbound
                            , sessionProfile = layerZero
                            }
                        , exchange transport config session
                        )
                    )
    pure Provider{providerAcquire = acquire}

-- | What Koios declares: no binding, no evidence, no lineage.
layerZero :: CapabilityProfile
layerZero =
    CapabilityProfile
        { profileBindsPoints = False
        , profileEvidence = []
        , profileWalksLineage = False
        }

exchange :: Transport -> Config -> Text -> Exchange
exchange transport config session =
    Exchange
        { exchangeOutputs = \(OutputsRequest query) ->
            answering AnswerOutputs $ do
                inputs <- evaluate transport config query
                entries <- outputEntries transport config inputs
                pure (OperationAnswer session entries Nothing)
        , exchangeProtocolParameters = \_ ->
            answering AnswerProtocolParameters $ do
                parameters <-
                    single' transport cliProtocolParamsRequest
                        >>= liftEither . decodeProtocolParameters
                pure (OperationAnswer session parameters Nothing)
        , exchangeTip = \_ ->
            answering AnswerTip $ do
                row <- single' transport tipRequest >>= liftEither . decodeTip
                pure
                    ( OperationAnswer
                        session
                        TipValue
                            { tipSlot = tipRowSlot row
                            , tipBlockHash = BlockHash (tipRowHash row)
                            , tipHeight = tipRowHeight row
                            , tipBlockTime = tipRowTime row
                            }
                        ()
                    )
        , exchangeNetworkTime = \_ -> case configNetworkTime config of
            Nothing -> notCovered OperationNetworkTime
            Just pinned ->
                answering AnswerNetworkTime $ do
                    genesis <- single' transport genesisRequest
                    maybe
                        (pure ())
                        (throwE . Unavailable)
                        (genesisFault (pinnedNetwork pinned) (pinnedTime pinned) genesis)
                    pure (OperationAnswer session (pinnedTime pinned) Nothing)
        , exchangeServedNetwork = \_ ->
            answering AnswerServedNetwork $ do
                magic <-
                    single' transport genesisRequest
                        >>= liftEither . decodeNetworkMagic
                pure (OperationAnswer session (Network magic) ())
        , exchangeScriptRegistered = \(ScriptRegisteredRequest (ScriptHash script)) ->
            answering AnswerScriptRegistered $ do
                registered <- scriptRegistered transport config script
                pure (OperationAnswer session registered ())
        , exchangeMintRecord = \(MintRecordRequest asset) ->
            answering AnswerMintRecord $ do
                record <- mintRecord transport asset
                pure (OperationAnswer session record ())
        , exchangeHistory = \(HistoryRequest asset from through) ->
            answering AnswerHistory $ do
                blocks <- assetHistory transport config asset from through
                pure (OperationAnswer session blocks ())
        , exchangeInclusion = \(InclusionRequest ids) ->
            answering AnswerInclusion $ do
                results <- inclusion transport config ids
                pure (OperationAnswer session results ())
        , exchangeTransactions = \(TransactionsRequest ids) ->
            answering AnswerTransactions $ do
                material <- transactions transport config ids
                pure (OperationAnswer session material ())
        , exchangeLineage = \(LineageRequest input frontier) ->
            answering AnswerLineage $ do
                material <- lineage transport config input frontier
                pure (OperationAnswer session material ())
        , exchangeRelease = pure ()
        }
  where
    notCovered operation = pure (Left (RefuseNotCovered (NotCoveredRefusal operation)))

{- | Run a read. The answer is accepted only if it satisfies the format: it
is encoded and decoded through the codec of the format, so that a value the
format does not admit (a hash of the wrong size, say) is refused as
unavailable instead of being returned. Every failure of the transport or
of decoding, an exception included, is the unavailable refusal with its
reason; only an asynchronous exception escapes.
-}
answering :: (a -> Answer) -> Step a -> IO (Either Refusal a)
answering wrap step = do
    result <- try (runExceptT (step >>= satisfying wrap))
    case result of
        Right (Right answer) -> pure (Right answer)
        Right (Left failure) -> pure (Left (refusal failure))
        Left e
            | Just (SomeAsyncException _) <- fromException e -> throwIO e
            | otherwise ->
                pure
                    ( Left
                        ( refusal
                            ( Unavailable
                                ( "Koios read failed: "
                                    <> T.pack (displayException (e :: SomeException))
                                )
                            )
                        )
                    )

satisfying :: (a -> Answer) -> a -> Step a
satisfying wrap value = case decode answerCodec (encode answerCodec (wrap value)) of
    Right received
        | receivedValue received == wrap value -> pure value
    Right _ -> throwE (Unavailable "the answer is not the one it encodes")
    Left e ->
        throwE
            ( Unavailable
                ("the answer does not satisfy the format: " <> T.pack (show e))
            )

-- ---------------------------------------------------------------------
-- Outputs

-- | The outputs a query names, as references, each once.
evaluate :: Transport -> Config -> OutputQuery -> Step (Set TxInput)
evaluate transport config = go
  where
    listing request =
        unspent
            <$> ( pagedRows transport config outputOrder request
                    >>= liftEither . decodeUtxoRows
                )
    go = \case
        QueryAddress (Address bytes) -> do
            text <-
                maybe
                    (throwE (NotCovered OperationOutputs))
                    pure
                    (renderAddress bytes)
            listing (addressUtxosRequest text)
        QueryAsset (Asset (PolicyId policy) (AssetName name)) ->
            listing (assetUtxosRequest [(policy, name)])
        QueryPolicy (PolicyId policy) -> do
            names <-
                pagedRows
                    transport
                    config
                    "asset_name.asc"
                    (policyAssetListRequest policy)
                    >>= liftEither . decodeAssetNames
            found <-
                traverse
                    (\batch -> listing (assetUtxosRequest [(policy, name) | name <- batch]))
                    (batches (configPageSize config) names)
            pure (Set.unions found)
        QueryInput (TxInput (TxId txid) index) -> do
            rows <-
                single' transport (utxoInfoRequest [(txid, index)])
                    >>= liftEither . decodeUtxoRows . listOf
            pure (Set.filter (== TxInput (TxId txid) index) (unspent rows))
        QueryReferenceScript (ScriptHash scriptHash) ->
            listing (referenceScriptUtxosRequest [scriptHash])
        QueryAnyOf queries -> Set.unions <$> traverse go (NE.toList queries)
        QueryAllOf (first :| rest) ->
            foldr Set.intersection <$> go first <*> traverse go rest
    unspent rows =
        Set.fromList
            [ TxInput (TxId (utxoTx row)) (utxoIndex row)
            | row <- rows
            , not (utxoSpent row)
            ]

listOf :: Value -> [Value]
listOf = \case
    Array v -> V.toList v
    other -> [other]

-- ---------------------------------------------------------------------
-- Transactions and inclusion

transactions
    :: Transport -> Config -> NonEmpty TxId -> Step (NonEmpty TxMaterial)
transactions transport config ids = do
    rows <-
        fetchTransactions
            transport
            config
            (nub [txid | TxId txid <- NE.toList ids])
    forM ids $ \(TxId txid) -> case Map.lookup txid rows of
        Nothing -> throwE (NotCovered OperationTransactions)
        Just (_, parts) -> pure (txMaterial parts)

{- | The first link of a lineage: the transaction that created the output,
unless the consumer already holds it. The output must be one of its own.
-}
lineage
    :: Transport -> Config -> TxInput -> [TxId] -> Step [TxMaterial]
lineage transport config input@(TxInput creator@(TxId txid) _) frontier
    | creator `elem` frontier = pure []
    | otherwise = do
        rows <- fetchTransactions transport config [txid]
        case Map.lookup txid rows of
            Nothing -> throwE (NotCovered OperationLineage)
            Just (_, parts) -> do
                _ <- outputEntry rows input
                pure [txMaterial parts]

inclusion
    :: Transport
    -> Config
    -> NonEmpty TxId
    -> Step (NonEmpty InclusionResult)
inclusion transport config ids = do
    let asked = nub [txid | TxId txid <- NE.toList ids]
    statuses <-
        single' transport (txStatusRequest asked)
            >>= liftEither . decodeStatusRows
    let confirmations =
            Map.fromList
                [ (statusTx row, n)
                | row <- statuses
                , Just n <- [statusConfirmations row]
                ]
    blocks <-
        fetchTransactions
            transport
            config
            (filter (`Map.member` confirmations) asked)
    forM ids $ \(TxId txid) -> case Map.lookup txid confirmations of
        Nothing -> pure NotFound
        Just n -> case Map.lookup txid blocks of
            Nothing ->
                throwE
                    ( Unavailable
                        "Koios counts confirmations of a transaction it does not return"
                    )
            Just (row, _) ->
                pure
                    (Included (ChainPoint (cborSlot row) (BlockHash (cborBlock row))) n)

-- ---------------------------------------------------------------------
-- Script registration and mint records

{- | Whether the stake credential of a script is registered on the network
of the session: the status of its reward account, which Koios does not list
when the address was never seen.
-}
scriptRegistered
    :: Transport -> Config -> ByteString -> Step Bool
scriptRegistered transport config script = do
    let Network magic = configNetwork config
        header = 0xf0 + (if magic == mainnetMagic then 1 else 0)
    address <-
        maybe
            (throwE (Unavailable "the stake credential has no address"))
            pure
            (renderAddress (BS.cons header script))
    rows <-
        single' transport (accountInfoRequest address)
            >>= liftEither . decodeAccountRows
    case rows of
        [] -> pure False
        [AccountRow named status]
            | named /= address ->
                throwE
                    (Unavailable ("Koios answered for the stake address " <> named))
            | status == "registered" -> pure True
            | status == "not registered" -> pure False
            | otherwise ->
                throwE (Unavailable ("Koios gives the account the status " <> status))
        _ ->
            throwE
                (Unavailable "Koios answered several accounts for one stake address")
  where
    mainnetMagic = 764824073

{- | The mint record of an asset: the latest minting transaction and the
current supply from @asset_info@, and the outputs that transaction spent
from @tx_info@. An asset Koios has no row for has no record.
-}
mintRecord :: Transport -> Asset -> Step (Maybe MintRecord)
mintRecord transport (Asset (PolicyId policy) (AssetName name)) = do
    rows <-
        single' transport (assetInfoRequest policy name)
            >>= liftEither . decodeAssetRows
    case rows of
        [] -> pure Nothing
        [AssetRow{assetRowPolicy, assetRowName, assetMintingTx, assetSupply}]
            | assetRowPolicy /= policy || assetRowName /= name ->
                throwE (Unavailable "Koios answered for another asset")
            | assetSupply < 0 || assetSupply > toInteger (maxBound :: Word64) ->
                throwE (Unavailable "the supply is not a 64-bit natural number")
            | otherwise -> do
                infos <-
                    single' transport (txInfoRequest [assetMintingTx])
                        >>= liftEither . decodeTxInfoRows
                case [row | row <- infos, infoTx row == assetMintingTx] of
                    [TxInfoRow{infoInputs}] ->
                        pure
                            ( Just
                                MintRecord
                                    { mintTx = TxId assetMintingTx
                                    , mintSpent =
                                        [TxInput (TxId t) index | (t, index) <- infoInputs]
                                    , mintSupply = fromInteger assetSupply
                                    }
                            )
                    _ ->
                        throwE
                            ( Unavailable
                                "Koios did not answer the minting transaction once"
                            )
        _ -> throwE (Unavailable "Koios answered several rows for one asset")
