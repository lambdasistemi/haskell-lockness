{- |
Module      : Lockness.Koios.Provider
Description : The Lockness objects, answered from Koios
Copyright   : (c) lambdasistemi, 2026
License     : Apache-2.0

The provider of the Koios backend: layer zero. It holds no named point, so
every answer is read at the tip and says so, and a read at a named point is
refused @unavailable-point@ without a request to Koios. No answer carries
a witness and no lineage is walked. Koios cannot serve a consistent
snapshot, so separate reads may see different tips.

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
import Lockness.Seam.Provider (Provider (..))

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
    Nothing -> pure (Right (provider transport config))

-- | What Koios declares: no named points, no evidence, no lineage walk.
layerZero :: CapabilityProfile
layerZero =
    CapabilityProfile
        { profileBindsPoints = False
        , profileEvidence = []
        , profileWalksLineage = False
        }

{- | A request is served only for the network of the configuration. A state
read at a named point is refused @unavailable-point@ without asking Koios:
Koios holds no named point. The point of every state answer is the tip.
-}
guarded
    :: Config
    -> Network
    -> Maybe ReadAt
    -> IO (Either Refusal a)
    -> IO (Either Refusal a)
guarded config asked at run
    | asked /= configNetwork config =
        pure
            ( Left
                ( RefuseWrongNetwork
                    WrongNetworkRefusal
                        { wrongAsked = asked
                        , wrongServed = configNetwork config
                        }
                )
            )
    | Just (AtPoint point) <- at =
        pure
            ( Left
                ( RefuseUnavailablePoint
                    UnavailablePointRefusal
                        { unavailableNetwork = asked
                        , unavailablePoint = point
                        }
                )
            )
    | otherwise = run

provider :: Transport -> Config -> Provider
provider transport config =
    Provider
        { providerOutputs = \(OutputsRequest network at query) ->
            guarded config network (Just at) $
                answering AnswerOutputs $ do
                    inputs <- evaluate transport config query
                    entries <- outputEntries transport config inputs
                    pure (atTip entries Nothing)
        , providerProtocolParameters = \(ProtocolParametersRequest network at) ->
            guarded config network (Just at) $
                answering AnswerProtocolParameters $ do
                    parameters <-
                        single' transport cliProtocolParamsRequest
                            >>= liftEither . decodeProtocolParameters
                    pure (atTip parameters Nothing)
        , providerNetworkTime = \(NetworkTimeRequest network at) ->
            guarded config network (Just at) $ case configNetworkTime config of
                Nothing -> notCovered OperationNetworkTime
                Just pinned ->
                    answering AnswerNetworkTime $ do
                        genesis <- single' transport genesisRequest
                        maybe
                            (pure ())
                            (throwE . Unavailable)
                            (genesisFault (pinnedNetwork pinned) (pinnedTime pinned) genesis)
                        pure (atTip (pinnedTime pinned) Nothing)
        , providerScriptRegistered =
            \(ScriptRegisteredRequest network at (ScriptHash script)) ->
                guarded config network (Just at) $
                    answering AnswerScriptRegistered $ do
                        registered <- scriptRegistered transport config script
                        pure (atTip registered ())
        , providerMintRecord = \(MintRecordRequest network at asset) ->
            guarded config network (Just at) $
                answering AnswerMintRecord $ do
                    record <- mintRecord transport asset
                    pure (atTip record ())
        , providerHistory = \(HistoryRequest network at _ _ _) ->
            guarded config network (Just at) (notCovered OperationHistory)
        , providerInclusion = \(InclusionRequest network at ids) ->
            guarded config network (Just at) $
                answering AnswerInclusion $ do
                    results <- inclusion transport config ids
                    pure (atTip results ())
        , providerTransactions = \(TransactionsRequest network ids) ->
            guarded config network Nothing $
                answering AnswerTransactions $ do
                    material <- transactions transport config ids
                    pure (atTip material ())
        , providerLineage = \(LineageRequest network input frontier) ->
            guarded config network Nothing $
                answering AnswerLineage $ do
                    result <- lineage transport config input frontier
                    pure (atTip result ())
        , providerTip = \(TipRequest network) ->
            guarded config network Nothing $
                answering AnswerTip $ do
                    row <- single' transport tipRequest >>= liftEither . decodeTip
                    pure
                        ( atTip
                            TipValue
                                { tipSlot = tipRowSlot row
                                , tipBlockHash = BlockHash (tipRowHash row)
                                , tipHeight = tipRowHeight row
                                , tipBlockTime = tipRowTime row
                                }
                            ()
                        )
        , providerServedNetwork = \(ServedNetworkRequest network) ->
            guarded config network Nothing $ do
                read' <-
                    answering AnswerServedNetwork $ do
                        magic <-
                            single' transport genesisRequest
                                >>= liftEither . decodeNetworkMagic
                        pure (atTip (Network magic) ())
                pure (read' >>= servesTheConfiguredNetwork)
        , providerProfile = \(ProfileRequest network) ->
            guarded config network Nothing $
                pure (Right (atTip layerZero ()))
        , providerPoints = \(PointsRequest network) ->
            guarded config network Nothing $
                pure (Right (atTip [] ()))
        }
  where
    atTip value witness =
        OperationAnswer
            { answerNetwork = configNetwork config
            , answerAt = AtTip
            , answerValue = value
            , answerWitness = witness
            }
    notCovered operation =
        pure (Left (RefuseNotCovered (NotCoveredRefusal operation)))
    -- the service says it serves another network than the configured one:
    -- the answer would contradict its own network, so it is the refusal
    servesTheConfiguredNetwork answer
        | answerValue answer == answerNetwork answer = Right answer
        | otherwise =
            Left
                ( RefuseWrongNetwork
                    WrongNetworkRefusal
                        { wrongAsked = answerNetwork answer
                        , wrongServed = answerValue answer
                        }
                )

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
    :: Transport
    -> Config
    -> NonEmpty TxId
    -> Step (NonEmpty TransactionResult)
transactions transport config ids = do
    rows <-
        fetchTransactions
            transport
            config
            (nub [txid | TxId txid <- NE.toList ids])
    forM ids $ \(TxId txid) -> case Map.lookup txid rows of
        Nothing -> pure TransactionNotFound
        Just (_, parts) -> pure (TransactionFound (txMaterial parts))

{- | The first link of a lineage: the transaction that created the output,
unless the consumer already holds it. The output must be one of its own.
-}
lineage
    :: Transport -> Config -> TxInput -> [TxId] -> Step LineageResult
lineage transport config input@(TxInput creator@(TxId txid) _) frontier
    | creator `elem` frontier = pure (LineageWalk [])
    | otherwise = do
        rows <- fetchTransactions transport config [txid]
        case Map.lookup txid rows of
            Nothing -> pure LineageNotFound
            Just (_, parts) -> do
                _ <- outputEntry rows input
                pure (LineageWalk [txMaterial parts])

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
of the network of the provider: the status of its reward account, which Koios does not list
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
