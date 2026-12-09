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
    , defaultConfig
    , koiosProviderVia
    ) where

import Control.Monad (forM)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Except (ExceptT, runExceptT, throwE)
import Data.Aeson (Value (..))
import Data.ByteString (ByteString)
import Data.IORef (atomicModifyIORef', newIORef)
import Data.List (nub)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Vector qualified as V
import Lockness.Koios.Address (renderAddress)
import Lockness.Koios.Cbor
    ( Parts (..)
    , bodyOutputs
    , splitTransaction
    )
import Lockness.Koios.Client (paged, single)
import Lockness.Koios.Transport (HttpRequest, Transport)
import Lockness.Koios.Wire
import Lockness.Seam.Objects
import Lockness.Seam.Provider (Exchange (..), Provider (..))

-- | Where the service is, which network it serves and how it is paged.
data Config = Config
    { configNetwork :: Network
    , configBaseUrl :: Text
    , configPageSize :: Int
    -- ^ rows asked for per page
    , configPageCeiling :: Int
    -- ^ most pages one query reads
    }
    deriving stock (Eq, Show)

-- | Pages of 1000 rows, Koios's maximum, and at most 100 pages.
defaultConfig :: Network -> Text -> Config
defaultConfig network url =
    Config
        { configNetwork = network
        , configBaseUrl = url
        , configPageSize = 1000
        , configPageCeiling = 100
        }

-- | Why a read stopped.
data Failure
    = Unavailable Text
    | NotCovered OperationName

type Step = ExceptT Failure IO

refusal :: Failure -> Refusal
refusal = \case
    Unavailable reason ->
        RefuseUnavailable (UnavailableRefusal reason)
    NotCovered operation ->
        RefuseNotCovered (NotCoveredRefusal operation)

-- | The provider over a given transport.
koiosProviderVia :: Transport -> Config -> IO Provider
koiosProviderVia transport config = do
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
            answering $ do
                inputs <- evaluate transport config query
                entries <- outputEntries transport config inputs
                pure (OperationAnswer session entries Nothing)
        , exchangeProtocolParameters = \_ ->
            notCovered OperationProtocolParameters
        , exchangeTip = \_ ->
            answering $ do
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
        , exchangeNetworkTime = \_ -> notCovered OperationNetworkTime
        , exchangeServedNetwork = \_ ->
            answering $ do
                magic <-
                    single' transport genesisRequest
                        >>= liftEither . decodeNetworkMagic
                pure (OperationAnswer session (Network magic) ())
        , exchangeScriptRegistered = \_ ->
            notCovered OperationScriptRegistered
        , exchangeMintRecord = \_ -> notCovered OperationMintRecord
        , exchangeHistory = \_ -> notCovered OperationHistory
        , exchangeInclusion = \(InclusionRequest ids) ->
            answering $ do
                results <- inclusion transport config ids
                pure (OperationAnswer session results ())
        , exchangeTransactions = \(TransactionsRequest ids) ->
            answering $ do
                material <- transactions transport config ids
                pure (OperationAnswer session material ())
        , exchangeLineage = \_ -> notCovered OperationLineage
        , exchangeRelease = pure ()
        }
  where
    notCovered operation = pure (Left (RefuseNotCovered (NotCoveredRefusal operation)))

answering :: Step a -> IO (Either Refusal a)
answering step = either (Left . refusal) Right <$> runExceptT step

liftEither :: Either Text a -> Step a
liftEither = either (throwE . Unavailable) pure

single' :: Transport -> HttpRequest -> Step Value
single' transport request =
    liftIO (single transport request) >>= liftEither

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
        QueryReferenceScript (ScriptHash hash) ->
            listing (referenceScriptUtxosRequest [hash])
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

batches :: Int -> [a] -> [[a]]
batches _ [] = []
batches n xs = let (here, rest) = splitAt n xs in here : batches n rest

-- | The outputs of references, each cut out of its creating transaction.
outputEntries
    :: Transport -> Config -> Set TxInput -> Step [OutputEntry]
outputEntries transport config inputs = do
    let references = Set.toAscList inputs
        creators = nub [txid | TxInput (TxId txid) _ <- references]
    rows <- fetchTransactions transport config creators
    forM references $ \input@(TxInput (TxId txid) index) -> do
        row <-
            maybe
                (throwE (Unavailable "Koios has no creating transaction"))
                pure
                (Map.lookup txid rows)
        outputs <-
            liftEither
                (splitTransaction (cborBytes row) >>= bodyOutputs . partBody)
        case drop (fromIntegral index) outputs of
            (bytes : _) ->
                pure OutputEntry{entryInput = input, entryOutput = Output bytes}
            [] ->
                throwE
                    (Unavailable "Koios names an output its transaction does not have")

-- | The transactions of the given ids, by id, fetched in batches.
fetchTransactions
    :: Transport
    -> Config
    -> [ByteString]
    -> Step (Map ByteString CborRow)
fetchTransactions transport config ids = do
    found <-
        forM (batches (configPageSize config) ids) $ \batch ->
            single' transport (txCborRequest batch)
                >>= liftEither . decodeCborRows
    pure (Map.fromList [(cborTx row, row) | row <- concat found])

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
        Just row -> do
            parts <- liftEither (splitTransaction (cborBytes row))
            pure
                TxMaterial
                    { txBody = TransactionBody (partBody parts)
                    , txWitnesses = WitnessSet (partWitnesses parts)
                    , txAuxiliary = AuxiliaryData <$> partAuxiliary parts
                    , txValid = partValid parts
                    }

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
            Just row ->
                pure
                    (Included (ChainPoint (cborSlot row) (BlockHash (cborBlock row))) n)
