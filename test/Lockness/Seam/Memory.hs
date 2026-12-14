{-# LANGUAGE DataKinds #-}

{- |
Module      : Lockness.Seam.Memory
Description : An in-memory provider built from plain functions, counting what it receives
Copyright   : (c) lambdasistemi, 2026
License     : Apache-2.0

The providers of the tests of the typed interface. A provider here is a
declaration (the capability profile it answers the profile query with), a
function from every request to an answer or a refusal, and a record of every
request it receives. Nothing is read from the example corpus: the objects
are built here, so that the reading code is tested against a provider that
is a value made of functions, as a ledger provider's would be.

'serving' is a provider that behaves as the format asks: it answers a state
read with the network and the point it was asked at, refuses a named point
it does not hold, and answers an archive read without a point. A test makes
it misbehave by changing one answer.
-}
module Lockness.Seam.Memory
    ( -- * Objects
      Fixtures (..)
    , fixtures
    , operations
    , operationOf
    , answerOf
    , materialOf

      -- * A provider
    , Script (..)
    , serving
    , Memory (..)
    , memory
    , requestsReceived
    , withAnswer
    , forgetEvidence
    , ask
    , askAtTip
    , requestFor

      -- * Declarations
    , bindingProfile
    , layerZeroProfile
    , profileOfKinds
    ) where

import Crypto.Hash (Blake2b_256, Digest, hash)
import Data.ByteArray qualified as BA
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE
import Lockness.Seam.Capability
    ( Evidence
    , Profile (..)
    , evidencePayload
    )
import Lockness.Seam.Objects
import Lockness.Seam.Provider (Provider (..))
import Lockness.Seam.Reader

-- | The objects the tests start from.
data Fixtures = Fixtures
    { fixtureNetwork :: Network
    -- ^ the network every fixture is for
    , fixturePoint :: ChainPoint
    -- ^ a point the provider holds
    , fixtureOtherPoint :: ChainPoint
    -- ^ another point the provider holds
    , fixtureSameSlot :: ChainPoint
    -- ^ another block of the slot of 'fixturePoint'
    , fixtureOtherSlot :: ChainPoint
    -- ^ a point the provider does not hold
    , fixtureTransactions :: NonEmpty (TxId, TxMaterial)
    -- ^ three transactions, each body hashing to the id beside it
    , fixtureEntries :: [OutputEntry]
    -- ^ two outputs of the first transaction
    , fixtureEvidence :: NonEmpty TreeEvidence
    -- ^ two tree evidence objects of distinguishable kinds
    , fixtureHeld :: [HeldPoint]
    -- ^ two held points with distinguishable values
    }

blockHash :: Char -> BlockHash
blockHash c = BlockHash (BC.replicate 32 c)

materialOf :: ByteString -> (TxId, TxMaterial)
materialOf body =
    ( TxId (BA.convert (hash body :: Digest Blake2b_256))
    , TxMaterial
        { txBody = TransactionBody body
        , txWitnesses = WitnessSet (body <> "-witnesses")
        , txAuxiliary = Nothing
        , txValid = True
        }
    )

-- | The objects the tests start from.
fixtures :: Fixtures
fixtures =
    Fixtures
        { fixtureNetwork = Network 1
        , fixturePoint = ChainPoint 1000 (blockHash 'a')
        , fixtureOtherPoint = ChainPoint 980 (blockHash 'b')
        , fixtureSameSlot = ChainPoint 1000 (blockHash 'c')
        , fixtureOtherSlot = ChainPoint 1001 (blockHash 'd')
        , fixtureTransactions = transactions'
        , fixtureEntries =
            [ OutputEntry (TxInput first 0) (Output "output-0")
            , OutputEntry (TxInput first 1) (Output "output-1")
            ]
        , fixtureEvidence =
            TreeEvidence
                TreeAddressMembership
                (BS.replicate 32 1)
                (Proof "proof-membership")
                :| [ TreeEvidence
                        TreeAddressCompleteness
                        (BS.replicate 32 2)
                        (Proof "proof-completeness")
                   ]
        , fixtureHeld =
            [ HeldPoint
                (ChainPoint 1000 (blockHash 'a'))
                7
                (NextMove 1 20)
            , HeldPoint
                (ChainPoint 980 (blockHash 'b'))
                431
                (NextMove 12 240)
            ]
        }
  where
    transactions' =
        materialOf "transaction-body-1"
            :| [materialOf "transaction-body-2", materialOf "transaction-body-3"]
    (first, _) = NE.head transactions'

-- | The operations, in the order of the format.
operations :: [OperationName]
operations = [minBound .. maxBound]

-- | The operation a request is the input of.
operationOf :: Request -> OperationName
operationOf = \case
    RequestOutputs _ -> OperationOutputs
    RequestProtocolParameters _ -> OperationProtocolParameters
    RequestTip _ -> OperationTip
    RequestNetworkTime _ -> OperationNetworkTime
    RequestServedNetwork _ -> OperationServedNetwork
    RequestScriptRegistered _ -> OperationScriptRegistered
    RequestMintRecord _ -> OperationMintRecord
    RequestHistory _ -> OperationHistory
    RequestInclusion _ -> OperationInclusion
    RequestTransactions _ -> OperationTransactions
    RequestLineage _ -> OperationLineage
    RequestProfile _ -> OperationProfile
    RequestPoints _ -> OperationPoints

-- | The operation an answer is the output of.
answerOf :: Answer -> OperationName
answerOf = \case
    AnswerOutputs _ -> OperationOutputs
    AnswerProtocolParameters _ -> OperationProtocolParameters
    AnswerTip _ -> OperationTip
    AnswerNetworkTime _ -> OperationNetworkTime
    AnswerServedNetwork _ -> OperationServedNetwork
    AnswerScriptRegistered _ -> OperationScriptRegistered
    AnswerMintRecord _ -> OperationMintRecord
    AnswerHistory _ -> OperationHistory
    AnswerInclusion _ -> OperationInclusion
    AnswerTransactions _ -> OperationTransactions
    AnswerLineage _ -> OperationLineage
    AnswerProfile _ -> OperationProfile
    AnswerPoints _ -> OperationPoints

-- | A profile that reads at named points and declares the given kinds.
profileOfKinds :: [EvidenceKind] -> CapabilityProfile
profileOfKinds kinds =
    CapabilityProfile
        { profileBindsPoints = True
        , profileEvidence = kinds
        , profileWalksLineage = True
        }

-- | A profile that reads at named points and declares every kind.
bindingProfile :: CapabilityProfile
bindingProfile = profileOfKinds [minBound .. maxBound]

-- | The profile of a provider that reads at no named point.
layerZeroProfile :: CapabilityProfile
layerZeroProfile =
    CapabilityProfile
        { profileBindsPoints = False
        , profileEvidence = []
        , profileWalksLineage = False
        }

-- | What a provider declares and how it answers.
data Script = Script
    { scriptProfile :: CapabilityProfile
    -- ^ what the profile query answers
    , scriptRefuseProfile :: Maybe Refusal
    -- ^ refuse the profile query with this
    , scriptRespond :: Request -> Either Refusal Answer
    -- ^ the answer to every other request
    }

{- | A provider that holds 'fixturePoint' and 'fixtureOtherPoint' (none, when
its profile reads at no named point) and behaves as the format asks. A
read at the tip is answered at the point the provider holds as its tip,
when it names points, and at the tip otherwise.
-}
serving :: CapabilityProfile -> Script
serving profile =
    Script
        profile
        Nothing
        (\request -> respond (networkOf request) request)
  where
    Fixtures
        { fixturePoint = tipPoint
        , fixtureOtherPoint = otherPoint
        , fixtureTransactions = txs
        , fixtureEntries = entries
        , fixtureEvidence = evidence
        , fixtureHeld = held
        } = fixtures
    binds = profileBindsPoints profile
    served = [tipPoint, otherPoint]
    boundTo network asked = case asked of
        AtTip -> Right (if binds then AtPoint tipPoint else AtTip)
        AtPoint point
            | binds && point `elem` served -> Right (AtPoint point)
            | otherwise ->
                Left
                    ( RefuseUnavailablePoint
                        UnavailablePointRefusal
                            { unavailableNetwork = network
                            , unavailablePoint = point
                            }
                    )
    state network asked value witness k = do
        at <- boundTo network asked
        pure (k (OperationAnswer network at value witness))
    stateW network asked value witness k = do
        at <- boundTo network asked
        pure (k (OperationAnswer network at value (witnessAt at witness)))
    witnessAt at witness = case at of
        AtPoint _ -> witness
        AtTip -> Nothing
    respond network = \case
        RequestOutputs r ->
            stateW
                network
                (outputsAt r)
                entries
                (if binds then Just evidence else Nothing)
                AnswerOutputs
        RequestProtocolParameters r ->
            stateW
                network
                (protocolParametersAt r)
                parameters
                Nothing
                AnswerProtocolParameters
        RequestNetworkTime r ->
            stateW network (networkTimeAt r) timing Nothing AnswerNetworkTime
        RequestScriptRegistered r ->
            state network (scriptRegisteredAt r) True () AnswerScriptRegistered
        RequestMintRecord r ->
            state network (mintRecordAt r) Nothing () AnswerMintRecord
        RequestHistory r -> state network (historyAt r) [] () AnswerHistory
        RequestInclusion r ->
            state
                network
                (inclusionAt r)
                (fmap (const NotFound) (inclusionTxIds r))
                ()
                AnswerInclusion
        RequestTransactions r ->
            state
                network
                AtTip
                ( fmap
                    ( \i ->
                        maybe
                            TransactionNotFound
                            TransactionFound
                            (lookup i (foldr (:) [] txs))
                    )
                    (transactionsTxIds r)
                )
                ()
                AnswerTransactions
        RequestLineage _ -> state network AtTip (LineageWalk []) () AnswerLineage
        RequestTip _ ->
            state
                network
                AtTip
                (TipValue (pointSlot tipPoint) (pointBlockHash tipPoint) 50 1000)
                ()
                AnswerTip
        RequestServedNetwork _ -> state network AtTip network () AnswerServedNetwork
        RequestProfile _ -> state network AtTip profile () AnswerProfile
        RequestPoints _ ->
            state network AtTip (if binds then held else []) () AnswerPoints

-- | The network a request names.
networkOf :: Request -> Network
networkOf = \case
    RequestOutputs r -> outputsNetwork r
    RequestProtocolParameters r -> protocolParametersNetwork r
    RequestTip r -> tipRequestNetwork r
    RequestNetworkTime r -> networkTimeNetwork r
    RequestServedNetwork r -> servedNetworkNetwork r
    RequestScriptRegistered r -> scriptRegisteredNetwork r
    RequestMintRecord r -> mintRecordNetwork r
    RequestHistory r -> historyNetwork r
    RequestInclusion r -> inclusionNetwork r
    RequestTransactions r -> transactionsNetwork r
    RequestLineage r -> lineageNetwork r
    RequestProfile r -> profileRequestNetwork r
    RequestPoints r -> pointsRequestNetwork r

-- | A request of an operation, for the network of the fixtures, at the tip.
requestFor :: OperationName -> Request
requestFor = \case
    OperationOutputs ->
        RequestOutputs
            (OutputsRequest network AtTip (QueryAddress (Address "address")))
    OperationProtocolParameters ->
        RequestProtocolParameters (ProtocolParametersRequest network AtTip)
    OperationTip -> RequestTip (TipRequest network)
    OperationNetworkTime -> RequestNetworkTime (NetworkTimeRequest network AtTip)
    OperationServedNetwork -> RequestServedNetwork (ServedNetworkRequest network)
    OperationScriptRegistered ->
        RequestScriptRegistered
            (ScriptRegisteredRequest network AtTip (ScriptHash (BS.replicate 28 3)))
    OperationMintRecord ->
        RequestMintRecord
            ( MintRecordRequest
                network
                AtTip
                (Asset (PolicyId (BS.replicate 28 4)) (AssetName "token"))
            )
    OperationHistory ->
        RequestHistory
            ( HistoryRequest
                network
                AtTip
                (Asset (PolicyId (BS.replicate 28 4)) (AssetName "token"))
                Nothing
                Nothing
            )
    OperationInclusion ->
        RequestInclusion
            ( InclusionRequest
                network
                AtTip
                (fmap fst (fixtureTransactions fixtures))
            )
    OperationTransactions ->
        RequestTransactions
            (TransactionsRequest network (fmap fst (fixtureTransactions fixtures)))
    OperationLineage ->
        RequestLineage
            ( LineageRequest
                network
                (TxInput (fst (NE.head (fixtureTransactions fixtures))) 0)
                []
            )
    OperationProfile -> RequestProfile (ProfileRequest network)
    OperationPoints -> RequestPoints (PointsRequest network)
  where
    network = fixtureNetwork fixtures

-- | Protocol parameters: values chosen to be distinguishable, not to be those of a network.
parameters :: ProtocolParameters
parameters =
    ProtocolParameters
        { ppMinFeeA = 44
        , ppMinFeeB = 155381
        , ppMaxBlockBodySize = 90112
        , ppMaxTxSize = 16384
        , ppMaxBlockHeaderSize = 1100
        , ppKeyDeposit = 2000000
        , ppPoolDeposit = 500000000
        , ppMaxEpoch = 18
        , ppNOpt = 500
        , ppPoolPledgeInfluence = Ratio 3 10
        , ppExpansionRate = Ratio 3 1000
        , ppTreasuryGrowthRate = Ratio 1 5
        , ppMinPoolCost = 170000000
        , ppCoinsPerUtxoByte = 4310
        , ppCostModels = CostModels [1, 2] [3] [-4, 5]
        , ppExecutionPrices =
            ExecutionPrices (Ratio 577 10000) (Ratio 721 10000000)
        , ppMaxTxExUnits = ExUnits 14000000 10000000000
        , ppMaxBlockExUnits = ExUnits 62000000 20000000000
        , ppMaxValueSize = 5000
        , ppCollateralPercentage = 150
        , ppMaxCollateralInputs = 3
        , ppPoolVotingThresholds = PoolVotingThresholds r r r r r
        , ppDrepVotingThresholds = DrepVotingThresholds r r r r r r r r r r
        , ppMinCommitteeSize = 7
        , ppCommitteeTermLimit = 146
        , ppGovActionValidityPeriod = 6
        , ppGovActionDeposit = 100000000000
        , ppDrepDeposit = 500000000
        , ppDrepInactivityPeriod = 20
        , ppMinFeeRefScriptCostPerByte = Ratio 15 1
        , ppProtocolVersion = ProtocolVersion 10 0
        }
  where
    r = Ratio 2 3

timing :: NetworkTime
timing =
    NetworkTime
        0
        (EraSummary (EraBound 0 0 0) Nothing 432000 1000 129600 :| [])

-- | Change the answer a script gives to the requests of an operation.
withAnswer :: OperationName -> (Answer -> Answer) -> Script -> Script
withAnswer operation change script =
    script
        { scriptRespond = \request ->
            let answered = scriptRespond script request
            in  if operationOf request == operation
                    then change <$> answered
                    else answered
        }

-- | A provider that records what it receives.
data Memory = Memory
    { memoryProvider :: Provider
    , memoryReceived :: IORef [Request]
    }

-- | The requests a provider received, in order.
requestsReceived :: Memory -> IO [Request]
requestsReceived = fmap reverse . readIORef . memoryReceived

-- | A provider made of plain functions that serves a script and records what it receives.
memory :: Script -> IO Memory
memory script = do
    received <- newIORef []
    let serve
            :: (request -> Request)
            -> (Answer -> Maybe answer)
            -> request
            -> IO (Either Refusal answer)
        serve wrap select request = do
            atomicModifyIORef' received (\xs -> (wrap request : xs, ()))
            pure $ case scriptRespond script (wrap request) of
                Left refusal -> Left refusal
                Right answer -> maybe (Left mismatch) Right (select answer)
        mismatch =
            RefuseUnavailable
                UnavailableRefusal{unavailableReason = "another operation"}
        provider =
            Provider
                { providerOutputs = serve RequestOutputs $ \case
                    AnswerOutputs a -> Just a
                    _ -> Nothing
                , providerProtocolParameters = serve RequestProtocolParameters $ \case
                    AnswerProtocolParameters a -> Just a
                    _ -> Nothing
                , providerNetworkTime = serve RequestNetworkTime $ \case
                    AnswerNetworkTime a -> Just a
                    _ -> Nothing
                , providerScriptRegistered = serve RequestScriptRegistered $ \case
                    AnswerScriptRegistered a -> Just a
                    _ -> Nothing
                , providerMintRecord = serve RequestMintRecord $ \case
                    AnswerMintRecord a -> Just a
                    _ -> Nothing
                , providerHistory = serve RequestHistory $ \case
                    AnswerHistory a -> Just a
                    _ -> Nothing
                , providerInclusion = serve RequestInclusion $ \case
                    AnswerInclusion a -> Just a
                    _ -> Nothing
                , providerTransactions = serve RequestTransactions $ \case
                    AnswerTransactions a -> Just a
                    _ -> Nothing
                , providerLineage = serve RequestLineage $ \case
                    AnswerLineage a -> Just a
                    _ -> Nothing
                , providerTip = serve RequestTip $ \case
                    AnswerTip a -> Just a
                    _ -> Nothing
                , providerServedNetwork = serve RequestServedNetwork $ \case
                    AnswerServedNetwork a -> Just a
                    _ -> Nothing
                , providerProfile = \request -> do
                    atomicModifyIORef' received (\xs -> (RequestProfile request : xs, ()))
                    pure $ case scriptRefuseProfile script of
                        Just refusal -> Left refusal
                        Nothing -> case scriptRespond script (RequestProfile request) of
                            Right (AnswerProfile answer) -> Right answer{answerValue = scriptProfile script}
                            Right _ -> Left mismatch
                            Left refusal -> Left refusal
                , providerPoints = serve RequestPoints $ \case
                    AnswerPoints a -> Just a
                    _ -> Nothing
                }
    pure Memory{memoryProvider = provider, memoryReceived = received}

-- | The witness of an answer as the provider served it.
forgetEvidence
    :: OperationAnswer value (Maybe (NonEmpty (Evidence p e)))
    -> OperationAnswer value (Maybe (NonEmpty e))
forgetEvidence answer =
    answer
        { answerWitness = fmap (fmap evidencePayload) (answerWitness answer)
        }

{- | Make a request of any operation to a reader that reads at named points,
at the point the request names, and give the answer back as the provider
served it.
-}
ask
    :: Reader ('Profile 'True ks)
    -> Request
    -> IO (Either ReadRefusal Answer)
ask = askWith $ \case
    AtTip -> atTip
    AtPoint point -> atPoint point

{- | The same for a reader of any profile: every state read stands at the
tip, whatever the request names.
-}
askAtTip :: Reader p -> Request -> IO (Either ReadRefusal Answer)
askAtTip = askWith (const atTip)

askWith
    :: (ReadAt -> At p)
    -> Reader p
    -> Request
    -> IO (Either ReadRefusal Answer)
askWith at reader = \case
    RequestOutputs q ->
        fmap (AnswerOutputs . forgetEvidence)
            <$> outputs reader (at (outputsAt q)) (outputsQuery q)
    RequestProtocolParameters q ->
        fmap (AnswerProtocolParameters . forgetEvidence)
            <$> protocolParameters reader (at (protocolParametersAt q))
    RequestTip _ -> fmap AnswerTip <$> tip reader
    RequestNetworkTime q ->
        fmap (AnswerNetworkTime . forgetEvidence)
            <$> networkTime reader (at (networkTimeAt q))
    RequestServedNetwork _ -> fmap AnswerServedNetwork <$> servedNetwork reader
    RequestScriptRegistered q ->
        fmap AnswerScriptRegistered
            <$> scriptRegistered
                reader
                (at (scriptRegisteredAt q))
                (scriptRegisteredScript q)
    RequestMintRecord q ->
        fmap AnswerMintRecord
            <$> mintRecord reader (at (mintRecordAt q)) (mintRecordAsset q)
    RequestHistory q ->
        fmap AnswerHistory
            <$> history
                reader
                (at (historyAt q))
                (historyAsset q)
                (historyFromHeight q)
                (historyThroughHeight q)
    RequestInclusion q ->
        fmap AnswerInclusion
            <$> inclusion reader (at (inclusionAt q)) (inclusionTxIds q)
    RequestTransactions q ->
        fmap AnswerTransactions <$> transactions reader (transactionsTxIds q)
    RequestLineage q ->
        fmap AnswerLineage
            <$> lineage reader (lineageFrom q) (lineageFrontier q)
    RequestProfile _ ->
        pure
            ( Left
                (Refused (unavailable "the profile is asked once, by withProvider"))
            )
    RequestPoints _ -> fmap AnswerPoints <$> points reader
  where
    unavailable reason =
        RefuseUnavailable UnavailableRefusal{unavailableReason = reason}
