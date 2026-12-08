{- |
Module      : Lockness.Seam.Objects
Description : The objects of the Lockness seam data format, version one
Copyright   : (c) lambdasistemi, 2026
License     : Apache-2.0

One type for every rule family of the Lockness seam data format
(@contracts/seam/v1/seam.cddl@ of Lockness): the shared values, the
session with its binding and capability profile, the evidence an answer
may carry, the input of every operation, the answer of every operation,
the protocol parameters and the provider refusals.

Bytes the format carries as the ledger encodes them (outputs, transaction
bodies, witness sets, auxiliary data and proofs) are newtypes over the
received 'ByteString'. They are never decoded into ledger values here and
never re-encoded.

The types describe the shapes of the format. Whether an answer is true is
the consumer's check; no type here classifies an answer.
-}
module Lockness.Seam.Objects
    ( -- * Shared values
      Network (..)
    , BlockHash (..)
    , TxId (..)
    , PolicyId (..)
    , ScriptHash (..)
    , AssetName (..)
    , Address (..)
    , Asset (..)
    , ChainPoint (..)
    , TxInput (..)
    , OutputEntry (..)

      -- * Ledger bytes kept as received
    , Output (..)
    , TransactionBody (..)
    , WitnessSet (..)
    , AuxiliaryData (..)
    , Proof (..)
    , TxMaterial (..)
    , HistoricalTx (..)

      -- * Session
    , Binding (..)
    , EvidenceKind (..)
    , CapabilityProfile (..)
    , AcquireAt (..)
    , Acquisition (..)
    , Session (..)

      -- * Evidence
    , TreeEvidenceKind (..)
    , TreeEvidence (..)
    , ProtocolParametersEvidence (..)
    , EraHistoryEvidence (..)

      -- * Requests
    , OutputQuery (..)
    , OutputsRequest (..)
    , ProtocolParametersRequest (..)
    , TipRequest (..)
    , NetworkTimeRequest (..)
    , ServedNetworkRequest (..)
    , ScriptRegisteredRequest (..)
    , MintRecordRequest (..)
    , HistoryRequest (..)
    , InclusionRequest (..)
    , TransactionsRequest (..)
    , LineageRequest (..)
    , Request (..)

      -- * Answers
    , OperationAnswer (..)
    , TipValue (..)
    , EraBound (..)
    , EraSummary (..)
    , NetworkTime (..)
    , MintRecord (..)
    , HistoryBlock (..)
    , InclusionResult (..)
    , OutputsAnswer
    , ProtocolParametersAnswer
    , TipAnswer
    , NetworkTimeAnswer
    , ServedNetworkAnswer
    , ScriptRegisteredAnswer
    , MintRecordAnswer
    , HistoryAnswer
    , InclusionAnswer
    , TransactionsAnswer
    , LineageAnswer
    , Answer (..)

      -- * Protocol parameters
    , Ratio (..)
    , ExUnits (..)
    , CostModels (..)
    , PoolVotingThresholds (..)
    , DrepVotingThresholds (..)
    , ExecutionPrices (..)
    , ProtocolVersion (..)
    , ProtocolParameters (..)

      -- * Refusals
    , OperationName (..)
    , UnavailablePointRefusal (..)
    , SessionEndedRefusal (..)
    , WrongNetworkRefusal (..)
    , NotCoveredRefusal (..)
    , UnavailableRefusal (..)
    , Refusal (..)
    ) where

import Data.ByteString (ByteString)
import Data.Int (Int64)
import Data.List.NonEmpty (NonEmpty)
import Data.Text (Text)
import Data.Word (Word16, Word32, Word64)

-- ---------------------------------------------------------------------
-- Shared values

-- | The network magic.
newtype Network = Network Word64
    deriving stock (Eq, Ord, Show)

-- | A block hash: 32 bytes.
newtype BlockHash = BlockHash ByteString
    deriving stock (Eq, Ord, Show)

-- | A transaction id, the blake2b-256 hash of a body: 32 bytes.
newtype TxId = TxId ByteString
    deriving stock (Eq, Ord, Show)

-- | A policy id: 28 bytes.
newtype PolicyId = PolicyId ByteString
    deriving stock (Eq, Ord, Show)

-- | A script hash: 28 bytes.
newtype ScriptHash = ScriptHash ByteString
    deriving stock (Eq, Ord, Show)

-- | An asset name: at most 32 bytes.
newtype AssetName = AssetName ByteString
    deriving stock (Eq, Ord, Show)

-- | The ledger's address bytes.
newtype Address = Address ByteString
    deriving stock (Eq, Ord, Show)

-- | An asset: a policy and a name under it.
data Asset = Asset
    { assetPolicy :: PolicyId
    , assetName :: AssetName
    }
    deriving stock (Eq, Ord, Show)

-- | A point of the chain.
data ChainPoint = ChainPoint
    { pointSlot :: Word64
    , pointBlockHash :: BlockHash
    }
    deriving stock (Eq, Ord, Show)

-- | A transaction output reference.
data TxInput = TxInput
    { inputTxId :: TxId
    , inputIndex :: Word64
    }
    deriving stock (Eq, Ord, Show)

-- | An output with the input that refers to it.
data OutputEntry = OutputEntry
    { entryInput :: TxInput
    , entryOutput :: Output
    }
    deriving stock (Eq, Show)

-- ---------------------------------------------------------------------
-- Ledger bytes kept as received

{- | An output's bytes exactly as they appear inside the CBOR of the
transaction that created it.
-}
newtype Output = Output ByteString
    deriving stock (Eq, Ord, Show)

-- | A transaction body as its block holds it.
newtype TransactionBody = TransactionBody ByteString
    deriving stock (Eq, Ord, Show)

-- | A transaction witness set as its block holds it.
newtype WitnessSet = WitnessSet ByteString
    deriving stock (Eq, Ord, Show)

-- | A transaction's auxiliary data as its block holds it.
newtype AuxiliaryData = AuxiliaryData ByteString
    deriving stock (Eq, Ord, Show)

-- | Opaque proof bytes. Their layout belongs to the index implementation.
newtype Proof = Proof ByteString
    deriving stock (Eq, Ord, Show)

{- | A transaction as its block holds it. The transaction id is the hash of
the body, and an output's bytes are a slice of the body.
-}
data TxMaterial = TxMaterial
    { txBody :: TransactionBody
    , txWitnesses :: WitnessSet
    , txAuxiliary :: Maybe AuxiliaryData
    -- ^ absent when the transaction has none
    , txValid :: Bool
    -- ^ false exactly when the block lists the transaction as invalid
    }
    deriving stock (Eq, Show)

{- | A historical transaction: the material of a transaction with every
spent and referenced input resolved.
-}
data HistoricalTx = HistoricalTx
    { historicalMaterial :: TxMaterial
    , historicalSpent :: [OutputEntry]
    , historicalReferences :: [OutputEntry]
    }
    deriving stock (Eq, Show)

-- ---------------------------------------------------------------------
-- Session

-- | Whether a session is fixed at a chain point.
data Binding
    = Bound ChainPoint
    | Unbound
    deriving stock (Eq, Show)

-- | The kinds of evidence of the format, version one and later.
data EvidenceKind
    = AddressMembership
    | AddressCompleteness
    | AssetMembership
    | AssetCompleteness
    | ProtocolParametersKind
    | EraHistoryKind
    deriving stock (Eq, Ord, Show, Enum, Bounded)

{- | What a provider declares it can do. A profile that does not bind
points serves no evidence kind.
-}
data CapabilityProfile = CapabilityProfile
    { profileBindsPoints :: Bool
    , profileEvidence :: [EvidenceKind]
    -- ^ each kind listed once; empty when the profile binds no points
    , profileWalksLineage :: Bool
    }
    deriving stock (Eq, Show)

-- | Where an acquisition asks the session to stand.
data AcquireAt
    = AtLatest
    | AtPoint ChainPoint
    deriving stock (Eq, Show)

-- | The input of the operation that opens a session.
data Acquisition = Acquisition
    { acquireNetwork :: Network
    , acquireAt :: AcquireAt
    }
    deriving stock (Eq, Show)

-- | The answer to an acquisition.
data Session = Session
    { sessionId :: Text
    , sessionNetwork :: Network
    , sessionBinding :: Binding
    -- ^ agrees with the profile: bound exactly when it binds points
    , sessionProfile :: CapabilityProfile
    }
    deriving stock (Eq, Show)

-- ---------------------------------------------------------------------
-- Evidence

-- | The evidence kinds of the two proof trees, served in version one.
data TreeEvidenceKind
    = TreeAddressMembership
    | TreeAddressCompleteness
    | TreeAssetMembership
    | TreeAssetCompleteness
    deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | Evidence from one of the two trees.
data TreeEvidence = TreeEvidence
    { treeKind :: TreeEvidenceKind
    , treePartnerRoot :: ByteString
    -- ^ the root of the other tree: 32 bytes
    , treeProof :: Proof
    }
    deriving stock (Eq, Show)

-- | Evidence of the protocol parameters, defined for later versions.
newtype ProtocolParametersEvidence = ProtocolParametersEvidence Proof
    deriving stock (Eq, Show)

-- | Evidence of the era history, defined for later versions.
newtype EraHistoryEvidence = EraHistoryEvidence Proof
    deriving stock (Eq, Show)

-- ---------------------------------------------------------------------
-- Requests

-- | A query over outputs.
data OutputQuery
    = QueryAddress Address
    | QueryAsset Asset
    | QueryPolicy PolicyId
    | QueryInput TxInput
    | QueryReferenceScript ScriptHash
    | QueryAnyOf (NonEmpty OutputQuery)
    | QueryAllOf (NonEmpty OutputQuery)
    deriving stock (Eq, Show)

newtype OutputsRequest = OutputsRequest
    { outputsQuery :: OutputQuery
    }
    deriving stock (Eq, Show)

data ProtocolParametersRequest = ProtocolParametersRequest
    deriving stock (Eq, Show)

data TipRequest = TipRequest
    deriving stock (Eq, Show)

data NetworkTimeRequest = NetworkTimeRequest
    deriving stock (Eq, Show)

data ServedNetworkRequest = ServedNetworkRequest
    deriving stock (Eq, Show)

newtype ScriptRegisteredRequest = ScriptRegisteredRequest
    { scriptRegisteredScript :: ScriptHash
    }
    deriving stock (Eq, Show)

newtype MintRecordRequest = MintRecordRequest
    { mintRecordAsset :: Asset
    }
    deriving stock (Eq, Show)

data HistoryRequest = HistoryRequest
    { historyAsset :: Asset
    , historyFromHeight :: Maybe Word64
    , historyThroughHeight :: Maybe Word64
    }
    deriving stock (Eq, Show)

newtype InclusionRequest = InclusionRequest
    { inclusionTxIds :: NonEmpty TxId
    }
    deriving stock (Eq, Show)

newtype TransactionsRequest = TransactionsRequest
    { transactionsTxIds :: NonEmpty TxId
    }
    deriving stock (Eq, Show)

data LineageRequest = LineageRequest
    { lineageFrom :: TxInput
    -- ^ an output; the walk starts at its creating transaction
    , lineageFrontier :: [TxId]
    -- ^ transactions the consumer already holds
    }
    deriving stock (Eq, Show)

-- | The input of any operation, acquisition included.
data Request
    = RequestAcquire Acquisition
    | RequestOutputs OutputsRequest
    | RequestProtocolParameters ProtocolParametersRequest
    | RequestTip TipRequest
    | RequestNetworkTime NetworkTimeRequest
    | RequestServedNetwork ServedNetworkRequest
    | RequestScriptRegistered ScriptRegisteredRequest
    | RequestMintRecord MintRecordRequest
    | RequestHistory HistoryRequest
    | RequestInclusion InclusionRequest
    | RequestTransactions TransactionsRequest
    | RequestLineage LineageRequest
    deriving stock (Eq, Show)

-- ---------------------------------------------------------------------
-- Answers

{- | The answer of one operation: it names its session, carries the value
and, for the operations that admit one, a witness. The witness type is
@()@ for an operation that admits none.
-}
data OperationAnswer value witness = OperationAnswer
    { answerSession :: Text
    , answerValue :: value
    , answerWitness :: witness
    }
    deriving stock (Eq, Show)

-- | The tip of the chain.
data TipValue = TipValue
    { tipSlot :: Word64
    , tipBlockHash :: BlockHash
    , tipHeight :: Word64
    , tipBlockTime :: Word64
    -- ^ seconds
    }
    deriving stock (Eq, Show)

-- | A boundary of an era.
data EraBound = EraBound
    { boundTime :: Word64
    -- ^ milliseconds relative to the system start
    , boundSlot :: Word64
    , boundEpoch :: Word64
    }
    deriving stock (Eq, Show)

-- | One era of the era history.
data EraSummary = EraSummary
    { eraStart :: EraBound
    , eraEnd :: Maybe EraBound
    -- ^ absent for the current era
    , eraEpochSize :: Word64
    , eraSlotLength :: Word64
    -- ^ milliseconds
    , eraSafeZone :: Word64
    -- ^ slots
    }
    deriving stock (Eq, Show)

-- | The network time: the system start and the eras.
data NetworkTime = NetworkTime
    { systemStart :: Word64
    -- ^ milliseconds since the Unix epoch
    , systemEras :: NonEmpty EraSummary
    }
    deriving stock (Eq, Show)

-- | What a provider knows of the minting of an asset.
data MintRecord = MintRecord
    { mintTx :: TxId
    , mintSpent :: [TxInput]
    , mintSupply :: Word64
    }
    deriving stock (Eq, Show)

-- | The transactions of one block that touch an asset.
data HistoryBlock = HistoryBlock
    { blockHeight :: Word64
    , blockPoint :: ChainPoint
    , blockTransactions :: NonEmpty HistoricalTx
    }
    deriving stock (Eq, Show)

-- | The result for one requested transaction id.
data InclusionResult
    = -- | the point of the block and the confirmations
      Included ChainPoint Word64
    | NotFound
    deriving stock (Eq, Show)

type OutputsAnswer =
    OperationAnswer [OutputEntry] (Maybe (NonEmpty TreeEvidence))

type ProtocolParametersAnswer =
    OperationAnswer
        ProtocolParameters
        (Maybe (NonEmpty ProtocolParametersEvidence))

type TipAnswer = OperationAnswer TipValue ()

type NetworkTimeAnswer =
    OperationAnswer NetworkTime (Maybe (NonEmpty EraHistoryEvidence))

type ServedNetworkAnswer = OperationAnswer Network ()

type ScriptRegisteredAnswer = OperationAnswer Bool ()

type MintRecordAnswer = OperationAnswer (Maybe MintRecord) ()

type HistoryAnswer = OperationAnswer [HistoryBlock] ()

type InclusionAnswer = OperationAnswer (NonEmpty InclusionResult) ()

type TransactionsAnswer = OperationAnswer (NonEmpty TxMaterial) ()

type LineageAnswer = OperationAnswer [TxMaterial] ()

-- | The answer of any operation but the acquisition.
data Answer
    = AnswerOutputs OutputsAnswer
    | AnswerProtocolParameters ProtocolParametersAnswer
    | AnswerTip TipAnswer
    | AnswerNetworkTime NetworkTimeAnswer
    | AnswerServedNetwork ServedNetworkAnswer
    | AnswerScriptRegistered ScriptRegisteredAnswer
    | AnswerMintRecord MintRecordAnswer
    | AnswerHistory HistoryAnswer
    | AnswerInclusion InclusionAnswer
    | AnswerTransactions TransactionsAnswer
    | AnswerLineage LineageAnswer
    deriving stock (Eq, Show)

-- ---------------------------------------------------------------------
-- Protocol parameters

{- | A rational number: a numerator over a positive denominator. The
protocol parameters that are unit intervals hold a numerator not above the
denominator.
-}
data Ratio = Ratio
    { ratioNumerator :: Word64
    , ratioDenominator :: Word64
    }
    deriving stock (Eq, Ord, Show)

-- | Execution units: both within the ledger's signed 64-bit range.
data ExUnits = ExUnits
    { exMem :: Word64
    , exSteps :: Word64
    }
    deriving stock (Eq, Show)

-- | The cost coefficients of each Plutus language.
data CostModels = CostModels
    { costPlutusV1 :: [Int64]
    , costPlutusV2 :: [Int64]
    , costPlutusV3 :: [Int64]
    }
    deriving stock (Eq, Show)

data PoolVotingThresholds = PoolVotingThresholds
    { poolMotionNoConfidence :: Ratio
    , poolCommitteeNormal :: Ratio
    , poolCommitteeNoConfidence :: Ratio
    , poolHardForkInitiation :: Ratio
    , poolSecurityRelevantParameter :: Ratio
    }
    deriving stock (Eq, Show)

data DrepVotingThresholds = DrepVotingThresholds
    { drepMotionNoConfidence :: Ratio
    , drepCommitteeNormal :: Ratio
    , drepCommitteeNoConfidence :: Ratio
    , drepUpdateConstitution :: Ratio
    , drepHardForkInitiation :: Ratio
    , drepPpNetworkGroup :: Ratio
    , drepPpEconomicGroup :: Ratio
    , drepPpTechnicalGroup :: Ratio
    , drepPpGovernanceGroup :: Ratio
    , drepTreasuryWithdrawal :: Ratio
    }
    deriving stock (Eq, Show)

-- | The prices of one unit of memory and of one step.
data ExecutionPrices = ExecutionPrices
    { priceMem :: Ratio
    , priceSteps :: Ratio
    }
    deriving stock (Eq, Show)

-- | The protocol version in force.
data ProtocolVersion = ProtocolVersion
    { versionMajor :: Word64
    -- ^ 0 to 12
    , versionMinor :: Word32
    }
    deriving stock (Eq, Show)

{- | The Conway protocol parameters in force, one entry per parameter.
Names follow the ledger's; sizes follow the ledger's CDDL.
-}
data ProtocolParameters = ProtocolParameters
    { ppMinFeeA :: Word64
    , ppMinFeeB :: Word64
    , ppMaxBlockBodySize :: Word32
    , ppMaxTxSize :: Word32
    , ppMaxBlockHeaderSize :: Word16
    , ppKeyDeposit :: Word64
    , ppPoolDeposit :: Word64
    , ppMaxEpoch :: Word32
    , ppNOpt :: Word16
    , ppPoolPledgeInfluence :: Ratio
    , ppExpansionRate :: Ratio
    , ppTreasuryGrowthRate :: Ratio
    , ppMinPoolCost :: Word64
    , ppCoinsPerUtxoByte :: Word64
    , ppCostModels :: CostModels
    , ppExecutionPrices :: ExecutionPrices
    , ppMaxTxExUnits :: ExUnits
    , ppMaxBlockExUnits :: ExUnits
    , ppMaxValueSize :: Word32
    , ppCollateralPercentage :: Word16
    , ppMaxCollateralInputs :: Word16
    , ppPoolVotingThresholds :: PoolVotingThresholds
    , ppDrepVotingThresholds :: DrepVotingThresholds
    , ppMinCommitteeSize :: Word16
    , ppCommitteeTermLimit :: Word32
    , ppGovActionValidityPeriod :: Word32
    , ppGovActionDeposit :: Word64
    , ppDrepDeposit :: Word64
    , ppDrepInactivityPeriod :: Word32
    , ppMinFeeRefScriptCostPerByte :: Ratio
    , ppProtocolVersion :: ProtocolVersion
    }
    deriving stock (Eq, Show)

-- ---------------------------------------------------------------------
-- Refusals

-- | The operations whose answers a provider may decline to cover.
data OperationName
    = OperationOutputs
    | OperationProtocolParameters
    | OperationTip
    | OperationNetworkTime
    | OperationServedNetwork
    | OperationScriptRegistered
    | OperationMintRecord
    | OperationHistory
    | OperationInclusion
    | OperationTransactions
    | OperationLineage
    deriving stock (Eq, Ord, Show, Enum, Bounded)

{- | An acquisition at a named point the provider does not serve, or a read
on a bound session that is over.
-}
data UnavailablePointRefusal = UnavailablePointRefusal
    { unavailableNetwork :: Network
    , unavailablePoint :: ChainPoint
    }
    deriving stock (Eq, Show)

-- | The same for an unbound session, which has no point to echo.
newtype SessionEndedRefusal = SessionEndedRefusal
    { endedSessionId :: Text
    }
    deriving stock (Eq, Show)

-- | An acquisition on a network the provider does not serve.
data WrongNetworkRefusal = WrongNetworkRefusal
    { wrongAsked :: Network
    , wrongServed :: Network
    }
    deriving stock (Eq, Show)

-- | An operation the provider's declared coverage does not include.
newtype NotCoveredRefusal = NotCoveredRefusal
    { notCoveredOperation :: OperationName
    }
    deriving stock (Eq, Show)

-- | The provider cannot answer now: availability, never evidence.
newtype UnavailableRefusal = UnavailableRefusal
    { unavailableReason :: Text
    }
    deriving stock (Eq, Show)

-- | The five provider refusals.
data Refusal
    = RefuseUnavailablePoint UnavailablePointRefusal
    | RefuseSessionEnded SessionEndedRefusal
    | RefuseWrongNetwork WrongNetworkRefusal
    | RefuseNotCovered NotCoveredRefusal
    | RefuseUnavailable UnavailableRefusal
    deriving stock (Eq, Show)
