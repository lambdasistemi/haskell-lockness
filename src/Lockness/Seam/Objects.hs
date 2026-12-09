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
    -- ^ the policy the asset is minted under
    , assetName :: AssetName
    -- ^ the name of the asset under its policy
    }
    deriving stock (Eq, Ord, Show)

-- | A point of the chain.
data ChainPoint = ChainPoint
    { pointSlot :: Word64
    -- ^ the slot of the block
    , pointBlockHash :: BlockHash
    -- ^ the hash of the block
    }
    deriving stock (Eq, Ord, Show)

-- | A transaction output reference.
data TxInput = TxInput
    { inputTxId :: TxId
    -- ^ the transaction that created the output
    , inputIndex :: Word64
    -- ^ the position of the output among the outputs of that transaction
    }
    deriving stock (Eq, Ord, Show)

-- | An output with the input that refers to it.
data OutputEntry = OutputEntry
    { entryInput :: TxInput
    -- ^ the reference of the output
    , entryOutput :: Output
    -- ^ the bytes of the output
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
    -- ^ the body of the transaction
    , txWitnesses :: WitnessSet
    -- ^ the witness set of the transaction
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
    -- ^ the transaction as its block holds it
    , historicalSpent :: [OutputEntry]
    -- ^ the outputs the transaction spends: its inputs, or its collateral inputs when it is invalid
    , historicalReferences :: [OutputEntry]
    -- ^ the outputs its reference inputs name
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
    -- ^ whether a session of the provider is bound to a chain point
    , profileEvidence :: [EvidenceKind]
    -- ^ each kind listed once; empty when the profile binds no points
    , profileWalksLineage :: Bool
    -- ^ whether a lineage answer may go beyond the first link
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
    -- ^ the network the session is asked for
    , acquireAt :: AcquireAt
    -- ^ where the session stands
    }
    deriving stock (Eq, Show)

-- | The answer to an acquisition.
data Session = Session
    { sessionId :: Text
    -- ^ the identifier every answer of the session names
    , sessionNetwork :: Network
    -- ^ the network of the session
    , sessionBinding :: Binding
    -- ^ agrees with the profile: bound exactly when it binds points
    , sessionProfile :: CapabilityProfile
    -- ^ what the provider declares it can do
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
    -- ^ which proof tree and claim the evidence is of
    , treePartnerRoot :: ByteString
    -- ^ the root of the other tree: 32 bytes
    , treeProof :: Proof
    -- ^ the proof bytes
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

-- | the request of the outputs operation
newtype OutputsRequest = OutputsRequest
    { outputsQuery :: OutputQuery
    -- ^ the query over outputs
    }
    deriving stock (Eq, Show)

-- | the request of the protocol-parameters operation
data ProtocolParametersRequest = ProtocolParametersRequest
    deriving stock (Eq, Show)

-- | the request of the tip operation
data TipRequest = TipRequest
    deriving stock (Eq, Show)

-- | the request of the network-time operation
data NetworkTimeRequest = NetworkTimeRequest
    deriving stock (Eq, Show)

-- | the request of the served-network operation
data ServedNetworkRequest = ServedNetworkRequest
    deriving stock (Eq, Show)

-- | the request of the script-registered operation
newtype ScriptRegisteredRequest = ScriptRegisteredRequest
    { scriptRegisteredScript :: ScriptHash
    -- ^ the script whose stake credential is asked about
    }
    deriving stock (Eq, Show)

-- | the request of the mint-record operation
newtype MintRecordRequest = MintRecordRequest
    { mintRecordAsset :: Asset
    -- ^ the asset whose mint record is asked for
    }
    deriving stock (Eq, Show)

-- | the request of the history operation
data HistoryRequest = HistoryRequest
    { historyAsset :: Asset
    -- ^ the asset whose history is asked for
    , historyFromHeight :: Maybe Word64
    -- ^ the lowest block height to answer, included
    , historyThroughHeight :: Maybe Word64
    -- ^ the highest block height to answer, included
    }
    deriving stock (Eq, Show)

-- | the request of the inclusion operation
newtype InclusionRequest = InclusionRequest
    { inclusionTxIds :: NonEmpty TxId
    -- ^ the transactions whose inclusion is asked about
    }
    deriving stock (Eq, Show)

-- | the request of the transactions operation
newtype TransactionsRequest = TransactionsRequest
    { transactionsTxIds :: NonEmpty TxId
    -- ^ the transactions asked for
    }
    deriving stock (Eq, Show)

-- | the request of the lineage operation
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
    -- ^ the session the answer belongs to
    , answerValue :: value
    -- ^ the value of the answer
    , answerWitness :: witness
    -- ^ the witness of the answer, when it admits one
    }
    deriving stock (Eq, Show)

-- | The tip of the chain.
data TipValue = TipValue
    { tipSlot :: Word64
    -- ^ the slot of the tip
    , tipBlockHash :: BlockHash
    -- ^ the hash of the block at the tip
    , tipHeight :: Word64
    -- ^ the height of the block at the tip
    , tipBlockTime :: Word64
    -- ^ seconds
    }
    deriving stock (Eq, Show)

-- | A boundary of an era.
data EraBound = EraBound
    { boundTime :: Word64
    -- ^ milliseconds relative to the system start
    , boundSlot :: Word64
    -- ^ the slot of the boundary
    , boundEpoch :: Word64
    -- ^ the epoch of the boundary
    }
    deriving stock (Eq, Show)

-- | One era of the era history.
data EraSummary = EraSummary
    { eraStart :: EraBound
    -- ^ where the era starts
    , eraEnd :: Maybe EraBound
    -- ^ absent for the current era
    , eraEpochSize :: Word64
    -- ^ the number of slots of an epoch of the era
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
    -- ^ the eras, in order
    }
    deriving stock (Eq, Show)

-- | What a provider knows of the minting of an asset.
data MintRecord = MintRecord
    { mintTx :: TxId
    -- ^ the transaction that minted the asset
    , mintSpent :: [TxInput]
    -- ^ the outputs that transaction spent
    , mintSupply :: Word64
    -- ^ the current supply of the asset
    }
    deriving stock (Eq, Show)

-- | The transactions of one block that touch an asset.
data HistoryBlock = HistoryBlock
    { blockHeight :: Word64
    -- ^ the height of the block
    , blockPoint :: ChainPoint
    -- ^ the point of the block
    , blockTransactions :: NonEmpty HistoricalTx
    -- ^ the transactions of the block that touch the asset
    }
    deriving stock (Eq, Show)

-- | The result for one requested transaction id.
data InclusionResult
    = -- | the point of the block and the confirmations
      Included ChainPoint Word64
    | NotFound
    deriving stock (Eq, Show)

-- | the answer of the outputs operation
type OutputsAnswer =
    OperationAnswer [OutputEntry] (Maybe (NonEmpty TreeEvidence))

-- | the answer of the protocol-parameters operation
type ProtocolParametersAnswer =
    OperationAnswer
        ProtocolParameters
        (Maybe (NonEmpty ProtocolParametersEvidence))

-- | the answer of the tip operation
type TipAnswer = OperationAnswer TipValue ()

-- | the answer of the network-time operation
type NetworkTimeAnswer =
    OperationAnswer NetworkTime (Maybe (NonEmpty EraHistoryEvidence))

-- | the answer of the served-network operation
type ServedNetworkAnswer = OperationAnswer Network ()

-- | the answer of the script-registered operation
type ScriptRegisteredAnswer = OperationAnswer Bool ()

-- | the answer of the mint-record operation
type MintRecordAnswer = OperationAnswer (Maybe MintRecord) ()

-- | the answer of the history operation
type HistoryAnswer = OperationAnswer [HistoryBlock] ()

-- | the answer of the inclusion operation
type InclusionAnswer = OperationAnswer (NonEmpty InclusionResult) ()

-- | the answer of the transactions operation
type TransactionsAnswer = OperationAnswer (NonEmpty TxMaterial) ()

-- | the answer of the lineage operation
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
    -- ^ the numerator
    , ratioDenominator :: Word64
    -- ^ the denominator, at least one
    }
    deriving stock (Eq, Ord, Show)

-- | Execution units: both within the ledger's signed 64-bit range.
data ExUnits = ExUnits
    { exMem :: Word64
    -- ^ the memory units
    , exSteps :: Word64
    -- ^ the step units
    }
    deriving stock (Eq, Show)

-- | The cost coefficients of each Plutus language.
data CostModels = CostModels
    { costPlutusV1 :: [Int64]
    -- ^ the coefficients of Plutus version 1
    , costPlutusV2 :: [Int64]
    -- ^ the coefficients of Plutus version 2
    , costPlutusV3 :: [Int64]
    -- ^ the coefficients of Plutus version 3
    }
    deriving stock (Eq, Show)

-- | the thresholds the pools vote against
data PoolVotingThresholds = PoolVotingThresholds
    { poolMotionNoConfidence :: Ratio
    -- ^ threshold of a motion of no confidence
    , poolCommitteeNormal :: Ratio
    -- ^ threshold of a committee update in a normal state
    , poolCommitteeNoConfidence :: Ratio
    -- ^ threshold of a committee update in a state of no confidence
    , poolHardForkInitiation :: Ratio
    -- ^ threshold of a hard fork initiation
    , poolSecurityRelevantParameter :: Ratio
    -- ^ threshold of a change of a security relevant parameter
    }
    deriving stock (Eq, Show)

-- | the thresholds the delegated representatives vote against
data DrepVotingThresholds = DrepVotingThresholds
    { drepMotionNoConfidence :: Ratio
    -- ^ threshold of a motion of no confidence
    , drepCommitteeNormal :: Ratio
    -- ^ threshold of a committee update in a normal state
    , drepCommitteeNoConfidence :: Ratio
    -- ^ threshold of a committee update in a state of no confidence
    , drepUpdateConstitution :: Ratio
    -- ^ threshold of a constitution update
    , drepHardForkInitiation :: Ratio
    -- ^ threshold of a hard fork initiation
    , drepPpNetworkGroup :: Ratio
    -- ^ threshold of a change of a network parameter
    , drepPpEconomicGroup :: Ratio
    -- ^ threshold of a change of an economic parameter
    , drepPpTechnicalGroup :: Ratio
    -- ^ threshold of a change of a technical parameter
    , drepPpGovernanceGroup :: Ratio
    -- ^ threshold of a change of a governance parameter
    , drepTreasuryWithdrawal :: Ratio
    -- ^ threshold of a treasury withdrawal
    }
    deriving stock (Eq, Show)

-- | The prices of one unit of memory and of one step.
data ExecutionPrices = ExecutionPrices
    { priceMem :: Ratio
    -- ^ the price of one unit of memory
    , priceSteps :: Ratio
    -- ^ the price of one step
    }
    deriving stock (Eq, Show)

-- | The protocol version in force.
data ProtocolVersion = ProtocolVersion
    { versionMajor :: Word64
    -- ^ 0 to 12
    , versionMinor :: Word32
    -- ^ the minor protocol version
    }
    deriving stock (Eq, Show)

{- | The Conway protocol parameters in force, one entry per parameter.
Names follow the ledger's; sizes follow the ledger's CDDL.
-}
data ProtocolParameters = ProtocolParameters
    { ppMinFeeA :: Word64
    -- ^ the fee per byte of a transaction
    , ppMinFeeB :: Word64
    -- ^ the fixed fee of a transaction
    , ppMaxBlockBodySize :: Word32
    -- ^ the largest body of a block, in bytes
    , ppMaxTxSize :: Word32
    -- ^ the largest transaction, in bytes
    , ppMaxBlockHeaderSize :: Word16
    -- ^ the largest block header, in bytes
    , ppKeyDeposit :: Word64
    -- ^ the deposit of a stake key registration
    , ppPoolDeposit :: Word64
    -- ^ the deposit of a pool registration
    , ppMaxEpoch :: Word32
    -- ^ the furthest epoch a pool retirement may name
    , ppNOpt :: Word16
    -- ^ the target number of pools
    , ppPoolPledgeInfluence :: Ratio
    -- ^ the influence of the pledge on the rewards of a pool
    , ppExpansionRate :: Ratio
    -- ^ the monetary expansion
    , ppTreasuryGrowthRate :: Ratio
    -- ^ the share of the rewards that goes to the treasury
    , ppMinPoolCost :: Word64
    -- ^ the minimum fixed cost of a pool
    , ppCoinsPerUtxoByte :: Word64
    -- ^ the minimum value of an output, per byte
    , ppCostModels :: CostModels
    -- ^ the cost models of the Plutus languages
    , ppExecutionPrices :: ExecutionPrices
    -- ^ the prices of execution units
    , ppMaxTxExUnits :: ExUnits
    -- ^ the execution units a transaction may use
    , ppMaxBlockExUnits :: ExUnits
    -- ^ the execution units a block may use
    , ppMaxValueSize :: Word32
    -- ^ the largest value of an output, in bytes
    , ppCollateralPercentage :: Word16
    -- ^ the collateral a script transaction must cover, in percent of its fee
    , ppMaxCollateralInputs :: Word16
    -- ^ the most collateral inputs of a transaction
    , ppPoolVotingThresholds :: PoolVotingThresholds
    -- ^ the thresholds of the pools
    , ppDrepVotingThresholds :: DrepVotingThresholds
    -- ^ the thresholds of the delegated representatives
    , ppMinCommitteeSize :: Word16
    -- ^ the smallest constitutional committee
    , ppCommitteeTermLimit :: Word32
    -- ^ the longest term of a committee member, in epochs
    , ppGovActionValidityPeriod :: Word32
    -- ^ how long a governance action stays open, in epochs
    , ppGovActionDeposit :: Word64
    -- ^ the deposit of a governance action
    , ppDrepDeposit :: Word64
    -- ^ the deposit of a delegated representative registration
    , ppDrepInactivityPeriod :: Word32
    -- ^ the epochs after which an inactive representative is not counted
    , ppMinFeeRefScriptCostPerByte :: Ratio
    -- ^ the fee per byte of reference scripts
    , ppProtocolVersion :: ProtocolVersion
    -- ^ the protocol version in force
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
    -- ^ the network of the point
    , unavailablePoint :: ChainPoint
    -- ^ the point the provider does not serve
    }
    deriving stock (Eq, Show)

-- | The same for an unbound session, which has no point to echo.
newtype SessionEndedRefusal = SessionEndedRefusal
    { endedSessionId :: Text
    -- ^ the session that is over
    }
    deriving stock (Eq, Show)

-- | An acquisition on a network the provider does not serve.
data WrongNetworkRefusal = WrongNetworkRefusal
    { wrongAsked :: Network
    -- ^ the network that was asked for
    , wrongServed :: Network
    -- ^ the network the provider serves
    }
    deriving stock (Eq, Show)

-- | An operation the provider's declared coverage does not include.
newtype NotCoveredRefusal = NotCoveredRefusal
    { notCoveredOperation :: OperationName
    -- ^ the operation the provider does not cover
    }
    deriving stock (Eq, Show)

-- | The provider cannot answer now: availability, never evidence.
newtype UnavailableRefusal = UnavailableRefusal
    { unavailableReason :: Text
    -- ^ why the provider cannot answer now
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
