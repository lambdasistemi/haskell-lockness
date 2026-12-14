{- |
Module      : Lockness.Seam.Objects
Description : The objects of the Lockness seam data format, version two
Copyright   : (c) lambdasistemi, 2026
License     : Apache-2.0

One type for every rule family of the Lockness seam data format
(@contracts/seam/v2/seam.cddl@ of Lockness): the shared values, the
capability profile, the evidence an answer may carry, the input of every
operation, the answer of every operation, the protocol parameters and the
provider refusals. The format has no sessions: every request names its
network, a state read names the chain point it reads at (or the tip), and
its answer states the network and the point it was bound to.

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

      -- * Profile and point selector
    , EvidenceKind (..)
    , CapabilityProfile (..)
    , ReadAt (..)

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
    , ProfileRequest (..)
    , PointsRequest (..)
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
    , TransactionResult (..)
    , LineageResult (..)
    , NextMove (..)
    , HeldPoint (..)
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
    , ProfileAnswer
    , PointsAnswer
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
newtype Network
    = -- | The constructor of the network type.
      Network Word64
    deriving stock (Eq, Ord, Show)

-- | A block hash: 32 bytes.
newtype BlockHash
    = -- | The constructor of the block hash type.
      BlockHash ByteString
    deriving stock (Eq, Ord, Show)

-- | A transaction id, the blake2b-256 hash of a body: 32 bytes.
newtype TxId
    = -- | The constructor of the tx id type.
      TxId ByteString
    deriving stock (Eq, Ord, Show)

-- | A policy id: 28 bytes.
newtype PolicyId
    = -- | The constructor of the policy id type.
      PolicyId ByteString
    deriving stock (Eq, Ord, Show)

-- | A script hash: 28 bytes.
newtype ScriptHash
    = -- | The constructor of the script hash type.
      ScriptHash ByteString
    deriving stock (Eq, Ord, Show)

-- | An asset name: at most 32 bytes.
newtype AssetName
    = -- | The constructor of the asset name type.
      AssetName ByteString
    deriving stock (Eq, Ord, Show)

-- | The ledger's address bytes.
newtype Address
    = -- | The constructor of the address type.
      Address ByteString
    deriving stock (Eq, Ord, Show)

-- | An asset: a policy and a name under it.
data Asset
    = -- | The constructor of the asset type.
      Asset
      { assetPolicy :: PolicyId
    -- ^ the policy the asset is minted under
      , assetName :: AssetName
    -- ^ the name of the asset under its policy
      }
    deriving stock (Eq, Ord, Show)

-- | A point of the chain.
data ChainPoint
    = -- | The constructor of the chain point type.
      ChainPoint
      { pointSlot :: Word64
    -- ^ the slot of the block
      , pointBlockHash :: BlockHash
    -- ^ the hash of the block
      }
    deriving stock (Eq, Ord, Show)

-- | A transaction output reference.
data TxInput
    = -- | The constructor of the tx input type.
      TxInput
      { inputTxId :: TxId
    -- ^ the transaction that created the output
      , inputIndex :: Word64
    -- ^ the position of the output among the outputs of that transaction
      }
    deriving stock (Eq, Ord, Show)

-- | An output with the input that refers to it.
data OutputEntry
    = -- | The constructor of the output entry type.
      OutputEntry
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
newtype Output
    = -- | The constructor of the output type.
      Output ByteString
    deriving stock (Eq, Ord, Show)

-- | A transaction body as its block holds it.
newtype TransactionBody
    = -- | The constructor of the transaction body type.
      TransactionBody ByteString
    deriving stock (Eq, Ord, Show)

-- | A transaction witness set as its block holds it.
newtype WitnessSet
    = -- | The constructor of the witness set type.
      WitnessSet ByteString
    deriving stock (Eq, Ord, Show)

-- | A transaction's auxiliary data as its block holds it.
newtype AuxiliaryData
    = -- | The constructor of the auxiliary data type.
      AuxiliaryData ByteString
    deriving stock (Eq, Ord, Show)

-- | Opaque proof bytes. Their layout belongs to the index implementation.
newtype Proof
    = -- | The constructor of the proof type.
      Proof ByteString
    deriving stock (Eq, Ord, Show)

{- | A transaction as its block holds it. The transaction id is the hash of
the body, and an output's bytes are a slice of the body.
-}
data TxMaterial
    = -- | The constructor of the tx material type.
      TxMaterial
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
data HistoricalTx
    = -- | The constructor of the historical tx type.
      HistoricalTx
      { historicalMaterial :: TxMaterial
    -- ^ the transaction as its block holds it
      , historicalSpent :: [OutputEntry]
    -- ^ the outputs the transaction spends: its inputs, or its collateral inputs when it is invalid
      , historicalReferences :: [OutputEntry]
    -- ^ the outputs its reference inputs name
      }
    deriving stock (Eq, Show)

-- ---------------------------------------------------------------------
-- Profile and point selector

-- | The kinds of evidence of the format, version one and later.
data EvidenceKind
    = -- | Membership of an address in the address tree.
      AddressMembership
    | -- | Completeness of the outputs of an address.
      AddressCompleteness
    | -- | Membership of an asset in the asset tree.
      AssetMembership
    | -- | Completeness of the outputs of an asset.
      AssetCompleteness
    | -- | The protocol parameters.
      ProtocolParametersKind
    | -- | The era history.
      EraHistoryKind
    deriving stock (Eq, Ord, Show, Enum, Bounded)

{- | What a provider declares it can do. A profile that does not bind
points serves no evidence kind.
-}
data CapabilityProfile
    = -- | The constructor of the capability profile type.
      CapabilityProfile
      { profileBindsPoints :: Bool
    -- ^ whether the provider reads at a named chain point
      , profileEvidence :: [EvidenceKind]
    -- ^ each kind listed once; empty when the profile binds no points
      , profileWalksLineage :: Bool
    -- ^ whether a lineage answer may go beyond the first link
      }
    deriving stock (Eq, Show)

-- | Where a state read stands: at a named point of the chain, or at the tip.
data ReadAt
    = -- | A named point of the chain.
      AtPoint ChainPoint
    | -- | The tip, whichever point the provider holds as its tip.
      AtTip
    deriving stock (Eq, Show)

-- ---------------------------------------------------------------------
-- Evidence

-- | The evidence kinds of the two proof trees, served in version one.
data TreeEvidenceKind
    = -- | Membership of an address in the address tree.
      TreeAddressMembership
    | -- | Completeness of the outputs of an address.
      TreeAddressCompleteness
    | -- | Membership of an asset in the asset tree.
      TreeAssetMembership
    | -- | Completeness of the outputs of an asset.
      TreeAssetCompleteness
    deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | Evidence from one of the two trees.
data TreeEvidence
    = -- | The constructor of the tree evidence type.
      TreeEvidence
      { treeKind :: TreeEvidenceKind
    -- ^ which proof tree and claim the evidence is of
      , treePartnerRoot :: ByteString
    -- ^ the root of the other tree: 32 bytes
      , treeProof :: Proof
    -- ^ the proof bytes
      }
    deriving stock (Eq, Show)

-- | Evidence of the protocol parameters, defined for later versions.
newtype ProtocolParametersEvidence
    = -- | The constructor of the protocol parameters evidence type.
      ProtocolParametersEvidence Proof
    deriving stock (Eq, Show)

-- | Evidence of the era history, defined for later versions.
newtype EraHistoryEvidence
    = -- | The constructor of the era history evidence type.
      EraHistoryEvidence Proof
    deriving stock (Eq, Show)

-- ---------------------------------------------------------------------
-- Requests

-- | A query over outputs.
data OutputQuery
    = -- | The outputs selected by address.
      QueryAddress Address
    | -- | The outputs selected by asset.
      QueryAsset Asset
    | -- | The outputs selected by policy.
      QueryPolicy PolicyId
    | -- | The outputs selected by input.
      QueryInput TxInput
    | -- | The outputs selected by reference script.
      QueryReferenceScript ScriptHash
    | -- | The outputs of any of the queries.
      QueryAnyOf (NonEmpty OutputQuery)
    | -- | The outputs of all of the queries.
      QueryAllOf (NonEmpty OutputQuery)
    deriving stock (Eq, Show)

-- | the request of the outputs operation
data OutputsRequest
    = -- | The constructor of the outputs request type.
      OutputsRequest
      { outputsNetwork :: Network
    -- ^ the network the request is for
      , outputsAt :: ReadAt
    -- ^ where the read stands
      , outputsQuery :: OutputQuery
    -- ^ the query over outputs
      }
    deriving stock (Eq, Show)

-- | the request of the protocol-parameters operation
data ProtocolParametersRequest
    = -- | The constructor of the protocol parameters request type.
      ProtocolParametersRequest
      { protocolParametersNetwork :: Network
    -- ^ the network the request is for
      , protocolParametersAt :: ReadAt
    -- ^ where the read stands
      }
    deriving stock (Eq, Show)

-- | the request of the tip operation
newtype TipRequest
    = -- | The constructor of the tip request type.
      TipRequest
      { tipRequestNetwork :: Network
    -- ^ the network the request is for
      }
    deriving stock (Eq, Show)

-- | the request of the network-time operation
data NetworkTimeRequest
    = -- | The constructor of the network time request type.
      NetworkTimeRequest
      { networkTimeNetwork :: Network
    -- ^ the network the request is for
      , networkTimeAt :: ReadAt
    -- ^ where the read stands
      }
    deriving stock (Eq, Show)

-- | the request of the served-network operation
newtype ServedNetworkRequest
    = -- | The constructor of the served network request type.
      ServedNetworkRequest
      { servedNetworkNetwork :: Network
    -- ^ the network the request is for
      }
    deriving stock (Eq, Show)

-- | the request of the script-registered operation
data ScriptRegisteredRequest
    = -- | The constructor of the script registered request type.
      ScriptRegisteredRequest
      { scriptRegisteredNetwork :: Network
    -- ^ the network the request is for
      , scriptRegisteredAt :: ReadAt
    -- ^ where the read stands
      , scriptRegisteredScript :: ScriptHash
    -- ^ the script whose stake credential is asked about
      }
    deriving stock (Eq, Show)

-- | the request of the mint-record operation
data MintRecordRequest
    = -- | The constructor of the mint record request type.
      MintRecordRequest
      { mintRecordNetwork :: Network
    -- ^ the network the request is for
      , mintRecordAt :: ReadAt
    -- ^ where the read stands
      , mintRecordAsset :: Asset
    -- ^ the asset whose mint record is asked for
      }
    deriving stock (Eq, Show)

-- | the request of the history operation
data HistoryRequest
    = -- | The constructor of the history request type.
      HistoryRequest
      { historyNetwork :: Network
    -- ^ the network the request is for
      , historyAt :: ReadAt
    -- ^ where the read stands: the history is answered up to it
      , historyAsset :: Asset
    -- ^ the asset whose history is asked for
      , historyFromHeight :: Maybe Word64
    -- ^ the lowest block height to answer, included
      , historyThroughHeight :: Maybe Word64
    -- ^ the highest block height to answer, included
      }
    deriving stock (Eq, Show)

-- | the request of the inclusion operation
data InclusionRequest
    = -- | The constructor of the inclusion request type.
      InclusionRequest
      { inclusionNetwork :: Network
    -- ^ the network the request is for
      , inclusionAt :: ReadAt
    -- ^ where the read stands: confirmations are relative to it
      , inclusionTxIds :: NonEmpty TxId
    -- ^ the transactions whose inclusion is asked about
      }
    deriving stock (Eq, Show)

-- | the request of the transactions operation: an archive read, at no point
data TransactionsRequest
    = -- | The constructor of the transactions request type.
      TransactionsRequest
      { transactionsNetwork :: Network
    -- ^ the network the request is for
      , transactionsTxIds :: NonEmpty TxId
    -- ^ the transactions asked for
      }
    deriving stock (Eq, Show)

-- | the request of the lineage operation: an archive read, at no point
data LineageRequest
    = -- | The constructor of the lineage request type.
      LineageRequest
      { lineageNetwork :: Network
    -- ^ the network the request is for
      , lineageFrom :: TxInput
    -- ^ an output; the walk starts at its creating transaction
      , lineageFrontier :: [TxId]
    -- ^ transactions the consumer already holds
      }
    deriving stock (Eq, Show)

-- | the request of the profile operation
newtype ProfileRequest
    = -- | The constructor of the profile request type.
      ProfileRequest
      { profileRequestNetwork :: Network
    -- ^ the network the request is for
      }
    deriving stock (Eq, Show)

-- | the request of the points operation
newtype PointsRequest
    = -- | The constructor of the points request type.
      PointsRequest
      { pointsRequestNetwork :: Network
    -- ^ the network the request is for
      }
    deriving stock (Eq, Show)

-- | The input of any operation.
data Request
    = -- | The request of the outputs operation.
      RequestOutputs OutputsRequest
    | -- | The request of the protocol-parameters operation.
      RequestProtocolParameters ProtocolParametersRequest
    | -- | The request of the tip operation.
      RequestTip TipRequest
    | -- | The request of the network-time operation.
      RequestNetworkTime NetworkTimeRequest
    | -- | The request of the served-network operation.
      RequestServedNetwork ServedNetworkRequest
    | -- | The request of the script-registered operation.
      RequestScriptRegistered ScriptRegisteredRequest
    | -- | The request of the mint-record operation.
      RequestMintRecord MintRecordRequest
    | -- | The request of the history operation.
      RequestHistory HistoryRequest
    | -- | The request of the inclusion operation.
      RequestInclusion InclusionRequest
    | -- | The request of the transactions operation.
      RequestTransactions TransactionsRequest
    | -- | The request of the lineage operation.
      RequestLineage LineageRequest
    | -- | The request of the profile operation.
      RequestProfile ProfileRequest
    | -- | The request of the points operation.
      RequestPoints PointsRequest
    deriving stock (Eq, Show)

-- ---------------------------------------------------------------------
-- Answers

{- | The answer of any operation: the network it was read on, the point it
was read at, the value and, for the operations that admit one, a witness.
The point is the one the request named for a state read (or, for a read at
the tip, the point the provider holds as its tip, or the tip unnamed); for
an archive read it is the position of the archive at the time of the read;
for a provider read it is the tip. The point of an archive or provider answer
carries no witness and binds no snapshot. The witness type is @()@ for an
operation that admits none.
-}
data OperationAnswer value witness
    = -- | The answer of an operation.
      OperationAnswer
      { answerNetwork :: Network
    -- ^ the network the answer was read on
      , answerAt :: ReadAt
    -- ^ the point the answer was read at
      , answerValue :: value
    -- ^ the value of the answer
      , answerWitness :: witness
    -- ^ the witness of the answer, when it admits one
      }
    deriving stock (Eq, Show)

-- | The tip of the chain.
data TipValue
    = -- | The constructor of the tip value type.
      TipValue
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
data EraBound
    = -- | The constructor of the era bound type.
      EraBound
      { boundTime :: Word64
    -- ^ milliseconds relative to the system start
      , boundSlot :: Word64
    -- ^ the slot of the boundary
      , boundEpoch :: Word64
    -- ^ the epoch of the boundary
      }
    deriving stock (Eq, Show)

-- | One era of the era history.
data EraSummary
    = -- | The constructor of the era summary type.
      EraSummary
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
data NetworkTime
    = -- | The constructor of the network time type.
      NetworkTime
      { systemStart :: Word64
    -- ^ milliseconds since the Unix epoch
      , systemEras :: NonEmpty EraSummary
    -- ^ the eras, in order
      }
    deriving stock (Eq, Show)

-- | What a provider knows of the minting of an asset.
data MintRecord
    = -- | The constructor of the mint record type.
      MintRecord
      { mintTx :: TxId
    -- ^ the transaction that minted the asset
      , mintSpent :: [TxInput]
    -- ^ the outputs that transaction spent
      , mintSupply :: Word64
    -- ^ the current supply of the asset
      }
    deriving stock (Eq, Show)

-- | The transactions of one block that touch an asset.
data HistoryBlock
    = -- | The constructor of the history block type.
      HistoryBlock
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
    | -- | The transaction is not on the chain.
      NotFound
    deriving stock (Eq, Show)

-- | The result for one requested transaction of the archive.
data TransactionResult
    = -- | The archive holds the transaction.
      TransactionFound TxMaterial
    | -- | The archive does not hold the transaction; never a proof of absence.
      TransactionNotFound
    deriving stock (Eq, Show)

-- | The answer of a lineage read.
data LineageResult
    = {- | The transactions walking back from the creator of the output. The
      provider may stop anywhere: the list is never a claim of completeness.
      -}
      LineageWalk [TxMaterial]
    | -- | The archive does not hold the creating transaction.
      LineageNotFound
    deriving stock (Eq, Show)

-- | When the cursor of a held point next moves.
data NextMove
    = -- | The constructor of the next move type.
      NextMove
      { nextMoveBlocks :: Word64
    -- ^ the exact number of blocks until the cursor next moves
      , nextMoveSeconds :: Word64
    -- ^ an estimate, at about 20 seconds per block
      }
    deriving stock (Eq, Show)

-- | A point a provider holds, and what is known of its cursor.
data HeldPoint
    = -- | The constructor of the held point type.
      HeldPoint
      { heldPoint :: ChainPoint
    -- ^ the point
      , heldSinceMoved :: Word64
    -- ^ seconds since the cursor holding it last moved or jumped
      , heldNextMove :: NextMove
    -- ^ when the cursor next moves
      }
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
type TransactionsAnswer =
    OperationAnswer (NonEmpty TransactionResult) ()

-- | the answer of the lineage operation
type LineageAnswer = OperationAnswer LineageResult ()

-- | the answer of the profile operation
type ProfileAnswer = OperationAnswer CapabilityProfile ()

-- | the answer of the points operation: the held points, possibly none
type PointsAnswer = OperationAnswer [HeldPoint] ()

-- | The answer of any operation.
data Answer
    = -- | The answer of the outputs operation.
      AnswerOutputs OutputsAnswer
    | -- | The answer of the protocol-parameters operation.
      AnswerProtocolParameters ProtocolParametersAnswer
    | -- | The answer of the tip operation.
      AnswerTip TipAnswer
    | -- | The answer of the network-time operation.
      AnswerNetworkTime NetworkTimeAnswer
    | -- | The answer of the served-network operation.
      AnswerServedNetwork ServedNetworkAnswer
    | -- | The answer of the script-registered operation.
      AnswerScriptRegistered ScriptRegisteredAnswer
    | -- | The answer of the mint-record operation.
      AnswerMintRecord MintRecordAnswer
    | -- | The answer of the history operation.
      AnswerHistory HistoryAnswer
    | -- | The answer of the inclusion operation.
      AnswerInclusion InclusionAnswer
    | -- | The answer of the transactions operation.
      AnswerTransactions TransactionsAnswer
    | -- | The answer of the lineage operation.
      AnswerLineage LineageAnswer
    | -- | The answer of the profile operation.
      AnswerProfile ProfileAnswer
    | -- | The answer of the points operation.
      AnswerPoints PointsAnswer
    deriving stock (Eq, Show)

-- ---------------------------------------------------------------------
-- Protocol parameters

{- | A rational number: a numerator over a positive denominator. The
protocol parameters that are unit intervals hold a numerator not above the
denominator.
-}
data Ratio
    = -- | The constructor of the ratio type.
      Ratio
      { ratioNumerator :: Word64
    -- ^ the numerator
      , ratioDenominator :: Word64
    -- ^ the denominator, at least one
      }
    deriving stock (Eq, Ord, Show)

-- | Execution units: both within the ledger's signed 64-bit range.
data ExUnits
    = -- | The constructor of the ex units type.
      ExUnits
      { exMem :: Word64
    -- ^ the memory units
      , exSteps :: Word64
    -- ^ the step units
      }
    deriving stock (Eq, Show)

-- | The cost coefficients of each Plutus language.
data CostModels
    = -- | The constructor of the cost models type.
      CostModels
      { costPlutusV1 :: [Int64]
    -- ^ the coefficients of Plutus version 1
      , costPlutusV2 :: [Int64]
    -- ^ the coefficients of Plutus version 2
      , costPlutusV3 :: [Int64]
    -- ^ the coefficients of Plutus version 3
      }
    deriving stock (Eq, Show)

-- | the thresholds the pools vote against
data PoolVotingThresholds
    = -- | The constructor of the pool voting thresholds type.
      PoolVotingThresholds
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
data DrepVotingThresholds
    = -- | The constructor of the drep voting thresholds type.
      DrepVotingThresholds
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
data ExecutionPrices
    = -- | The constructor of the execution prices type.
      ExecutionPrices
      { priceMem :: Ratio
    -- ^ the price of one unit of memory
      , priceSteps :: Ratio
    -- ^ the price of one step
      }
    deriving stock (Eq, Show)

-- | The protocol version in force.
data ProtocolVersion
    = -- | The constructor of the protocol version type.
      ProtocolVersion
      { versionMajor :: Word64
    -- ^ 0 to 12
      , versionMinor :: Word32
    -- ^ the minor protocol version
      }
    deriving stock (Eq, Show)

{- | The Conway protocol parameters in force, one entry per parameter.
Names follow the ledger's; sizes follow the ledger's CDDL.
-}
data ProtocolParameters
    = -- | The constructor of the protocol parameters type.
      ProtocolParameters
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
    = -- | The outputs operation.
      OperationOutputs
    | -- | The protocol-parameters operation.
      OperationProtocolParameters
    | -- | The tip operation.
      OperationTip
    | -- | The network-time operation.
      OperationNetworkTime
    | -- | The served-network operation.
      OperationServedNetwork
    | -- | The script-registered operation.
      OperationScriptRegistered
    | -- | The mint-record operation.
      OperationMintRecord
    | -- | The history operation.
      OperationHistory
    | -- | The inclusion operation.
      OperationInclusion
    | -- | The transactions operation.
      OperationTransactions
    | -- | The lineage operation.
      OperationLineage
    | -- | The profile operation.
      OperationProfile
    | -- | The points operation.
      OperationPoints
    deriving stock (Eq, Ord, Show, Enum, Bounded)

{- | A state read at a point the provider does not hold, or one that finished
after its point retired. Never the answer to a read at the tip.
-}
data UnavailablePointRefusal
    = -- | The constructor of the unavailable point refusal type.
      UnavailablePointRefusal
      { unavailableNetwork :: Network
    -- ^ the network of the point
      , unavailablePoint :: ChainPoint
    -- ^ the point the provider does not hold
      }
    deriving stock (Eq, Show)

-- | A request naming a network the provider does not serve.
data WrongNetworkRefusal
    = -- | The constructor of the wrong network refusal type.
      WrongNetworkRefusal
      { wrongAsked :: Network
    -- ^ the network that was asked for
      , wrongServed :: Network
    -- ^ the network the provider serves
      }
    deriving stock (Eq, Show)

-- | An operation the provider's declared coverage does not include.
newtype NotCoveredRefusal
    = -- | The constructor of the not covered refusal type.
      NotCoveredRefusal
      { notCoveredOperation :: OperationName
    -- ^ the operation the provider does not cover
      }
    deriving stock (Eq, Show)

-- | The provider cannot answer now: availability, never evidence.
newtype UnavailableRefusal
    = -- | The constructor of the unavailable refusal type.
      UnavailableRefusal
      { unavailableReason :: Text
    -- ^ why the provider cannot answer now
      }
    deriving stock (Eq, Show)

-- | The four provider refusals.
data Refusal
    = -- | The unavailable point refusal.
      RefuseUnavailablePoint UnavailablePointRefusal
    | -- | The wrong network refusal.
      RefuseWrongNetwork WrongNetworkRefusal
    | -- | The not covered refusal.
      RefuseNotCovered NotCoveredRefusal
    | -- | The unavailable refusal.
      RefuseUnavailable UnavailableRefusal
    deriving stock (Eq, Show)
