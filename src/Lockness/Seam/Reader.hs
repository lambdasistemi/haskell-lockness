{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE TypeFamilies #-}

{- |
Module      : Lockness.Seam.Reader
Description : A reader typed by the capability profile its provider declared
Copyright   : (c) lambdasistemi, 2026
License     : Apache-2.0

The operations of the seam as a record of functions, one per operation of
the data format, typed by the capability profile the provider declared.
The reader keeps no state between two reads: every read names its network
and, when it is a state read, the point it stands at or the tip.

'withProvider' is the only way to a 'Reader'. It asks the provider for its
capability profile once, compares it to what the consumer requires
(nothing, reads at named points, evidence kinds) and, when the profile
falls short, answers a typed refusal naming every missing capability
before any other request reaches the provider. Otherwise the consumer's
code runs, typed by a profile that satisfies the requirement and by
nothing more. A named point is a value only a provider that reads at named
points admits ('atPoint'); the tip is admitted by every provider
('atTip'). Evidence of a kind is therefore never assumed by code that did
not ask for it.

A read answers or refuses. It is refused, and never answered, when the
provider refuses; when the answer is for another network or bound to
another point than the one named; when a provider that reads at no named
point answers a point; when an @inclusion@ or @transactions@ answer does
not have one entry per requested id, or a transaction body does not hash
to the id requested at its position; when a witness is on an answer bound
to no named point; and when a witness holds evidence of a kind the profile
does not declare. A refusal for a point the provider does not hold is the
provider's own, passed on by name. No type here classifies an answer: the
evidence is carried untouched.
-}
module Lockness.Seam.Reader
    ( -- * Reading from a provider
      withProvider
    , ProfileRefusal (..)

      -- * The reader
    , Reader
    , readerNetwork
    , readerWalksLineage
    , profileOf

      -- * Where a state read stands
    , At
    , atPoint
    , atTip

      -- * The operations
    , outputs
    , protocolParameters
    , networkTime
    , scriptRegistered
    , mintRecord
    , history
    , inclusion
    , transactions
    , lineage
    , tip
    , servedNetwork
    , points

      -- * What a read answers
    , ReadRefusal (..)
    , OutputsAnswerOf
    , ProtocolParametersAnswerOf
    , NetworkTimeAnswerOf
    ) where

import Crypto.Hash (Blake2b_256, Digest, digestFromByteString, hash)
import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NE
import Data.Word (Word64)
import Lockness.Seam.Capability
    ( Capability
    , Declaration (..)
    , DeclarationFault
    , Dict (..)
    , Evidence
    , Profile (..)
    , SBool (..)
    , SKinds
    , SProfile (..)
    , SRequirement
    , Satisfies
    , declare
    , noKinds
    , reflectProfile
    , satisfy
    )
import Lockness.Seam.Objects
    ( Asset
    , CapabilityProfile (..)
    , ChainPoint
    , EraHistoryEvidence
    , EvidenceKind (..)
    , HistoryRequest (..)
    , InclusionRequest (..)
    , LineageRequest (..)
    , MintRecordRequest (..)
    , Network
    , NetworkTime
    , NetworkTimeRequest (..)
    , OperationAnswer (..)
    , OperationName (..)
    , OutputEntry
    , OutputQuery
    , OutputsRequest (..)
    , PointsRequest (..)
    , ProfileRequest (..)
    , ProtocolParameters
    , ProtocolParametersEvidence
    , ProtocolParametersRequest (..)
    , ReadAt (..)
    , Refusal
    , ScriptHash
    , ScriptRegisteredRequest (..)
    , ServedNetworkRequest (..)
    , TipRequest (..)
    , TransactionBody (..)
    , TransactionResult (..)
    , TransactionsRequest (..)
    , TreeEvidence (..)
    , TreeEvidenceKind (..)
    , TxId (..)
    , TxInput
    , TxMaterial (..)
    )
import Lockness.Seam.Objects qualified as Objects
import Lockness.Seam.Provider (Provider (..))

-- ---------------------------------------------------------------------
-- Refusals

-- | Why no reader was made.
data ProfileRefusal
    = -- | the provider refused the profile query, with the refusal it gave
      RefusedProfile Refusal
    | -- | the provider's declaration contradicts itself
      InvalidDeclaration DeclarationFault
    | {- | the answer to the profile query is for another network: the
      network asked and the one the answer names
      -}
      ProfileForOtherNetwork Network Network
    | {- | the provider declares that it reads at no named point and answers
      the profile query at one
      -}
      ProfileAtPointWithoutBinding ChainPoint
    | {- | the provider's declaration lacks capabilities the consumer
      requires: each one, snapshot first
      -}
      MissingCapabilities (NonEmpty Capability)
    deriving stock (Eq, Show)

-- | Why a read has no answer.
data ReadRefusal
    = -- | the provider refused, with the refusal it gave
      Refused Refusal
    | {- | the answer is for another network: the network asked and the one
      the answer names
      -}
      AnswerForOtherNetwork Network Network
    | {- | the answer of a state read is bound to another point than the one
      named: the point asked and the one the answer names (the tip when the
      answer does not name one)
      -}
      AnswerBoundElsewhere ReadAt ReadAt
    | {- | a provider that reads at no named point answered a read at a
      point: a state, archive or provider read (the profile query has its
      own refusal)
      -}
      PointFromUnbindingProvider ChainPoint
    | {- | a @served-network@ answer whose value is another network than the
      answer's: the network of the answer and the value
      -}
      ServedNetworkContradicted Network Network
    | -- | a witness on an answer bound to no named point: the operation
      WitnessWithoutPoint OperationName
    | {- | an @inclusion@ or @transactions@ answer without one entry per
      requested id: the operation, the ids requested and the entries
      answered
      -}
      WrongEntryCount OperationName Int Int
    | {- | a @transactions@ answer whose body at a position does not hash to
      the id requested at that position: the operation and the position,
      from zero
      -}
      EntryNotAsked OperationName Int
    | -- | the answer carries evidence of a kind the profile does not declare
      UndeclaredEvidence EvidenceKind
    | {- | a provider that reads at no named point answered the points query
      with held points: how many
      -}
      HeldPointsWithoutBinding Int
    deriving stock (Eq, Show)

-- ---------------------------------------------------------------------
-- The reader

-- | The answer of @outputs@: its witness holds evidence the profile declares.
type OutputsAnswerOf p =
    OperationAnswer
        [OutputEntry]
        (Maybe (NonEmpty (Evidence p TreeEvidence)))

-- | The answer of @protocol-parameters@.
type ProtocolParametersAnswerOf p =
    OperationAnswer
        ProtocolParameters
        (Maybe (NonEmpty (Evidence p ProtocolParametersEvidence)))

-- | The answer of @network-time@.
type NetworkTimeAnswerOf p =
    OperationAnswer
        NetworkTime
        (Maybe (NonEmpty (Evidence p EraHistoryEvidence)))

type Reading a = IO (Either ReadRefusal a)

{- | Where a state read stands, for a provider of profile @p@: a named point
only when the profile reads at named points, the tip always.
-}
data At (p :: Profile) where
    TipOf :: At p
    PointOf :: ChainPoint -> At ('Profile 'True ks)

-- | Stand at a named point. It type-checks only for a profile that reads at named points.
atPoint :: ChainPoint -> At ('Profile 'True ks)
atPoint = PointOf

-- | Stand at the tip: any provider reads there.
atTip :: At p
atTip = TipOf

readAtOf :: At p -> ReadAt
readAtOf = \case
    TipOf -> AtTip
    PointOf point -> AtPoint point

{- | A reader, typed by the profile its provider declared. Its operations are
the fields; each reaches the provider once.
-}
data Reader (p :: Profile) = Reader
    { readerNetwork :: Network
    -- ^ the network every read is for
    , readerWalksLineage :: Bool
    -- ^ whether a @lineage@ answer may go beyond the first link
    , profileOf :: SProfile p
    -- ^ the profile of the provider, as a value
    , outputs :: At p -> OutputQuery -> Reading (OutputsAnswerOf p)
    -- ^ the outputs operation
    , protocolParameters
        :: At p -> Reading (ProtocolParametersAnswerOf p)
    -- ^ the protocol-parameters operation
    , networkTime :: At p -> Reading (NetworkTimeAnswerOf p)
    -- ^ the network-time operation
    , scriptRegistered
        :: At p -> ScriptHash -> Reading Objects.ScriptRegisteredAnswer
    -- ^ the script-registered operation
    , mintRecord :: At p -> Asset -> Reading Objects.MintRecordAnswer
    -- ^ the mint-record operation
    , history
        :: At p
        -> Asset
        -> Maybe Word64
        -> Maybe Word64
        -> Reading Objects.HistoryAnswer
    -- ^ the history operation: an asset, the lowest and the highest height
    , inclusion
        :: At p -> NonEmpty TxId -> Reading Objects.InclusionAnswer
    -- ^ the inclusion operation
    , transactions
        :: NonEmpty TxId -> Reading Objects.TransactionsAnswer
    -- ^ the transactions operation: an archive read, at no point
    , lineage
        :: TxInput -> [TxId] -> Reading Objects.LineageAnswer
    -- ^ the lineage operation: an archive read, at no point
    , tip :: Reading Objects.TipAnswer
    -- ^ the tip operation
    , servedNetwork :: Reading Objects.ServedNetworkAnswer
    -- ^ the served-network operation
    , points :: Reading Objects.PointsAnswer
    -- ^ the points operation: the points the provider holds
    }

-- ---------------------------------------------------------------------
-- Making a reader

{- | Read from a provider, in the code of a consumer.

The provider is asked for its capability profile, once, and nothing else
before the comparison. The continuation is written for any profile that
satisfies the requirement. When the declaration of the provider does not,
the result is 'MissingCapabilities' naming every missing capability and the
provider has seen the profile query and nothing else.
-}
withProvider
    :: forall r a
     . SRequirement r
    -> Network
    -> Provider
    -> ( forall b ks
          . (Satisfies r ('Profile b ks))
         => Reader ('Profile b ks)
         -> IO a
       )
    -> IO (Either ProfileRefusal a)
withProvider requirement network provider use = do
    answered <- providerProfile provider (ProfileRequest network)
    case answered of
        Left refusal -> pure (Left (RefusedProfile refusal))
        Right answer@OperationAnswer{answerValue = declared}
            | answerNetwork answer /= network ->
                pure (Left (ProfileForOtherNetwork network (answerNetwork answer)))
            | otherwise -> case reflectProfile declared of
                Left fault -> pure (Left (InvalidDeclaration fault))
                Right (Declaration profile) -> case profile of
                    SUnbound -> case answerAt answer of
                        AtPoint bound ->
                            pure (Left (ProfileAtPointWithoutBinding bound))
                        AtTip -> decide declared SFalse noKinds profile
                    SBound kinds -> decide declared STrue kinds profile
  where
    decide
        :: CapabilityProfile
        -> SBool b
        -> SKinds ks
        -> SProfile ('Profile b ks)
        -> IO (Either ProfileRefusal a)
    decide declared binds kinds profile =
        case satisfy requirement binds kinds of
            Left missing -> pure (Left (MissingCapabilities missing))
            Right Dict ->
                Right <$> use (assemble network provider declared profile)

assemble
    :: forall p
     . Network
    -> Provider
    -> CapabilityProfile
    -> SProfile p
    -> Reader p
assemble network provider declared profile =
    Reader
        { readerNetwork = network
        , readerWalksLineage = profileWalksLineage declared
        , profileOf = profile
        , outputs = \at query ->
            stateRead
                (readAtOf at)
                (providerOutputs provider)
                (OutputsRequest network (readAtOf at) query)
                (evidenced profile OperationOutputs treeEvidenceKind)
        , protocolParameters = \at ->
            stateRead
                (readAtOf at)
                (providerProtocolParameters provider)
                (ProtocolParametersRequest network (readAtOf at))
                ( evidenced
                    profile
                    OperationProtocolParameters
                    (const ProtocolParametersKind)
                )
        , networkTime = \at ->
            stateRead
                (readAtOf at)
                (providerNetworkTime provider)
                (NetworkTimeRequest network (readAtOf at))
                (evidenced profile OperationNetworkTime (const EraHistoryKind))
        , scriptRegistered = \at script ->
            stateRead
                (readAtOf at)
                (providerScriptRegistered provider)
                (ScriptRegisteredRequest network (readAtOf at) script)
                (unwitnessed OperationScriptRegistered)
        , mintRecord = \at asset ->
            stateRead
                (readAtOf at)
                (providerMintRecord provider)
                (MintRecordRequest network (readAtOf at) asset)
                (unwitnessed OperationMintRecord)
        , history = \at asset from through ->
            stateRead
                (readAtOf at)
                (providerHistory provider)
                (HistoryRequest network (readAtOf at) asset from through)
                (unwitnessed OperationHistory)
        , inclusion = \at ids ->
            stateRead
                (readAtOf at)
                (providerInclusion provider)
                (InclusionRequest network (readAtOf at) ids)
                ( \answer -> do
                    entries OperationInclusion ids (answerValue answer)
                    pure answer
                )
        , transactions = \ids ->
            plainRead
                profile
                network
                (providerTransactions provider)
                (TransactionsRequest network ids)
                ( \answer -> do
                    entries OperationTransactions ids (answerValue answer)
                    bodiesAsked ids answer
                )
        , lineage = \from frontier ->
            plainRead
                profile
                network
                (providerLineage provider)
                (LineageRequest network from frontier)
                Right
        , tip =
            plainRead
                profile
                network
                (providerTip provider)
                (TipRequest network)
                Right
        , servedNetwork =
            plainRead
                profile
                network
                (providerServedNetwork provider)
                (ServedNetworkRequest network)
                servesItsNetwork
        , points =
            plainRead
                profile
                network
                (providerPoints provider)
                (PointsRequest network)
                (heldOnlyIfBinding profile)
        }
  where
    stateRead
        :: ReadAt
        -> (request -> IO (Either Refusal (OperationAnswer value witness)))
        -> request
        -> ( OperationAnswer value witness
             -> Either ReadRefusal (OperationAnswer value witness')
           )
        -> Reading (OperationAnswer value witness')
    stateRead asked call request check = do
        answered <- call request
        pure $ case answered of
            Left refusal -> Left (Refused refusal)
            Right answer -> boundAsAsked profile network asked answer >> check answer

{- | An archive or provider read: its answer is for the network asked, and a
provider that reads at no named point answers it at the unnamed tip.
-}
plainRead
    :: SProfile p
    -> Network
    -> (request -> IO (Either Refusal (OperationAnswer value witness)))
    -> request
    -> ( OperationAnswer value witness
         -> Either ReadRefusal (OperationAnswer value witness')
       )
    -> Reading (OperationAnswer value witness')
plainRead profile network call request check = do
    answered <- call request
    pure $ case answered of
        Left refusal -> Left (Refused refusal)
        Right answer
            | answerNetwork answer /= network ->
                Left (AnswerForOtherNetwork network (answerNetwork answer))
            | SUnbound <- profile
            , AtPoint bound <- answerAt answer ->
                Left (PointFromUnbindingProvider bound)
            | otherwise -> check answer

-- | The network a provider says it serves is the network of its answer.
servesItsNetwork
    :: Objects.ServedNetworkAnswer
    -> Either ReadRefusal Objects.ServedNetworkAnswer
servesItsNetwork answer
    | answerValue answer == answerNetwork answer = Right answer
    | otherwise =
        Left
            (ServedNetworkContradicted (answerNetwork answer) (answerValue answer))

-- ---------------------------------------------------------------------
-- The checks the format cannot say

{- | The answer of a state read is for the network asked and bound to the point named.
A read at the tip may be answered at any point, unless the provider reads
at no named point: it then answers at the tip.
-}
boundAsAsked
    :: SProfile p
    -> Network
    -> ReadAt
    -> OperationAnswer value witness
    -> Either ReadRefusal ()
boundAsAsked profile network asked answer
    | answerNetwork answer /= network =
        Left (AnswerForOtherNetwork network (answerNetwork answer))
    | otherwise = case (asked, answerAt answer, profile) of
        (AtPoint named, AtPoint bound, _)
            | named == bound -> Right ()
        (AtPoint _, answered, _) -> Left (AnswerBoundElsewhere asked answered)
        (AtTip, AtTip, _) -> Right ()
        (AtTip, AtPoint bound, SUnbound) -> Left (PointFromUnbindingProvider bound)
        (AtTip, AtPoint _, SBound _) -> Right ()

-- | The witness of an answer of an operation that admits none is empty.
unwitnessed
    :: OperationName
    -> OperationAnswer value ()
    -> Either ReadRefusal (OperationAnswer value ())
unwitnessed _ = Right

{- | Keep the witness, as evidence of the kinds the profile declares, and
only on an answer bound to a named point.
-}
evidenced
    :: SProfile p
    -> OperationName
    -> (e -> EvidenceKind)
    -> OperationAnswer value (Maybe (NonEmpty e))
    -> Either
        ReadRefusal
        (OperationAnswer value (Maybe (NonEmpty (Evidence p e))))
evidenced profile operation kindOf answer = do
    witness <- traverse (traverse declared) (answerWitness answer)
    case (witness, answerAt answer) of
        (Just _, AtTip) -> Left (WitnessWithoutPoint operation)
        _ -> Right answer{answerWitness = witness}
  where
    declared e =
        maybe
            (Left (UndeclaredEvidence (kindOf e)))
            Right
            (declare profile (kindOf e) e)

-- | The answer has one entry per requested id.
entries
    :: OperationName
    -> NonEmpty TxId
    -> NonEmpty entry
    -> Either ReadRefusal ()
entries operation ids answered
    | asked == given = Right ()
    | otherwise = Left (WrongEntryCount operation asked given)
  where
    asked = NE.length ids
    given = NE.length answered

heldOnlyIfBinding
    :: SProfile p
    -> Objects.PointsAnswer
    -> Either ReadRefusal Objects.PointsAnswer
heldOnlyIfBinding profile answer = case (profile, answerValue answer) of
    (SUnbound, held@(_ : _)) -> Left (HeldPointsWithoutBinding (length held))
    _ -> Right answer

treeEvidenceKind :: TreeEvidence -> EvidenceKind
treeEvidenceKind evidence = case treeKind evidence of
    TreeAddressMembership -> AddressMembership
    TreeAddressCompleteness -> AddressCompleteness
    TreeAssetMembership -> AssetMembership
    TreeAssetCompleteness -> AssetCompleteness

{- | The body of each transaction found hashes to the id requested at its
position: the format defines a transaction id as the blake2b-256 hash of the
body, so this checks that the provider answered what was asked. It says
nothing of whether the transaction is valid or in the chain. An id the
archive does not hold is answered not-found, which asserts nothing.
-}
bodiesAsked
    :: NonEmpty TxId
    -> Objects.TransactionsAnswer
    -> Either ReadRefusal Objects.TransactionsAnswer
bodiesAsked ids answer =
    case [ position
         | (position, TxId asked, TransactionFound material) <-
            zip3
                [0 ..]
                (NE.toList ids)
                (NE.toList (answerValue answer))
         , not (hashesTo asked (txBody material))
         ] of
        position : _ -> Left (EntryNotAsked OperationTransactions position)
        [] -> Right answer
  where
    hashesTo asked (TransactionBody body) =
        digestFromByteString asked == Just (hash body :: Digest Blake2b_256)
