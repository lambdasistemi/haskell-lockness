{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE TypeFamilies #-}

{- |
Module      : Lockness.Seam.Session
Description : A session typed by the capability profile its provider declared
Copyright   : (c) lambdasistemi, 2026
License     : Apache-2.0

The operations of the seam as a record of functions, one per operation of
the data format, typed by the capability profile the provider declared when
the session was acquired.

'openSession' is the only way to a 'Seam'. It takes what the consumer
requires of the session (nothing, a snapshot, evidence kinds), asks the
provider to acquire, and compares the declaration the provider answers with
to the requirement. When the declaration falls short the result is a typed
refusal naming every missing capability and no operation request is made;
otherwise the consumer's code runs, typed by a profile that satisfies the
requirement and by nothing more. A snapshot or evidence is therefore never
assumed by code that did not ask for it.

An operation answers or refuses. A read is refused, and never answered,
when the provider's answer names another session, when an @inclusion@ or
@transactions@ answer does not have one entry per requested id, or when it
carries evidence of a kind the profile does not declare. After the scope of
'openSession' ends every operation refuses, without reaching the provider.
No type here classifies an answer: the evidence is carried untouched.
-}
module Lockness.Seam.Session
    ( -- * Opening a session
      openSession
    , OpenRefusal (..)

      -- * The session
    , Seam
    , seamId
    , seamNetwork
    , seamWalksLineage
    , profileOf
    , seamPoint
    , boundPoint

      -- * The operations
    , outputs
    , protocolParameters
    , tip
    , networkTime
    , servedNetwork
    , scriptRegistered
    , mintRecord
    , history
    , inclusion
    , transactions
    , lineage

      -- * What a read answers
    , ReadRefusal (..)
    , OutputsAnswerOf
    , ProtocolParametersAnswerOf
    , NetworkTimeAnswerOf
    ) where

import Control.Concurrent.STM
    ( TVar
    , atomically
    , modifyTVar'
    , newTVarIO
    , readTVar
    , retry
    , writeTVar
    )
import Control.Exception (bracket, finally)
import Control.Monad (when)
import Crypto.Hash (Blake2b_256, Digest, digestFromByteString, hash)
import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NE
import Data.Text (Text)
import Lockness.Seam.Capability
    ( BindingOf
    , Capability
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
    , reflectSession
    , satisfy
    )
import Lockness.Seam.Objects
    ( AcquireAt (..)
    , Acquisition (..)
    , Binding (..)
    , CapabilityProfile (..)
    , ChainPoint
    , EraHistoryEvidence
    , EvidenceKind (..)
    , HistoryAnswer
    , HistoryRequest
    , InclusionAnswer
    , InclusionRequest (..)
    , LineageAnswer
    , LineageRequest
    , MintRecordAnswer
    , MintRecordRequest
    , Network
    , NetworkTime
    , OperationAnswer (..)
    , OperationName (..)
    , OutputEntry
    , OutputsRequest
    , ProtocolParameters
    , ProtocolParametersEvidence
    , ProtocolParametersRequest
    , Refusal (..)
    , ScriptRegisteredAnswer
    , ScriptRegisteredRequest
    , ServedNetworkAnswer
    , ServedNetworkRequest
    , Session (..)
    , SessionEndedRefusal (..)
    , TipAnswer
    , TipRequest
    , TransactionBody (..)
    , TransactionsAnswer
    , TransactionsRequest (..)
    , TreeEvidence (..)
    , TreeEvidenceKind (..)
    , TxId (..)
    , TxMaterial (..)
    , UnavailablePointRefusal (..)
    )
import Lockness.Seam.Objects qualified as Objects
import Lockness.Seam.Provider (Exchange (..), Provider (..))

-- ---------------------------------------------------------------------
-- Refusals

-- | Why a session was not opened.
data OpenRefusal
    = -- | the provider refused the acquisition, with the refusal it gave
      RefusedAcquisition Refusal
    | {- | the provider's declaration lacks capabilities the consumer
      requires: each one, snapshot first
      -}
      MissingCapabilities (NonEmpty Capability)
    | -- | the provider's declaration contradicts itself
      InvalidDeclaration DeclarationFault
    | {- | the acquisition asked for a named point and the session is not bound
      there: the point asked and the binding of the session
      -}
      AcquiredElsewhere ChainPoint Binding
    deriving stock (Eq, Show)

-- | Why a read has no answer.
data ReadRefusal
    = -- | the provider refused, with the refusal it gave
      Refused Refusal
    | {- | the provider answered for another session: the session's id and
      the one the answer names
      -}
      ForeignSession Text Text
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
    deriving stock (Eq, Show)

-- ---------------------------------------------------------------------
-- The session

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

{- | An open session, typed by the profile its provider declared. Its
operations are the fields; each reaches the provider once, and none after
the scope of 'openSession' has ended.
-}
data Seam (p :: Profile) = Seam
    { seamId :: Text
    -- ^ the session the reads belong to
    , seamNetwork :: Network
    -- ^ the network of the session
    , seamWalksLineage :: Bool
    -- ^ whether a @lineage@ answer may go beyond the first link
    , profileOf :: SProfile p
    -- ^ the profile of the provider, as a value
    , seamBound :: BindingOf p
    , outputs :: OutputsRequest -> Reading (OutputsAnswerOf p)
    -- ^ the outputs operation
    , protocolParameters
        :: ProtocolParametersRequest
        -> Reading (ProtocolParametersAnswerOf p)
    -- ^ the protocol-parameters operation
    , tip :: TipRequest -> Reading TipAnswer
    -- ^ the tip operation
    , networkTime
        :: Objects.NetworkTimeRequest -> Reading (NetworkTimeAnswerOf p)
    -- ^ the network-time operation
    , servedNetwork :: ServedNetworkRequest -> Reading ServedNetworkAnswer
    -- ^ the served-network operation
    , scriptRegistered
        :: ScriptRegisteredRequest -> Reading ScriptRegisteredAnswer
    -- ^ the script-registered operation
    , mintRecord :: MintRecordRequest -> Reading MintRecordAnswer
    -- ^ the mint-record operation
    , history :: HistoryRequest -> Reading HistoryAnswer
    -- ^ the history operation
    , inclusion :: InclusionRequest -> Reading InclusionAnswer
    -- ^ the inclusion operation
    , transactions :: TransactionsRequest -> Reading TransactionsAnswer
    -- ^ the transactions operation
    , lineage :: LineageRequest -> Reading LineageAnswer
    -- ^ the lineage operation
    }

-- | The point of a session, when its profile binds points.
seamPoint :: Seam p -> Maybe ChainPoint
seamPoint seam = case profileOf seam of
    SUnbound -> Nothing
    SBound _ -> Just (seamBound seam)

{- | The point a session is bound to. It exists only for a session whose
profile binds points: for a session of any other profile it does not
type-check.
-}
boundPoint :: Seam ('Profile 'True ks) -> ChainPoint
boundPoint = seamBound

-- ---------------------------------------------------------------------
-- Opening

{- | Open a session on a provider for the code of a consumer.

The continuation is written for any profile that satisfies the
requirement. When the declaration of the provider does not, the result is
'MissingCapabilities' and the provider has seen the acquisition and nothing
else; the session is released. The session is released when the
continuation ends, however it ends.
-}
openSession
    :: forall r a
     . SRequirement r
    -> Provider
    -> Acquisition
    -> ( forall b ks
          . (Satisfies r ('Profile b ks))
         => Seam ('Profile b ks)
         -> IO a
       )
    -> IO (Either OpenRefusal a)
openSession requirement provider acquisition use = do
    ended <- newScope
    -- from the moment the provider hands a session over, it is released
    -- once, whichever way the code below ends
    bracket (providerAcquire provider acquisition) (release ended) $ \case
        Left refusal -> pure (Left (RefusedAcquisition refusal))
        Right (session, exchange) -> case reflectSession session of
            Left fault -> pure (Left (InvalidDeclaration fault))
            Right (Declaration profile bound)
                | Just elsewhere <- boundElsewhere acquisition session ->
                    pure (Left elsewhere)
                | otherwise -> case profile of
                    SUnbound ->
                        decide SFalse noKinds profile bound session exchange ended
                    SBound kinds ->
                        decide STrue kinds profile bound session exchange ended
  where
    release ended = \case
        Left _ -> pure ()
        -- the wait for the reads in flight can be interrupted: the session
        -- is released whichever way it ends
        Right (_, exchange) ->
            endScope ended `finally` exchangeRelease exchange
    decide
        :: SBool b
        -> SKinds ks
        -> SProfile ('Profile b ks)
        -> BindingOf ('Profile b ks)
        -> Session
        -> Exchange
        -> Scope
        -> IO (Either OpenRefusal a)
    decide binds kinds profile bound session exchange ended =
        case satisfy requirement binds kinds of
            Left missing -> pure (Left (MissingCapabilities missing))
            Right Dict ->
                Right <$> use (assemble session exchange ended profile bound)

-- ---------------------------------------------------------------------
-- Assembling the session

data Context = Context
    { contextSession :: Session
    , contextScope :: Scope
    }

assemble
    :: Session
    -> Exchange
    -> Scope
    -> SProfile p
    -> BindingOf p
    -> Seam p
assemble session exchange ended profile bound =
    Seam
        { seamId = sessionId session
        , seamNetwork = sessionNetwork session
        , seamWalksLineage =
            profileWalksLineage (sessionProfile session)
        , profileOf = profile
        , seamBound = bound
        , outputs =
            reading context (exchangeOutputs exchange) $ \_ ->
                evidenced profile treeEvidenceKind
        , protocolParameters =
            reading context (exchangeProtocolParameters exchange) $ \_ ->
                evidenced profile (const ProtocolParametersKind)
        , tip = reading context (exchangeTip exchange) (const Right)
        , networkTime =
            reading context (exchangeNetworkTime exchange) $ \_ ->
                evidenced profile (const EraHistoryKind)
        , servedNetwork =
            reading context (exchangeServedNetwork exchange) (const Right)
        , scriptRegistered =
            reading
                context
                (exchangeScriptRegistered exchange)
                (const Right)
        , mintRecord =
            reading context (exchangeMintRecord exchange) (const Right)
        , history =
            reading context (exchangeHistory exchange) (const Right)
        , inclusion =
            reading
                context
                (exchangeInclusion exchange)
                (entries OperationInclusion (NE.length . inclusionTxIds))
        , transactions =
            reading
                context
                (exchangeTransactions exchange)
                ( \request answer ->
                    entries
                        OperationTransactions
                        (NE.length . transactionsTxIds)
                        request
                        answer
                        >>= bodiesAsked request
                )
        , lineage =
            reading context (exchangeLineage exchange) (const Right)
        }
  where
    context = Context session ended

treeEvidenceKind :: TreeEvidence -> EvidenceKind
treeEvidenceKind evidence = case treeKind evidence of
    TreeAddressMembership -> AddressMembership
    TreeAddressCompleteness -> AddressCompleteness
    TreeAssetMembership -> AssetMembership
    TreeAssetCompleteness -> AssetCompleteness

{- | One operation of the session: refuse when the scope is over, ask the
provider, and refuse an answer for another session or one the operation's
own check refuses.
-}
reading
    :: Context
    -> (request -> IO (Either Refusal (OperationAnswer value witness)))
    -> ( request
         -> OperationAnswer value witness
         -> Either ReadRefusal (OperationAnswer value witness')
       )
    -> request
    -> Reading (OperationAnswer value witness')
reading Context{contextSession, contextScope} call check request =
    withRead
        contextScope
        (pure (Left (Refused (sessionOver contextSession))))
        $ do
            answered <- call request
            pure $ case answered of
                Left refusal -> Left (Refused refusal)
                Right answer
                    | answerSession answer /= sessionId contextSession ->
                        Left
                            ( ForeignSession
                                (sessionId contextSession)
                                (answerSession answer)
                            )
                    | otherwise -> check request answer

{- | What a read of a session that is over answers: the refusal of a bound
session echoes its point, that of an unbound session names it.
-}
sessionOver :: Session -> Refusal
sessionOver Session{sessionId, sessionNetwork, sessionBinding} =
    case sessionBinding of
        Objects.Bound point ->
            RefuseUnavailablePoint
                UnavailablePointRefusal
                    { unavailableNetwork = sessionNetwork
                    , unavailablePoint = point
                    }
        Objects.Unbound ->
            RefuseSessionEnded SessionEndedRefusal{endedSessionId = sessionId}

-- | The answer has one entry per requested id.
entries
    :: OperationName
    -> (request -> Int)
    -> request
    -> OperationAnswer (NonEmpty entry) ()
    -> Either ReadRefusal (OperationAnswer (NonEmpty entry) ())
entries operation requested request answer
    | asked == answered = Right answer
    | otherwise = Left (WrongEntryCount operation asked answered)
  where
    asked = requested request
    answered = NE.length (answerValue answer)

-- | Keep the witness, as evidence of the kinds the profile declares.
evidenced
    :: SProfile p
    -> (e -> EvidenceKind)
    -> OperationAnswer value (Maybe (NonEmpty e))
    -> Either
        ReadRefusal
        (OperationAnswer value (Maybe (NonEmpty (Evidence p e))))
evidenced profile kindOf answer = do
    witness <- traverse (traverse declared) (answerWitness answer)
    pure answer{answerWitness = witness}
  where
    declared e =
        maybe
            (Left (UndeclaredEvidence (kindOf e)))
            Right
            (declare profile (kindOf e) e)

{- | An acquisition at a named point is answered by a session bound at
exactly that point: another point, another block of the slot, or no
binding at all is a session that is not the one asked for.
-}
boundElsewhere :: Acquisition -> Session -> Maybe OpenRefusal
boundElsewhere Acquisition{acquireAt} Session{sessionBinding} =
    case acquireAt of
        AtLatest -> Nothing
        AtPoint asked
            | sessionBinding == Bound asked -> Nothing
            | otherwise -> Just (AcquiredElsewhere asked sessionBinding)

-- ---------------------------------------------------------------------
-- The scope of a session

{- | Whether a session is open and how many reads are inside the provider.
Ending the scope and a read are ordered by it: a read that is admitted
completes before the session is released, and a read that is not admitted
is refused without touching the provider.
-}
data Scope = Scope
    { scopeOpen :: TVar Bool
    , scopeReading :: TVar Int
    }

newScope :: IO Scope
newScope = Scope <$> newTVarIO True <*> newTVarIO 0

{- | End the scope: refuse every read that has not started, then wait for
the reads that have, which complete first.
-}
endScope :: Scope -> IO ()
endScope Scope{scopeOpen, scopeReading} = do
    atomically (writeTVar scopeOpen False)
    atomically (readTVar scopeReading >>= \n -> when (n /= 0) retry)

{- | Run a read inside the scope, or the refusal when the scope is over. The
read is counted from before it starts to after it ends, however it ends.
-}
withRead :: Scope -> IO a -> IO a -> IO a
withRead Scope{scopeOpen, scopeReading} over run =
    bracket admit leave $ \admitted -> if admitted then run else over
  where
    admit = atomically $ do
        open <- readTVar scopeOpen
        when open (modifyTVar' scopeReading (+ 1))
        pure open
    leave admitted =
        when admitted (atomically (modifyTVar' scopeReading (subtract 1)))

{- | The body of each transaction answered hashes to the id requested at its
position: the format defines a transaction id as the blake2b-256 hash of the
body, so this checks that the provider answered what was asked. It says
nothing of whether the transaction is valid or in the chain.
-}
bodiesAsked
    :: TransactionsRequest
    -> TransactionsAnswer
    -> Either ReadRefusal TransactionsAnswer
bodiesAsked request answer =
    case [ position
         | (position, TxId asked, material) <-
            zip3
                [0 ..]
                (NE.toList (transactionsTxIds request))
                (NE.toList (answerValue answer))
         , not (hashesTo asked (txBody material))
         ] of
        position : _ -> Left (EntryNotAsked OperationTransactions position)
        [] -> Right answer
  where
    hashesTo asked (TransactionBody body) =
        digestFromByteString asked == Just (hash body :: Digest Blake2b_256)
