{- |
Module      : Lockness.Seam.Memory
Description : An in-memory provider that counts what it receives
Copyright   : (c) lambdasistemi, 2026
License     : Apache-2.0

The providers of the tests of the typed interface. The objects they serve
are decoded from the pinned corpus; a provider is a declaration (a session
object), the answers it gives and a record of every acquisition, every
operation request and every release it receives.
-}
module Lockness.Seam.Memory
    ( -- * Objects of the corpus
      Fixtures (..)
    , loadFixtures
    , operations
    , operationOf
    , answerOf
    , withSessionId

      -- * A provider
    , Script (..)
    , scriptFor
    , ask
    , forgetEvidence
    , withFixtures
    , requestFor
    , answerFrom
    , Memory (..)
    , memory
    , Event (..)
    , events
    , requestsReceived
    , acquisitionsReceived
    , releases

      -- * Declarations
    , declaring
    , declaringKinds
    ) where

import Control.Monad (forM)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.List.NonEmpty (NonEmpty)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Lockness.Seam.Capability (Evidence, evidencePayload)
import Lockness.Seam.Codec
    ( Codec
    , DecodeError (..)
    , answerCodec
    , decode
    , receivedValue
    , refusalCodec
    , requestCodec
    , sessionCodec
    )
import Lockness.Seam.Corpus (Corpus, exampleBytes)
import Lockness.Seam.Objects
import Lockness.Seam.Provider (Exchange (..), Provider (..))
import Lockness.Seam.Session
import Test.Hspec (Spec, expectationFailure, it)

-- | The objects of the corpus the tests start from.
data Fixtures = Fixtures
    { fixtureLayerZero :: Session
    -- ^ @session-layer-zero@
    , fixtureBound :: Session
    -- ^ @session-bound@
    , fixtureRequests :: [(OperationName, Request)]
    -- ^ one request of each operation
    , fixtureAnswers :: [(OperationName, Answer)]
    -- ^ one answer of each operation
    , fixtureRefusals :: [(String, Refusal)]
    -- ^ the refusals, by the name of their example
    , fixturePoint :: ChainPoint
    -- ^ the point of @session-bound@
    }

-- | The operations, in the order of the format.
operations :: [OperationName]
operations = [minBound .. maxBound]

-- | The operation a request is the input of, unless it is an acquisition.
operationOf :: Request -> Maybe OperationName
operationOf = \case
    RequestAcquire _ -> Nothing
    RequestOutputs _ -> Just OperationOutputs
    RequestProtocolParameters _ -> Just OperationProtocolParameters
    RequestTip _ -> Just OperationTip
    RequestNetworkTime _ -> Just OperationNetworkTime
    RequestServedNetwork _ -> Just OperationServedNetwork
    RequestScriptRegistered _ -> Just OperationScriptRegistered
    RequestMintRecord _ -> Just OperationMintRecord
    RequestHistory _ -> Just OperationHistory
    RequestInclusion _ -> Just OperationInclusion
    RequestTransactions _ -> Just OperationTransactions
    RequestLineage _ -> Just OperationLineage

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

-- | The answer, naming another session.
withSessionId :: Text -> Answer -> Answer
withSessionId sid = \case
    AnswerOutputs a -> AnswerOutputs a{answerSession = sid}
    AnswerProtocolParameters a ->
        AnswerProtocolParameters a{answerSession = sid}
    AnswerTip a -> AnswerTip a{answerSession = sid}
    AnswerNetworkTime a -> AnswerNetworkTime a{answerSession = sid}
    AnswerServedNetwork a -> AnswerServedNetwork a{answerSession = sid}
    AnswerScriptRegistered a ->
        AnswerScriptRegistered a{answerSession = sid}
    AnswerMintRecord a -> AnswerMintRecord a{answerSession = sid}
    AnswerHistory a -> AnswerHistory a{answerSession = sid}
    AnswerInclusion a -> AnswerInclusion a{answerSession = sid}
    AnswerTransactions a -> AnswerTransactions a{answerSession = sid}
    AnswerLineage a -> AnswerLineage a{answerSession = sid}

-- | Read the objects the tests use from the corpus.
loadFixtures :: Corpus -> Either String Fixtures
loadFixtures corpus = do
    layerZero <- object sessionCodec "session-layer-zero"
    bound <- object sessionCodec "session-bound"
    requests <- forM requestExamples $ \(name, example) -> do
        request <- object requestCodec example
        pure (name, request)
    answers <- forM answerExamples $ \(name, example) -> do
        answer <- object answerCodec example
        pure (name, answer)
    refusals <- forM refusalExamples $ \example -> do
        refusal <- object refusalCodec example
        pure (example, refusal)
    point <- case sessionBinding bound of
        Bound p -> Right p
        Unbound -> Left "session-bound is not bound"
    pure
        Fixtures
            { fixtureLayerZero = layerZero
            , fixtureBound = bound
            , fixtureRequests = requests
            , fixtureAnswers = answers
            , fixtureRefusals = refusals
            , fixturePoint = point
            }
  where
    object :: Codec a -> String -> Either String a
    object codec name = do
        let path = "valid/" <> name <> ".cbor"
        bytes <-
            maybe (Left ("no example " <> path)) Right $
                exampleBytes corpus path
        either
            (\(DecodeError why) -> Left (path <> ": " <> T.unpack why))
            (Right . receivedValue)
            (decode codec bytes)
    requestExamples =
        [ (OperationOutputs, "request-outputs-address")
        , (OperationProtocolParameters, "request-protocol-parameters")
        , (OperationTip, "request-tip")
        , (OperationNetworkTime, "request-network-time")
        , (OperationServedNetwork, "request-served-network")
        , (OperationScriptRegistered, "request-script-registered")
        , (OperationMintRecord, "request-mint-record")
        , (OperationHistory, "request-history")
        , (OperationInclusion, "request-inclusion")
        , (OperationTransactions, "request-transactions")
        , (OperationLineage, "request-lineage")
        ]
    answerExamples =
        [ (OperationOutputs, "answer-outputs-bound-witness")
        , (OperationProtocolParameters, "answer-protocol-parameters-witness")
        , (OperationTip, "answer-tip")
        , (OperationNetworkTime, "answer-network-time-witness")
        , (OperationServedNetwork, "answer-served-network")
        , (OperationScriptRegistered, "answer-script-registered")
        , (OperationMintRecord, "answer-mint-record")
        , (OperationHistory, "answer-history")
        , (OperationInclusion, "answer-inclusion")
        , (OperationTransactions, "answer-transactions")
        , (OperationLineage, "answer-lineage")
        ]
    refusalExamples =
        [ "refusal-unavailable-point"
        , "refusal-wrong-network"
        , "refusal-unavailable"
        ]

-- | What a provider declares and what it answers.
data Script = Script
    { scriptSession :: Session
    -- ^ the declaration: what an acquisition answers with
    , scriptAcquisition :: Maybe Refusal
    -- ^ refuse every acquisition with this
    , scriptAnswers :: [(OperationName, Answer)]
    -- ^ the answer of each operation; the session id is the session's
    , scriptDuring :: IO ()
    {- ^ run inside every request, after it is recorded and before it is
    answered: a provider that takes its time
    -}
    }

{- | A script that answers every operation with the fixture answer, naming
the session it declares.
-}
scriptFor :: Fixtures -> Session -> Script
scriptFor fixtures session =
    Script
        { scriptSession = session
        , scriptAcquisition = Nothing
        , scriptDuring = pure ()
        , scriptAnswers =
            [ (operation, withSessionId (sessionId session) answer)
            | (operation, answer) <- fixtureAnswers fixtures
            ]
        }

-- | The declaration of a session with another profile and binding.
declaring :: CapabilityProfile -> Binding -> Session -> Session
declaring profile binding session =
    session{sessionProfile = profile, sessionBinding = binding}

{- | The session with a profile that binds points and serves the given
kinds, bound where the session already is, or at the point given.
-}
declaringKinds :: ChainPoint -> [EvidenceKind] -> Session -> Session
declaringKinds point kinds =
    declaring
        CapabilityProfile
            { profileBindsPoints = True
            , profileEvidence = kinds
            , profileWalksLineage = True
            }
        (Bound point)

-- | A provider that records what it receives.
data Memory = Memory
    { memoryProvider :: Provider
    , memoryAcquired :: IORef [Acquisition]
    , memoryReceived :: IORef [Request]
    , memoryReleased :: IORef Int
    , memoryEvents :: IORef [Event]
    }

-- | The operation requests a provider received, in order.
requestsReceived :: Memory -> IO [Request]
requestsReceived = fmap reverse . readIORef . memoryReceived

-- | The acquisitions a provider received, in order.
acquisitionsReceived :: Memory -> IO [Acquisition]
acquisitionsReceived = fmap reverse . readIORef . memoryAcquired

-- | What happened at a provider, in order.
data Event
    = Acquired
    | Requested (Maybe OperationName)
    | Answered (Maybe OperationName)
    | Released
    deriving stock (Eq, Show)

-- | Everything that happened at a provider, in order.
events :: Memory -> IO [Event]
events = fmap reverse . readIORef . memoryEvents

-- | How many times a provider was told a session is over.
releases :: Memory -> IO Int
releases = readIORef . memoryReleased

-- | A provider that serves a script and records what it receives.
memory :: Script -> IO Memory
memory script = do
    acquired <- newIORef []
    received <- newIORef []
    released <- newIORef 0
    logged <- newIORef []
    let push ref x = atomicModifyIORef' ref (\xs -> (x : xs, ()))
        note = push logged
    let serve
            :: (request -> Request)
            -> (Answer -> Maybe answer)
            -> request
            -> IO (Either Refusal answer)
        serve wrap select request = do
            push received (wrap request)
            note (Requested (operationOf (wrap request)))
            scriptDuring script
            note (Answered (operationOf (wrap request)))
            pure $ case lookup' (wrap request) of
                Nothing ->
                    Left
                        ( RefuseUnavailable
                            UnavailableRefusal{unavailableReason = "no answer"}
                        )
                Just answer -> maybe (Left mismatch) Right (select answer)
        lookup' request = do
            operation <- operationOf request
            lookup operation (scriptAnswers script)
        mismatch =
            RefuseUnavailable
                UnavailableRefusal{unavailableReason = "another operation"}
        exchange =
            Exchange
                { exchangeOutputs =
                    serve RequestOutputs $ \case
                        AnswerOutputs a -> Just a
                        _ -> Nothing
                , exchangeProtocolParameters =
                    serve RequestProtocolParameters $ \case
                        AnswerProtocolParameters a -> Just a
                        _ -> Nothing
                , exchangeTip =
                    serve RequestTip $ \case
                        AnswerTip a -> Just a
                        _ -> Nothing
                , exchangeNetworkTime =
                    serve RequestNetworkTime $ \case
                        AnswerNetworkTime a -> Just a
                        _ -> Nothing
                , exchangeServedNetwork =
                    serve RequestServedNetwork $ \case
                        AnswerServedNetwork a -> Just a
                        _ -> Nothing
                , exchangeScriptRegistered =
                    serve RequestScriptRegistered $ \case
                        AnswerScriptRegistered a -> Just a
                        _ -> Nothing
                , exchangeMintRecord =
                    serve RequestMintRecord $ \case
                        AnswerMintRecord a -> Just a
                        _ -> Nothing
                , exchangeHistory =
                    serve RequestHistory $ \case
                        AnswerHistory a -> Just a
                        _ -> Nothing
                , exchangeInclusion =
                    serve RequestInclusion $ \case
                        AnswerInclusion a -> Just a
                        _ -> Nothing
                , exchangeTransactions =
                    serve RequestTransactions $ \case
                        AnswerTransactions a -> Just a
                        _ -> Nothing
                , exchangeLineage =
                    serve RequestLineage $ \case
                        AnswerLineage a -> Just a
                        _ -> Nothing
                , exchangeRelease =
                    note Released >> atomicModifyIORef' released (\n -> (n + 1, ()))
                }
        provider =
            Provider
                { providerAcquire = \acquisition -> do
                    push acquired acquisition
                    note Acquired
                    pure $ case scriptAcquisition script of
                        Just refusal -> Left refusal
                        Nothing -> Right (scriptSession script, exchange)
                }
    pure
        Memory
            { memoryProvider = provider
            , memoryAcquired = acquired
            , memoryReceived = received
            , memoryReleased = released
            , memoryEvents = logged
            }

-- | The witness of an answer as the provider served it.
forgetEvidence
    :: OperationAnswer value (Maybe (NonEmpty (Evidence p e)))
    -> OperationAnswer value (Maybe (NonEmpty e))
forgetEvidence answer =
    answer
        { answerWitness = fmap (fmap evidencePayload) (answerWitness answer)
        }

{- | Make a request of any operation to a session and give the answer back
as the provider served it. An acquisition is not an operation of a
session.
-}
ask :: Seam p -> Request -> IO (Either ReadRefusal Answer)
ask seam = \case
    RequestAcquire _ -> pure (Left (Refused notAnOperation))
    RequestOutputs q ->
        fmap (AnswerOutputs . forgetEvidence) <$> outputs seam q
    RequestProtocolParameters q ->
        fmap (AnswerProtocolParameters . forgetEvidence)
            <$> protocolParameters seam q
    RequestTip q -> fmap AnswerTip <$> tip seam q
    RequestNetworkTime q ->
        fmap (AnswerNetworkTime . forgetEvidence) <$> networkTime seam q
    RequestServedNetwork q ->
        fmap AnswerServedNetwork <$> servedNetwork seam q
    RequestScriptRegistered q ->
        fmap AnswerScriptRegistered <$> scriptRegistered seam q
    RequestMintRecord q -> fmap AnswerMintRecord <$> mintRecord seam q
    RequestHistory q -> fmap AnswerHistory <$> history seam q
    RequestInclusion q -> fmap AnswerInclusion <$> inclusion seam q
    RequestTransactions q ->
        fmap AnswerTransactions <$> transactions seam q
    RequestLineage q -> fmap AnswerLineage <$> lineage seam q
  where
    notAnOperation =
        RefuseUnavailable
            UnavailableRefusal{unavailableReason = "an acquisition"}

-- | A group that needs the objects of the corpus fails without them.
withFixtures :: Either String Corpus -> (Fixtures -> Spec) -> Spec
withFixtures loaded k = case loaded >>= loadFixtures of
    Left why -> it "the corpus objects are available" (expectationFailure why)
    Right fixtures -> k fixtures

-- | The request of an operation: the corpus has one for each.
requestFor :: Fixtures -> OperationName -> Request
requestFor fixtures operation =
    fromMaybe
        (error ("no request of " <> show operation))
        (lookup operation (fixtureRequests fixtures))

-- | The answer a script gives to an operation.
answerFrom :: Script -> OperationName -> Answer
answerFrom script operation =
    fromMaybe
        (error ("no answer of " <> show operation))
        (lookup operation (scriptAnswers script))
