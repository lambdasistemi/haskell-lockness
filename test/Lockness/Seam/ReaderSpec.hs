{-# LANGUAGE DataKinds #-}
{-# LANGUAGE RankNTypes #-}

module Lockness.Seam.ReaderSpec (spec) where

import Control.Monad (forM_)
import Data.Bifunctor (bimap)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE
import Lockness.Seam.Capability
import Lockness.Seam.Memory
import Lockness.Seam.Objects
import Lockness.Seam.Provider (Provider (..))
import Lockness.Seam.Reader
import Test.Hspec
    ( Spec
    , describe
    , expectationFailure
    , it
    , shouldBe
    )

spec :: Spec
spec = describe "Lockness.Seam.Reader" $ do
    describe "points" statePoints
    describe "points-held" heldPoints
    describe "profile" profileQuery
    describe "rules" rules
    describe "in-process" inProcess

network :: Network
network = fixtureNetwork fixtures

-- | The seven state reads of the format.
stateOperations :: [OperationName]
stateOperations =
    [ OperationOutputs
    , OperationProtocolParameters
    , OperationNetworkTime
    , OperationScriptRegistered
    , OperationMintRecord
    , OperationHistory
    , OperationInclusion
    ]

-- | Every operation a reader reads: the profile is asked once, by 'withProvider'.
readOperations :: [OperationName]
readOperations = filter (/= OperationProfile) operations

-- | The request of an operation, standing at the given point.
requestAt :: ReadAt -> OperationName -> Request
requestAt at operation = case requestFor operation of
    RequestOutputs r -> RequestOutputs r{outputsAt = at}
    RequestProtocolParameters r -> RequestProtocolParameters r{protocolParametersAt = at}
    RequestNetworkTime r -> RequestNetworkTime r{networkTimeAt = at}
    RequestScriptRegistered r -> RequestScriptRegistered r{scriptRegisteredAt = at}
    RequestMintRecord r -> RequestMintRecord r{mintRecordAt = at}
    RequestHistory r -> RequestHistory r{historyAt = at}
    RequestInclusion r -> RequestInclusion r{inclusionAt = at}
    other -> other

-- | The network and the point an answer says it was read at.
boundOf :: Answer -> Maybe (Network, ReadAt)
boundOf = \case
    AnswerOutputs a -> Just (answerNetwork a, answerAt a)
    AnswerProtocolParameters a -> Just (answerNetwork a, answerAt a)
    AnswerNetworkTime a -> Just (answerNetwork a, answerAt a)
    AnswerScriptRegistered a -> Just (answerNetwork a, answerAt a)
    AnswerMintRecord a -> Just (answerNetwork a, answerAt a)
    AnswerHistory a -> Just (answerNetwork a, answerAt a)
    AnswerInclusion a -> Just (answerNetwork a, answerAt a)
    AnswerTransactions a -> Just (answerNetwork a, answerAt a)
    AnswerLineage a -> Just (answerNetwork a, answerAt a)
    AnswerTip a -> Just (answerNetwork a, answerAt a)
    AnswerServedNetwork a -> Just (answerNetwork a, answerAt a)
    AnswerProfile a -> Just (answerNetwork a, answerAt a)
    AnswerPoints a -> Just (answerNetwork a, answerAt a)

{- | Run code for a provider that declared a profile reading at named points:
the consumer required it, so the code may name a point.
-}
onBinding
    :: Provider
    -> (forall ks. Reader ('Profile 'True ks) -> IO a)
    -> IO a
onBinding provider use =
    withProvider needSnapshot network provider use
        >>= either (fail . show) pure

onAny :: Provider -> (forall p. Reader p -> IO a) -> IO a
onAny provider use =
    withProvider needNothing network provider use
        >>= either (fail . show) pure

-- ---------------------------------------------------------------------
-- Row state-reads-take-point-or-tip

statePoints :: Spec
statePoints = do
    forM_ stateOperations $ \operation -> do
        it
            ( show operation
                <> ": a named point reaches the provider as that point, and the answer states it"
            )
            $ do
                let named = [fixturePoint fixtures, fixtureOtherPoint fixtures]
                p <- memory (serving bindingProfile)
                answers <- onBinding (memoryProvider p) $ \reader ->
                    traverse
                        (\point -> ask reader (requestAt (AtPoint point) operation))
                        named
                requests <- requestsReceived p
                requests
                    `shouldBe` ( RequestProfile (ProfileRequest network)
                                    : [requestAt (AtPoint point) operation | point <- named]
                               )
                map (fmap boundOf) answers
                    `shouldBe` [Right (Just (network, AtPoint point)) | point <- named]
        it (show operation <> ": the tip reaches the provider as the tip") $ do
            p <- memory (serving bindingProfile)
            _ <- onBinding (memoryProvider p) $ \reader ->
                ask reader (requestAt AtTip operation)
            requests <- requestsReceived p
            drop 1 requests `shouldBe` [requestAt AtTip operation]
        it
            ( show operation
                <> ": a provider that reads at no named point answers the tip, and says so"
            )
            $ do
                p <- memory (serving layerZeroProfile)
                answer <- onAny (memoryProvider p) $ \reader ->
                    askAtTip reader (requestAt AtTip operation)
                fmap boundOf answer `shouldBe` Right (Just (network, AtTip))
    it "a read carries the network the reader was made for" $ do
        let other = Network 7
        p <- memory (serving bindingProfile)
        _ <-
            withProvider needSnapshot other (memoryProvider p) $ \reader ->
                ask
                    reader
                    (requestAt (AtPoint (fixturePoint fixtures)) OperationOutputs)
        requests <- requestsReceived p
        requests
            `shouldBe` [ RequestProfile (ProfileRequest other)
                       , case requestAt (AtPoint (fixturePoint fixtures)) OperationOutputs of
                            RequestOutputs r -> RequestOutputs r{outputsNetwork = other}
                            x -> x
                       ]
    forM_ (filter (`notElem` stateOperations) readOperations) $ \operation ->
        it
            ( show operation
                <> ": the answer states its network and the point it was read at, though the request names none"
            )
            $ do
                p <- memory (serving bindingProfile)
                answer <- onBinding (memoryProvider p) $ \reader ->
                    ask reader (requestFor operation)
                fmap boundOf answer
                    `shouldBe` Right (Just (network, AtPoint (fixturePoint fixtures)))
    it "archive reads and provider reads carry no point in the request" $ do
        p <- memory (serving bindingProfile)
        _ <- onBinding (memoryProvider p) $ \reader -> do
            _ <- ask reader (requestFor OperationTransactions)
            _ <- ask reader (requestFor OperationLineage)
            _ <- ask reader (requestFor OperationTip)
            ask reader (requestFor OperationServedNetwork)
        requests <- requestsReceived p
        drop 1 requests
            `shouldBe` map
                requestFor
                [ OperationTransactions
                , OperationLineage
                , OperationTip
                , OperationServedNetwork
                ]

-- ---------------------------------------------------------------------
-- Row points-held

heldPoints :: Spec
heldPoints = do
    it
        "answers every held point with its since-moved and next-move, both intact"
        $ do
            p <- memory (serving bindingProfile)
            answer <- onBinding (memoryProvider p) points
            fmap answerValue answer `shouldBe` Right (fixtureHeld fixtures)
            fmap answerNetwork answer `shouldBe` Right network
            -- two points, every value of the first different from the second
            map heldSinceMoved (fixtureHeld fixtures) `shouldBe` [7, 431]
            map (nextMoveBlocks . heldNextMove) (fixtureHeld fixtures)
                `shouldBe` [1, 12]
            map (nextMoveSeconds . heldNextMove) (fixtureHeld fixtures)
                `shouldBe` [20, 240]
            requests <- requestsReceived p
            drop 1 requests `shouldBe` [RequestPoints (PointsRequest network)]
    it
        "a provider that reads at no named point answers a list that is empty"
        $ do
            p <- memory (serving layerZeroProfile)
            answer <- onAny (memoryProvider p) points
            fmap answerValue answer `shouldBe` Right []
            fmap answerAt answer `shouldBe` Right AtTip
    it "a provider that reads at a named point may hold none" $ do
        p <-
            memory
                ( withAnswer
                    OperationPoints
                    ( \case
                        AnswerPoints a -> AnswerPoints a{answerValue = []}
                        other -> other
                    )
                    (serving bindingProfile)
                )
        answer <- onBinding (memoryProvider p) points
        fmap answerValue answer `shouldBe` Right []
    it
        "held points from a provider that reads at no named point are refused"
        $ do
            p <-
                memory
                    ( withAnswer
                        OperationPoints
                        ( \case
                            AnswerPoints a -> AnswerPoints a{answerValue = fixtureHeld fixtures}
                            other -> other
                        )
                        (serving layerZeroProfile)
                    )
            answer <- onAny (memoryProvider p) points
            answer `shouldBe` Left (HeldPointsWithoutBinding 2)
    it "a refusal of the points query is passed on by name" $ do
        let refusal =
                RefuseUnavailable UnavailableRefusal{unavailableReason = "restarting"}
        p <-
            memory
                (serving bindingProfile)
                    { scriptRespond = \case
                        RequestPoints _ -> Left refusal
                        other -> scriptRespond (serving bindingProfile) other
                    }
        answer <- onBinding (memoryProvider p) points
        answer `shouldBe` Left (Refused refusal)

-- ---------------------------------------------------------------------
-- Row profile and typed refusal before any read

profileQuery :: Spec
profileQuery = do
    it
        "asks the profile once and nothing else before the code of the consumer runs"
        $ do
            p <- memory (serving bindingProfile)
            _ <- onAny (memoryProvider p) (\_ -> pure ())
            requests <- requestsReceived p
            requests `shouldBe` [RequestProfile (ProfileRequest network)]
    it
        "a consumer that requires more than is declared gets a refusal naming every missing capability, before any read"
        $ do
            p <- memory (serving layerZeroProfile)
            let required =
                    andEvidence
                        SAssetCompleteness
                        (andEvidence SAddressMembership needSnapshot)
            answer <-
                withProvider required network (memoryProvider p) $
                    const (fail "the code of the consumer must not run" :: IO ())
            answer
                `shouldBe` Left
                    ( MissingCapabilities
                        ( SnapshotNotDeclared
                            :| [ EvidenceNotDeclared AddressMembership
                               , EvidenceNotDeclared AssetCompleteness
                               ]
                        )
                    )
            requests <- requestsReceived p
            requests `shouldBe` [RequestProfile (ProfileRequest network)]
    it
        "a provider that declares part of what is required is refused for the rest"
        $ do
            p <- memory (serving (profileOfKinds [AddressMembership]))
            let required =
                    andEvidence
                        SAssetCompleteness
                        (andEvidence SAddressMembership needSnapshot)
            answer <-
                withProvider required network (memoryProvider p) (\_ -> pure ())
            answer
                `shouldBe` Left
                    (MissingCapabilities (EvidenceNotDeclared AssetCompleteness :| []))
    it "a refusal of the profile query is passed on by name" $ do
        let refusal =
                RefuseWrongNetwork
                    WrongNetworkRefusal{wrongAsked = network, wrongServed = Network 9}
        p <-
            memory (serving bindingProfile){scriptRefuseProfile = Just refusal}
        answer <-
            withProvider needNothing network (memoryProvider p) (\_ -> pure ())
        answer `shouldBe` Left (RefusedProfile refusal)
        requests <- requestsReceived p
        requests `shouldBe` [RequestProfile (ProfileRequest network)]
    it "a declaration that contradicts itself is refused before any read" $ do
        forM_
            [
                ( profileOfKinds [AddressMembership, AddressMembership]
                , EvidenceListedTwice AddressMembership
                )
            ,
                ( layerZeroProfile{profileEvidence = [AssetMembership]}
                , EvidenceWithoutBinding
                )
            ]
            $ \(declared, fault) -> do
                p <- memory (serving declared)
                answer <-
                    withProvider needNothing network (memoryProvider p) (\_ -> pure ())
                answer `shouldBe` Left (InvalidDeclaration fault)
                requests <- requestsReceived p
                requests `shouldBe` [RequestProfile (ProfileRequest network)]
    it
        "the declared profile reaches the code of the consumer as a type and as a value"
        $ do
            p <-
                memory (serving (profileOfKinds [AssetMembership, EraHistoryKind]))
            seen <- onAny (memoryProvider p) $ \reader ->
                pure
                    ( declaredKinds (profileOf reader)
                    , readerNetwork reader
                    , readerWalksLineage reader
                    )
            seen `shouldBe` ([AssetMembership, EraHistoryKind], network, True)

-- ---------------------------------------------------------------------
-- Row rules: not held, bound elsewhere, undeclared evidence, witness at the tip

-- | A provider that behaves, except that one operation's answer is changed.
changing :: OperationName -> (Answer -> Answer) -> IO Memory
changing operation change =
    memory (withAnswer operation change (serving bindingProfile))

-- | Say another network or point in the answer of any operation.
rebound
    :: (Network -> Network) -> (ReadAt -> ReadAt) -> Answer -> Answer
rebound network' at' = \case
    AnswerOutputs a -> AnswerOutputs (go a)
    AnswerProtocolParameters a -> AnswerProtocolParameters (go a)
    AnswerNetworkTime a -> AnswerNetworkTime (go a)
    AnswerScriptRegistered a -> AnswerScriptRegistered (go a)
    AnswerMintRecord a -> AnswerMintRecord (go a)
    AnswerHistory a -> AnswerHistory (go a)
    AnswerInclusion a -> AnswerInclusion (go a)
    AnswerTransactions a -> AnswerTransactions (go a)
    AnswerLineage a -> AnswerLineage (go a)
    AnswerTip a -> AnswerTip (go a)
    AnswerServedNetwork a -> AnswerServedNetwork (go a)
    AnswerProfile a -> AnswerProfile (go a)
    AnswerPoints a -> AnswerPoints (go a)
  where
    go a =
        a
            { answerNetwork = network' (answerNetwork a)
            , answerAt = at' (answerAt a)
            }

rules :: Spec
rules = do
    let point = fixturePoint fixtures
    forM_ stateOperations $ \operation -> do
        it
            ( show operation
                <> ": a point the provider does not hold is refused by name"
            )
            $ do
                p <- memory (serving bindingProfile)
                answer <- onBinding (memoryProvider p) $ \reader ->
                    ask reader (requestAt (AtPoint (fixtureOtherSlot fixtures)) operation)
                answer
                    `shouldBe` Left
                        ( Refused
                            ( RefuseUnavailablePoint
                                UnavailablePointRefusal
                                    { unavailableNetwork = network
                                    , unavailablePoint = fixtureOtherSlot fixtures
                                    }
                            )
                        )
        forM_
            [ ("another block of the slot", fixtureSameSlot fixtures)
            , ("another slot", fixtureOtherSlot fixtures)
            , ("the other held point", fixtureOtherPoint fixtures)
            ]
            $ \(name, elsewhere) ->
                it
                    ( show operation
                        <> ": an answer bound to "
                        <> name
                        <> " is refused, never answered"
                    )
                    $ do
                        p <- changing operation (rebound id (const (AtPoint elsewhere)))
                        answer <- onBinding (memoryProvider p) $ \reader ->
                            ask reader (requestAt (AtPoint point) operation)
                        answer
                            `shouldBe` Left (AnswerBoundElsewhere (AtPoint point) (AtPoint elsewhere))
        it
            ( show operation
                <> ": an answer bound to the tip for a named point is refused"
            )
            $ do
                p <- changing operation (rebound id (const AtTip))
                answer <- onBinding (memoryProvider p) $ \reader ->
                    ask reader (requestAt (AtPoint point) operation)
                answer `shouldBe` Left (AnswerBoundElsewhere (AtPoint point) AtTip)
        it
            (show operation <> ": control: the answer bound as asked is answered")
            $ do
                p <- memory (serving bindingProfile)
                answer <- onBinding (memoryProvider p) $ \reader ->
                    ask reader (requestAt (AtPoint point) operation)
                fmap boundOf answer `shouldBe` Right (Just (network, AtPoint point))
    forM_ readOperations $ \operation ->
        it (show operation <> ": an answer for another network is refused") $ do
            p <- changing operation (rebound (const (Network 9)) id)
            answer <- onBinding (memoryProvider p) $ \reader ->
                ask reader (requestAt (AtPoint point) operation)
            answer `shouldBe` Left (AnswerForOtherNetwork network (Network 9))
    it
        "an archive or provider answer may be bound to any point, or to the tip unnamed"
        $ forM_ (filter (`notElem` stateOperations) readOperations)
        $ \operation ->
            forM_ [AtTip, AtPoint (fixtureSameSlot fixtures)] $ \at -> do
                p <- changing operation (rebound id (const at))
                answer <- onBinding (memoryProvider p) $ \reader ->
                    ask reader (requestFor operation)
                (operation, fmap boundOf answer)
                    `shouldBe` (operation, Right (Just (network, at)))
    it "the answer to the profile query for another network is refused" $ do
        p <-
            memory
                ( withAnswer
                    OperationProfile
                    (rebound (const (Network 9)) id)
                    (serving bindingProfile)
                )
        answer <-
            withProvider needNothing network (memoryProvider p) (\_ -> pure ())
        answer `shouldBe` Left (ProfileForOtherNetwork network (Network 9))
    it "a binding provider may answer a read at the tip at any point" $ do
        p <-
            changing
                OperationOutputs
                (rebound id (const (AtPoint (fixtureOtherPoint fixtures))))
        answer <- onBinding (memoryProvider p) $ \reader ->
            ask reader (requestAt AtTip OperationOutputs)
        fmap boundOf answer
            `shouldBe` Right (Just (network, AtPoint (fixtureOtherPoint fixtures)))
    it
        "a provider that reads at no named point answering a tip read with a point is refused"
        $ do
            p <-
                memory
                    ( withAnswer
                        OperationScriptRegistered
                        (rebound id (const (AtPoint point)))
                        (serving layerZeroProfile)
                    )
            answer <- onAny (memoryProvider p) $ \reader ->
                askAtTip reader (requestAt AtTip OperationScriptRegistered)
            answer `shouldBe` Left (PointFromUnbindingProvider point)
    forM_ (filter (`notElem` stateOperations) readOperations) $ \operation -> do
        it
            ( show operation
                <> ": a provider that reads at no named point answers at the unnamed tip, a named point is refused"
            )
            $ do
                p <-
                    memory
                        ( withAnswer
                            operation
                            (rebound id (const (AtPoint point)))
                            (serving layerZeroProfile)
                        )
                answer <- onAny (memoryProvider p) $ \reader ->
                    askAtTip reader (requestFor operation)
                answer `shouldBe` Left (PointFromUnbindingProvider point)
        it
            ( show operation
                <> ": control: a provider that reads at no named point answering at the unnamed tip is answered"
            )
            $ do
                p <- memory (serving layerZeroProfile)
                answer <- onAny (memoryProvider p) $ \reader ->
                    askAtTip reader (requestFor operation)
                fmap boundOf answer `shouldBe` Right (Just (network, AtTip))
    it
        "the answer to the profile query at a named point from a provider that reads at no named point is refused"
        $ do
            p <-
                memory
                    ( withAnswer
                        OperationProfile
                        (rebound id (const (AtPoint point)))
                        (serving layerZeroProfile)
                    )
            answer <-
                withProvider needNothing network (memoryProvider p) (\_ -> pure ())
            answer `shouldBe` Left (ProfileAtPointWithoutBinding point)
    it
        "control: the answer to the profile query at a named point from a binding provider is accepted"
        $ do
            p <-
                memory
                    ( withAnswer
                        OperationProfile
                        (rebound id (const (AtPoint point)))
                        (serving bindingProfile)
                    )
            answer <-
                withProvider needNothing network (memoryProvider p) (\_ -> pure ())
            answer `shouldBe` Right ()
    it
        "a served network that is not the network of its answer is refused"
        $ do
            p <-
                changing
                    OperationServedNetwork
                    ( \case
                        AnswerServedNetwork a ->
                            AnswerServedNetwork a{answerValue = Network 9}
                        other -> other
                    )
            answer <- onBinding (memoryProvider p) $ \reader ->
                ask reader (requestFor OperationServedNetwork)
            answer `shouldBe` Left (ServedNetworkContradicted network (Network 9))
    it "a witness on an answer bound to the tip is refused" $ do
        p <-
            changing
                OperationOutputs
                ( \case
                    AnswerOutputs a ->
                        AnswerOutputs
                            a{answerAt = AtTip, answerWitness = Just (fixtureEvidence fixtures)}
                    other -> other
                )
        answer <- onBinding (memoryProvider p) $ \reader ->
            ask reader (requestAt AtTip OperationOutputs)
        answer `shouldBe` Left (WitnessWithoutPoint OperationOutputs)
    it
        "control: the same witness on an answer bound to a point is carried untouched"
        $ do
            p <- memory (serving bindingProfile)
            answer <- onBinding (memoryProvider p) $ \reader ->
                ask reader (requestAt (AtPoint point) OperationOutputs)
            case answer of
                Right (AnswerOutputs a) ->
                    answerWitness a `shouldBe` Just (fixtureEvidence fixtures)
                other -> expectationFailure (show other)
    it
        "evidence of a kind the profile does not declare is refused, naming the kind"
        $ do
            p <-
                memory
                    ( withAnswer
                        OperationOutputs
                        id
                        (serving (profileOfKinds [AddressMembership]))
                    )
            answer <- onBinding (memoryProvider p) $ \reader ->
                ask reader (requestAt (AtPoint point) OperationOutputs)
            -- the fixture evidence holds membership and completeness of an address
            answer `shouldBe` Left (UndeclaredEvidence AddressCompleteness)
    it "an inclusion answer without one entry per requested id is refused" $ do
        p <-
            changing
                OperationInclusion
                ( \case
                    AnswerInclusion a ->
                        AnswerInclusion a{answerValue = NotFound :| []}
                    other -> other
                )
        answer <- onBinding (memoryProvider p) $ \reader ->
            ask reader (requestFor OperationInclusion)
        answer `shouldBe` Left (WrongEntryCount OperationInclusion 3 1)
    it
        "a transactions answer without one entry per requested id is refused"
        $ do
            p <-
                changing
                    OperationTransactions
                    ( \case
                        AnswerTransactions a ->
                            AnswerTransactions
                                a{answerValue = NE.fromList (NE.take 2 (answerValue a))}
                        other -> other
                    )
            answer <- onBinding (memoryProvider p) $ \reader ->
                ask reader (requestFor OperationTransactions)
            answer `shouldBe` Left (WrongEntryCount OperationTransactions 3 2)
    it
        "a transactions answer whose body at a position does not hash to the id asked is refused, at that position"
        $ do
            let swapped = NE.fromList (reverse (NE.toList (fixtureTransactions fixtures)))
            p <-
                changing
                    OperationTransactions
                    ( \case
                        AnswerTransactions a ->
                            AnswerTransactions
                                a{answerValue = fmap (TransactionFound . snd) swapped}
                        other -> other
                    )
            answer <- onBinding (memoryProvider p) $ \reader ->
                ask reader (requestFor OperationTransactions)
            -- three transactions reversed: the middle one is still in place
            answer `shouldBe` Left (EntryNotAsked OperationTransactions 0)
    it
        "control: transactions found and not found, each at its position, are answered"
        $ do
            let (first, _) = NE.head (fixtureTransactions fixtures)
            p <- memory (serving bindingProfile)
            answer <- onBinding (memoryProvider p) $ \reader ->
                transactions
                    reader
                    (first :| [TxId "unknown-transaction-id-of-32-bytes", first])
            fmap (map isFound . NE.toList . answerValue) answer
                `shouldBe` Right [True, False, True]
    it "a refusal of a provider is passed on by name, whatever it is"
        $ forM_
            [ RefuseNotCovered
                NotCoveredRefusal{notCoveredOperation = OperationHistory}
            , RefuseUnavailable UnavailableRefusal{unavailableReason = "restarting"}
            , RefuseWrongNetwork
                WrongNetworkRefusal{wrongAsked = network, wrongServed = Network 9}
            ]
        $ \refusal -> do
            p <-
                memory
                    (serving bindingProfile)
                        { scriptRespond = \case
                            RequestProfile r ->
                                scriptRespond (serving bindingProfile) (RequestProfile r)
                            _ -> Left refusal
                        }
            answer <- onBinding (memoryProvider p) $ \reader ->
                ask reader (requestAt AtTip OperationHistory)
            answer `shouldBe` Left (Refused refusal)
  where
    isFound = \case
        TransactionFound _ -> True
        TransactionNotFound -> False

-- ---------------------------------------------------------------------
-- Row in-process: a provider built from plain functions

inProcess :: Spec
inProcess = do
    let (firstId, firstMaterial) = NE.head (fixtureTransactions fixtures)
        point = fixturePoint fixtures
        proof = Proof (mconcat ["proof", "\x00\xff\x80", "bytes"])
        evidence =
            TreeEvidence
                TreeAddressMembership
                (mconcat (replicate 32 "\x07"))
                proof
                :| []
        outputsAt' = \case
            AtPoint p | p == point -> Right (AtPoint p)
            AtTip -> Right (AtPoint point)
            AtPoint p ->
                Left
                    ( RefuseUnavailablePoint
                        UnavailablePointRefusal
                            { unavailableNetwork = network
                            , unavailablePoint = p
                            }
                    )
        uncovered operation = const (Left (RefuseNotCovered (NotCoveredRefusal operation)))
        provider =
            Provider
                { providerOutputs = \request -> pure $ do
                    at <- outputsAt' (outputsAt request)
                    Right
                        (OperationAnswer network at (fixtureEntries fixtures) (Just evidence))
                , providerProtocolParameters =
                    pure . uncovered OperationProtocolParameters
                , providerNetworkTime = pure . uncovered OperationNetworkTime
                , providerScriptRegistered = pure . uncovered OperationScriptRegistered
                , providerMintRecord = pure . uncovered OperationMintRecord
                , providerHistory = pure . uncovered OperationHistory
                , providerInclusion = pure . uncovered OperationInclusion
                , providerTransactions = \request ->
                    pure . Right $
                        OperationAnswer
                            network
                            (AtPoint point)
                            ( fmap
                                ( \i ->
                                    if i == firstId
                                        then TransactionFound firstMaterial
                                        else TransactionNotFound
                                )
                                (transactionsTxIds request)
                            )
                            ()
                , providerLineage = \_ ->
                    pure
                        ( Right
                            ( OperationAnswer
                                network
                                (AtPoint point)
                                (LineageWalk [firstMaterial])
                                ()
                            )
                        )
                , providerTip = pure . uncovered OperationTip
                , providerServedNetwork = \_ ->
                    pure (Right (OperationAnswer network (AtPoint point) network ()))
                , providerProfile = \_ ->
                    pure
                        ( Right
                            ( OperationAnswer
                                network
                                (AtPoint point)
                                (profileOfKinds [AddressMembership])
                                ()
                            )
                        )
                , providerPoints = \_ ->
                    pure
                        ( Right
                            ( OperationAnswer
                                network
                                (AtPoint point)
                                (take 1 (fixtureHeld fixtures))
                                ()
                            )
                        )
                }
        required = andEvidence SAddressMembership needSnapshot
    it "outputs by address arrive with their proof bytes untouched" $ do
        answer <-
            withProvider required network provider $ \reader ->
                fmap
                    ( \a ->
                        ( answerValue a
                        , answerAt a
                        , witnessOfKind SAddressMembership (answerWitness a)
                        )
                    )
                    <$> outputs reader (atPoint point) (QueryAddress (Address "an address"))
        answer
            `shouldBe` Right
                ( Right
                    ( fixtureEntries fixtures
                    , AtPoint point
                    , NE.toList evidence
                    )
                )
    it "transactions by id answer each id in order, found or not found" $ do
        answer <-
            withProvider required network provider $ \reader ->
                transactions
                    reader
                    (TxId "an id the archive does not hold......" :| [firstId, firstId])
        fmap (fmap answerValue) answer
            `shouldBe` Right
                ( Right
                    ( TransactionNotFound
                        :| [TransactionFound firstMaterial, TransactionFound firstMaterial]
                    )
                )
    it "a lineage walk and the held points are served by the same record" $ do
        answer <-
            withProvider required network provider $ \reader -> do
                walk <- lineage reader (TxInput firstId 0) []
                held <- points reader
                pure (walk, held)
        fmap
            (bimap (fmap answerValue) (fmap answerValue))
            answer
            `shouldBe` Right
                ( Right (LineageWalk [firstMaterial])
                , Right (take 1 (fixtureHeld fixtures))
                )
    it "an operation the provider does not cover is refused by name" $ do
        answer <-
            withProvider required network provider $ \reader -> tip reader
        answer
            `shouldBe` Right
                ( Left
                    ( Refused
                        (RefuseNotCovered (NotCoveredRefusal OperationTip))
                    )
                )
