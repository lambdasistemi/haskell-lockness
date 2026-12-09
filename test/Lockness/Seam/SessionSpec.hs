{-# LANGUAGE DataKinds #-}

module Lockness.Seam.SessionSpec (spec) where

import Control.Concurrent (forkIO, threadDelay, throwTo, yield)
import Control.Concurrent.Chan (newChan, readChan, writeChan)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Exception
    ( AsyncException (ThreadKilled)
    , SomeException
    , evaluate
    , finally
    , throwIO
    , try
    )
import Control.Monad (forM_, replicateM_, void)
import Data.ByteString qualified as BS
import Data.Either (isLeft, isRight)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE
import Data.Maybe (fromMaybe)
import Lockness.Seam.Capability
import Lockness.Seam.Corpus (loadCorpus)
import Lockness.Seam.Memory
import Lockness.Seam.Objects
import Lockness.Seam.Session
import System.IO.Unsafe (unsafePerformIO)
import System.Timeout (timeout)
import Test.Hspec
    ( Spec
    , describe
    , expectationFailure
    , it
    , runIO
    , shouldBe
    )

spec :: Spec
spec = describe "Lockness.Seam.Session" $ do
    loaded <- runIO loadCorpus
    describe "open" $ do
        describe "snapshot" (withFixtures loaded snapshot)
        describe "evidence" (withFixtures loaded evidence)
        describe "acquisition" (withFixtures loaded acquisition)
        describe "named point" (withFixtures loaded namedPoint)
    describe "rules" (withFixtures loaded rules)
    describe "release" (withFixtures loaded release)

acquireLatest :: Acquisition
acquireLatest =
    Acquisition{acquireNetwork = Network 42, acquireAt = AtLatest}

-- | What opening did, as the provider saw it.
data Seen a = Seen
    { seenOutcome :: Either OpenRefusal a
    , seenRan :: Bool
    -- ^ the code of the consumer ran
    , seenAcquisitions :: [Acquisition]
    , seenRequests :: [Request]
    , seenReleases :: Int
    }
    deriving stock (Eq, Show)

-- | Open a session on a script with a requirement given as data.
opening
    :: Script -> Bool -> [EvidenceKind] -> IO (Seen (Maybe ChainPoint))
opening = openingAt acquireLatest

-- | The same, for an acquisition.
openingAt
    :: Acquisition
    -> Script
    -> Bool
    -> [EvidenceKind]
    -> IO (Seen (Maybe ChainPoint))
openingAt asked script needsSnapshot kinds = do
    p <- memory script
    ran <- newIORef False
    outcome <- case someRequirement needsSnapshot kinds of
        SomeRequirement requirement ->
            openSession requirement (memoryProvider p) asked $ \seam -> do
                writeIORef ran True
                pure (seamPoint seam)
    Seen outcome
        <$> readIORef ran
        <*> acquisitionsReceived p
        <*> requestsReceived p
        <*> releases p

-- | The provider saw the acquisition and nothing else, and let go.
refusedAtOpening :: [Capability] -> Seen a -> IO ()
refusedAtOpening missing seen = do
    seenRan seen `shouldBe` False
    seenAcquisitions seen `shouldBe` [acquireLatest]
    seenRequests seen `shouldBe` []
    seenReleases seen `shouldBe` 1
    case (NE.nonEmpty missing, seenOutcome seen) of
        (Just expected, Left (MissingCapabilities got)) ->
            got `shouldBe` expected
        (_, other) ->
            expectationFailure
                ( "expected the refusal naming "
                    <> show missing
                    <> ", got "
                    <> either show (const "an open session") other
                )

-- ---------------------------------------------------------------------
-- Row refusal-at-open: snapshot

snapshot :: Fixtures -> Spec
snapshot fixtures = do
    let point = fixturePoint fixtures
        unboundOnly = scriptFor fixtures (fixtureLayerZero fixtures)
        binding' = scriptFor fixtures (fixtureBound fixtures)
    it "a snapshot required of a provider that declares none is refused" $
        opening unboundOnly True [] >>= refusedAtOpening [SnapshotNotDeclared]
    it "the refusal is the same whatever the provider could answer" $ do
        let answers = scriptAnswers unboundOnly
        forM_ [[], take 3 answers, answers] $ \some -> do
            seen <- opening unboundOnly{scriptAnswers = some} True []
            refusedAtOpening [SnapshotNotDeclared] seen
    it
        "a snapshot and evidence required of a provider that declares neither names both"
        $ opening unboundOnly True [AssetCompleteness]
            >>= refusedAtOpening
                [SnapshotNotDeclared, EvidenceNotDeclared AssetCompleteness]
    it "a snapshot required of a provider that declares one opens, bound" $ do
        seen <- opening binding' True []
        seenOutcome seen `shouldBe` Right (Just point)
        seenRan seen `shouldBe` True
        seenRequests seen `shouldBe` []
        seenReleases seen `shouldBe` 1
    it "nothing required opens a provider that declares nothing, unbound" $ do
        seen <- opening unboundOnly False []
        seenOutcome seen `shouldBe` Right Nothing
        seenRan seen `shouldBe` True
        seenReleases seen `shouldBe` 1

-- ---------------------------------------------------------------------
-- Row refusal-at-open: evidence

evidence :: Fixtures -> Spec
evidence fixtures = do
    let point = fixturePoint fixtures
        servingOnly kinds =
            scriptFor
                fixtures
                (declaringKinds point kinds (fixtureBound fixtures))
        unboundOnly = scriptFor fixtures (fixtureLayerZero fixtures)
    it "evidence required of a provider that declares none is refused" $
        opening unboundOnly False [AddressMembership]
            >>= refusedAtOpening [EvidenceNotDeclared AddressMembership]
    it "a kind the provider does not declare is refused, naming that kind" $
        opening (servingOnly [AddressMembership]) False [AddressCompleteness]
            >>= refusedAtOpening [EvidenceNotDeclared AddressCompleteness]
    it
        "every kind the provider does not declare is named, in the order of the kinds"
        $ opening
            (servingOnly [AddressMembership, AssetMembership])
            False
            [AssetCompleteness, AddressMembership, AddressCompleteness]
            >>= refusedAtOpening
                [ EvidenceNotDeclared AddressCompleteness
                , EvidenceNotDeclared AssetCompleteness
                ]
    it "evidence a provider declares in another order is found" $ do
        seen <-
            opening
                (servingOnly [EraHistoryKind, AddressMembership])
                False
                [AddressMembership, EraHistoryKind]
        seenOutcome seen `shouldBe` Right (Just point)
    it
        "a refused open leaves no request and one release, whatever the kind"
        $ forM_ [minBound .. maxBound :: EvidenceKind]
        $ \kind -> do
            seen <- opening unboundOnly False [kind]
            refusedAtOpening [EvidenceNotDeclared kind] seen
    it "evidence required of a provider that declares it opens" $ do
        seen <-
            opening
                (servingOnly [AddressMembership, AddressCompleteness])
                True
                [AddressMembership, AddressCompleteness]
        seenOutcome seen `shouldBe` Right (Just point)
        seenRequests seen `shouldBe` []

-- ---------------------------------------------------------------------
-- Refusals of the provider at acquisition

acquisition :: Fixtures -> Spec
acquisition fixtures =
    forM_ (fixtureRefusals fixtures) $ \(name, refusal) ->
        it (name <> " reaches the consumer as the provider gave it") $ do
            let script =
                    (scriptFor fixtures (fixtureBound fixtures))
                        { scriptAcquisition = Just refusal
                        }
            seen <- opening script False []
            seenOutcome seen `shouldBe` Left (RefusedAcquisition refusal)
            seenRan seen `shouldBe` False
            seenRequests seen `shouldBe` []

-- ---------------------------------------------------------------------
-- Row session rules

rules :: Fixtures -> Spec
rules fixtures = do
    let bound = fixtureBound fixtures
        point = fixturePoint fixtures
        everything =
            declaringKinds point [minBound .. maxBound] bound
        requests = fixtureRequests fixtures
        unboundSession = fixtureLayerZero fixtures
        scriptOf = scriptFor fixtures
        everyOperation k = forM_ requests (uncurry k)
    it
        "each operation reaches the provider once with its own request and returns its answer"
        $ everyOperation
        $ \operation request -> do
            let script = scriptOf everything
                answer = answerFrom script operation
            (result, received, _) <-
                inSession script (`ask` request)
            result `shouldBe` Right (Right answer)
            received `shouldBe` [request]
    it "an answer of another session is refused, whatever the operation" $
        everyOperation $ \operation request -> do
            let script =
                    (scriptOf everything)
                        { scriptAnswers =
                            [ (o, withSessionId "another" a)
                            | (o, a) <- scriptAnswers (scriptOf everything)
                            ]
                        }
            (result, received, _) <-
                inSession script (`ask` request)
            result
                `shouldBe` Right
                    ( Left
                        ( ForeignSession
                            (sessionId everything)
                            "another"
                        )
                    )
            received `shouldBe` [request]
            _ <- pure operation
            pure ()
    it
        "a provider refusal reaches the reader as given, whatever the operation"
        $ everyOperation
        $ \_ request -> do
            let script = (scriptOf everything){scriptAnswers = []}
                refusal =
                    RefuseUnavailable
                        UnavailableRefusal{unavailableReason = "no answer"}
            (result, _, _) <- inSession script (`ask` request)
            result `shouldBe` Right (Left (Refused refusal))
    it
        "a transactions answer is refused unless each body hashes to the id requested at its position"
        $ do
            let script = scriptOf everything
                (request, answer) =
                    case ( requestFor fixtures OperationTransactions
                         , answerFrom script OperationTransactions
                         ) of
                        (RequestTransactions r, AnswerTransactions a) -> (r, a)
                        _ -> error "the corpus has no transactions pair"
                serving a =
                    script
                        { scriptAnswers =
                            (OperationTransactions, AnswerTransactions a)
                                : filter
                                    ((/= OperationTransactions) . fst)
                                    (scriptAnswers script)
                        }
                asking r a = do
                    (result, _, _) <-
                        inSession (serving a) (`ask` RequestTransactions r)
                    pure result
                reversedAnswer =
                    answer{answerValue = NE.reverse (answerValue answer)}
                reversedRequest =
                    request{transactionsTxIds = NE.reverse (transactionsTxIds request)}
                doubled =
                    answer
                        { answerValue =
                            NE.head (answerValue answer)
                                :| [NE.head (answerValue answer)]
                        }
            NE.length (transactionsTxIds request) `shouldBe` 2
            asking request answer
                >>= (`shouldBe` Right (Right (AnswerTransactions answer)))
            asking request reversedAnswer
                >>= (`shouldBe` Right (Left (EntryNotAsked OperationTransactions 0)))
            asking reversedRequest answer
                >>= (`shouldBe` Right (Left (EntryNotAsked OperationTransactions 0)))
            asking reversedRequest reversedAnswer
                >>= (`shouldBe` Right (Right (AnswerTransactions reversedAnswer)))
            asking request doubled
                >>= (`shouldBe` Right (Left (EntryNotAsked OperationTransactions 1)))
    it
        "an inclusion or transactions answer needs one entry per requested id"
        $ forM_ [OperationInclusion, OperationTransactions]
        $ \operation -> do
            let request = requestFor fixtures operation
                answer = answerFrom (scriptOf everything) operation
                asked = case request of
                    RequestInclusion r -> NE.length (inclusionTxIds r)
                    RequestTransactions r -> NE.length (transactionsTxIds r)
                    _ -> error "not an inclusion or transactions request"
                resized n = case answer of
                    AnswerInclusion a ->
                        AnswerInclusion
                            a{answerValue = resize n (answerValue a)}
                    AnswerTransactions a ->
                        AnswerTransactions
                            a{answerValue = resize n (answerValue a)}
                    _ -> error "not an inclusion or transactions answer"
                serving n =
                    (scriptOf everything)
                        { scriptAnswers =
                            (operation, resized n)
                                : filter ((/= operation) . fst) (scriptAnswers (scriptOf everything))
                        }
            asked `shouldBe` 2
            forM_ [1, 3, 4] $ \n -> do
                (result, _, _) <-
                    inSession (serving n) (`ask` request)
                result `shouldBe` Right (Left (WrongEntryCount operation asked n))
            (result, _, _) <-
                inSession (serving asked) (`ask` request)
            result `shouldBe` Right (Right (resized asked))
    it "evidence of a kind the profile declares is carried untouched" $ do
        let script = scriptOf everything
            request = requestFor fixtures OperationOutputs
            answer = answerFrom script OperationOutputs
        (result, _, _) <- inSession script (`ask` request)
        result `shouldBe` Right (Right answer)
    it
        "evidence of a kind the profile does not declare is refused, whatever the operation"
        $ do
            let script =
                    scriptOf (declaringKinds point [AddressMembership] bound)
            forM_
                [ (OperationOutputs, AddressCompleteness)
                , (OperationProtocolParameters, ProtocolParametersKind)
                , (OperationNetworkTime, EraHistoryKind)
                ]
                $ \(operation, kind) -> do
                    let request = requestFor fixtures operation
                    (result, _, _) <- inSession script (`ask` request)
                    result `shouldBe` Right (Left (UndeclaredEvidence kind))
    it
        "after the scope every operation is refused and the provider sees nothing"
        $ forM_ [everything, unboundSession]
        $ \session -> do
            let script = scriptOf session
            p <- memory script
            kept <- newIORef Nothing
            _ <-
                openSession needNothing (memoryProvider p) acquireLatest $ \seam ->
                    writeIORef kept (Just (ask seam))
            Just later <- readIORef kept
            let over = case sessionBinding session of
                    Bound pt ->
                        RefuseUnavailablePoint
                            UnavailablePointRefusal
                                { unavailableNetwork = sessionNetwork session
                                , unavailablePoint = pt
                                }
                    Unbound ->
                        RefuseSessionEnded
                            SessionEndedRefusal
                                { endedSessionId = sessionId session
                                }
            forM_ requests $ \(_, request) ->
                later request `shouldReturn'` Left (Refused over)
            requestsReceived p >>= (`shouldBe` [])
            releases p >>= (`shouldBe` 1)
    it
        "a session ended by an exception is released once and refuses afterwards"
        $ do
            let script = scriptOf everything
            p <- memory script
            kept <- newIORef Nothing
            outcome <-
                try
                    ( openSession needNothing (memoryProvider p) acquireLatest $ \seam ->
                        do
                            writeIORef kept (Just (ask seam))
                            throwIO (userError "the consumer failed")
                            :: IO ()
                    )
            case outcome of
                Left (_ :: SomeException) -> pure ()
                Right _ -> expectationFailure "the exception was swallowed"
            releases p >>= (`shouldBe` 1)
            Just later <- readIORef kept
            let request = requestFor fixtures OperationTip
            result <- later request
            case result of
                Left (Refused _) -> pure ()
                other -> expectationFailure ("a read after the scope: " <> show other)
            requestsReceived p >>= (`shouldBe` [])
    it "a bound session keeps its point for its life" $ do
        let script = scriptOf everything
        p <- memory script
        seen <- newIORef []
        _ <-
            openSession needNothing (memoryProvider p) acquireLatest $ \seam -> do
                let before = seamPoint seam
                forM_ requests $ \(_, request) -> ask seam request
                let after = seamPoint seam
                writeIORef seen [before, after]
        readIORef seen >>= (`shouldBe` [Just point, Just point])
    it "a declaration that contradicts itself is refused before any read" $ do
        let profile = sessionProfile everything
            contradictions :: [(String, Session, DeclarationFault)]
            contradictions =
                [
                    ( "bound without a binding profile"
                    , everything
                        { sessionProfile =
                            profile{profileBindsPoints = False, profileEvidence = []}
                        }
                    , BindingContradictsProfile
                    )
                ,
                    ( "binding profile without a binding"
                    , everything{sessionBinding = Unbound}
                    , BindingContradictsProfile
                    )
                ,
                    ( "evidence without a binding profile"
                    , unboundSession
                        { sessionProfile =
                            (sessionProfile unboundSession){profileEvidence = [AddressMembership]}
                        }
                    , EvidenceWithoutBinding
                    )
                ,
                    ( "a kind listed twice"
                    , everything
                        { sessionProfile =
                            profile
                                { profileEvidence =
                                    [AddressMembership, AssetMembership, AddressMembership]
                                }
                        }
                    , EvidenceListedTwice AddressMembership
                    )
                ]
        forM_ contradictions $ \(name, session, fault) -> do
            seen <- opening (scriptOf session) False []
            (name, seenOutcome seen)
                `shouldBe` (name, Left (InvalidDeclaration fault))
            seenRan seen `shouldBe` False
            seenRequests seen `shouldBe` []
            seenReleases seen `shouldBe` 1
  where
    shouldReturn' action expected = action >>= (`shouldBe` expected)

-- | The entries of an answer, cut or repeated to a length.
resize :: Int -> NonEmpty a -> NonEmpty a
resize n entries =
    fromMaybe entries (NE.nonEmpty (take n (cycle (NE.toList entries))))

{- | Run code in a session of a script; what it returned and what the
provider saw.
-}
inSession
    :: Script
    -> (forall p. Seam p -> IO a)
    -> IO (Either OpenRefusal a, [Request], Int)
inSession script use = do
    p <- memory script
    result <- openSession needNothing (memoryProvider p) acquireLatest use
    received <- requestsReceived p
    released <- releases p
    pure (result, received, released)

-- ---------------------------------------------------------------------
-- The session is released on every way out, once the provider has handed it over

release :: Fixtures -> Spec
release fixtures = do
    let everything =
            declaringKinds
                (fixturePoint fixtures)
                [minBound .. maxBound]
                (fixtureBound fixtures)
        script = scriptFor fixtures everything
        -- the evidence kinds of a declaration that fail when they are read
        failing =
            everything
                { sessionProfile =
                    (sessionProfile everything)
                        { profileEvidence =
                            AddressMembership
                                : error "the declaration cannot be read"
                        }
                }
    it "a failure while the declaration is read releases the session once" $
        forM_ [needNothing', needSnapshot'] $ \needs -> do
            p <- memory script{scriptSession = failing}
            outcome <- try (needs (memoryProvider p))
            case outcome of
                Left (_ :: SomeException) -> pure ()
                Right _ -> expectationFailure "the failure was swallowed"
            releases p >>= (`shouldBe` 1)
            requestsReceived p >>= (`shouldBe` [])
    it
        "an asynchronous exception while the declaration is read releases the session once"
        $ do
            entered <- newEmptyMVar
            blocker <- newEmptyMVar
            done <- newEmptyMVar
            let waiting =
                    unsafePerformIO
                        (putMVar entered () >> takeMVar blocker >> pure [])
                session =
                    everything
                        { sessionProfile =
                            (sessionProfile everything)
                                { profileEvidence = AddressMembership : waiting
                                }
                        }
            p <- memory script{scriptSession = session}
            thread <-
                forkIO $
                    void (needSnapshot' (memoryProvider p))
                        `finally` putMVar done ()
            takeMVar entered
            throwTo thread ThreadKilled
            takeMVar done
            releases p >>= (`shouldBe` 1)
            requestsReceived p >>= (`shouldBe` [])
    it
        "an asynchronous exception in the code of the consumer releases the session once"
        $ do
            entered <- newEmptyMVar
            blocker <- newEmptyMVar
            done <- newEmptyMVar
            p <- memory script
            thread <-
                forkIO $
                    void
                        ( openSession
                            needNothing
                            (memoryProvider p)
                            acquireLatest
                            (\_ -> putMVar entered () >> takeMVar blocker)
                        )
                        `finally` putMVar done ()
            takeMVar entered
            throwTo thread ThreadKilled
            takeMVar done
            releases p >>= (`shouldBe` 1)
            requestsReceived p >>= (`shouldBe` [])
    it
        "a read in flight when the scope ends completes before the session is released"
        $ do
            entered <- newEmptyMVar
            unblock <- newEmptyMVar
            done <- newEmptyMVar
            result <- newEmptyMVar
            p <-
                memory
                    script
                        { scriptDuring = putMVar entered () >> takeMVar unblock
                        }
            _ <-
                forkIO $
                    void
                        ( openSession needNothing (memoryProvider p) acquireLatest $ \seam -> do
                            _ <- forkIO (ask seam tipRequest >>= putMVar result)
                            takeMVar entered
                        )
                        `finally` putMVar done ()
            threadDelay 100000
            putMVar unblock ()
            within (takeMVar done)
            read' <- within (takeMVar result)
            isRight read' `shouldBe` True
            events p
                >>= ( `shouldBe`
                        [ Acquired
                        , Requested (Just OperationTip)
                        , Answered (Just OperationTip)
                        , Released
                        ]
                    )
            releases p >>= (`shouldBe` 1)
    it
        "an exception delivered while the scope waits for a read still releases the session once"
        $ do
            entered <- newEmptyMVar
            unblock <- newEmptyMVar
            done <- newEmptyMVar
            result <- newEmptyMVar
            p <-
                memory
                    script
                        { scriptDuring = putMVar entered () >> takeMVar unblock
                        }
            opener <-
                forkIO $
                    void
                        ( openSession needNothing (memoryProvider p) acquireLatest $ \seam -> do
                            _ <- forkIO (ask seam tipRequest >>= putMVar result)
                            takeMVar entered
                        )
                        `finally` putMVar done ()
            -- The limit of this case: an interrupt delivered to the thread that
            -- ends a scope while it waits for admitted reads releases the
            -- exchange at once, and a read admitted before the end may then
            -- reach the released exchange. Reads that do not overlap an
            -- interrupted end are ordered, as the cases above test.
            --
            -- Here the read is inside the provider and the scope is waiting for it.
            threadDelay 100000
            throwTo opener ThreadKilled
            within (takeMVar done)
            releases p >>= (`shouldBe` 1)
            events p
                >>= (`shouldBe` [Acquired, Requested (Just OperationTip), Released])
            -- the read that was inside the provider still returns
            putMVar unblock ()
            read' <- within (takeMVar result)
            isRight read' `shouldBe` True
            events p
                >>= ( `shouldBe`
                        [ Acquired
                        , Requested (Just OperationTip)
                        , Released
                        , Answered (Just OperationTip)
                        ]
                    )
            releases p >>= (`shouldBe` 1)
    it
        "a read that starts after the scope has ended is refused and never reaches the exchange"
        $ do
            gate <- newEmptyMVar
            result <- newEmptyMVar
            p <- memory script
            _ <-
                openSession needNothing (memoryProvider p) acquireLatest $ \seam ->
                    void $
                        forkIO (takeMVar gate >> ask seam tipRequest >>= putMVar result)
            putMVar gate ()
            read' <- within (takeMVar result)
            isLeft read' `shouldBe` True
            events p >>= (`shouldBe` [Acquired, Released])
    it "reads of one session do not wait for each other" $ do
        entered <- newChan
        unblock <- newChan
        results <- newEmptyMVar
        p <-
            memory
                script{scriptDuring = writeChan entered () >> readChan unblock}
        _ <-
            openSession needNothing (memoryProvider p) acquireLatest $ \seam -> do
                forM_ [1, 2 :: Int] $ \_ ->
                    forkIO (ask seam tipRequest >>= putMVar results)
                -- both reads are inside the provider at the same time
                forM_ [1, 2 :: Int] $ \_ -> within (readChan entered)
                forM_ [1, 2 :: Int] $ \_ -> writeChan unblock ()
                forM_ [1, 2 :: Int] $ \_ ->
                    within (takeMVar results) >>= (\r -> isRight r `shouldBe` True)
        releases p >>= (`shouldBe` 1)
    it "reads on other threads and the end of the scope never interleave" $
        replicateM_ 200 $ do
            p <- memory script
            finished <- newEmptyMVar
            _ <-
                openSession needNothing (memoryProvider p) acquireLatest $ \seam ->
                    forM_ [1, 2, 3 :: Int] $ \_ ->
                        forkIO $ do
                            replicateM_ 5 (yield >> ask seam tipRequest)
                            putMVar finished ()
            replicateM_ 3 (within (takeMVar finished))
            seen <- events p
            let afterRelease = drop 1 (dropWhile (/= Released) seen)
            filter isRequest afterRelease `shouldBe` []
            length (filter (== Released) seen) `shouldBe` 1
    it "control: a session opened and used is released once" $ do
        p <- memory script
        _ <-
            openSession needNothing (memoryProvider p) acquireLatest $
                \seam -> ask seam (requestFor fixtures OperationTip)
        releases p >>= (`shouldBe` 1)
  where
    needNothing' provider =
        openSession needNothing provider acquireLatest (\_ -> pure ())
            >>= evaluate
    needSnapshot' provider =
        openSession needSnapshot provider acquireLatest (\_ -> pure ())
            >>= evaluate

-- ---------------------------------------------------------------------
-- The point asked is the point bound

namedPoint :: Fixtures -> Spec
namedPoint fixtures = do
    let asked = fixturePoint fixtures
        other = asked{pointSlot = pointSlot asked + 1}
        at point =
            Acquisition
                { acquireNetwork = Network 42
                , acquireAt = AtPoint point
                }
        script = scriptFor fixtures
        bound = fixtureBound fixtures
        refusedAt point session = do
            seen <- openingAt (at point) (script session) False []
            seenRan seen `shouldBe` False
            seenAcquisitions seen `shouldBe` [at point]
            seenRequests seen `shouldBe` []
            seenReleases seen `shouldBe` 1
            pure (seenOutcome seen)
    it "a session bound at the point asked opens" $ do
        seen <- openingAt (at asked) (script bound) True []
        seenOutcome seen `shouldBe` Right (Just asked)
        seenRan seen `shouldBe` True
    it "a session bound at another point is refused" $ do
        outcome <- refusedAt asked bound{sessionBinding = Bound other}
        outcome `shouldBe` Left (AcquiredElsewhere asked (Bound other))
    it "a session bound at another block of the slot is refused" $ do
        let block = BlockHash (BS.replicate 32 0)
            sameSlot = asked{pointBlockHash = block}
        outcome <- refusedAt asked bound{sessionBinding = Bound sameSlot}
        outcome `shouldBe` Left (AcquiredElsewhere asked (Bound sameSlot))
    it "an unbound session for a named point is refused" $ do
        outcome <- refusedAt asked (fixtureLayerZero fixtures)
        outcome `shouldBe` Left (AcquiredElsewhere asked Unbound)
    it "a refusal for the requirement does not hide the point refusal" $ do
        seen <-
            openingAt
                (at asked)
                (script (fixtureLayerZero fixtures))
                True
                []
        seenOutcome seen `shouldBe` Left (AcquiredElsewhere asked Unbound)
    it "latest opens at whatever the declaration binds" $ do
        boundSeen <- opening (script bound) False []
        unboundSeen <- opening (script (fixtureLayerZero fixtures)) False []
        seenOutcome boundSeen `shouldBe` Right (Just asked)
        seenOutcome unboundSeen `shouldBe` Right Nothing

-- | Wait for something, and fail instead of waiting for ever.
within :: IO a -> IO a
within action =
    timeout 10000000 action
        >>= maybe (fail "nothing happened in ten seconds") pure

isRequest :: Event -> Bool
isRequest = \case
    Requested _ -> True
    _ -> False

tipRequest :: Request
tipRequest = RequestTip TipRequest
