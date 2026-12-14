{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}

module Lockness.Seam.CapabilitySpec (spec) where

import Control.Exception (TypeError (..), evaluate, try)
import Control.Monad (forM_, replicateM, void)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.List (isInfixOf)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (isJust, isNothing)
import Lockness.Seam.Capability
import Lockness.Seam.Memory
import Lockness.Seam.Objects
import Lockness.Seam.Reader
import Lockness.Seam.TypeErrors
import Test.Hspec
    ( Expectation
    , Spec
    , describe
    , expectationFailure
    , it
    , shouldBe
    )

spec :: Spec
spec = describe "Lockness.Seam.Capability" $ do
    describe "type errors" $ do
        describe "named point" namedPoint
        describe "evidence" evidence
    describe "declared" declared

-- ---------------------------------------------------------------------
-- Code that must not compile

{- | The expression is a type error, and its message says each of the
fragments. An expression that evaluates is code the interface lets through.
-}
refused :: [String] -> IO a -> Expectation
refused fragments action = do
    outcome <- try (action >>= evaluate)
    case outcome of
        Right _ -> expectationFailure "evaluated without a type error"
        Left (TypeError message) ->
            forM_ fragments $ \fragment ->
                if fragment `isInfixOf` message
                    then pure ()
                    else
                        expectationFailure
                            ( "the type error does not say "
                                <> show fragment
                                <> ":\n"
                                <> message
                            )

network :: Network
network = fixtureNetwork fixtures

point :: ChainPoint
point = fixturePoint fixtures

query :: OutputQuery
query = QueryAddress (Address "address")

-- | A provider that declares the profile and answers as the format asks.
providing :: CapabilityProfile -> IO Memory
providing = memory . serving

namedPoint :: Spec
namedPoint = do
    it "code for a provider of any profile cannot name a point" $
        refused ["Couldn't match", "atPoint"] $
            void (evaluate (namedPointForAnyProfile point))
    it "code for a provider that reads at no named point cannot name one" $
        refused ["Couldn't match", "atPoint"] $
            void (evaluate (namedPointForLayerZero point))
    it "code that required nothing cannot name a point" $ do
        provider <- providing bindingProfile
        refused ["Couldn't match", "atPoint"] $
            namedPointWithoutSnapshot
                (memoryProvider provider)
                network
                point
                query
                >>= traverse evaluate
    it
        "control: code written for a provider that reads at named points names one"
        $ void (evaluate (namedPointForBinding point))
    it "control: code for a provider of any profile stands at the tip" $
        void (evaluate tipForAnyProfile)
    it "control: code that required a snapshot reads at a named point" $ do
        provider <- providing bindingProfile
        answered <-
            namedPointWithSnapshot (memoryProvider provider) network point query
        answered `shouldBe` Right (Right (fixtureEntries fixtures))
        requests <- requestsReceived provider
        requests
            `shouldBe` [ RequestProfile (ProfileRequest network)
                       , RequestOutputs (OutputsRequest network (AtPoint point) query)
                       ]

-- ---------------------------------------------------------------------

evidence :: Spec
evidence = do
    let provider = providing bindingProfile
        evidenceOf kind = Just (Evidence kind 7 :| [])
    it "evidence of a kind the profile does not declare cannot be read" $
        refused
            [ "does not declare evidence of kind AddressCompleteness"
            , "witnessOfKind"
            ]
            (evaluate (length (undeclaredKind (evidenceOf SAddressMembership))))
    it "evidence cannot be read from a profile that declares none" $
        refused
            ["does not declare evidence of kind AddressMembership"]
            (evaluate (length (layerZeroKind Nothing)))
    it "evidence of a kind cannot be read for any profile" $
        refused
            ["Declared AddressMembership p", "witnessOfKind"]
            (evaluate (length (anyProfileKind Nothing)))
    it "evidence cannot be made for a profile that declares none" $
        refused
            ["does not declare evidence of kind AddressMembership"]
            (evaluate forgedEvidence)
    it "code that required one kind cannot read another" $ do
        p <- provider
        refused ["AddressCompleteness", "witnessOfKind"] $
            completenessWhenMembershipRequired (memoryProvider p) network query
                >>= traverse (evaluate . length)
    it "code that required nothing cannot read evidence" $ do
        p <- provider
        refused ["AddressMembership", "witnessOfKind"] $
            membershipWhenNothingRequired (memoryProvider p) network query
                >>= traverse (evaluate . length)
    it "control: evidence of a declared kind is read" $ do
        length (declaredKind Nothing) `shouldBe` 0
        declaredKind (evidenceOf SAddressMembership) `shouldBe` [7]
        evidencePayload declaredEvidence `shouldBe` 0
    it "control: code that required a kind reads that kind" $ do
        p <- provider
        read' <-
            membershipWhenMembershipRequired (memoryProvider p) network query
        fmap length read' `shouldBe` Right 1

-- ---------------------------------------------------------------------
-- The profile a provider declares, as a type

declared :: Spec
declared = do
    let everyKind = [minBound .. maxBound] :: [EvidenceKind]
        subsets =
            [ [k | (k, True) <- zip everyKind flags]
            | flags <- replicateM (length everyKind) [False, True]
            ]
        -- a declaration: no named point, or named points and the kinds served
        declarations = Nothing : map Just subsets
        profileOfDeclaration = \case
            Nothing -> layerZeroProfile
            Just kinds -> profileOfKinds kinds
        expected snapshot required declaration =
            [SnapshotNotDeclared | snapshot, isNothing declaration]
                <> [ EvidenceNotDeclared k
                   | k <- everyKind
                   , k `elem` required
                   , k `notElem` concat declaration
                   ]
    it
        "the outcome is that of the declaration, for every declaration and requirement; the provider sees the profile query and nothing else"
        $ forM_ declarations
        $ \declaration ->
            forM_ [False, True] $ \snapshot ->
                forM_ subsets $ \required -> do
                    p <- memory (serving (profileOfDeclaration declaration))
                    got <- case someRequirement snapshot required of
                        SomeRequirement requirement ->
                            withProvider
                                requirement
                                network
                                (memoryProvider p)
                                ( \reader ->
                                    pure
                                        ( case profileOf reader of
                                            SUnbound -> False
                                            SBound _ -> True
                                        , declaredKinds (profileOf reader)
                                        )
                                )
                    requests <- requestsReceived p
                    requests `shouldBe` [RequestProfile (ProfileRequest network)]
                    let context = show (declaration, snapshot, required)
                    case (expected snapshot required declaration, got) of
                        ([], Right seen) ->
                            (context, seen)
                                `shouldBe` ( context
                                           , (isJust declaration, concat declaration)
                                           )
                        (m : ms, Left (MissingCapabilities missing)) ->
                            (context, missing) `shouldBe` (context, m :| ms)
                        (_, other) ->
                            expectationFailure (context <> ": " <> show other)
    it
        "two providers that behave alike and declare differently read differently"
        $ do
            let required = someRequirement True []
            unbound <- opened (serving layerZeroProfile) required
            bound <- opened (serving bindingProfile) required
            unbound
                `shouldBe` Left (MissingCapabilities (SnapshotNotDeclared :| []))
            bound `shouldBe` Right ()
    it "evidence a provider serves without declaring it is refused" $ do
        -- the provider declares layer zero and still attaches a witness
        p <-
            memory
                ( withAnswer
                    OperationOutputs
                    ( \case
                        AnswerOutputs a ->
                            AnswerOutputs
                                a{answerWitness = Just (fixtureEvidence fixtures)}
                        other -> other
                    )
                    (serving layerZeroProfile)
                )
        answered <-
            withProvider needNothing network (memoryProvider p) $ \reader ->
                askAtTip reader (requestFor OperationOutputs)
        answered
            `shouldBe` Right (Left (UndeclaredEvidence AddressMembership))
    it "a declaration says whether lineages are walked" $ do
        seen <- newIORef []
        forM_ [True, False] $ \flag -> do
            p <-
                memory
                    (serving bindingProfile)
                        { scriptProfile = bindingProfile{profileWalksLineage = flag}
                        }
            _ <-
                withProvider needNothing network (memoryProvider p) $ \reader -> do
                    old <- readIORef seen
                    writeIORef seen (old <> [readerWalksLineage reader])
            pure ()
        readIORef seen >>= (`shouldBe` [True, False])
  where
    opened :: Script -> SomeRequirement -> IO (Either ProfileRefusal ())
    opened script (SomeRequirement requirement) = do
        p <- memory script
        withProvider requirement network (memoryProvider p) (\_ -> pure ())
