{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}

module Lockness.Seam.CapabilitySpec (spec) where

import Control.Exception (TypeError (..), evaluate, try)
import Control.Monad (forM_, replicateM)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.List (isInfixOf)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (isNothing)
import Lockness.Seam.Capability
import Lockness.Seam.Corpus (loadCorpus)
import Lockness.Seam.Memory
import Lockness.Seam.Objects
import Lockness.Seam.Session
import Lockness.Seam.TypeErrors
import Test.Hspec
    ( Expectation
    , Spec
    , describe
    , expectationFailure
    , it
    , runIO
    , shouldBe
    )

spec :: Spec
spec = describe "Lockness.Seam.Capability" $ do
    loaded <- runIO loadCorpus
    describe "type errors" $ do
        describe "binding" (withFixtures loaded binding)
        describe "evidence" (withFixtures loaded evidence)
    describe "declared" (withFixtures loaded declared)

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

acquireLatest :: Acquisition
acquireLatest =
    Acquisition{acquireNetwork = Network 42, acquireAt = AtLatest}

-- | A provider declaring a session of the corpus.
providing :: Fixtures -> Session -> IO Memory
providing fixtures = memory . scriptFor fixtures

binding :: Fixtures -> Spec
binding fixtures = do
    let point = fixturePoint fixtures
    it "code for a session of any profile cannot read the bound point" $ do
        provider <- providing fixtures (fixtureBound fixtures)
        refused ["Couldn't match", "boundPoint"] $ do
            openSession needNothing (memoryProvider provider) acquireLatest $
                \seam -> evaluate (pointOfAnySession seam)
    it
        "code for a session that binds no point cannot read the bound point"
        $ do
            provider <- providing fixtures (fixtureLayerZero fixtures)
            refused ["Couldn't match", "boundPoint"] $ do
                openSession needNothing (memoryProvider provider) acquireLatest $
                    \seam -> case profileOf seam of
                        SUnbound -> evaluate (pointOfUnbound seam)
                        SBound _ -> fail "a session that binds points"
    it "code that required nothing cannot read the bound point" $ do
        provider <- providing fixtures (fixtureBound fixtures)
        refused ["Couldn't match", "boundPoint"] $ do
            opened <-
                pointWithoutSnapshot
                    (memoryProvider provider)
                    acquireLatest
            traverse evaluate opened
    it "control: code written for a bound profile reads the point" $ do
        provider <- providing fixtures (fixtureBound fixtures)
        opened <-
            openSession needNothing (memoryProvider provider) acquireLatest $
                \seam -> case profileOf seam of
                    SBound _ -> Just <$> evaluate (pointOfBound seam)
                    SUnbound -> pure Nothing
        opened `shouldBe` Right (Just point)
    it "control: code that required a snapshot reads the bound point" $ do
        provider <- providing fixtures (fixtureBound fixtures)
        opened <-
            pointWithSnapshot (memoryProvider provider) acquireLatest
        opened `shouldBe` Right point

-- ---------------------------------------------------------------------

evidence :: Fixtures -> Spec
evidence fixtures = do
    let provider = providing fixtures (fixtureBound fixtures)
        query = case lookup OperationOutputs (fixtureRequests fixtures) of
            Just (RequestOutputs q) -> q
            _ -> error "no outputs request in the corpus"
        evidenceOf profile = Just (Evidence profile 7 :| [])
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
            completenessWhenMembershipRequired
                (memoryProvider p)
                acquireLatest
                query
                >>= traverse (evaluate . length)
    it "code that required nothing cannot read evidence" $ do
        p <- provider
        refused ["AddressMembership", "witnessOfKind"] $
            membershipWhenNothingRequired
                (memoryProvider p)
                acquireLatest
                query
                >>= traverse (evaluate . length)
    it "control: evidence of a declared kind is read" $ do
        length (declaredKind Nothing) `shouldBe` 0
        declaredKind (evidenceOf SAddressMembership) `shouldBe` [7]
        evidencePayload declaredEvidence `shouldBe` 0
    it "control: code that required a kind reads that kind" $ do
        p <- provider
        read' <-
            membershipWhenMembershipRequired
                (memoryProvider p)
                acquireLatest
                query
        fmap length read' `shouldBe` Right 1

-- ---------------------------------------------------------------------
-- Row profile-from-declaration

declared :: Fixtures -> Spec
declared fixtures = do
    let point = fixturePoint fixtures
        everyKind = [minBound .. maxBound] :: [EvidenceKind]
        subsets =
            [ [k | (k, True) <- zip everyKind flags]
            | flags <- replicateM (length everyKind) [False, True]
            ]
        -- a declaration: nothing bound, or bound and serving the kinds
        declarations = Nothing : map Just subsets
        sessionOf = \case
            Nothing -> fixtureLayerZero fixtures
            Just kinds -> declaringKinds point kinds (fixtureBound fixtures)
        expected snapshot required declaration =
            [SnapshotNotDeclared | snapshot, isNothing declaration]
                <> [ EvidenceNotDeclared k
                   | k <- everyKind
                   , k `elem` required
                   , k `notElem` concat declaration
                   ]
    it
        "the outcome is that of the declaration, for every declaration and requirement"
        $ forM_ declarations
        $ \declaration ->
            forM_ [False, True] $ \snapshot ->
                forM_ subsets $ \required -> do
                    p <- memory (scriptFor fixtures (sessionOf declaration))
                    got <- case someRequirement snapshot required of
                        SomeRequirement requirement ->
                            openSession
                                requirement
                                (memoryProvider p)
                                acquireLatest
                                ( \seam ->
                                    pure
                                        ( seamPoint seam
                                        , declaredKinds (profileOf seam)
                                        )
                                )
                    requests <- requestsReceived p
                    requests `shouldBe` []
                    let context =
                            show (declaration, snapshot, required)
                    case (expected snapshot required declaration, got) of
                        ([], Right seen) ->
                            (context, seen)
                                `shouldBe` ( context
                                           ,
                                               ( point <$ declaration
                                               , concat declaration
                                               )
                                           )
                        (m : ms, Left (MissingCapabilities missing)) ->
                            (context, missing) `shouldBe` (context, m :| ms)
                        (_, other) ->
                            expectationFailure (context <> ": " <> show other)
    it
        "two providers that behave alike and declare differently open differently"
        $ do
            let required = someRequirement True []
            unbound <-
                opened (scriptFor fixtures (fixtureLayerZero fixtures)) required
            bound <- opened (scriptFor fixtures (fixtureBound fixtures)) required
            unbound
                `shouldBe` Left (MissingCapabilities (SnapshotNotDeclared :| []))
            bound `shouldBe` Right ()
    it "providers that declare alike open alike, whatever else they are" $ do
        let session = fixtureBound fixtures
            others =
                [ session
                , session{sessionId = "another-session"}
                , session{sessionNetwork = Network 1}
                ]
            required = someRequirement True [AddressMembership]
        outcomes <- mapM (\s -> opened (scriptFor fixtures s) required) others
        outcomes `shouldBe` replicate (length others) (Right ())
    it "evidence a provider serves without declaring it is refused" $ do
        -- the answers of the corpus carry witnesses; the layer-zero
        -- declaration says there are none
        p <- memory (scriptFor fixtures (fixtureLayerZero fixtures))
        let request = requestFor fixtures OperationOutputs
        answered <-
            openSession needNothing (memoryProvider p) acquireLatest $
                \seam -> ask seam request
        answered
            `shouldBe` Right (Left (UndeclaredEvidence AddressMembership))
    it "a declaration says whether lineages are walked" $ do
        seen <- newIORef []
        forM_ [True, False] $ \flag -> do
            let walks = fixtureBound fixtures
                session =
                    walks
                        { sessionProfile =
                            (sessionProfile walks){profileWalksLineage = flag}
                        }
            p <- memory (scriptFor fixtures session)
            _ <-
                openSession needNothing (memoryProvider p) acquireLatest $
                    \seam -> do
                        old <- readIORef seen
                        writeIORef seen (old <> [seamWalksLineage seam])
            pure ()
        readIORef seen >>= (`shouldBe` [True, False])
  where
    opened :: Script -> SomeRequirement -> IO (Either OpenRefusal ())
    opened script (SomeRequirement requirement) = do
        p <- memory script
        openSession
            requirement
            (memoryProvider p)
            acquireLatest
            (\_ -> pure ())
