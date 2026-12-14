{- |
Module      : Lockness.UniqueTokenSpec
Description : The walk of a unique token, over a recorded path and over built chains
Copyright   : (c) lambdasistemi, 2026
License     : Apache-2.0

The cases of the walk, in groups: the recorded preprod token through the Koios
backend ("recorded"), the refusals by name ("refusals"), the named starts
("starts"), the reads the provider receives ("reads"), a provider that walks
lineage ("lineage") and the bytes of every answer ("bytes"). Every answer of
every case is also held to the rules of 'violations'.
-}
module Lockness.UniqueTokenSpec
    ( spec
    ) where

import Control.Monad (forM_)
import Data.Aeson (Value (..))
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString qualified as BS
import Data.List (nub, sort)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Vector qualified as V
import Data.Word (Word64)
import Lockness.Koios.Harness
    ( Opened (..)
    , assetBb41
    , configured
    , expectedEntry
    , expectedJson
    , fixtureDirectory
    , hexTxId
    , materialOf
    , openOver
    , preprod
    , providerAnsweringWith
    , txIdC8c5
    , withField
    )
import Lockness.Koios.Oracle (hexText)
import Lockness.Koios.Scripted (loadRecordings)
import Lockness.Koios.Transport (HttpRequest (..), HttpResponse (..))
import Lockness.Seam.Build
import Lockness.Seam.Capability (needNothing)
import Lockness.Seam.Objects
import Lockness.Seam.Provider (Provider (..))
import Lockness.Seam.Reader
    ( ReadRefusal (..)
    , atTip
    , outputs
    , withProvider
    )
import Lockness.Seam.UniqueToken
import Lockness.UniqueToken.Chain
import Lockness.UniqueToken.Written
import Test.Hspec
    ( Spec
    , around_
    , describe
    , expectationFailure
    , it
    , runIO
    , shouldBe
    , shouldNotBe
    , shouldReturn
    , shouldSatisfy
    )

spec :: Spec
spec = describe "Lockness.UniqueToken" $ around_ holdingAnswers $ do
    recordedSpec
    refusalsSpec
    startsSpec
    readsSpec
    lineageSpec
    bytesSpec

-- ---------------------------------------------------------------------
-- Helpers

{- | Every example is run first; the answers it obtained are held to the
rules of every answer afterwards, so that a case fails for the property it
names before it fails for the general rules.
-}
holdingAnswers :: IO () -> IO ()
holdingAnswers example = forgetOwed >> example >> checkOwed

refsOf :: WalkAnswer -> ([TxId], [Maybe TxInput], [Maybe TxInput])
refsOf (WalkAnswer _ steps) =
    ( map stepTransaction steps
    , map (fmap entryInput . stepSpent) steps
    , map (fmap entryInput . stepCreated) steps
    )

-- | The answer of a walk that is not refused.
answered :: Either WalkRefusal WalkAnswer -> IO WalkAnswer
answered = either (\e -> fail ("refused: " <> show e)) pure

-- | The answer of a walk over a world, held to the rules of every answer.
walked
    :: Chain
    -> World
    -> WalkStart
    -> [TxInput]
    -> IO (WalkAnswer, [Request])
walked c w start checkpoints = do
    (result, requests) <- walk (chainOracle c) w start checkpoints
    a <- answered result
    pure (a, requests)

refused :: World -> WalkStart -> [TxInput] -> IO WalkRefusal
refused w start checkpoints = do
    (result, _) <- walk (oracleOfBuilt []) w start checkpoints
    case result of
        Left r -> pure r
        Right a -> fail ("answered: " <> show a)

holder :: Chain -> Int -> TxInput
holder c n = chainHolders c !! n

-- ---------------------------------------------------------------------
-- Recorded

-- | A transaction of the recorded path.
data Moved = Moved
    { movedTx :: TxId
    , movedSpent :: Maybe TxInput
    , movedCreated :: TxInput
    }

reference :: Text -> TxInput
reference text = case T.splitOn "#" text of
    [txid, index] -> TxInput (hexTxId txid) (read (T.unpack index))
    _ -> error ("not a reference: " <> T.unpack text)

recordedPath :: IO [Moved]
recordedPath = do
    value <- expectedJson "unique-token-walk.json"
    case value of
        Array rows -> pure (map moved (V.toList rows))
        _ -> fail "the expected path is not a list"
  where
    moved (Object o) =
        Moved
            { movedTx = hexTxId (text "tx" o)
            , movedSpent = case KM.lookup (Key.fromText "spent") o of
                Just (String s) -> Just (reference s)
                _ -> Nothing
            , movedCreated = reference (text "created" o)
            }
    moved _ = error "a row of the expected path is not an object"
    text key o = case KM.lookup (Key.fromText key) o of
        Just (String s) -> s
        _ -> error ("no text field " <> T.unpack key)

recordedSpec :: Spec
recordedSpec = describe "recorded" $ do
    recordings <- runIO (loadRecordings fixtureDirectory)
    path <- runIO recordedPath
    let oracle =
            Oracle
                { oracleMaterial = Just . materialOf recordings
                , oracleOutput = Just . entryOutput . expectedEntry recordings
                }
        created = map movedCreated path
        -- the answer, and what the walk asked of the reader
        walkRecorded start checkpoints = do
            Opened{openedProvider} <- openOver recordings
            (traced, requests) <- tracing openedProvider
            result <-
                withProvider needNothing preprod traced $ \reader ->
                    walkUniqueToken reader assetBb41 start checkpoints
            asked <- requests
            case result of
                Left e -> fail ("no reader: " <> show e)
                Right r -> do
                    a <- answered r
                    owe oracle a
                    pure (a, readsOf asked)
        newestOf = last created
        oldestRef = case created of
            r : _ -> r
            [] -> error "the recorded path is empty"
        asExpected steps a = refsOf a `shouldBe` expectedRefs steps
        expectedRefs steps =
            ( map movedTx steps
            , map movedSpent steps
            , map (Just . movedCreated) steps
            )
    it
        "the recorded path moves the token at least three times after its mint"
        $ length path `shouldSatisfy` (>= 4)
    it
        "walks the whole path from the live output: the mint first, oldest first, no intersection"
        $ do
            (a, _) <- walkRecorded FromLiveOutput []
            walkEnd a `shouldBe` NoIntersection
            asExpected path a
            fmap (fmap entryInput . stepSpent) (take 1 (walkSteps a))
                `shouldBe` [Nothing]
    describe "with a checkpoint on the path" $ do
        it
            "names it and returns only the steps after it, its creator not among them"
            $ forM_ [0 .. length path - 2]
            $ \n -> do
                let checkpoint = created !! n
                (a, _) <- walkRecorded FromLiveOutput [checkpoint]
                walkEnd a `shouldBe` Intersection checkpoint
                asExpected (drop (n + 1) path) a
                map stepTransaction (walkSteps a)
                    `shouldSatisfy` notElem (movedTx (path !! n))
        it
            "names the newest one on the chain when several are on the path, whatever the order given"
            $ do
                (a, _) <- walkRecorded FromLiveOutput [created !! 3, created !! 1]
                walkEnd a `shouldBe` Intersection (created !! 3)
                asExpected (drop 4 path) a
                (b, _) <- walkRecorded FromLiveOutput [created !! 1, created !! 3]
                walkEnd b `shouldBe` Intersection (created !! 3)
                asExpected (drop 4 path) b
        it
            "gives no steps, and asks the reader for no transaction, when the start is the checkpoint"
            $ do
                (a, asked) <- walkRecorded FromLiveOutput [newestOf]
                a `shouldBe` WalkAnswer (Intersection newestOf) []
                readOutputs asked `shouldBe` [QueryAsset assetBb41]
                readBatches asked `shouldBe` []
                (b, asked') <- walkRecorded (FromOutput newestOf) [newestOf]
                b `shouldBe` WalkAnswer (Intersection newestOf) []
                readOutputs asked' `shouldBe` []
                readBatches asked' `shouldBe` []
        it
            "counts at the reader: a bare outputs read asks it for no transaction, though the backend fetches one to cut the output"
            $ do
                Opened{openedProvider, openedRequests} <- openOver recordings
                (traced, requests) <- tracing openedProvider
                found <-
                    withProvider needNothing preprod traced $ \reader ->
                        fmap
                            (fmap (map entryInput . answerValue))
                            (outputs reader atTip (QueryAsset assetBb41))
                found `shouldBe` Right (Right [newestOf])
                asked <- readsOf <$> requests
                readBatches asked `shouldBe` []
                http <- openedRequests
                any ((== "/tx_cbor") . httpPath) http `shouldBe` True
        it
            "asks for the creator of the live output first and for no transaction twice"
            $ do
                (_, asked) <- walkRecorded FromLiveOutput []
                take 1 (readBatches asked) `shouldBe` [[movedTx (last path)]]
                let ids = concat (readBatches asked)
                length ids `shouldBe` length (nub ids)
                readOutputs asked `shouldBe` [QueryAsset assetBb41]
                readOthers asked `shouldBe` []
        it "stops at the mint output when it is the only checkpoint" $ do
            (a, _) <- walkRecorded FromLiveOutput [oldestRef]
            walkEnd a `shouldBe` Intersection oldestRef
            asExpected (drop 1 path) a
    describe "with the newest checkpoint rolled back" $ do
        it "names the surviving one, passing the rolled-back one" $ do
            let rolledBack = TxInput (TxId (BS.replicate 32 0xab)) 0
            (a, _) <-
                walkRecorded
                    FromLiveOutput
                    [rolledBack, created !! 3, created !! 1]
            walkEnd a `shouldBe` Intersection (created !! 3)
            asExpected (drop 4 path) a
        it
            "passes a checkpoint that is another output of a transaction on the path"
            $ do
                let TxInput txid _ = newestOf
                    sibling = TxInput txid 1
                (a, _) <- walkRecorded FromLiveOutput [sibling, created !! 2]
                walkEnd a `shouldBe` Intersection (created !! 2)
                asExpected (drop 3 path) a
    describe "with no checkpoint on the path" $
        it "walks to the mint and says no intersection, whatever was supplied" $ do
            let off =
                    [ TxInput (TxId (BS.replicate 32 0xab)) 0
                    , TxInput (TxId (BS.replicate 32 0xcd)) 2
                    , let TxInput txid _ = oldestRef in TxInput txid 1
                    ]
            (a, _) <- walkRecorded FromLiveOutput off
            walkEnd a `shouldBe` NoIntersection
            asExpected path a

-- ---------------------------------------------------------------------
-- Refusals

fundingRef :: Word64 -> TxInput
fundingRef = (`holderOf` 0) . funding

-- | A world whose ledger holds the given transactions and the fundings they spend.
worldOf :: [Built] -> World
worldOf bs =
    (world (chain 0))
        { worldLedger = ledgerOf (bs <> map funding [0 .. 9])
        , worldLive = []
        }

refusalsSpec :: Spec
refusalsSpec = describe "refusals" $ do
    let c = chain 3
        w = world c
        newest = last (chainPath c)
        inserted = [holderOf newest k | k <- [0 .. 2]]
        nonHolder = case [r | r <- inserted, r /= holder c 3] of
            r : _ -> r
            [] -> error "no sibling output"
    it
        "names every live output when several well-formed outputs hold the token, and picks none"
        $ do
            let live = [entryOf c 3, entryOf c 2, entryOf c 1]
            r <- refused w{worldLive = live} FromLiveOutput []
            r `shouldBe` SeveralLiveOutputs (NE.fromList (map entryInput live))
    it "refuses when no live output holds the token" $ do
        r <- refused w{worldLive = []} FromLiveOutput []
        r `shouldBe` NoLiveOutput
    describe "a start that does not hold the token" $ do
        it
            "names the output of a named start, even when its sibling holds the token"
            $ do
                r <- refused w (FromOutput nonHolder) []
                r `shouldBe` StartWithoutToken nonHolder
        it
            "names the live output the provider gave when it does not hold the token"
            $ do
                let bad = OutputEntry nonHolder (Output "x")
                r <- refused w{worldLive = [bad]} FromLiveOutput []
                r `shouldBe` StartWithoutToken nonHolder
    describe "several inputs of one transaction hold the token" $ do
        let two =
                build
                    ( (plain 21 [fundingRef 0] [tokenOutput 0, tokenOutput 1])
                        { specMint = Just mintOfToken
                        }
                    )
            spender =
                build
                    ( plain
                        22
                        [holderOf two 0, holderOf two 1, fundingRef 3]
                        [tokenOutput 2]
                    )
        it "names the transaction and both outputs of one creator, kept apart" $ do
            r <-
                refused (worldOf [two, spender]) (FromOutput (holderOf spender 0)) []
            r
                `shouldBe` SeveralInputsHoldToken
                    (builtId spender)
                    (holderOf two 0 :| [holderOf two 1])
        it "names the holders of two creators, in the order of the inputs" $ do
            let one =
                    build
                        ((plain 23 [fundingRef 4] [tokenOutput 0]){specMint = Just mintOfToken})
                other =
                    build
                        ((plain 24 [fundingRef 5] [tokenOutput 1]){specMint = Just mintOfToken})
                both =
                    build
                        ( plain
                            25
                            [holderOf other 0, fundingRef 6, holderOf one 0]
                            [tokenOutput 2]
                        )
            r <-
                refused (worldOf [one, other, both]) (FromOutput (holderOf both 0)) []
            r
                `shouldBe` SeveralInputsHoldToken
                    (builtId both)
                    (holderOf other 0 :| [holderOf one 0])
    describe "an input listed twice is one input" $ do
        let parent =
                build
                    ((plain 71 [fundingRef 0] [tokenOutput 0]){specMint = Just mintOfToken})
            twice =
                build
                    (plain 72 [holderOf parent 0, holderOf parent 0] [tokenOutput 1])
        it "is one holder, not several: the walk goes on through it" $ do
            (result, _) <-
                walk
                    (oracleOfBuilt (parent : twice : map funding [0 .. 9]))
                    (worldOf [parent, twice])
                    (FromOutput (holderOf twice 0))
                    []
            a <- answered result
            map stepTransaction (walkSteps a)
                `shouldBe` [builtId parent, builtId twice]
            walkEnd a `shouldBe` NoIntersection
    describe "several outputs of one transaction hold the token" $ do
        let two =
                build
                    (plain 61 [fundingRef 0] [tokenOutput 0, tokenOutput 1])
                        { specMint = Just mintOfToken
                        }
            both = holderOf two 0 :| [holderOf two 1]
            viaFirst = build (plain 62 [holderOf two 0] [tokenOutput 2])
            viaSecond = build (plain 63 [holderOf two 1] [tokenOutput 2])
        it
            "names the transaction and every output at a start transaction that created several"
            $ do
                r <- refused (worldOf [two]) (FromTransaction (builtId two)) []
                r `shouldBe` SeveralOutputsHoldToken (builtId two) both
        it "names them at a middle step reached through the first of two" $ do
            r <-
                refused
                    (worldOf [two, viaFirst])
                    (FromOutput (holderOf viaFirst 0))
                    []
            r `shouldBe` SeveralOutputsHoldToken (builtId two) both
        it "names them at a middle step reached through the second of two" $ do
            r <-
                refused
                    (worldOf [two, viaSecond])
                    (FromOutput (holderOf viaSecond 0))
                    []
            r `shouldBe` SeveralOutputsHoldToken (builtId two) both
        it "names them at the creator of a start named by the caller" $ do
            r <- refused (worldOf [two]) (FromOutput (holderOf two 1)) []
            r `shouldBe` SeveralOutputsHoldToken (builtId two) both
        it
            "does not raise it for an invalid transaction: it creates only its collateral return"
            $ do
                let invalid =
                        build
                            (plain 64 [fundingRef 0] [tokenOutput 0, tokenOutput 1])
                                { specValid = False
                                , specCollateral = [fundingRef 1]
                                , specReturn = Just (tokenOutput 2)
                                }
                r <- refused (worldOf [invalid]) (FromOutput (holderOf invalid 2)) []
                r `shouldBe` TokenWithoutOrigin (builtId invalid)
    describe
        "every transaction the walk reads is decoded in every field its rules name"
        $ do
            let parent =
                    build
                        ((plain 91 [fundingRef 0] [tokenOutput 0]){specMint = Just mintOfToken})
                ada = legacyOutput (BS.replicate 29 0x66) (coinValue (uint 7)) []
                badValue = legacyOutput (BS.replicate 29 0x66) (array [nullItem, mapOf []]) []
                undecodable what r = case r of
                    UndecodableTransaction i _ -> i `shouldBe` what
                    other -> expectationFailure (show other)
            it
                "refuses a move whose mint is malformed, though it needs no mint to decide"
                $ do
                    let move =
                            build
                                (plain 92 [holderOf parent 0] [tokenOutput 1])
                                    { specMint = Just nullItem
                                    }
                    r <-
                        refused (worldOf [parent, move]) (FromOutput (holderOf move 0)) []
                    undecodable (builtId move) r
            it
                "refuses a move with a malformed value in an output that does not hold the token"
                $ do
                    let move = build (plain 93 [holderOf parent 0] [tokenOutput 1, badValue])
                    r <-
                        refused (worldOf [parent, move]) (FromOutput (holderOf move 0)) []
                    undecodable (builtId move) r
            it "refuses a move whose inputs are not a list" $ do
                let theBody = body [(0, uint 3), (1, array [tokenOutput 1])]
                    move =
                        Built
                            { builtId = bodyId theBody
                            , builtMaterial =
                                TxMaterial
                                    { txBody = TransactionBody theBody
                                    , txWitnesses = WitnessSet (mapOf [])
                                    , txAuxiliary = Nothing
                                    , txValid = True
                                    }
                            , builtOutputs = [tokenOutput 1]
                            , builtSpends = []
                            , builtCreates = [(0, tokenOutput 1)]
                            }
                r <-
                    refused (worldOf [parent, move]) (FromOutput (holderOf move 0)) []
                undecodable (builtId move) r
            it
                "refuses the creator of an input that does not hold the token when its mint is malformed"
                $ do
                    let other = build (plain 95 [fundingRef 1] [ada]){specMint = Just nullItem}
                        move =
                            build (plain 96 [holderOf parent 0, holderOf other 0] [tokenOutput 1])
                    r <-
                        refused
                            (worldOf [parent, other, move])
                            (FromOutput (holderOf move 0))
                            []
                    undecodable (builtId other) r
            it
                "refuses the creator of an input that does not hold the token when a value of its outputs is malformed"
                $ do
                    let other = build (plain 97 [fundingRef 1] [ada, badValue])
                        move =
                            build (plain 98 [holderOf parent 0, holderOf other 0] [tokenOutput 1])
                    r <-
                        refused
                            (worldOf [parent, other, move])
                            (FromOutput (holderOf move 0))
                            []
                    undecodable (builtId other) r
            it "refuses a start transaction with a malformed mint" $ do
                let start =
                        build
                            (plain 99 [holderOf parent 0] [tokenOutput 1])
                                { specMint = Just nullItem
                                }
                r <-
                    refused (worldOf [parent, start]) (FromTransaction (builtId start)) []
                undecodable (builtId start) r
            it
                "does not read the mint of an invalid transaction, which has no effect"
                $ do
                    let invalid =
                            build
                                (plain 100 [fundingRef 0] [tokenOutput 0])
                                    { specValid = False
                                    , specCollateral = [holderOf parent 0]
                                    , specMint = Just nullItem
                                    }
                    (result, _) <-
                        walk
                            (oracleOfBuilt (parent : invalid : map funding [0 .. 9]))
                            (worldOf [parent, invalid])
                            (FromTransaction (builtId invalid))
                            []
                    a <- answered result
                    map stepTransaction (walkSteps a)
                        `shouldBe` [builtId parent, builtId invalid]
    describe
        "an invalid transaction mints nothing: only its collateral and its collateral return take effect"
        $ do
            let attempt returned =
                    build
                        (plain 81 [fundingRef 0] [tokenOutput 0])
                            { specMint = Just mintOfToken
                            , specValid = False
                            , specCollateral = [fundingRef 1]
                            , specReturn = returned
                            }
                without = attempt Nothing
                returning = attempt (Just (tokenOutput 1))
                spender = build (plain 82 [holderOf returning 1] [tokenOutput 2])
            it "has no origin as a start transaction, with no collateral return" $ do
                r <-
                    refused (worldOf [without]) (FromTransaction (builtId without)) []
                r `shouldBe` TokenWithoutOrigin (builtId without)
            it
                "has no origin as a start transaction, with a collateral return that holds the token"
                $ do
                    r <-
                        refused (worldOf [returning]) (FromTransaction (builtId returning)) []
                    r `shouldBe` TokenWithoutOrigin (builtId returning)
            it "has no origin at a middle step reached at its collateral return" $ do
                r <-
                    refused (worldOf [returning]) (FromOutput (holderOf returning 1)) []
                r `shouldBe` TokenWithoutOrigin (builtId returning)
            it
                "has no origin when a later transaction spends its collateral return"
                $ do
                    r <-
                        refused
                            (worldOf [returning, spender])
                            (FromOutput (holderOf spender 0))
                            []
                    r `shouldBe` TokenWithoutOrigin (builtId returning)
    describe "a transaction that neither spends the token nor mints it" $ do
        let origin recipe =
                let s = build recipe
                in  (s, worldOf [s])
        it "has no origin when it spends only other outputs" $ do
            let (s, w') = origin (plain 31 [fundingRef 0] [tokenOutput 0])
            r <- refused w' (FromOutput (holderOf s 0)) []
            r `shouldBe` TokenWithoutOrigin (builtId s)
        it "has no origin when it mints other assets only" $ do
            let (s, w') =
                    origin
                        (plain 32 [fundingRef 0] [tokenOutput 0])
                            { specMint =
                                Just
                                    ( mintItem
                                        [ (BS.replicate 28 0xcc, [("unrelated", uint 5)])
                                        , (policy, [("other-name", uint 1)])
                                        ]
                                    )
                            }
            r <- refused w' (FromOutput (holderOf s 0)) []
            r `shouldBe` TokenWithoutOrigin (builtId s)
        it "has no origin when it burns the token" $ do
            let (s, w') =
                    origin
                        (plain 33 [fundingRef 0] [tokenOutput 0])
                            { specMint = Just (mintItem [(policy, [(tokenName, negative 0)])])
                            }
            r <- refused w' (FromOutput (holderOf s 0)) []
            r `shouldBe` TokenWithoutOrigin (builtId s)
        it
            "has no origin when it spends the output beside the one that holds the token"
            $ do
                let parent =
                        build
                            ( ( plain
                                    34
                                    [fundingRef 0]
                                    [ tokenOutput 0
                                    , legacyOutput (BS.replicate 29 0x65) (coinValue (uint 9)) []
                                    ]
                              )
                                { specMint = Just mintOfToken
                                }
                            )
                    s = build (plain 35 [holderOf parent 1] [tokenOutput 1])
                r <- refused (worldOf [parent, s]) (FromOutput (holderOf s 0)) []
                r `shouldBe` TokenWithoutOrigin (builtId s)
        it
            "is refused as a start from a transaction that spent nothing of the token"
            $ do
                let s =
                        build
                            ( plain
                                36
                                [fundingRef 0]
                                [legacyOutput (BS.replicate 29 0x66) (coinValue (uint 7)) []]
                            )
                r <- refused (worldOf [s]) (FromTransaction (builtId s)) []
                r `shouldBe` TokenWithoutOrigin (builtId s)
    describe "a transaction the provider does not supply" $ do
        let without i = w{worldLedger = Map.delete i (worldLedger w)}
        it "names the creator of the start" $ do
            let i = builtId newest
            r <- refused (without i) FromLiveOutput []
            r `shouldBe` TransactionNotSupplied i
        it "names the one missing among the creators of a batch" $
            forM_ [0, 2] $ \k -> do
                let i = inputTxId (builtSpends newest !! k)
                r <- refused (without i) FromLiveOutput []
                r `shouldBe` TransactionNotSupplied i
        it
            "names a transaction missing late in the walk, and returns no partial walk"
            $ do
                let i = inputTxId (firstSpend (chainMint c))
                r <- refused (without i) FromLiveOutput []
                r `shouldBe` TransactionNotSupplied i
    describe "a transaction that does not decode" $ do
        let truncated =
                let b = builtMaterial (chainMint c)
                    bytes = case txBody b of TransactionBody x -> BS.take 20 x
                in  ( bodyId bytes
                    , b{txBody = TransactionBody bytes}
                    )
            (badId, badMaterial) = truncated
            withBad = w{worldLedger = Map.insert badId badMaterial (worldLedger w)}
        it
            "names a truncated creator of the start whose body hashes to its id"
            $ do
                r <- refused withBad (FromOutput (TxInput badId 0)) []
                case r of
                    UndecodableTransaction i _ -> i `shouldBe` badId
                    other -> expectationFailure (show other)
        it "names a truncated creator of a spent input" $ do
            let s = build (plain 41 [TxInput badId 0] [tokenOutput 0])
            r <-
                refused
                    withBad
                        { worldLedger =
                            Map.insert (builtId s) (builtMaterial s) (worldLedger withBad)
                        }
                    (FromOutput (holderOf s 0))
                    []
            case r of
                UndecodableTransaction i _ -> i `shouldBe` badId
                other -> expectationFailure (show other)
        it
            "names the transaction and the index when the creator has no output there"
            $ do
                let parent = chainMint c
                    s = build (plain 42 [TxInput (builtId parent) 7] [tokenOutput 0])
                r <-
                    refused
                        w
                            { worldLedger = Map.insert (builtId s) (builtMaterial s) (worldLedger w)
                            }
                        (FromOutput (holderOf s 0))
                        []
                case r of
                    UndecodableTransaction i msg -> do
                        i `shouldBe` builtId parent
                        msg `shouldSatisfy` T.isInfixOf "no output at index 7"
                    other -> expectationFailure (show other)
        it "names the start output that its creator does not have" $ do
            let parent = chainMint c
            r <- refused w (FromOutput (TxInput (builtId parent) 9)) []
            case r of
                UndecodableTransaction i msg -> do
                    i `shouldBe` builtId parent
                    msg `shouldSatisfy` T.isInfixOf "no output at index 9"
                other -> expectationFailure (show other)
    describe "a refusal of the reader" $ do
        let refusal = RefuseUnavailable UnavailableRefusal{unavailableReason = "not now"}
        it "is passed through when the outputs read is refused" $ do
            r <-
                refused
                    w
                        { worldRefusing = \o -> if o == OperationOutputs then Just refusal else Nothing
                        }
                    FromLiveOutput
                    []
            r `shouldBe` ReaderRefused (Refused refusal)
        it "is passed through when the transactions read is refused" $ do
            r <-
                refused
                    w
                        { worldRefusing = \o -> if o == OperationTransactions then Just refusal else Nothing
                        }
                    FromLiveOutput
                    []
            r `shouldBe` ReaderRefused (Refused refusal)
        it "is passed through when a body is not the transaction asked" $ do
            let i = builtId newest
                other = builtMaterial (chainMint c)
            r <-
                refused
                    w{worldLedger = Map.insert i other (worldLedger w)}
                    FromLiveOutput
                    []
            r `shouldBe` ReaderRefused (EntryNotAsked OperationTransactions 0)

    describe "over answers written from the recorded ones" $ do
        recordings <- runIO (loadRecordings fixtureDirectory)
        let hex = hexTxId
            tx3327 =
                hex "33279a6d1268819b20991e251de2733c64db7aa9664ae38aea4ef9558a3400ad"
            tx0393 =
                hex "03933597c0fd71f289af95320a0215e2594e12fc56223c1fde386749d39b8ecf"
            txF6de =
                hex "f6deaaae1d0e2d6debff7adf21a54547b3ecf059b04a4582630cca1ac1504af7"
            live = TxInput txIdC8c5 0
            walkWith changes start checkpoints = do
                provider <-
                    providerAnsweringWith configured (answering recordings changes)
                result <-
                    withProvider needNothing preprod provider $ \reader ->
                        walkUniqueToken reader assetBb41 start checkpoints
                answered' <- either (\e -> fail ("no reader: " <> show e)) pure result
                -- an answer is held to the rules of every answer, here too
                either
                    (const (pure ()))
                    ( owe
                        Oracle
                            { oracleMaterial = Just . materialOf recordings
                            , oracleOutput = Just . entryOutput . expectedEntry recordings
                            }
                    )
                    answered'
                pure answered'
            refusedWith changes start checkpoints = do
                result <- walkWith changes start checkpoints
                case result of
                    Left r -> pure r
                    Right a -> fail ("answered: " <> show a)
            -- written from the transaction c8c5be03: its inputs replaced
            spendingTwoHolders =
                writtenFrom
                    recordings
                    txIdC8c5
                    (setInputs [TxInput tx3327 0, TxInput tx0393 0])
                    id
            spendingNoHolder =
                writtenFrom recordings txIdC8c5 (setInputs [TxInput txF6de 0]) id
            -- written from the transaction c8c5be03: its first output created twice
            creatingTwoHolders =
                writtenFrom
                    recordings
                    txIdC8c5
                    id
                    (\case o : _ -> [o, o]; [] -> [])
            -- written from the transaction c8c5be03: its outputs removed
            creatingNothing = writtenFrom recordings txIdC8c5 (dropEntry 1) id
        describe "controls: the writers give answers the backend accepts" $ do
            let backend changes =
                    providerAnsweringWith configured (answering recordings changes)
                liveOutputs changes = do
                    provider <- backend changes
                    answer <-
                        providerOutputs
                            provider
                            (OutputsRequest preprod AtTip (QueryAsset assetBb41))
                    pure (fmap (map entryInput . answerValue) answer)
                found changes ids = do
                    provider <- backend changes
                    answer <-
                        providerTransactions
                            provider
                            (TransactionsRequest preprod (NE.fromList ids))
                    pure
                        ( fmap
                            ( map
                                ( \case
                                    TransactionFound _ -> True
                                    TransactionNotFound -> False
                                )
                                . NE.toList
                                . answerValue
                            )
                            answer
                        )
            it
                "the recorded asset_utxos answer rewritten without a change is the recorded live output"
                $ liveOutputs unchanged{changeAssetUtxos = Just (rewriteRows id)}
                    `shouldReturn` Right [live]
            it
                "rewritten as an empty list, the backend answers no output (not a refusal)"
                $ liveOutputs
                    unchanged{changeAssetUtxos = Just (rewriteRows (const []))}
                    `shouldReturn` Right []
            it
                "rewritten with a second row, the backend answers both outputs (not a refusal)"
                $ do
                    let second rows =
                            rows
                                <> [ withField
                                        "tx_hash"
                                        (String (hexText (case tx3327 of TxId b -> b)))
                                        row
                                   | row <- take 1 rows
                                   ]
                    answer <-
                        liveOutputs unchanged{changeAssetUtxos = Just (rewriteRows second)}
                    fmap sort answer `shouldBe` Right (sort [live, TxInput tx3327 0])
            it
                "each written transaction is supplied by the backend under its own id"
                $ forM_
                    [ spendingTwoHolders
                    , spendingNoHolder
                    , creatingTwoHolders
                    , creatingNothing
                    ]
                $ \wr ->
                    found unchanged{changeWritten = [wr]} [writtenId wr]
                        `shouldReturn` Right [True]
            it
                "an absent transaction is not found at its position and the others are found"
                $ found unchanged{changeAbsent = [tx3327]} [txIdC8c5, tx3327, tx0393]
                    `shouldReturn` Right [True, False, True]
            it "a batch of recorded transactions is supplied, in the order asked" $
                found unchanged [tx3327, txIdC8c5, txF6de]
                    `shouldReturn` Right [True, True, True]
        it
            "no live output: the recorded asset_utxos answer written as an empty list"
            $ do
                r <-
                    refusedWith
                        unchanged{changeAssetUtxos = Just (rewriteRows (const []))}
                        FromLiveOutput
                        []
                r `shouldBe` NoLiveOutput
        it
            "several live outputs: the recorded asset_utxos answer written with a second row, the output of 33279a6d"
            $ do
                let second rows =
                        rows
                            <> [ withField
                                    "tx_hash"
                                    (String (hexText (case tx3327 of TxId b -> b)))
                                    row
                               | row <- take 1 rows
                               ]
                r <-
                    refusedWith
                        unchanged{changeAssetUtxos = Just (rewriteRows second)}
                        FromLiveOutput
                        []
                case r of
                    SeveralLiveOutputs found ->
                        sort (NE.toList found)
                            `shouldBe` sort [live, TxInput tx3327 0]
                    other -> expectationFailure (show other)
        it
            "a start without the token: the recorded output c8c5be03 #1 (its change), the recordings unchanged"
            $ do
                r <- refusedWith unchanged (FromOutput (TxInput txIdC8c5 1)) []
                r `shouldBe` StartWithoutToken (TxInput txIdC8c5 1)
        it
            "no output at the index: the recorded transaction c8c5be03 asked for its output 7"
            $ do
                r <- refusedWith unchanged (FromOutput (TxInput txIdC8c5 7)) []
                case r of
                    UndecodableTransaction i msg -> do
                        i `shouldBe` txIdC8c5
                        msg `shouldSatisfy` T.isInfixOf "no output at index 7"
                    other -> expectationFailure (show other)
        it "a body that does not read: c8c5be03 written without its outputs" $ do
            r <-
                refusedWith
                    unchanged{changeWritten = [creatingNothing]}
                    (FromTransaction (writtenId creatingNothing))
                    []
            case r of
                UndecodableTransaction i _ -> i `shouldBe` writtenId creatingNothing
                other -> expectationFailure (show other)
        it
            "several inputs hold the token: c8c5be03 written spending the outputs of 33279a6d and 03933597 that hold it"
            $ do
                r <-
                    refusedWith
                        unchanged{changeWritten = [spendingTwoHolders]}
                        (FromTransaction (writtenId spendingTwoHolders))
                        []
                r
                    `shouldBe` SeveralInputsHoldToken
                        (writtenId spendingTwoHolders)
                        (TxInput tx3327 0 :| [TxInput tx0393 0])
        it
            "several outputs hold the token: c8c5be03 written with its token output created twice"
            $ do
                r <-
                    refusedWith
                        unchanged{changeWritten = [creatingTwoHolders]}
                        (FromTransaction (writtenId creatingTwoHolders))
                        []
                r
                    `shouldBe` SeveralOutputsHoldToken
                        (writtenId creatingTwoHolders)
                        ( TxInput (writtenId creatingTwoHolders) 0
                            :| [TxInput (writtenId creatingTwoHolders) 1]
                        )
        it
            "no origin: c8c5be03 written spending only an output of f6deaaae, which does not hold the token (its mint is of another asset)"
            $ do
                r <-
                    refusedWith
                        unchanged{changeWritten = [spendingNoHolder]}
                        (FromTransaction (writtenId spendingNoHolder))
                        []
                r `shouldBe` TokenWithoutOrigin (writtenId spendingNoHolder)
        it
            "a transaction not supplied: the recorded answer for 33279a6d written as no row"
            $ do
                r <-
                    refusedWith
                        unchanged{changeAbsent = [tx3327]}
                        FromLiveOutput
                        []
                r `shouldBe` TransactionNotSupplied tx3327
        it
            "a refusal of the reader: the recorded asset_utxos answer written with status 500"
            $ do
                r <-
                    refusedWith
                        unchanged
                            { changeAssetUtxos = Just (\response -> response{httpStatus = 500})
                            }
                        FromLiveOutput
                        []
                case r of
                    ReaderRefused (Refused (RefuseUnavailable _)) -> pure ()
                    other -> expectationFailure (show other)

-- ---------------------------------------------------------------------
-- Starts

startsSpec :: Spec
startsSpec = describe "starts" $ do
    let c = chain 4
        w = world c
    it
        "starts at a named output, by its exact index, and reads no outputs by asset"
        $ forM_ [0 .. 4]
        $ \n -> do
            (a, requests) <- walked c w (FromOutput (holder c n)) []
            walkEnd a `shouldBe` NoIntersection
            map stepTransaction (walkSteps a)
                `shouldBe` map builtId (take (n + 1) (chainPath c))
            readOutputs (readsOf requests) `shouldBe` []
    it "stops a walk from a named output at its checkpoint" $ do
        (a, _) <- walked c w (FromOutput (holder c 3)) [holder c 1]
        walkEnd a `shouldBe` Intersection (holder c 1)
        map stepTransaction (walkSteps a)
            `shouldBe` map builtId (take 2 (drop 2 (chainPath c)))
    describe "from a transaction that spent the token" $ do
        let burner =
                build
                    ( plain
                        90
                        [holder c 4, fundingRef 1]
                        [legacyOutput (BS.replicate 29 0x66) (coinValue (uint 7)) []]
                    )
                        { specMint = Just (mintItem [(policy, [(tokenName, negative 0)])])
                        }
            burning =
                w
                    { worldLedger =
                        Map.insert (builtId burner) (builtMaterial burner) (worldLedger w)
                    }
            oracle = oracleOfBuilt (burner : chainPath c <> chainFunding c)
        it
            "ends with a step that burned the token: it created no token output"
            $ do
                (result, requests) <-
                    walk oracle burning (FromTransaction (builtId burner)) []
                a <- answered result
                walkEnd a `shouldBe` NoIntersection
                map stepTransaction (walkSteps a)
                    `shouldBe` map builtId (chainPath c) <> [builtId burner]
                let lastStep = last (walkSteps a)
                stepCreated lastStep `shouldBe` Nothing
                fmap entryInput (stepSpent lastStep) `shouldBe` Just (holder c 4)
                readOutputs (readsOf requests) `shouldBe` []
        it "returns the burn alone when the token it spent is the checkpoint" $ do
            (result, _) <-
                walk oracle burning (FromTransaction (builtId burner)) [holder c 4]
            a <- answered result
            walkEnd a `shouldBe` Intersection (holder c 4)
            map stepTransaction (walkSteps a) `shouldBe` [builtId burner]
        it
            "starts at a transaction that moved the token and created its output"
            $ do
                let moved = chainPath c !! 2
                (a, _) <- walked c w (FromTransaction (builtId moved)) []
                map stepTransaction (walkSteps a)
                    `shouldBe` map builtId (take 3 (chainPath c))
                fmap (fmap entryInput . stepCreated) (take 1 (reverse (walkSteps a)))
                    `shouldBe` [Just (holder c 2)]

-- ---------------------------------------------------------------------
-- Reads

-- | The batches the walk of a chain must ask, newest step first.
expectedBatches :: Chain -> [[TxId]]
expectedBatches c = go [builtId (last path)] (reverse path)
  where
    path = chainPath c
    go known (b : older) =
        let creators = nub [inputTxId i | i <- builtSpends b]
            fresh = filter (`notElem` known) creators
        in  [fresh | not (null fresh)] <> go (known <> fresh) older
    go _ [] = []

readsSpec :: Spec
readsSpec = describe "reads" $ do
    it
        "asks the live output by asset once, then one batch per step of the creators not yet read"
        $ forM_ [0 .. 5]
        $ \n -> do
            let c = chain n
            (_, requests) <- walked c (world c) FromLiveOutput []
            let r = readsOf requests
            readOutputs r `shouldBe` [QueryAsset asset]
            map sort (readBatches r)
                `shouldBe` map sort ([builtId (last (chainPath c))] : expectedBatches c)
            readLineages r `shouldBe` []
            readOthers r `shouldBe` []
    it
        "asks once for the parent of a transaction that spends two of its outputs, in the batch of that step"
        $ do
            let c = chain 4
                parentsOf b = map inputTxId (builtSpends b)
                sharing b = length (parentsOf b) /= length (nub (parentsOf b))
            -- the chain has such steps: the case is not vacuous
            map builtId (filter sharing (chainPath c))
                `shouldSatisfy` (not . null)
            (_, requests) <- walked c (world c) FromLiveOutput []
            let batches = readBatches (readsOf requests)
            forM_ batches $ \batch -> length batch `shouldBe` length (nub batch)
            forM_ (filter sharing (chainPath c)) $ \b ->
                forM_
                    ( filter
                        (\p -> length (filter (== p) (parentsOf b)) > 1)
                        (nub (parentsOf b))
                    )
                    $ \p ->
                        length (concatMap (filter (== p)) batches) `shouldBe` 1
    it "never asks for a transaction twice" $
        forM_ [1 .. 5] $ \n -> do
            let c = chain n
            (_, requests) <- walked c (world c) FromLiveOutput []
            let ids = concat (readBatches (readsOf requests))
            length ids `shouldSatisfy` (> n)
            length ids `shouldBe` length (nub ids)
    it "asks for fewer transactions when a checkpoint is met" $ do
        let c = chain 5
        (a, requests) <- walked c (world c) FromLiveOutput [holder c 3]
        walkEnd a `shouldBe` Intersection (holder c 3)
        let asked = concat (readBatches (readsOf requests))
        asked `shouldSatisfy` notElem (builtId (chainMint c))
    it
        "uses no operation beyond outputs and transactions, even with a provider that walks lineage"
        $ do
            let c = chain 3
            (_, requests) <-
                walked
                    c
                    (world c)
                        { worldProfile = lineageProfile
                        , worldLineage = \_ _ -> LineageNotFound
                        }
                    FromLiveOutput
                    []
            readBatches (readsOf requests) `shouldSatisfy` (not . null)
            readOthers (readsOf requests) `shouldBe` []

-- ---------------------------------------------------------------------
-- Lineage

lineageProfile :: CapabilityProfile
lineageProfile =
    CapabilityProfile
        { profileBindsPoints = False
        , profileEvidence = []
        , profileWalksLineage = True
        }

lineageSpec :: Spec
lineageSpec = describe "lineage" $ do
    let c = chain 4
        plainWorld = world c
        -- material that no transaction of the walk is, nor ever needs: a
        -- transaction nobody spends from, and one whose body is cut short
        stranger =
            build
                (plain 777 [TxInput (TxId (BS.replicate 32 0x99)) 0] [tokenOutput 0])
        cutShort =
            let m = builtMaterial (chainMint c)
            in  m
                    { txBody = case txBody m of TransactionBody b -> TransactionBody (BS.take 20 b)
                    }
        unrelated = [builtMaterial stranger, cutShort]
        supplying materials =
            plainWorld
                { worldProfile = lineageProfile
                , worldLineage = \_ _ -> LineageWalk materials
                }
        newestFirst = map builtMaterial (reverse (chainPath c))
        askedIds requests = concat (readBatches (readsOf requests))
    it
        "answers exactly what a provider that does not walk lineage answers"
        $ do
            (plainAnswer, _) <- walked c plainWorld FromLiveOutput [holder c 1]
            map stepTransaction (walkSteps plainAnswer)
                `shouldBe` map builtId (drop 2 (chainPath c))
            forM_
                [ unrelated <> newestFirst <> map builtMaterial (chainFunding c)
                , unrelated <> newestFirst
                , newestFirst <> unrelated
                , newestFirst <> map builtMaterial (chainFunding c) <> unrelated
                , take 2 newestFirst
                , reverse newestFirst
                , []
                ]
                $ \materials -> do
                    (a, _) <- walked c (supplying materials) FromLiveOutput [holder c 1]
                    a `shouldBe` plainAnswer
    it
        "uses the material it was given: a transaction it supplied is not asked again"
        $ forM_ [take 1 newestFirst, take 3 newestFirst, newestFirst]
        $ \materials -> do
            (a, requests) <- walked c (supplying materials) FromLiveOutput []
            map stepTransaction (walkSteps a) `shouldBe` map builtId (chainPath c)
            askedIds requests `shouldSatisfy` (not . null)
            let supplied = map materialId materials
            askedIds requests `shouldSatisfy` all (`notElem` supplied)
    it
        "asks nothing of the transactions when the lineage supplies everything the walk reads"
        $ do
            (a, requests) <-
                walked
                    c
                    (supplying (newestFirst <> map builtMaterial (chainFunding c)))
                    FromLiveOutput
                    []
            map stepTransaction (walkSteps a) `shouldBe` map builtId (chainPath c)
            readBatches (readsOf requests) `shouldBe` []
    it
        "ignores material that is not a transaction the walk needs, whatever its place in the answer"
        $ do
            (a, requests) <-
                walked c (supplying (unrelated <> newestFirst)) FromLiveOutput []
            map stepTransaction (walkSteps a) `shouldBe` map builtId (chainPath c)
            askedIds requests `shouldSatisfy` notElem (builtId stranger)
    describe "the sequence of reads of a provider that walks lineage" $ do
        let top = length (chainPath c) - 1
            -- checkpoints newest first, as a caller holds them, and the
            -- one the walk meets: the first of them on the path
            cases = [[], [1, 0], [3, 2, 1]] :: [[Int]]
            checkpointsOf = map (holder c)

            -- the reads the walk implies: before each batch of creators not
            -- yet known, and not already supplied by an earlier lineage
            -- answer, a lineage read from the output being expanded with the
            -- transactions of all the checkpoints as the frontier; whatever
            -- an answer supplies is kept until it is used, the rest is asked
            -- in a batch. The answer may depend on where the read starts.
            modelTraceWith answerFor checkpoints =
                let ev0 =
                        fetchModel
                            (holder c top)
                            [builtId (chainPath c !! top)]
                            ([], [], 0 :: Int)
                in  fst ev0 <> expand top (snd ev0)
              where
                frontier = map inputTxId checkpoints
                fetchModel from ids (known, pool, calls) =
                    let unseen = nub (filter (`notElem` known) ids)
                        remaining = filter (`notElem` pool) unseen
                        pool' = pool <> map materialId (answerFor calls from)
                        rest = filter (`notElem` pool') remaining
                    in  if null remaining
                            then ([], (known <> unseen, pool, calls))
                            else
                                ( AskedLineage from frontier
                                    : [AskedTransactions (sort rest) | not (null rest)]
                                , (known <> unseen, pool', calls + 1)
                                )
                expand i state =
                    let (events, state') =
                            fetchModel
                                (holder c i)
                                (map inputTxId (builtSpends (chainPath c !! i)))
                                state
                    in  events
                            <> if i == 0 || (holder c (i - 1) `elem` checkpoints)
                                then []
                                else expand (i - 1) state'
            modelTrace supplied = modelTraceWith (\_ _ -> supplied)

            -- before each batch of creators, a lineage read from the output
            -- being expanded with the transactions of ALL the checkpoints as
            -- the frontier: the start's creator, then each step down to the
            -- one that meets the checkpoint
            expectedTrace ks = modelTrace [] (checkpointsOf ks)
            sortedBatches =
                map
                    ( \case
                        AskedTransactions ids -> AskedTransactions (sort ids)
                        other -> other
                    )
            traceOf ks = do
                (_, requests) <-
                    walked c (supplying []) FromLiveOutput (checkpointsOf ks)
                pure (sortedBatches (askedOf requests))
        it
            "asks, before every batch, from the output being expanded, with every checkpoint as the frontier"
            $ forM_ cases
            $ \ks ->
                traceOf ks >>= (`shouldBe` expectedTrace ks)
        describe "the check tells the wrong sequences from the right one" $ do
            let ks = [1, 0] :: [Int]
                right = expectedTrace ks
                firstCheckpointOnly =
                    map
                        (\case AskedLineage f fr -> AskedLineage f (take 1 fr); other -> other)
                        right
                lineageOnce = take 2 right <> [t | t@(AskedTransactions _) <- drop 2 right]
                staleFrom =
                    case right of
                        AskedLineage f _ : _ ->
                            map
                                (\case AskedLineage _ fr -> AskedLineage f fr; other -> other)
                                right
                        _ -> right
                afterItsBatch = concat [[b, l] | (l, b) <- pairs right]
                pairs (l : b : rest) = (l, b) : pairs rest
                pairs _ = []
            it
                "the right sequence has a lineage read from more than one output and a frontier of several transactions"
                $ do
                    length (nub [f | AskedLineage f _ <- right]) `shouldSatisfy` (> 1)
                    all (\case AskedLineage _ fr -> length fr > 1; _ -> True) right
                        `shouldBe` True
            it
                "differs from a walk that gives only the first checkpoint's transaction"
                $ firstCheckpointOnly `shouldNotBe` right
            it "differs from a walk that asks the lineage once" $
                lineageOnce `shouldNotBe` right
            it "differs from a walk that keeps asking from the first output" $
                staleFrom `shouldNotBe` right
            it
                "differs from a walk that asks the lineage after the batch it is for"
                $ afterItsBatch `shouldNotBe` right
        it
            "reads nothing for a step whose creators are all read"
            $ do
                let reads' = [() | AskedLineage _ _ <- modelTrace [] []]
                length reads' `shouldSatisfy` (< length (chainPath c) + 1)
                (_, requests) <- walked c (supplying []) FromLiveOutput []
                length (readLineages (readsOf requests)) `shouldBe` length reads'
        describe "when the answer depends on where the read starts" $ do
            let newest = chainPath c !! top
                parent = chainPath c !! (top - 1)
                -- the first read supplies the child and its parent, the later
                -- ones nothing
                answerFor n _
                    | n == 0 = [builtMaterial newest, builtMaterial parent]
                    | otherwise = []
                dependent =
                    plainWorld
                        { worldProfile = lineageProfile
                        , worldLineageNth = Just (\n from -> LineageWalk (answerFor n from))
                        }
            it
                "keeps what one answer supplied until it is needed: the parent supplied with the child is never asked for"
                $ do
                    (a, requests) <- walked c dependent FromLiveOutput []
                    map stepTransaction (walkSteps a) `shouldBe` map builtId (chainPath c)
                    askedIds requests `shouldSatisfy` notElem (builtId parent)
            it
                "asks exactly the sequence the answers imply, and gives the answer of a provider that does not walk lineage"
                $ forM_ [[], map (holder c) [1, 0]]
                $ \checkpoints -> do
                    (plain', _) <- walked c plainWorld FromLiveOutput checkpoints
                    (a, requests) <- walked c dependent FromLiveOutput checkpoints
                    a `shouldBe` plain'
                    sortedBatches (askedOf requests)
                        `shouldBe` modelTraceWith answerFor checkpoints
        describe
            "when the answer is a function of the output the read starts from"
            $ do
                let
                    -- from the newest output it supplies the newest transaction and
                    -- every older one but the mint; from any other output, nothing
                    answerFor _ from
                        | from == holder c top =
                            [builtMaterial (chainPath c !! k) | k <- [top, top - 1 .. 1]]
                        | otherwise = []
                    byOrigin =
                        plainWorld
                            { worldProfile = lineageProfile
                            , worldLineageNth = Just (\n from -> LineageWalk (answerFor n from))
                            }
                    suppliedIds = [builtId (chainPath c !! k) | k <- [top, top - 1 .. 1]]
                it
                    "asks for none of what the first answer supplied, whatever the later answers"
                    $ do
                        (a, requests) <- walked c byOrigin FromLiveOutput []
                        map stepTransaction (walkSteps a) `shouldBe` map builtId (chainPath c)
                        askedIds requests `shouldSatisfy` all (`notElem` suppliedIds)
                it
                    "asks exactly the sequence the answers imply, and gives the answer of a provider that does not walk lineage"
                    $ forM_ [[], map (holder c) [1, 0], [holder c 0]]
                    $ \checkpoints -> do
                        (plain', _) <- walked c plainWorld FromLiveOutput checkpoints
                        (a, requests) <- walked c byOrigin FromLiveOutput checkpoints
                        a `shouldBe` plain'
                        sortedBatches (askedOf requests)
                            `shouldBe` modelTraceWith answerFor checkpoints
        describe "when the provider supplies only part" $ do
            let supplies =
                    [ take 1 newestFirst
                    , take 2 newestFirst
                    , take 3 newestFirst
                    , newestFirst
                    ]
                frontiers = [[], map (holder c) [1, 0]]
                head' xs = case xs of
                    x : _ -> x
                    [] -> error "no origin"
                froms = concatMap (\case AskedLineage f _ -> [f]; _ -> [])
                withFroms = go
                  where
                    go (f : fs) (AskedLineage _ fr : rest) = AskedLineage f fr : go fs rest
                    go fs (other : rest) = other : go fs rest
                    go _ [] = []
            it
                "asks exactly that sequence: every lineage read's origin and frontier, interleaved with the batches"
                $ forM_ supplies
                $ \supplied -> forM_ frontiers $ \checkpoints -> do
                    (_, requests) <-
                        walked c (supplying supplied) FromLiveOutput checkpoints
                    sortedBatches (askedOf requests)
                        `shouldBe` modelTrace supplied checkpoints
            describe
                "the check tells the stale and shifted walks from the right one"
                $ do
                    let supplied = take 1 newestFirst
                        checkpoints = map (holder c) [1, 0]
                        right = modelTrace supplied checkpoints
                        origins = froms right
                    it
                        "the sequence has reads from four different outputs, after the first read"
                        $ length (nub origins) `shouldSatisfy` (>= 3)
                    it "differs from a walk that asks from the first output every time" $
                        withFroms (map (const (head' origins)) origins) right
                            `shouldNotBe` right
                    it
                        "differs from a walk that asks from the first output four times and then goes on"
                        $ withFroms (replicate 4 (head' origins) <> drop 4 origins) right
                            `shouldNotBe` right
                    it
                        "differs from a walk that is one read behind: each read from the previous origin"
                        $ withFroms (take 1 origins <> origins) right `shouldNotBe` right
                    it "differs from a walk that stops asking after the first read" $
                        take 2 right <> [t | t@(AskedTransactions _) <- drop 2 right]
                            `shouldNotBe` right
    it "passes on a refusal of the lineage operation" $ do
        let refusal =
                RefuseUnavailable UnavailableRefusal{unavailableReason = "no lineage"}
        r <-
            refused
                (supplying [])
                    { worldRefusing = \o -> if o == OperationLineage then Just refusal else Nothing
                    }
                FromLiveOutput
                []
        r `shouldBe` ReaderRefused (Refused refusal)
    it "does not ask the lineage of a provider that does not walk it" $ do
        (_, requests) <- walked c plainWorld FromLiveOutput []
        readBatches (readsOf requests) `shouldSatisfy` (not . null)
        readLineages (readsOf requests) `shouldBe` []

-- ---------------------------------------------------------------------
-- Bytes

bytesSpec :: Spec
bytesSpec = describe "bytes" $ do
    let c = chain 7
        oracle = chainOracle c
    it
        "returns the material and the outputs as received, in every form the token output takes"
        $ do
            (a, _) <- walked c (world c) FromLiveOutput []
            length (walkSteps a) `shouldBe` 8
            forM_ (zip (walkSteps a) (chainPath c)) $ \(s, b) ->
                stepMaterial s `shouldBe` builtMaterial b
            violations oracle a `shouldBe` []
    it "keeps the witness set and the auxiliary data of every transaction" $ do
        (a, _) <- walked c (world c) FromLiveOutput []
        map (txAuxiliary . stepMaterial) (walkSteps a)
            `shouldSatisfy` (\xs -> any (/= Nothing) xs && elem Nothing xs)
        map (txWitnesses . stepMaterial) (walkSteps a)
            `shouldBe` map (txWitnesses . builtMaterial) (chainPath c)
    describe "the rules every answer is held to can fail" $ do
        let answerOf = do
                (a, _) <- walked c (world c) FromLiveOutput []
                length (walkSteps a) `shouldBe` length (chainPath c)
                pure a
            broken name change =
                it name $ do
                    a <- answerOf
                    violations oracle (change a) `shouldNotBe` []
            onStep n f a =
                a
                    { walkSteps =
                        [ if i == n then f s else s | (i, s) <- zip [0 :: Int ..] (walkSteps a)
                        ]
                    }
            bumpIndex e =
                e
                    { entryInput =
                        (entryInput e){inputIndex = inputIndex (entryInput e) + 1}
                    }
            flipLast (Output o) = Output (BS.init o <> BS.pack [BS.last o + 1])
        it "accepts the untouched answer" $ do
            a <- answerOf
            violations oracle a `shouldBe` []
        broken
            "refuses a created output of the right transaction and the wrong index"
            $ onStep 3 (\s -> s{stepCreated = bumpIndex <$> stepCreated s})
        broken
            "refuses a spent output of the right transaction and the wrong index"
            $ onStep 4 (\s -> s{stepSpent = bumpIndex <$> stepSpent s})
        broken "refuses output bytes that were written again" $
            onStep
                2
                ( \s ->
                    s
                        { stepCreated =
                            (\e -> e{entryOutput = flipLast (entryOutput e)}) <$> stepCreated s
                        }
                )
        broken "refuses a witness set that was changed" $
            onStep
                5
                ( \s ->
                    s{stepMaterial = (stepMaterial s){txWitnesses = WitnessSet "changed"}}
                )
        broken "refuses a mint that spends an output" $
            onStep 0 (\s -> s{stepSpent = stepCreated s})
        broken
            "refuses a first step that is not the mint when nothing was met"
            $ \a -> a{walkSteps = drop 1 (walkSteps a)}
    it
        "does not take the output beside the one that holds the token for the one that held it"
        $ do
            let parent =
                    build
                        ( plain
                            51
                            [fundingRef 0]
                            [ tokenOutput 0
                            , legacyOutput (BS.replicate 29 0x65) (coinValue (uint 9)) []
                            ]
                        )
                            { specMint = Just mintOfToken
                            }
                s = build (plain 52 [holderOf parent 1] [tokenOutput 1])
            r <- refused (worldOf [parent, s]) (FromOutput (holderOf s 0)) []
            r `shouldBe` TokenWithoutOrigin (builtId s)
    it
        "reads an output as it is, whatever its form, from the transaction that created it"
        $ forM_ [0 .. 3]
        $ \variant -> do
            let parent =
                    build
                        ( ( plain
                                (60 + fromIntegral variant)
                                [fundingRef 0]
                                [ legacyOutput (BS.replicate 29 0x65) (coinValue (uint 9)) []
                                , tokenOutput variant
                                ]
                          )
                            { specMint = Just mintOfToken
                            }
                        )
                next =
                    build
                        ( plain
                            (70 + fromIntegral variant)
                            [holderOf parent 1]
                            [tokenOutput variant]
                        )
                w = worldOf [parent, next]
            (result, _) <-
                walk
                    (oracleOfBuilt (parent : next : map funding [0 .. 9]))
                    w
                    (FromOutput (holderOf next 0))
                    []
            a <- answered result
            fmap (fmap entryOutput . stepCreated) (walkSteps a)
                `shouldBe` [ Just (Output (tokenOutput variant))
                           , Just (Output (tokenOutput variant))
                           ]
