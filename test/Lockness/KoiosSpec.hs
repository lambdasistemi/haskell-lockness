module Lockness.KoiosSpec
    ( spec
    , stanzasOf
    , stanzaNamed
    , exposedModules
    ) where

import Control.Exception (ErrorCall (..), throwIO)
import Control.Monad (forM_, unless, void, when)
import Data.Aeson (Value (..))
import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KM
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Either (fromLeft)
import Data.IORef (readIORef, writeIORef)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Text qualified as T
import Data.Vector qualified as V
import Data.Word (Word64)
import Lockness.Koios qualified as Public
import Lockness.Koios.Harness
import Lockness.Koios.HistorySpec qualified as HistorySpec
import Lockness.Koios.Http (httpTransport)
import Lockness.Koios.LineageSpec qualified as LineageSpec
import Lockness.Koios.LoopbackSpec qualified as LoopbackSpec
import Lockness.Koios.MintRecordSpec qualified as MintRecordSpec
import Lockness.Koios.NetworkTimeSpec qualified as NetworkTimeSpec
import Lockness.Koios.Oracle
import Lockness.Koios.ProtocolParametersSpec qualified as ProtocolParametersSpec
import Lockness.Koios.Provider
    ( Config (..)
    , PinnedNetworkTime (..)
    , defaultConfig
    , koiosProviderVia
    )
import Lockness.Koios.ScriptRegisteredSpec qualified as ScriptRegisteredSpec
import Lockness.Koios.Scripted
import Lockness.Koios.SubmitSpec qualified as SubmitSpec
import Lockness.Koios.Surface (inScope)
import Lockness.Koios.TokenSpec qualified as TokenSpec
import Lockness.Koios.Transport
    ( HttpRequest (..)
    , HttpResponse (..)
    , RequestBody (..)
    , Transport (..)
    )
import Lockness.Seam.Objects
import Lockness.Seam.Provider (Provider (..))
import Test.Hspec
    ( Spec
    , after_
    , describe
    , expectationFailure
    , it
    , runIO
    , shouldBe
    )

spec :: Spec
spec = after_ assertNoUnrecordedRequest $ describe "Lockness.Koios" $ do
    recordings <- runIO (loadRecordings fixtureDirectory)
    describe "layer zero" $ do
        describe "profile" $ do
            profile recordings
            configuration recordings
        describe "named point" (namedPoint recordings)
        describe "reads" $ do
            readsOf recordings
            failures recordings
    describe "objects" $ do
        objects recordings
        describe "identity" (identity recordings)
        describe "collateral return" collateralReturn
        describe "format" (format recordings)
        describe "queries" (queries recordings)
        ProtocolParametersSpec.spec recordings
        NetworkTimeSpec.spec recordings
        ScriptRegisteredSpec.spec recordings
        MintRecordSpec.spec recordings
        HistorySpec.spec recordings
        LineageSpec.spec recordings
    describe "Lockness.Koios.Submit" $ do
        SubmitSpec.spec recordings
        LoopbackSpec.spec
        TokenSpec.spec
    describe "surface" surface

-- | A request no recording answered fails the example that made it.
assertNoUnrecordedRequest :: IO ()
assertNoUnrecordedRequest = do
    unrecorded <- readIORef unrecordedRequests
    writeIORef unrecordedRequests []
    unless (null unrecorded) $
        expectationFailure ("unrecorded requests: " <> show unrecorded)
    wrong <- readIORef answerViolations
    writeIORef answerViolations []
    unless (null wrong) $
        expectationFailure
            ( "answers that do not name the network of their request and the tip: "
                <> show wrong
            )

-- ---------------------------------------------------------------------
-- A provider over recordings

-- ---------------------------------------------------------------------
-- The profile and the held points

layerZeroProfile :: CapabilityProfile
layerZeroProfile =
    CapabilityProfile
        { profileBindsPoints = False
        , profileEvidence = []
        , profileWalksLineage = False
        }

profile :: [Recording] -> Spec
profile recordings = do
    it
        "answers the profile query with layer zero: no named point, no evidence, no lineage"
        $ do
            Opened{openedProvider, openedRequests} <- openOver recordings
            answer <- providerProfile openedProvider (ProfileRequest preprod)
            answer
                `shouldBe` Right (OperationAnswer preprod AtTip layerZeroProfile ())
            roundTrips (AnswerProfile <$> answer)
            openedRequests >>= (`shouldBe` [])
    it "answers the points query with no point" $ do
        Opened{openedProvider, openedRequests} <- openOver recordings
        answer <- providerPoints openedProvider (PointsRequest preprod)
        answer `shouldBe` Right (OperationAnswer preprod AtTip [] ())
        roundTrips (AnswerPoints <$> answer)
        openedRequests >>= (`shouldBe` [])
    it "serves the network it names in the request" $ do
        Opened{openedProvider} <- openOver recordings
        answer <-
            providerServedNetwork openedProvider (ServedNetworkRequest preprod)
        fmap answerValue answer `shouldBe` Right preprod

-- ---------------------------------------------------------------------
-- A named point, and a network it does not serve

pointNotHeld :: ChainPoint
pointNotHeld =
    ChainPoint
        { pointSlot = 133795571
        , pointBlockHash =
            BlockHash
                ( hexBytes
                    "6945a02ef15a7633c9719abe9daa9649cad198098c339af5bad99d4483d1191f"
                )
        }

-- | The seven state reads of the format, each made at the given point.
stateReadsAt
    :: ReadAt
    -> Network
    -> Provider
    -> [(OperationName, IO (Either Refusal ()))]
stateReadsAt at network koios =
    [
        ( OperationOutputs
        , forget
            ( providerOutputs
                koios
                (OutputsRequest network at (QueryInput (TxInput txId9c82 0)))
            )
        )
    ,
        ( OperationProtocolParameters
        , forget
            ( providerProtocolParameters
                koios
                (ProtocolParametersRequest network at)
            )
        )
    ,
        ( OperationNetworkTime
        , forget (providerNetworkTime koios (NetworkTimeRequest network at))
        )
    ,
        ( OperationScriptRegistered
        , forget
            ( providerScriptRegistered
                koios
                (ScriptRegisteredRequest network at scriptRegistered)
            )
        )
    ,
        ( OperationMintRecord
        , forget
            (providerMintRecord koios (MintRecordRequest network at asset7c58))
        )
    ,
        ( OperationHistory
        , forget
            ( providerHistory
                koios
                (HistoryRequest network at assetBb41 Nothing Nothing)
            )
        )
    ,
        ( OperationInclusion
        , forget
            ( providerInclusion
                koios
                (InclusionRequest network at (txIdC8c5 :| [txIdZero]))
            )
        )
    ]
  where
    forget = fmap void

namedPoint :: [Recording] -> Spec
namedPoint recordings = do
    pinned <- runIO NetworkTimeSpec.loadPinned
    let pinnedConfig =
            configured
                { configNetworkTime = Just (PinnedNetworkTime preprod pinned)
                }
    forM_ [0 .. 6 :: Int] $ \index ->
        it
            ( "refuses a named point on state read number "
                <> show index
                <> " as unavailable-point, echoing the point, without asking Koios"
            )
            $ do
                Opened{openedProvider, openedRequests} <-
                    openWith pinnedConfig recordings
                let (operation, run) =
                        stateReadsAt (AtPoint pointNotHeld) preprod openedProvider !! index
                answer <- run
                (operation, answer)
                    `shouldBe` ( operation
                               , Left
                                    ( RefuseUnavailablePoint
                                        UnavailablePointRefusal
                                            { unavailableNetwork = preprod
                                            , unavailablePoint = pointNotHeld
                                            }
                                    )
                               )
                openedRequests >>= (`shouldBe` [])
    it "control: the same reads at the tip reach Koios" $ do
        Opened{openedProvider, openedRequests} <-
            openWith pinnedConfig recordings
        answers <-
            traverse
                (\(operation, run) -> (,) operation <$> run)
                ( filter
                    ((/= OperationHistory) . fst)
                    (stateReadsAt AtTip preprod openedProvider)
                )
        [operation | (operation, Left _) <- answers] `shouldBe` []
        requests <- openedRequests
        null requests `shouldBe` False
    it
        "refuses a network it does not serve, on every operation, without asking Koios"
        $ do
            let other = Network 2
                refused =
                    Left
                        ( RefuseWrongNetwork
                            WrongNetworkRefusal{wrongAsked = other, wrongServed = preprod}
                        )
            Opened{openedProvider = koios, openedRequests} <-
                openWith pinnedConfig recordings
            forM_ (stateReadsAt AtTip other koios) $ \(operation, run) -> do
                answer <- run
                (operation, answer) `shouldBe` (operation, refused)
            a <- providerTip koios (TipRequest other)
            void a `shouldBe` refused
            b <- providerServedNetwork koios (ServedNetworkRequest other)
            void b `shouldBe` refused
            c <-
                providerTransactions
                    koios
                    (TransactionsRequest other (txIdC8c5 :| []))
            void c `shouldBe` refused
            d <-
                providerLineage koios (LineageRequest other (TxInput txIdC8c5 0) [])
            void d `shouldBe` refused
            e <- providerProfile koios (ProfileRequest other)
            void e `shouldBe` refused
            f <- providerPoints koios (PointsRequest other)
            void f `shouldBe` refused
            openedRequests >>= (`shouldBe` [])

-- ---------------------------------------------------------------------
-- Reads at the tip

readsOf :: [Recording] -> Spec
readsOf recordings = do
    pinned <- runIO NetworkTimeSpec.loadPinned
    it
        "answers every state read at the tip, on the network asked, with no witness"
        $ do
            Opened{openedProvider} <-
                openWith
                    configured
                        { configNetworkTime = Just (PinnedNetworkTime preprod pinned)
                        }
                    recordings
            outputs <-
                providerOutputs
                    openedProvider
                    (OutputsRequest preprod AtTip (QueryInput (TxInput txId9c82 0)))
            (answerNetwork <$> outputs, answerAt <$> outputs)
                `shouldBe` (Right preprod, Right AtTip)
            fmap answerWitness outputs `shouldBe` Right Nothing
            roundTrips (AnswerOutputs <$> outputs)
            included <-
                providerInclusion
                    openedProvider
                    (InclusionRequest preprod AtTip (txIdC8c5 :| [txIdZero]))
            (answerNetwork <$> included, answerAt <$> included)
                `shouldBe` (Right preprod, Right AtTip)
            roundTrips (AnswerInclusion <$> included)
            parameters <-
                providerProtocolParameters
                    openedProvider
                    (ProtocolParametersRequest preprod AtTip)
            (answerNetwork <$> parameters, answerAt <$> parameters)
                `shouldBe` (Right preprod, Right AtTip)
            fmap answerWitness parameters `shouldBe` Right Nothing
            roundTrips (AnswerProtocolParameters <$> parameters)
            time <-
                providerNetworkTime openedProvider (NetworkTimeRequest preprod AtTip)
            (answerNetwork <$> time, answerAt <$> time)
                `shouldBe` (Right preprod, Right AtTip)
            fmap answerWitness time `shouldBe` Right Nothing
            roundTrips (AnswerNetworkTime <$> time)
            registered <-
                providerScriptRegistered
                    openedProvider
                    (ScriptRegisteredRequest preprod AtTip scriptRegistered)
            (answerNetwork <$> registered, answerAt <$> registered)
                `shouldBe` (Right preprod, Right AtTip)
            roundTrips (AnswerScriptRegistered <$> registered)
            minted <-
                providerMintRecord
                    openedProvider
                    (MintRecordRequest preprod AtTip asset7c58)
            (answerNetwork <$> minted, answerAt <$> minted)
                `shouldBe` (Right preprod, Right AtTip)
            roundTrips (AnswerMintRecord <$> minted)
    it "answers the archive reads with no point at all" $ do
        Opened{openedProvider} <- openOver recordings
        material <-
            providerTransactions
                openedProvider
                (TransactionsRequest preprod (txIdC8c5 :| []))
        roundTrips (AnswerTransactions <$> material)
        walk <-
            providerLineage
                openedProvider
                (LineageRequest preprod (TxInput txIdC8c5 0) [])
        roundTrips (AnswerLineage <$> walk)
    it "answers a Koios failure with unavailable and its reason" $ do
        koios <- providerAnswering (\_ -> pure (Left "connection refused"))
        tip <- providerTip koios (TipRequest preprod)
        case tip of
            Left (RefuseUnavailable (UnavailableRefusal reason)) ->
                unless
                    ("connection refused" `T.isInfixOf` reason)
                    (expectationFailure (T.unpack reason))
            other -> expectationFailure (show (void other))
    it "answers a server error with unavailable" $ do
        koios <-
            providerAnswering (\_ -> pure (Right (HttpResponse 500 [] "oops")))
        tip <- providerTip koios (TipRequest preprod)
        case tip of
            Left (RefuseUnavailable _) -> pure ()
            other -> expectationFailure (show (void other))
    it "never answers a shorter list than Koios announced" $ do
        let answering request = case lookup "offset" (httpQuery request) of
                Just "20" ->
                    pure (Right (HttpResponse 500 [] "second page failed"))
                _ -> transportSend (transportOver recordings) request
        koios <- providerAnswering answering
        a <-
            providerOutputs
                koios
                (OutputsRequest preprod AtTip (QueryAddress address483f))
        case a of
            Left (RefuseUnavailable _) -> pure ()
            other -> expectationFailure (show (void other))

-- ---------------------------------------------------------------------
-- G3.4 the same objects

objects :: [Recording] -> Spec
objects recordings = do
    it
        "cuts each recorded transaction so that the hash of its body is its recorded id"
        $ do
            let rows =
                    [ row
                    | r <- recordings
                    , recordingPath r == "/tx_cbor"
                    , row <- rowsOf (httpResponseBody (recordingResponse r))
                    ]
            unless
                (length rows >= 40)
                (expectationFailure "fewer than 40 recorded transactions")
            forM_ rows $ \row ->
                bodyHash
                    (sliceBody (sliceTransaction (hexBytes (textField "cbor" row))))
                    `shouldBe` textField "tx_hash" row
    it "answers the tip as the recorded tip" $ do
        Opened{openedProvider} <- openOver recordings
        expected <- expectedJson "tip.json"
        let want =
                TipValue
                    { tipSlot = number "slot" expected
                    , tipBlockHash =
                        BlockHash (hexBytes (textField "block-hash" expected))
                    , tipHeight = number "height" expected
                    , tipBlockTime = number "block-time" expected
                    }
        answer <- providerTip openedProvider (TipRequest preprod)
        fmap answerValue answer `shouldBe` Right want
        roundTrips (AnswerTip <$> answer)
    it "answers the served network as the genesis of the service" $ do
        Opened{openedProvider} <- openOver recordings
        expected <- expectedJson "served-network.json"
        answer <-
            providerServedNetwork openedProvider (ServedNetworkRequest preprod)
        fmap answerValue answer
            `shouldBe` Right (Network (number "network" expected))
        roundTrips (AnswerServedNetwork <$> answer)
    it
        "refuses a served network that the service contradicts, and answers nothing"
        $ do
            koios <-
                NetworkTimeSpec.providerEditedWith
                    recordings
                    configured
                    (NetworkTimeSpec.setGenesis "networkmagic" (String "2"))
            answer <- providerServedNetwork koios (ServedNetworkRequest preprod)
            void answer
                `shouldBe` Left
                    ( RefuseWrongNetwork
                        WrongNetworkRefusal
                            { wrongAsked = preprod
                            , wrongServed = Network 2
                            }
                    )
    describe
        "the served network is the exact unsigned integer every genesis row states"
        $ do
            let genesisOf magics = \case
                    Array rows
                        | (Object row : _) <- V.toList rows ->
                            Array
                                ( V.fromList
                                    [Object (KM.insert "networkmagic" m row) | m <- magics]
                                )
                    other -> other
                served magics = do
                    -- the genesis the transport answers is the edited one: the
                    -- magics it holds are read back from the answered body
                    koios <-
                        NetworkTimeSpec.providerEditedWith
                            recordings
                            configured
                            (genesisOf magics)
                    providerServedNetwork koios (ServedNetworkRequest preprod)
                refusedAsUndecodable name magics =
                    it ("is unavailable, never a success: " <> name) $ do
                        answer <- served magics
                        unavailableWith "network magic" answer
                serving name magics want =
                    it ("is answered as the magic of the genesis: " <> name) $ do
                        answer <- served magics
                        fmap (\a -> (answerNetwork a, answerValue a)) answer
                            `shouldBe` Right (preprod, Network want)
            refusedAsUndecodable "a number with a fraction" [Number 1.5]
            refusedAsUndecodable "a negative number" [Number (-1)]
            refusedAsUndecodable
                "a number beyond 64 bits"
                [Number 18446744073709551616]
            refusedAsUndecodable "a string that is not a decimal" [String "1x"]
            refusedAsUndecodable "an empty string" [String ""]
            refusedAsUndecodable
                "a string beyond 64 bits"
                [String "18446744073709551616"]
            refusedAsUndecodable "a boolean" [Bool True]
            refusedAsUndecodable "rows that disagree" [Number 1, Number 2]
            refusedAsUndecodable
                "rows that disagree, the first one the configured"
                [String "1", Number 1.5]
            refusedAsUndecodable "no row" []
            serving "one number" [Number 1] 1
            serving "one integral number written with a fraction" [Number 1.0] 1
            serving "one string" [String "1"] 1
            serving "rows that agree" [Number 1, String "1"] 1
            it "another magic that is well formed is wrong-network, naming it" $ do
                answer <- served [Number 18446744073709551615]
                void answer
                    `shouldBe` Left
                        ( RefuseWrongNetwork
                            WrongNetworkRefusal
                                { wrongAsked = preprod
                                , wrongServed = Network 18446744073709551615
                                }
                        )
    it
        "answers inclusion as the block and confirmations of each transaction, in the order asked"
        $ do
            Opened{openedProvider} <- openOver recordings
            expected <- expectedJson "inclusion.json"
            let want = case expected of
                    Array rows -> inclusionOf <$> V.toList rows
                    _ -> []
            answer <-
                providerInclusion
                    openedProvider
                    (InclusionRequest preprod AtTip (txIdC8c5 :| [txIdZero]))
            fmap (foldr (:) [] . answerValue) answer `shouldBe` Right want
            roundTrips (AnswerInclusion <$> answer)
    it "answers a transaction as the parts of its recorded CBOR" $ do
        Opened{openedProvider} <- openOver recordings
        let ids = txIdC8c5 :| [txIdEc79, txIdC8c5]
        answer <-
            providerTransactions openedProvider (TransactionsRequest preprod ids)
        fmap answerValue answer
            `shouldBe` Right (TransactionFound . materialOf recordings <$> ids)
        roundTrips (AnswerTransactions <$> answer)
    it
        "answers a transaction Koios does not know as not found, at its position, never a gap or a refusal"
        $ do
            Opened{openedProvider} <- openOver recordings
            answer <-
                providerTransactions
                    openedProvider
                    (TransactionsRequest preprod (txIdZero :| [txIdC8c5, txIdZero]))
            fmap answerValue answer
                `shouldBe` Right
                    ( TransactionNotFound
                        :| [ TransactionFound (materialOf recordings txIdC8c5)
                           , TransactionNotFound
                           ]
                    )
            roundTrips (AnswerTransactions <$> answer)
    describe "outputs" (forM_ singleQueries (outputCase recordings))
    it
        "refuses a Byron address query as not-covered, without asking Koios"
        $ do
            Opened{openedProvider, openedRequests} <- openOver recordings
            answer <-
                providerOutputs
                    openedProvider
                    ( OutputsRequest
                        preprod
                        AtTip
                        (QueryAddress (Address (BS.pack [0x82, 0xd8, 0x18, 0x58, 0x21])))
                    )
            void answer
                `shouldBe` Left
                    (RefuseNotCovered (NotCoveredRefusal OperationOutputs))
            openedRequests >>= (`shouldBe` [])

-- ---------------------------------------------------------------------
-- G3.5 output queries

queries :: [Recording] -> Spec
queries recordings = forM_ compositeQueries (outputCase recordings)

-- | One output query and the file of its expected inputs.
data Case = Case String OutputQuery FilePath

singleQueries :: [Case]
singleQueries =
    [ Case "an asset" (QueryAsset assetBb41) "outputs-asset-bb41.json"
    , Case
        "an input"
        (QueryInput (TxInput txId9c82 0))
        "outputs-input-9c82.json"
    , Case
        "another input"
        (QueryInput (TxInput txIdE8f6 0))
        "outputs-input-e8f6.json"
    , Case
        "a reference script"
        (QueryReferenceScript scriptC05d)
        "outputs-ref-c05d.json"
    , Case
        "another reference script"
        (QueryReferenceScript scriptA93d)
        "outputs-ref-a93d.json"
    , Case
        "a reference script nobody holds"
        (QueryReferenceScript scriptNone)
        "outputs-ref-empty.json"
    , Case
        "an address with two assets"
        (QueryAddress address70fd)
        "outputs-address-70fd.json"
    , Case
        "an address without outputs"
        (QueryAddress addressEmpty)
        "outputs-address-empty.json"
    ]

compositeQueries :: [Case]
compositeQueries =
    [ Case
        "an address of 46 outputs, read in three pages"
        (QueryAddress address483f)
        "outputs-address-483f.json"
    , Case
        "a policy: every output of every asset under it"
        (QueryPolicy policy8ac9Id)
        "outputs-policy-8ac9.json"
    , Case
        "any-of: the union, an output held by both reported once"
        ( QueryAnyOf
            (QueryInput (TxInput txId9c82 0) :| [QueryReferenceScript scriptC05d])
        )
        "outputs-anyof-input-ref.json"
    , Case
        "any-of: an asset and its policy"
        (QueryAnyOf (QueryAsset assetBb41 :| [QueryPolicy policy8ac9Id]))
        "outputs-anyof-asset-policy.json"
    , Case
        "any-of: an empty answer and an output"
        ( QueryAnyOf
            (QueryAddress addressEmpty :| [QueryInput (TxInput txId9c82 0)])
        )
        "outputs-anyof-empty-input.json"
    , Case
        "all-of: the intersection of an asset and its policy"
        (QueryAllOf (QueryAsset assetBb41 :| [QueryPolicy policy8ac9Id]))
        "outputs-allof-asset-policy.json"
    , Case
        "all-of: an output that is also a reference script holder"
        ( QueryAllOf
            (QueryInput (TxInput txIdE8f6 0) :| [QueryReferenceScript scriptA93d])
        )
        "outputs-allof-input-ref.json"
    , Case
        "all-of: nothing in common"
        ( QueryAllOf
            (QueryInput (TxInput txId9c82 0) :| [QueryReferenceScript scriptA93d])
        )
        "outputs-allof-disjoint.json"
    , Case
        "all-of: one side empty"
        ( QueryAllOf
            (QueryAddress addressEmpty :| [QueryInput (TxInput txId9c82 0)])
        )
        "outputs-allof-empty-input.json"
    ]

outputCase :: [Recording] -> Case -> Spec
outputCase recordings (Case name query file) = it name $ do
    Opened{openedProvider} <- openOver recordings
    inputs <- expectedInputs file
    answer <-
        providerOutputs openedProvider (OutputsRequest preprod AtTip query)
    fmap answerValue answer
        `shouldBe` Right (expectedEntry recordings <$> inputs)
    fmap answerWitness answer `shouldBe` Right Nothing
    roundTrips (AnswerOutputs <$> answer)

-- ---------------------------------------------------------------------
-- Expected values

expectedInputs :: FilePath -> IO [TxInput]
expectedInputs name = do
    value <- expectedJson name
    case value of
        Object o
            | Just (Array v) <- KM.lookup "inputs" o ->
                pure (inputOf <$> V.toList v)
        _ -> fail (name <> ": no inputs")
  where
    inputOf (String s) =
        let (txid, rest) = T.breakOn "#" s
        in  TxInput (TxId (hexBytes txid)) (read (T.unpack (T.drop 1 rest)))
    inputOf _ = error "inputOf"

inclusionOf :: Value -> InclusionResult
inclusionOf = \case
    String "not-found" -> NotFound
    Object o
        | Just v@(Object _) <- KM.lookup "included" o ->
            Included
                ( ChainPoint
                    (number "slot" v)
                    (BlockHash (hexBytes (textField "block-hash" v)))
                )
                (number "confirmations" v)
    other -> error ("inclusionOf " <> show other)

-- ---------------------------------------------------------------------
-- G3.7 surface

{- | The sublibrary exposes the one module, and the seam library does not
depend on it. The cabal file is read as text: this is a lead, not the
proof. The proof is the build, where a dependency of the seam library on
its own sublibrary is a component cycle.
-}
surface :: Spec
surface = do
    cabal <- runIO (lines <$> readFile "haskell-lockness.cabal")
    let stanzas = stanzasOf cabal
    it "brings into scope exactly the constructor and its configuration" $
        inScope
            `shouldBe` [ ("koiosProvider", True)
                       , ("defaultConfig", True)
                       , ("Config", True)
                       , ("configNetwork", True)
                       , ("configBaseUrl", True)
                       , ("configPageSize", True)
                       , ("configPageCeiling", True)
                       , ("configNetworkTime", True)
                       , ("configTokenFile", True)
                       , ("PinnedNetworkTime", True)
                       , ("pinnedNetwork", True)
                       , ("pinnedTime", True)
                       , ("koiosProviderVia", False)
                       , ("Transport", False)
                       , ("transportSend", False)
                       , ("HttpRequest", False)
                       , ("HttpResponse", False)
                       , ("HttpMethod", False)
                       , ("httpMethod", False)
                       , ("httpPath", False)
                       , ("httpQuery", False)
                       , ("httpBody", False)
                       , ("RequestBody", False)
                       , ("JsonBody", False)
                       , ("CborBody", False)
                       , ("httpStatus", False)
                       , ("httpHeaders", False)
                       , ("httpResponseBody", False)
                       , ("httpTransport", False)
                       , ("renderAddress", False)
                       , ("splitTransaction", False)
                       , ("bodyOutputs", False)
                       , ("single", False)
                       , ("paged", False)
                       ]
    it
        "exposes exactly Lockness.Koios and Lockness.Koios.Submitter from the koios sublibrary"
        $ exposedModules (stanzaNamed "library koios" stanzas)
            `shouldBe` ["Lockness.Koios", "Lockness.Koios.Submitter"]
    it "keeps the seam library free of the sublibrary" $ do
        let body = stanzaNamed "library" stanzas
        when
            (any (T.isInfixOf "koios" . T.toLower . T.pack) body)
            (expectationFailure "the seam library names koios")

stanzasOf :: [String] -> [(String, [String])]
stanzasOf = go
  where
    go [] = []
    go (l : ls)
        | startsStanza l =
            let (body, rest) = break startsStanza ls
            in  (T.unpack (T.strip (T.pack l)), body) : go rest
        | otherwise = go ls
    startsStanza l = case l of
        (c : _) -> c /= ' ' && c /= '-'
        [] -> False

stanzaNamed :: String -> [(String, [String])] -> [String]
stanzaNamed name stanzas = concat [body | (header, body) <- stanzas, header == name]

exposedModules :: [String] -> [String]
exposedModules body = case break (isKey key) body of
    (_, l : rest) ->
        words (drop (length key) (stripped l))
            <> concatMap words (takeWhile (not . isKeyLine) rest)
    _ -> []
  where
    stripped = T.unpack . T.strip . T.pack
    key = "exposed-modules:" :: String
    isKey k l = take (length k) (stripped l) == k
    isKeyLine l = null (stripped l) || ':' `elem` l

-- ---------------------------------------------------------------------
-- Repairs: what a read refuses, instead of serving

{- | A transaction row that names one transaction and holds the CBOR of
another is refused, wherever the transaction is used.
-}
identity :: [Recording] -> Spec
identity recordings = do
    let c8c5 = "c8c5be03023b828cffd1dc623b345c3ef061f73b0d7ddb1b8b4d924d2a1c57a3"
        ec79 = "ec79c9dd851e09cd2f93806b414d9f07d2a18562ae745939577377fc40ef02ad"
        swapped =
            editedRow recordings ec79 (withField "tx_hash" (String c8c5))
    it "refuses an output cut from the CBOR of another transaction" $ do
        koios <- providerAnswering (answeringCbor recordings c8c5 swapped)
        answer <-
            providerOutputs
                koios
                (OutputsRequest preprod AtTip (QueryAsset assetBb41))
        unavailableWith "Koios returned for transaction" answer
    it "refuses a transaction served as another" $ do
        koios <- providerAnswering (answeringCbor recordings c8c5 swapped)
        answer <-
            providerTransactions
                koios
                (TransactionsRequest preprod (txIdC8c5 :| []))
        unavailableWith "Koios returned for transaction" answer
    it
        "refuses the block of a transaction counted from the CBOR of another"
        $ do
            koios <- providerAnswering (answeringCbor recordings c8c5 swapped)
            answer <-
                providerInclusion
                    koios
                    (InclusionRequest preprod AtTip (txIdC8c5 :| [txIdZero]))
            unavailableWith "Koios returned for transaction" answer

{- | A derived transaction: two regular outputs and a collateral return,
built here by hand, so that the expected bytes are written down.
-}
derivedOutput0
    , derivedOutput1
    , derivedReturn
    , derivedBody
        :: ByteString
derivedOutput0 = BS.pack [0x82, 0x41, 0xaa, 0x01]
derivedOutput1 = BS.pack [0x82, 0x41, 0xbb, 0x02]
-- an eight-byte integer where one byte would do: kept as received
derivedReturn =
    BS.pack [0xa2, 0x00, 0x41, 0xcc, 0x01, 0x1b, 0, 0, 0, 0, 0, 0, 0, 5]
derivedBody =
    BS.concat
        [ BS.pack [0xa2, 0x01, 0x82]
        , derivedOutput0
        , derivedOutput1
        , BS.pack [0x10]
        , derivedReturn
        ]

derivedTransaction :: Bool -> ByteString
derivedTransaction valid =
    BS.concat
        [ BS.pack [0x84]
        , derivedBody
        , BS.pack [0xa0, if valid then 0xf5 else 0xf4, 0xf6]
        ]

-- | Koios, for the derived transaction: its output listing and its CBOR.
derivedKoios :: Bool -> HttpRequest -> IO (Either Text HttpResponse)
derivedKoios valid request = pure . Right . jsonResponse $ case httpPath request of
    "/utxo_info" -> encodeRows [row (referenceIndex request)]
    "/tx_cbor" ->
        encodeRows
            [ object'
                [ ("tx_hash", String derivedHash)
                , ("block_hash", String (T.replicate 64 "0"))
                , ("absolute_slot", Number 1)
                , ("cbor", String (hexText (derivedTransaction valid)))
                ]
            ]
    other -> error ("derived Koios: " <> T.unpack other)
  where
    row index =
        object'
            [ ("tx_hash", String derivedHash)
            , ("tx_index", Number (fromIntegral index))
            , ("is_spent", Bool False)
            ]
    encodeRows = LBS.toStrict . Aeson.encode . Array . V.fromList
    object' = Object . KM.fromList . map (first Key.fromText)
    referenceIndex q = case httpBody q of
        JsonBody (Object o)
            | Just (Array v) <- KM.lookup "_utxo_refs" o
            , [String ref] <- V.toList v ->
                read (T.unpack (T.drop 1 (T.dropWhile (/= '#') ref))) :: Integer
        _ -> error "derived Koios: no reference"

derivedHash :: Text
derivedHash = bodyHash derivedBody

derivedInput :: Word64 -> OutputQuery
derivedInput = QueryInput . TxInput (hexTxId derivedHash)

{- | The live output of a transaction whose validity flag is false is its
collateral return, at the index after the regular outputs.
-}
collateralReturn :: Spec
collateralReturn = do
    let entry index bytes =
            OutputEntry (TxInput (hexTxId derivedHash) index) (Output bytes)
        outputsOf valid index = do
            koios <- providerAnswering (derivedKoios valid)
            providerOutputs
                koios
                (OutputsRequest preprod AtTip (derivedInput index))
    it
        "serves the collateral return of an invalid transaction as received"
        $ do
            answer <- outputsOf False 2
            fmap answerValue answer `shouldBe` Right [entry 2 derivedReturn]
    it "does not serve a regular output of an invalid transaction" $ do
        answer <- outputsOf False 0
        unavailableWith "does not have" answer
    it "does not serve the collateral return of a valid transaction" $ do
        answer <- outputsOf True 2
        unavailableWith "does not have" answer
    it "serves the regular outputs of a valid transaction as received" $ do
        answer <- outputsOf True 1
        fmap answerValue answer `shouldBe` Right [entry 1 derivedOutput1]
    forM_
        [ ("one past the regular outputs of a valid transaction", True, 2)
        , ("two past them", True, 3)
        ,
            ( "the largest index the format admits, on a valid transaction"
            , True
            , maxBound
            )
        , ("2^63, on a valid transaction", True, 2 ^ (63 :: Int))
        , ("one past the collateral return", False, 3)
        ,
            ( "the largest index the format admits, on an invalid transaction"
            , False
            , maxBound
            )
        , ("2^63, on an invalid transaction", False, 2 ^ (63 :: Int))
        ,
            ( "2^63 + 2, on an invalid transaction"
            , False
            , 2 ^ (63 :: Int) + 2
            )
        ]
        $ \(name, valid, index) ->
            it ("refuses an index that names no output: " <> name) $ do
                answer <- outputsOf valid index
                unavailableWith "does not have" answer
    it "reports an invalid transaction as invalid, bytes as received" $ do
        koios <- providerAnswering (derivedKoios False)
        answer <-
            providerTransactions
                koios
                (TransactionsRequest preprod (hexTxId derivedHash :| []))
        fmap (fmap (fmap txValid . found) . answerValue) answer
            `shouldBe` Right (Just False :| [])
        fmap (fmap (fmap txBody . found) . answerValue) answer
            `shouldBe` Right (Just (TransactionBody derivedBody) :| [])

found :: TransactionResult -> Maybe TxMaterial
found = \case
    TransactionFound material -> Just material
    TransactionNotFound -> Nothing

-- | A value the format does not admit is refused, never answered.
format :: [Recording] -> Spec
format recordings = do
    let c8c5 = "c8c5be03023b828cffd1dc623b345c3ef061f73b0d7ddb1b8b4d924d2a1c57a3"
    it "refuses a tip whose block hash has 31 bytes" $ do
        let short =
                LBS.toStrict . Aeson.encode . Array . V.singleton . Object $
                    KM.fromList
                        [ ("hash", String (T.replicate 62 "a"))
                        , ("abs_slot", Number 1)
                        , ("block_height", Number 1)
                        , ("block_time", Number 1)
                        ]
        koios <- providerAnswering (\_ -> pure (Right (jsonResponse short)))
        answer <- providerTip koios (TipRequest preprod)
        unavailableWith "format" answer
    it "refuses an inclusion whose block hash has 31 bytes" $ do
        let short =
                editedRow
                    recordings
                    c8c5
                    (withField "block_hash" (String (T.replicate 62 "b")))
        koios <- providerAnswering (answeringCbor recordings c8c5 short)
        answer <-
            providerInclusion
                koios
                (InclusionRequest preprod AtTip (txIdC8c5 :| [txIdZero]))
        unavailableWith "format" answer

-- | Every failure of a read is the unavailable refusal; none escapes.
failures :: [Recording] -> Spec
failures _ = do
    it "answers an exception of the transport with unavailable" $ do
        koios <- providerOver (Transport (\_ -> throwIO (userError "boom")))
        answer <- providerTip koios (TipRequest preprod)
        unavailableWith "boom" answer
    it "answers an error call of the transport with unavailable" $ do
        koios <- providerOver (Transport (\_ -> throwIO (ErrorCall "bang")))
        answer <- providerTip koios (TipRequest preprod)
        unavailableWith "bang" answer

-- | A configuration that cannot work is refused when the provider is built.
configuration :: [Recording] -> Spec
configuration recordings = do
    let refused config = do
            (transport, _) <- scriptedTransport recordings
            koiosProviderVia transport config
        fault = \case
            Left _ -> pure ()
            Right _ -> expectationFailure "the configuration was accepted"
    it "refuses a page size of zero" $
        refused configured{configPageSize = 0} >>= fault
    it "refuses a negative page size" $
        refused configured{configPageSize = -3} >>= fault
    it "refuses a page ceiling of zero" $
        refused configured{configPageCeiling = 0} >>= fault
    it "accepts a positive page size and ceiling" $
        refused configured{configPageSize = 1, configPageCeiling = 1}
            >>= either (expectationFailure . T.unpack) (const (pure ()))
    it "refuses a base URL that is not one, naming it" $ do
        built <- Public.koiosProvider (defaultConfig preprod "not a url")
        fromLeft "built" built `shouldBe` "not a base URL: not a url"
        transport <- httpTransport (defaultConfig preprod "not a url")
        fromLeft "built" transport
            `shouldBe` "not a base URL: not a url"
    it "builds the live provider for a base URL" $
        Public.koiosProvider
            (defaultConfig preprod "https://koios.invalid/api/v1")
            >>= either (expectationFailure . T.unpack) (const (pure ()))
