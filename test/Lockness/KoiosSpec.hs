module Lockness.KoiosSpec (spec) where

import Codec.CBOR.Read (deserialiseFromBytes)
import Codec.CBOR.Term (Term (..), decodeTerm)
import Control.Exception (ErrorCall (..), throwIO)
import Control.Monad (forM_, unless, void, when)
import Data.Aeson
    ( Value (..)
    , eitherDecodeFileStrict'
    , eitherDecodeStrict'
    )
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
import Data.Maybe (fromMaybe)
import Data.Scientific (toBoundedInteger)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Vector qualified as V
import Data.Word (Word64)
import Lockness.Koios qualified as Public
import Lockness.Koios.Http (httpTransport)
import Lockness.Koios.Oracle
import Lockness.Koios.Provider
    ( Config (..)
    , defaultConfig
    , koiosProviderVia
    )
import Lockness.Koios.Scripted
import Lockness.Koios.Surface (inScope)
import Lockness.Koios.Transport
    ( HttpRequest (..)
    , HttpResponse (..)
    , Transport (..)
    )
import Lockness.Seam.Codec
    ( answerCodec
    , decode
    , encode
    , receivedValue
    )
import Lockness.Seam.Objects
import Lockness.Seam.Provider (Exchange (..), Provider (..))
import System.FilePath ((</>))
import Test.Hspec
    ( Expectation
    , Spec
    , after_
    , describe
    , expectationFailure
    , it
    , runIO
    , shouldBe
    )

-- | The recordings of the preprod network.
fixtureDirectory :: FilePath
fixtureDirectory = "test/fixtures/koios/preprod"

preprod :: Network
preprod = Network 1

-- | Pages of 20 rows, as the recordings were made.
configured :: Config
configured =
    (defaultConfig preprod "https://koios.invalid")
        { configPageSize = 20
        }

latest :: Acquisition
latest = Acquisition{acquireNetwork = preprod, acquireAt = AtLatest}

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
    describe "surface" surface

-- | A request no recording answered fails the example that made it.
assertNoUnrecordedRequest :: IO ()
assertNoUnrecordedRequest = do
    unrecorded <- readIORef unrecordedRequests
    writeIORef unrecordedRequests []
    unless (null unrecorded) $
        expectationFailure ("unrecorded requests: " <> show unrecorded)

-- ---------------------------------------------------------------------
-- A provider over recordings

data Opened = Opened
    { openedSession :: Session
    , openedExchange :: Exchange
    , openedRequests :: IO [HttpRequest]
    }

providerOver :: Transport -> IO Provider
providerOver transport =
    koiosProviderVia transport configured
        >>= either (fail . T.unpack) pure

openOver :: [Recording] -> IO Opened
openOver recordings = do
    (transport, seen) <- scriptedTransport recordings
    provider <- providerOver transport
    acquired <- providerAcquire provider latest
    case acquired of
        Right (session, exchange) -> pure (Opened session exchange seen)
        Left refusal -> fail ("acquisition refused: " <> show refusal)

-- | An exchange over a transport given by its answering function.
exchangeOver
    :: (HttpRequest -> IO (Either Text HttpResponse)) -> IO Exchange
exchangeOver answer = do
    (transport, _) <- replying answer
    provider <- providerOver transport
    acquired <- providerAcquire provider latest
    case acquired of
        Right (_, exchange) -> pure exchange
        Left refusal -> fail ("acquisition refused: " <> show refusal)

-- ---------------------------------------------------------------------
-- G3.1 declaration

profile :: [Recording] -> Spec
profile recordings = do
    it "declares layer zero: no binding, no evidence, no lineage" $ do
        Opened{openedSession} <- openOver recordings
        sessionProfile openedSession
            `shouldBe` CapabilityProfile
                { profileBindsPoints = False
                , profileEvidence = []
                , profileWalksLineage = False
                }
    it "names the network it serves" $ do
        Opened{openedSession} <- openOver recordings
        sessionNetwork openedSession `shouldBe` preprod

-- ---------------------------------------------------------------------
-- G3.2 named point

namedPoint :: [Recording] -> Spec
namedPoint recordings = do
    let point =
            ChainPoint
                { pointSlot = 133795571
                , pointBlockHash =
                    BlockHash
                        ( hexBytes
                            "6945a02ef15a7633c9719abe9daa9649cad198098c339af5bad99d4483d1191f"
                        )
                }
    it "refuses a named point as unavailable-point, echoing the point" $ do
        (transport, seen) <- scriptedTransport recordings
        provider <- providerOver transport
        answer <-
            providerAcquire provider latest{acquireAt = AtPoint point}
        fmap fst answer
            `shouldBe` Left
                ( RefuseUnavailablePoint
                    UnavailablePointRefusal
                        { unavailableNetwork = preprod
                        , unavailablePoint = point
                        }
                )
        seen >>= (`shouldBe` [])
    it "refuses a network it does not serve, without asking Koios" $ do
        (transport, seen) <- scriptedTransport recordings
        provider <- providerOver transport
        answer <- providerAcquire provider latest{acquireNetwork = Network 2}
        fmap fst answer
            `shouldBe` Left
                ( RefuseWrongNetwork
                    WrongNetworkRefusal
                        { wrongAsked = Network 2
                        , wrongServed = preprod
                        }
                )
        seen >>= (`shouldBe` [])

-- ---------------------------------------------------------------------
-- G3.3 reads

readsOf :: [Recording] -> Spec
readsOf recordings = do
    it "opens an unbound session" $ do
        Opened{openedSession} <- openOver recordings
        sessionBinding openedSession `shouldBe` Unbound
    it "opens a distinct session each time" $ do
        (transport, _) <- scriptedTransport recordings
        provider <- providerOver transport
        a <- providerAcquire provider latest
        b <- providerAcquire provider latest
        case (a, b) of
            (Right (x, _), Right (y, _)) ->
                unless
                    (sessionId x /= sessionId y)
                    (expectationFailure "the same session id twice")
            _ -> expectationFailure "an acquisition was refused"
    it "answers every read with the id of its session and no witness" $ do
        Opened{openedSession, openedExchange} <- openOver recordings
        let session = sessionId openedSession
        outputs <-
            exchangeOutputs
                openedExchange
                (OutputsRequest (QueryInput (TxInput txId9c82 0)))
        fmap answerSession outputs `shouldBe` Right session
        fmap answerWitness outputs `shouldBe` Right Nothing
        tip <- exchangeTip openedExchange TipRequest
        fmap answerSession tip `shouldBe` Right session
        served <- exchangeServedNetwork openedExchange ServedNetworkRequest
        fmap answerSession served `shouldBe` Right session
        included <-
            exchangeInclusion
                openedExchange
                (InclusionRequest (txIdC8c5 :| [txIdZero]))
        fmap answerSession included `shouldBe` Right session
        material <-
            exchangeTransactions
                openedExchange
                (TransactionsRequest (txIdC8c5 :| []))
        fmap answerSession material `shouldBe` Right session
    it
        "refuses the operations of the second half as not-covered, without asking Koios"
        $ do
            Opened{openedExchange, openedRequests} <- openOver recordings
            let covered operation =
                    Left (RefuseNotCovered (NotCoveredRefusal operation))
                anAsset = Asset (PolicyId policy8ac9) (AssetName "")
            a <-
                exchangeProtocolParameters openedExchange ProtocolParametersRequest
            void a `shouldBe` covered OperationProtocolParameters
            b <- exchangeNetworkTime openedExchange NetworkTimeRequest
            void b `shouldBe` covered OperationNetworkTime
            c <-
                exchangeScriptRegistered
                    openedExchange
                    (ScriptRegisteredRequest (ScriptHash (BS.replicate 28 0)))
            void c `shouldBe` covered OperationScriptRegistered
            d <- exchangeMintRecord openedExchange (MintRecordRequest anAsset)
            void d `shouldBe` covered OperationMintRecord
            e <-
                exchangeHistory
                    openedExchange
                    (HistoryRequest anAsset Nothing Nothing)
            void e `shouldBe` covered OperationHistory
            f <-
                exchangeLineage
                    openedExchange
                    (LineageRequest (TxInput txIdC8c5 0) [])
            void f `shouldBe` covered OperationLineage
            openedRequests >>= (`shouldBe` [])
    it "answers a Koios failure with unavailable and its reason" $ do
        exchange <- exchangeOver (\_ -> pure (Left "connection refused"))
        tip <- exchangeTip exchange TipRequest
        case tip of
            Left (RefuseUnavailable (UnavailableRefusal reason)) ->
                unless
                    ("connection refused" `T.isInfixOf` reason)
                    (expectationFailure (T.unpack reason))
            other -> expectationFailure (show (void other))
    it "answers a server error with unavailable" $ do
        exchange <-
            exchangeOver (\_ -> pure (Right (HttpResponse 500 [] "oops")))
        tip <- exchangeTip exchange TipRequest
        case tip of
            Left (RefuseUnavailable _) -> pure ()
            other -> expectationFailure (show (void other))
    it "never answers a shorter list than Koios announced" $ do
        let answering request = case lookup "offset" (httpQuery request) of
                Just "20" ->
                    pure (Right (HttpResponse 500 [] "second page failed"))
                _ -> transportSend (transportOver recordings) request
        exchange <- exchangeOver answering
        a <-
            exchangeOutputs
                exchange
                (OutputsRequest (QueryAddress address483f))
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
        Opened{openedExchange} <- openOver recordings
        expected <- expectedJson "tip.json"
        let want =
                TipValue
                    { tipSlot = number "slot" expected
                    , tipBlockHash =
                        BlockHash (hexBytes (textField "block-hash" expected))
                    , tipHeight = number "height" expected
                    , tipBlockTime = number "block-time" expected
                    }
        answer <- exchangeTip openedExchange TipRequest
        fmap answerValue answer `shouldBe` Right want
        roundTrips (AnswerTip <$> answer)
    it "answers the served network as the genesis of the service" $ do
        Opened{openedExchange} <- openOver recordings
        expected <- expectedJson "served-network.json"
        answer <- exchangeServedNetwork openedExchange ServedNetworkRequest
        fmap answerValue answer
            `shouldBe` Right (Network (number "network" expected))
        roundTrips (AnswerServedNetwork <$> answer)
    it
        "answers inclusion as the block and confirmations of each transaction, in the order asked"
        $ do
            Opened{openedExchange} <- openOver recordings
            expected <- expectedJson "inclusion.json"
            let want = case expected of
                    Array rows -> inclusionOf <$> V.toList rows
                    _ -> []
            answer <-
                exchangeInclusion
                    openedExchange
                    (InclusionRequest (txIdC8c5 :| [txIdZero]))
            fmap (foldr (:) [] . answerValue) answer `shouldBe` Right want
            roundTrips (AnswerInclusion <$> answer)
    it "answers a transaction as the parts of its recorded CBOR" $ do
        Opened{openedExchange} <- openOver recordings
        let ids = txIdC8c5 :| [txIdEc79, txIdC8c5]
        answer <-
            exchangeTransactions openedExchange (TransactionsRequest ids)
        fmap answerValue answer
            `shouldBe` Right (materialOf recordings <$> ids)
        roundTrips (AnswerTransactions <$> answer)
    it
        "refuses a transaction Koios does not know as not-covered, never a gap"
        $ do
            Opened{openedExchange} <- openOver recordings
            answer <-
                exchangeTransactions
                    openedExchange
                    (TransactionsRequest (txIdC8c5 :| [txIdZero]))
            void answer
                `shouldBe` Left
                    (RefuseNotCovered (NotCoveredRefusal OperationTransactions))
    describe "outputs" (forM_ singleQueries (outputCase recordings))
    it
        "refuses a Byron address query as not-covered, without asking Koios"
        $ do
            Opened{openedExchange, openedRequests} <- openOver recordings
            answer <-
                exchangeOutputs
                    openedExchange
                    ( OutputsRequest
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
    Opened{openedExchange} <- openOver recordings
    inputs <- expectedInputs file
    answer <- exchangeOutputs openedExchange (OutputsRequest query)
    fmap answerValue answer
        `shouldBe` Right (expectedEntry recordings <$> inputs)
    fmap answerWitness answer `shouldBe` Right Nothing
    roundTrips (AnswerOutputs <$> answer)

{- | The output an input names: its bytes cut out of the recorded creating
transaction by the oracle.
-}
expectedEntry :: [Recording] -> TxInput -> OutputEntry
expectedEntry recordings input@(TxInput (TxId txid) index) =
    OutputEntry
        { entryInput = input
        , entryOutput = Output (outputSlices body !! fromIntegral index)
        }
  where
    body = sliceBody (sliceTransaction (cborOf recordings txid))

cborOf :: [Recording] -> ByteString -> ByteString
cborOf recordings txid =
    hexBytes
        ( fromMaybe
            (error ("no recorded transaction " <> T.unpack (hexText txid)))
            (recordedTransaction recordings (hexText txid))
        )

materialOf :: [Recording] -> TxId -> TxMaterial
materialOf recordings (TxId txid) =
    TxMaterial
        { txBody = TransactionBody (sliceBody parts)
        , txWitnesses = WitnessSet (sliceWitnesses parts)
        , txAuxiliary = AuxiliaryData <$> sliceAuxiliary parts
        , txValid = sliceValid parts
        }
  where
    parts = sliceTransaction (cborOf recordings txid)

-- ---------------------------------------------------------------------
-- Expected values

expectedJson :: FilePath -> IO Value
expectedJson name =
    eitherDecodeFileStrict' (fixtureDirectory </> "expected" </> name)
        >>= either fail pure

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

rowsOf :: ByteString -> [Value]
rowsOf body = case eitherDecodeStrict' body of
    Right (Array v) -> V.toList v
    _ -> []

textField :: Text -> Value -> Text
textField key (Object o) | Just (String s) <- KM.lookup (Key.fromText key) o = s
textField key _ = error ("no text field " <> T.unpack key)

number :: Text -> Value -> Word64
number key (Object o)
    | Just (Number n) <- KM.lookup (Key.fromText key) o
    , Just w <- toBoundedInteger n =
        w
number key _ = error ("no number field " <> T.unpack key)

-- ---------------------------------------------------------------------
-- The codec

-- | An answer, encoded and decoded again, is the same answer.
roundTrips :: Either Refusal Answer -> Expectation
roundTrips = \case
    Left refusal -> expectationFailure (show refusal)
    Right answer -> do
        let bytes = encode answerCodec answer
        case decode answerCodec bytes of
            Right received -> receivedValue received `shouldBe` answer
            Left e -> expectationFailure (show e)
        witnessKeys bytes `shouldBe` Right 0

{- | How many times the encoded answer holds a map key "witness", at the top
of the answer or anywhere inside it. A layer-zero provider never carries one.
-}
witnessKeys :: ByteString -> Either String Int
witnessKeys bytes =
    case deserialiseFromBytes decodeTerm (LBS.fromStrict bytes) of
        Left e -> Left (show e)
        Right (_, term) -> Right (count term)
  where
    count = \case
        TMap pairs -> sum [keyCount k + count k + count v | (k, v) <- pairs]
        TMapI pairs -> sum [keyCount k + count k + count v | (k, v) <- pairs]
        TList xs -> sum (map count xs)
        TListI xs -> sum (map count xs)
        TTagged _ t -> count t
        _ -> 0
    keyCount = \case
        TString "witness" -> 1
        TStringI "witness" -> 1
        _ -> 0

-- ---------------------------------------------------------------------
-- Things the recordings name

txId9c82, txIdE8f6, txIdC8c5, txIdEc79, txIdZero :: TxId
txId9c82 =
    hexTxId
        "9c823210f66bafdacb067e974324d582d1f95fadf7ce72bd53ef9365ee287635"
txIdE8f6 =
    hexTxId
        "e8f6921d3f3ed0d8b1f4a1f1b171fb181b5373665eae2af9412f041e97f7a2ff"
txIdC8c5 =
    hexTxId
        "c8c5be03023b828cffd1dc623b345c3ef061f73b0d7ddb1b8b4d924d2a1c57a3"
txIdEc79 =
    hexTxId
        "ec79c9dd851e09cd2f93806b414d9f07d2a18562ae745939577377fc40ef02ad"
txIdZero =
    hexTxId
        "0000000000000000000000000000000000000000000000000000000000000000"

hexTxId :: Text -> TxId
hexTxId = TxId . hexBytes

policy8ac9 :: ByteString
policy8ac9 = hexBytes "8ac9562f5fb6be9b9b913ae2ad2cc1d9e038f7f7039256f1ac9f7a62"

policy8ac9Id :: PolicyId
policy8ac9Id = PolicyId policy8ac9

assetBb41 :: Asset
assetBb41 =
    Asset
        policy8ac9Id
        ( AssetName
            ( hexBytes
                "bb41081f54d9c2cad883dbefe690affb0db49cff800e7574822fd1f57d76e778"
            )
        )

scriptC05d, scriptA93d, scriptNone :: ScriptHash
scriptC05d =
    ScriptHash
        (hexBytes "7c58a200ab88798562d98e3223dff44d27e2be29b18387c1b1bd450c")
scriptA93d =
    ScriptHash
        (hexBytes "4d31c0bffb84f13bc885c4ccd55e70eab8cdb0e9a36a64115eafd0e3")
scriptNone = ScriptHash (BS.replicate 28 0)

address483f, address70fd, addressEmpty :: Address
address483f =
    Address
        ( bech32Bytes
            "addr_test1vp9nyjxd4pg6u5me3n379yu5kqy723uu5g5n96edt8m66ugf49x2v"
        )
address70fd =
    Address
        ( bech32Bytes
            "addr_test1wzzgcnajyue9szkgn73z5h2emj3c67p09msxx9anyumwcfg9479va"
        )
addressEmpty =
    Address
        ( bech32Bytes
            "addr_test1vrm7e5nmgm9yul7dsl7l6v6ate6lpjjjnq6wqvkz0tpcweghrtrk6"
        )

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
    it "exposes exactly Lockness.Koios from the koios sublibrary" $
        exposedModules (stanzaNamed "library koios" stanzas)
            `shouldBe` ["Lockness.Koios"]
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

unavailableWith :: Text -> Either Refusal a -> Expectation
unavailableWith part = \case
    Left (RefuseUnavailable (UnavailableRefusal reason))
        | part `T.isInfixOf` reason -> pure ()
        | otherwise ->
            expectationFailure
                ("reason without " <> show part <> ": " <> T.unpack reason)
    Left other -> expectationFailure (show other)
    Right _ -> expectationFailure "answered"

exchangeVia :: Transport -> IO Exchange
exchangeVia transport = do
    provider <- providerOver transport
    acquired <- providerAcquire provider latest
    case acquired of
        Right (_, exchange) -> pure exchange
        Left refusal -> fail ("acquisition refused: " <> show refusal)

-- | The recorded row of a transaction, edited.
editedRow :: [Recording] -> Text -> (Value -> Value) -> ByteString
editedRow recordings txid edit =
    case recordedBody recordings (cborRequest [txid]) of
        Just body ->
            LBS.toStrict
                (Aeson.encode (Array (V.fromList (edit <$> rowsOf body))))
        Nothing -> error "no recorded transaction"

withField :: Text -> Value -> Value -> Value
withField key new = \case
    Object o -> Object (KM.insert (Key.fromText key) new o)
    other -> other

jsonResponse :: ByteString -> HttpResponse
jsonResponse = HttpResponse 200 [("content-range", "0-0/*")]

{- | Answers the tx_cbor request of one transaction with given bytes, the
other requests from the recordings.
-}
answeringCbor
    :: [Recording]
    -> Text
    -> ByteString
    -> HttpRequest
    -> IO (Either Text HttpResponse)
answeringCbor recordings txid body request
    | request == cborRequest [txid] = pure (Right (jsonResponse body))
    | otherwise = transportSend (transportOver recordings) request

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
        exchange <- exchangeOver (answeringCbor recordings c8c5 swapped)
        answer <-
            exchangeOutputs exchange (OutputsRequest (QueryAsset assetBb41))
        unavailableWith "Koios returned for transaction" answer
    it "refuses a transaction served as another" $ do
        exchange <- exchangeOver (answeringCbor recordings c8c5 swapped)
        answer <-
            exchangeTransactions exchange (TransactionsRequest (txIdC8c5 :| []))
        unavailableWith "Koios returned for transaction" answer
    it
        "refuses the block of a transaction counted from the CBOR of another"
        $ do
            exchange <- exchangeOver (answeringCbor recordings c8c5 swapped)
            answer <-
                exchangeInclusion exchange (InclusionRequest (txIdC8c5 :| [txIdZero]))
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
        Just (Object o)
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
            exchange <- exchangeOver (derivedKoios valid)
            exchangeOutputs exchange (OutputsRequest (derivedInput index))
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
        exchange <- exchangeOver (derivedKoios False)
        answer <-
            exchangeTransactions
                exchange
                (TransactionsRequest (hexTxId derivedHash :| []))
        fmap (fmap txValid . answerValue) answer
            `shouldBe` Right (False :| [])
        fmap (fmap txBody . answerValue) answer
            `shouldBe` Right (TransactionBody derivedBody :| [])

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
        exchange <- exchangeOver (\_ -> pure (Right (jsonResponse short)))
        answer <- exchangeTip exchange TipRequest
        unavailableWith "format" answer
    it "refuses an inclusion whose block hash has 31 bytes" $ do
        let short =
                editedRow
                    recordings
                    c8c5
                    (withField "block_hash" (String (T.replicate 62 "b")))
        exchange <- exchangeOver (answeringCbor recordings c8c5 short)
        answer <-
            exchangeInclusion exchange (InclusionRequest (txIdC8c5 :| [txIdZero]))
        unavailableWith "format" answer

-- | Every failure of a read is the unavailable refusal; none escapes.
failures :: [Recording] -> Spec
failures _ = do
    it "answers an exception of the transport with unavailable" $ do
        exchange <- exchangeVia (Transport (\_ -> throwIO (userError "boom")))
        answer <- exchangeTip exchange TipRequest
        unavailableWith "boom" answer
    it "answers an error call of the transport with unavailable" $ do
        exchange <- exchangeVia (Transport (\_ -> throwIO (ErrorCall "bang")))
        answer <- exchangeTip exchange TipRequest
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
        transport <- httpTransport "not a url"
        fromLeft "built" transport
            `shouldBe` "not a base URL: not a url"
    it "builds the live provider for a base URL" $
        Public.koiosProvider
            (defaultConfig preprod "https://koios.invalid/api/v1")
            >>= either (expectationFailure . T.unpack) (const (pure ()))
