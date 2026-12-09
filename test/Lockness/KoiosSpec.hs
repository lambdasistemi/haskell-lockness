module Lockness.KoiosSpec (spec) where

import Codec.CBOR.Read (deserialiseFromBytes)
import Codec.CBOR.Term (Term (..), decodeTerm)
import Control.Monad (forM_, unless, void, when)
import Data.Aeson
    ( Value (..)
    , eitherDecodeFileStrict'
    , eitherDecodeStrict'
    )
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (fromMaybe)
import Data.Scientific (toBoundedInteger)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Vector qualified as V
import Data.Word (Word64)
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
spec = describe "Lockness.Koios" $ do
    recordings <- runIO (loadRecordings fixtureDirectory)
    describe "layer zero" $ do
        describe "profile" (profile recordings)
        describe "named point" (namedPoint recordings)
        describe "reads" (readsOf recordings)
    describe "objects" $ do
        objects recordings
        describe "queries" (queries recordings)
    describe "surface" surface

-- ---------------------------------------------------------------------
-- A provider over recordings

data Opened = Opened
    { openedSession :: Session
    , openedExchange :: Exchange
    , openedRequests :: IO [HttpRequest]
    }

providerOver :: Transport -> IO Provider
providerOver transport = koiosProviderVia transport configured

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
