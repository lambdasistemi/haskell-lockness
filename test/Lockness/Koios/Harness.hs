{- |
Module      : Lockness.Koios.Harness
Description : What the specs of the Koios backend share
Copyright   : (c) lambdasistemi, 2026
License     : Apache-2.0

A provider over recorded Koios answers, the expected values read from the
fixtures, and the checks every answer goes through: it is accepted by the
codec of the format and carries no witness.
-}
module Lockness.Koios.Harness
    ( fixtureDirectory
    , preprod
    , configured
    , Opened (..)
    , providerOver
    , providerWith
    , openOver
    , openWith
    , providerAnswering
    , providerAnsweringWith
    , expectedEntry
    , cborOf
    , materialOf
    , expectedJson
    , rowsOf
    , textField
    , number
    , roundTrips
    , answerMetadata
    , answerViolations
    , hexTxId
    , txId9c82
    , txIdE8f6
    , txIdC8c5
    , txIdEc79
    , txIdZero
    , policy8ac9
    , policy8ac9Id
    , assetBb41
    , asset7c58
    , scriptRegistered
    , scriptC05d
    , scriptA93d
    , scriptNone
    , address483f
    , address70fd
    , addressEmpty
    , unavailableWith
    , editedRow
    , withField
    , jsonResponse
    , answeringCbor
    ) where

import Codec.CBOR.Read (deserialiseFromBytes)
import Codec.CBOR.Term (Term (..), decodeTerm)
import Data.Aeson
    ( Value (..)
    , eitherDecodeFileStrict'
    , eitherDecodeStrict'
    )
import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.IORef (IORef, modifyIORef', newIORef)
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
import Lockness.Seam.Provider (Provider (..))
import System.FilePath ((</>))
import System.IO.Unsafe (unsafePerformIO)
import Test.Hspec
    ( Expectation
    , expectationFailure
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

-- | A provider over recordings, and the requests it sent to Koios.
data Opened = Opened
    { openedProvider :: Provider
    , openedRequests :: IO [HttpRequest]
    }

providerOver :: Transport -> IO Provider
providerOver = providerWith configured

-- | A provider over a transport, with the given configuration.
providerWith :: Config -> Transport -> IO Provider
providerWith config transport =
    checked
        <$> ( koiosProviderVia transport config
                >>= either (fail . T.unpack) pure
            )

openOver :: [Recording] -> IO Opened
openOver = openWith configured

-- | A provider over the recordings, with the given configuration.
openWith :: Config -> [Recording] -> IO Opened
openWith config recordings = do
    (transport, seen) <- scriptedTransport recordings
    provider <- providerWith config transport
    pure (Opened provider seen)

-- | A provider over a transport given by its answering function.
providerAnswering
    :: (HttpRequest -> IO (Either Text HttpResponse)) -> IO Provider
providerAnswering = providerAnsweringWith configured

-- | The same, with the given configuration.
providerAnsweringWith
    :: Config
    -> (HttpRequest -> IO (Either Text HttpResponse))
    -> IO Provider
providerAnsweringWith config answer = do
    (transport, _) <- replying answer
    providerWith config transport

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

expectedJson :: FilePath -> IO Value
expectedJson name =
    eitherDecodeFileStrict' (fixtureDirectory </> "expected" </> name)
        >>= either fail pure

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

{- | The network and the point an answer says it was read at, whatever the
operation. Koios holds no named point: every answer it gives is read at the
tip.
-}
answerMetadata :: Answer -> (Network, ReadAt)
answerMetadata = \case
    AnswerOutputs a -> (answerNetwork a, answerAt a)
    AnswerProtocolParameters a -> (answerNetwork a, answerAt a)
    AnswerTip a -> (answerNetwork a, answerAt a)
    AnswerNetworkTime a -> (answerNetwork a, answerAt a)
    AnswerServedNetwork a -> (answerNetwork a, answerAt a)
    AnswerScriptRegistered a -> (answerNetwork a, answerAt a)
    AnswerMintRecord a -> (answerNetwork a, answerAt a)
    AnswerHistory a -> (answerNetwork a, answerAt a)
    AnswerInclusion a -> (answerNetwork a, answerAt a)
    AnswerTransactions a -> (answerNetwork a, answerAt a)
    AnswerLineage a -> (answerNetwork a, answerAt a)
    AnswerProfile a -> (answerNetwork a, answerAt a)
    AnswerPoints a -> (answerNetwork a, answerAt a)

{- | Every answer a provider of this harness gave whose network is not the
one of its request or whose point is not the tip. The spec fails an example
that leaves one here: the check is made on every answer of every case, not
on the ones a case chose to compare.
-}
answerViolations :: IORef [String]
answerViolations = unsafePerformIO (newIORef [])
{-# NOINLINE answerViolations #-}

{- | The provider with each operation watched: every answer is noted in
'answerViolations' unless it names the network of its request and the tip.
-}
checked :: Provider -> Provider
checked p =
    Provider
        { providerOutputs =
            watch AnswerOutputs outputsNetwork (providerOutputs p)
        , providerProtocolParameters =
            watch
                AnswerProtocolParameters
                protocolParametersNetwork
                (providerProtocolParameters p)
        , providerNetworkTime =
            watch AnswerNetworkTime networkTimeNetwork (providerNetworkTime p)
        , providerScriptRegistered =
            watch
                AnswerScriptRegistered
                scriptRegisteredNetwork
                (providerScriptRegistered p)
        , providerMintRecord =
            watch AnswerMintRecord mintRecordNetwork (providerMintRecord p)
        , providerHistory =
            watch AnswerHistory historyNetwork (providerHistory p)
        , providerInclusion =
            watch AnswerInclusion inclusionNetwork (providerInclusion p)
        , providerTransactions =
            watch AnswerTransactions transactionsNetwork (providerTransactions p)
        , providerLineage =
            watch AnswerLineage lineageNetwork (providerLineage p)
        , providerTip = watch AnswerTip tipRequestNetwork (providerTip p)
        , providerServedNetwork = \request -> do
            answered <-
                watch
                    AnswerServedNetwork
                    servedNetworkNetwork
                    (providerServedNetwork p)
                    request
            case answered of
                Right answer
                    | answerValue answer /= answerNetwork answer ->
                        modifyIORef'
                            answerViolations
                            ( ( "served network "
                                    <> show (answerValue answer)
                                    <> " answered as "
                                    <> show (answerNetwork answer)
                              )
                                :
                            )
                _ -> pure ()
            pure answered
        , providerProfile =
            watch AnswerProfile profileRequestNetwork (providerProfile p)
        , providerPoints =
            watch AnswerPoints pointsRequestNetwork (providerPoints p)
        }
  where
    watch wrap networkOf call request = do
        answered <- call request
        case answered of
            Right answer
                | answerMetadata (wrap answer) /= (networkOf request, AtTip) ->
                    modifyIORef'
                        answerViolations
                        ( ( show (networkOf request)
                                <> " asked, answered "
                                <> show (answerMetadata (wrap answer))
                          )
                            :
                        )
            _ -> pure ()
        pure answered

{- | An answer, encoded and decoded again, is the same answer; it names the
network of the harness and the tip.
-}
roundTrips :: Either Refusal Answer -> Expectation
roundTrips = \case
    Left refusal -> expectationFailure (show refusal)
    Right answer -> do
        answerMetadata answer `shouldBe` (preprod, AtTip)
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

unavailableWith :: Text -> Either Refusal a -> Expectation
unavailableWith part = \case
    Left (RefuseUnavailable (UnavailableRefusal reason))
        | part `T.isInfixOf` reason -> pure ()
        | otherwise ->
            expectationFailure
                ("reason without " <> show part <> ": " <> T.unpack reason)
    Left other -> expectationFailure (show other)
    Right _ -> expectationFailure "answered"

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

-- | The asset of the recorded mint record: one token, minted once.
asset7c58 :: Asset
asset7c58 =
    Asset
        ( PolicyId
            (hexBytes "7c58a200ab88798562d98e3223dff44d27e2be29b18387c1b1bd450c")
        )
        ( AssetName
            ( hexBytes
                "1ffd2d0deb7896e08eda018f071f4fe15e542d3c603a430e974730358a1de516"
            )
        )

{- | The script of a registered stake credential of the recordings: the hash
inside the stake address @stake_test17zy7…@.
-}
scriptRegistered :: ScriptHash
scriptRegistered =
    ScriptHash
        ( BS.drop
            1
            ( bech32Bytes
                "stake_test17zy7ujlley7twgsnlqmpkue5338vgkqucz2uky864020czgktxcpl"
            )
        )
