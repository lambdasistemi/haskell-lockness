{- |
Module      : Lockness.Koios.SubmitSpec
Description : The Koios submitter over recorded and written answers
Copyright   : (c) lambdasistemi, 2026
License     : Apache-2.0

Every row of the rejection table of the specification, classified over a
recorded or a written answer. The expected transaction id of each case is
read from the recordings (the id Koios recorded for a transaction), never
computed by the code under test. The accepted answers are written in the
documented form of the submission service (status 202, a JSON string of the
id) around real preprod transactions: an accepted answer cannot be recorded
without spending, so none is recorded.
-}
module Lockness.Koios.SubmitSpec
    ( spec
    ) where

import Control.Exception (ErrorCall (..), throwIO)
import Control.Monad (forM_, void)
import Data.Aeson (Value (..))
import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.List (nubBy)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Lockness.Koios qualified as Live
import Lockness.Koios.Harness
    ( Opened (..)
    , configured
    , expectedJson
    , number
    , openOver
    , preprod
    , rowsOf
    , textField
    , txIdC8c5
    , txIdZero
    )
import Lockness.Koios.Oracle (hexBytes, hexText)
import Lockness.Koios.Provider (Config (..), koiosProviderVia)
import Lockness.Koios.Scripted
    ( Recording (..)
    , replying
    , scriptedTransport
    )
import Lockness.Koios.Submit (classifySubmission, koiosSubmitterVia)
import Lockness.Koios.Submitter qualified as Public
import Lockness.Koios.Transport
    ( HttpMethod (..)
    , HttpRequest (..)
    , HttpResponse (..)
    , RequestBody (..)
    )
import Lockness.Koios.Wire (submitTxRequest)
import Lockness.Seam.Objects
    ( BlockHash (..)
    , ChainPoint (..)
    , InclusionRequest (..)
    , InclusionResult (..)
    , OperationAnswer (..)
    , ReadAt (..)
    , TxId (..)
    )
import Lockness.Seam.Provider (Provider (..))
import Lockness.Submit
    ( SignedTransaction (..)
    , SubmitResult (..)
    , Submitter (..)
    )
import Test.Hspec
    ( Spec
    , describe
    , expectationFailure
    , it
    , shouldBe
    , shouldSatisfy
    )
import Test.QuickCheck
    ( Gen
    , arbitrary
    , choose
    , elements
    , forAll
    , listOf
    , oneof
    , property
    , suchThat
    )

spec :: [Recording] -> Spec
spec recordings = do
    describe "the request" request
    describe
        "the classification of every answer"
        (classification recordings)
    describe "the Koios submitter" (submitter recordings)
    describe "the constructors" constructors
    describe
        "the inclusion read after a submission"
        (inclusion recordings)

-- ---------------------------------------------------------------------
-- What the recordings hold

{- | The transactions the recordings hold, each as the id Koios recorded for
it and the CBOR it recorded, from the single-transaction @tx_cbor@ answers.
-}
transactionsOf :: [Recording] -> [(ByteString, ByteString)]
transactionsOf recordings =
    nubBy
        (\a b -> fst a == fst b)
        [ (hexBytes (textField "tx_hash" row), hexBytes (textField "cbor" row))
        | Recording{recordingPath = "/tx_cbor", recordingResponse = r} <-
            recordings
        , httpStatus r == 200
        , row <- rowsOf (httpResponseBody r)
        ]

-- | The preprod transaction of the inclusion recording and its CBOR.
included :: [Recording] -> (ByteString, ByteString)
included recordings = case [t | t@(i, _) <- transactionsOf recordings, i == idC8c5] of
    (t : _) -> t
    [] -> error "no recorded transaction c8c5"
  where
    TxId idC8c5 = txIdC8c5

-- | The recorded refusal: the transaction already on chain, resubmitted.
recordedRefusal :: [Recording] -> Recording
recordedRefusal recordings =
    case [r | r@Recording{recordingPath = "/submittx"} <- recordings] of
        [r] -> r
        other -> error ("recordings of /submittx: " <> show (length other))

-- ---------------------------------------------------------------------
-- Answers

answerOf :: Int -> ByteString -> Either Text HttpResponse
answerOf status = Right . HttpResponse status []

-- | The documented accepted answer: status 202 and the id as a JSON string.
acceptedAnswer :: ByteString -> Either Text HttpResponse
acceptedAnswer txid = answerOf 202 (jsonString (hexText txid))

jsonString :: Text -> ByteString
jsonString = LBS.toStrict . Aeson.encode . String

-- | The answer of a relay that cannot reach its node: singular#415, verbatim.
connectionErrorBody :: ByteString
connectionErrorBody =
    "{\"contents\":{\"contents\":\"Network.Socket.connect: <socket: 14>: does not exist (No such file or directory)\",\"tag\":\"TxCmdTxSubmitConnectionError\"},\"tag\":\"TxSubmitFail\"}"

-- | A validation verdict written in the form of the recorded one.
validationBody :: ByteString
validationBody =
    "{\"contents\":{\"contents\":{\"contents\":{\"era\":\"ShelleyBasedEraConway\",\"error\":[\"ConwayMempoolFailure \\\"fee too small\\\"\"],\"kind\":\"ShelleyTxValidationError\"},\"tag\":\"TxValidationErrorInCardanoMode\"},\"tag\":\"TxCmdTxSubmitValidationError\"},\"tag\":\"TxSubmitFail\"}"

-- | What a case of the table of answers expects.
data Expected
    = -- | Any result that is not known.
      NotKnownOf
    | -- | This result.
      Exactly SubmitResult

isNotKnown :: SubmitResult -> Bool
isNotKnown = \case
    NotKnown _ -> True
    _ -> False

-- ---------------------------------------------------------------------
-- The request

request :: Spec
request = do
    it "posts the bytes as given to /submittx as a CBOR body" $
        submitTxRequest "\x84\xa0"
            `shouldBe` HttpRequest
                { httpMethod = Post
                , httpPath = "/submittx"
                , httpQuery = []
                , httpBody = CborBody "\x84\xa0"
                }
    it "does not interpret the bytes" $
        property $
            forAll bytes $
                \b -> httpBody (submitTxRequest b) == CborBody b

-- ---------------------------------------------------------------------
-- The classification

classification :: [Recording] -> Spec
classification recordings = do
    let (txid, cbor) = included recordings
        transactions = transactionsOf recordings
        classify = classifySubmission cbor
    it "has several recorded transactions to classify over" $
        length transactions `shouldSatisfy` (> 1)
    describe "no answer" $ do
        it "is not known, with the reason of the transport" $
            case classify (Left "connection refused (preprod.koios.rest)") of
                NotKnown reason ->
                    reason `shouldSatisfy` T.isInfixOf "connection refused"
                other -> expectationFailure (show other)
    describe "a written accepted answer (202, the id as a JSON string)" $ do
        it "names the submitted transaction as a JSON string" $
            forM_ [200, 201, 202] $ \status ->
                classify (answerOf status (jsonString (hexText txid)))
                    `shouldBe` Submitted (TxId txid)
        it "names it as the bare hexadecimal text, with or without a newline" $
            forM_ ["", "\n", "\r\n"] $ \end ->
                classify (answerOf 202 (TE.encodeUtf8 (hexText txid) <> end))
                    `shouldBe` Submitted (TxId txid)
        it
            "names, for each recorded transaction, the id Koios recorded for it"
            $ forM_ transactions
            $ \(i, c) ->
                classifySubmission c (acceptedAnswer i)
                    `shouldBe` Submitted (TxId i)
        it "names another recorded transaction: not known" $
            forM_ transactions $ \(i, c) ->
                forM_ (take 3 [j | (j, _) <- transactions, j /= i]) $ \j ->
                    classifySubmission c (acceptedAnswer j)
                        `shouldSatisfy` isNotKnown
        it "names an id that differs in one byte: not known" $
            property $
                forAll (choose (0, BS.length txid - 1)) $ \at ->
                    forAll (choose (1, 255)) $ \delta ->
                        let wrong =
                                BS.take at txid
                                    <> BS.singleton (BS.index txid at + delta)
                                    <> BS.drop (at + 1) txid
                        in  isNotKnown (classify (acceptedAnswer wrong))
        it "names an id of the wrong size: not known" $
            forM_ [BS.take 31 txid, txid <> "\0", BS.empty] $ \i ->
                classify (acceptedAnswer i) `shouldSatisfy` isNotKnown
        it "names no readable id: not known"
            $ forM_
                [ ""
                , "\n"
                , "null"
                , "{}"
                , "[]"
                , "42"
                , "\"\""
                , "\"not hexadecimal\""
                , "{\"tx_hash\":\"" <> TE.encodeUtf8 (hexText txid) <> "\"}"
                , "[\"" <> TE.encodeUtf8 (hexText txid) <> "\"]"
                , "\"" <> TE.encodeUtf8 (hexText txid) <> "\"\"junk"
                , TE.encodeUtf8 (hexText txid) <> " and more"
                ]
            $ \body -> classify (answerOf 202 body) `shouldSatisfy` isNotKnown
        it "is not decided by the bytes of the answer, whatever they are" $
            property $
                forAll bytes $
                    \b -> isNotKnown (classify (answerOf 202 b))
    describe "a redirect" $ do
        it "is not known, even when its body names the submitted transaction" $
            forM_ [300, 301, 302, 303, 304, 307, 308] $ \status ->
                classify
                    ( Right
                        ( HttpResponse
                            status
                            [("location", "https://elsewhere.invalid/submittx")]
                            (jsonString (hexText txid))
                        )
                    )
                    `shouldSatisfy` isNotKnown
    describe "a refusal" $ do
        it "is the recorded validation verdict of preprod, as received" $ do
            let recorded = recordedRefusal recordings
                Recording{recordingResponse = response} = recorded
            httpStatus response `shouldBe` 400
            classify (Right response)
                `shouldBe` Rejected (httpResponseBody response)
        it "is a written validation verdict, as received" $
            classify (answerOf 400 validationBody)
                `shouldBe` Rejected validationBody
        it "is the verdict bytes as received, not a rendering of them" $
            forM_ ["", "\n", "  ", "\r\n"] $ \end ->
                classify (answerOf 400 (validationBody <> end))
                    `shouldBe` Rejected (validationBody <> end)
        it "carries a verdict whatever other headers the answer has" $
            classify
                ( Right
                    (HttpResponse 400 [("content-type", "text/plain")] validationBody)
                )
                `shouldBe` Rejected validationBody
    describe "an answer at 400 that is not a validation verdict" $ do
        it
            "is not known: the relay could not reach its node (singular#415 and #836)"
            $ classify (answerOf 400 connectionErrorBody)
                `shouldSatisfy` isNotKnown
        it "is not known: a body that does not decode (singular#873)"
            $ forM_
                [ ""
                , "Bad Request"
                , "<html><body>400</body></html>"
                , "{"
                , "null"
                , "[]"
                , "\"TxCmdTxSubmitValidationError\""
                , "{\"tag\":\"TxSubmitFail\"}"
                , "{\"tag\":\"TxSubmitFail\",\"contents\":null}"
                , "{\"tag\":\"TxSubmitFail\",\"contents\":{}}"
                , "{\"tag\":\"TxSubmitFail\",\"contents\":{\"tag\":7}}"
                ]
            $ \body -> classify (answerOf 400 body) `shouldSatisfy` isNotKnown
        it "is not known: another command error of the submission service"
            $ forM_
                [ "TxCmdTxReadError"
                , "TxCmdTxSubmitError"
                , "TxCmdTxSubmitConnectionError"
                , "TxCmdTxSubmitValidationErrorExtra"
                , "txcmdtxsubmitvalidationerror"
                ]
            $ \tag' ->
                classify (answerOf 400 (failure "TxSubmitFail" tag'))
                    `shouldSatisfy` isNotKnown
        it "is not known: not the failure of the submission service" $
            forM_ ["TxSubmitOk", "TxSubmitFailure", ""] $ \outer ->
                classify (answerOf 400 (failure outer "TxCmdTxSubmitValidationError"))
                    `shouldSatisfy` isNotKnown
        it "is not known: a verdict mentioned in a text is not a verdict" $
            classify
                ( answerOf
                    400
                    ( failureWith
                        "TxCmdTxSubmitConnectionError"
                        (String "TxCmdTxSubmitValidationError")
                    )
                )
                `shouldSatisfy` isNotKnown
        it "is not known: the verdict tag deeper than the command error" $
            classify
                ( answerOf
                    400
                    ( LBS.toStrict . Aeson.encode . Object $
                        KM.fromList
                            [ ("tag", String "TxSubmitFail")
                            ,
                                ( "contents"
                                , Object
                                    ( KM.fromList
                                        [ ("tag", String "TxCmdTxSubmitConnectionError")
                                        ,
                                            ( "contents"
                                            , Object
                                                ( KM.fromList
                                                    [("tag", String "TxCmdTxSubmitValidationError")]
                                                )
                                            )
                                        ]
                                    )
                                )
                            ]
                    )
                )
                `shouldSatisfy` isNotKnown
    describe "every other status" $ do
        it "is not known, whatever the body" $
            property $
                forAll otherStatus $ \status ->
                    forAll (oneof [bytes, elements [validationBody, connectionErrorBody]]) $ \b ->
                        isNotKnown (classify (answerOf status b))
        it "is not known: rate limit, outage, server failure, unauthorised" $
            forM_ [401, 403, 404, 413, 415, 429, 500, 502, 503, 504] $ \status ->
                classify (answerOf status validationBody)
                    `shouldSatisfy` isNotKnown
        it
            "is not known: an accepted-looking body at a status that is not 2xx"
            $ forM_ [199, 300, 400, 404, 500]
            $ \status ->
                classify (answerOf status (jsonString (hexText txid)))
                    `shouldSatisfy` isNotKnown
    describe "a refusal is nothing but the verdict at status 400" $ do
        it "is a result only at status 400" $
            property $
                forAll (choose (100, 599)) $ \status ->
                    forAll (oneof [bytes, elements [validationBody, connectionErrorBody]]) $ \b ->
                        case classify (answerOf status b) of
                            Rejected _ -> status == 400
                            _ -> True
        it
            "is a result at status 400 only for the verdict, whatever the other bytes"
            $ property
            $ forAll bytes
            $ \b -> isNotKnown (classify (answerOf 400 b))
        it
            "is a result of a failure body exactly when its command error is a validation error"
            $ property
            $ forAll (elements failureTags)
            $ \outer ->
                forAll (elements commandTags) $ \inner ->
                    let body = failure outer inner
                        result = classify (answerOf 400 body)
                    in  if outer == "TxSubmitFail" && inner == "TxCmdTxSubmitValidationError"
                            then result == Rejected body
                            else isNotKnown result
  where
    failureTags = ["TxSubmitFail", "TxSubmitOk", ""]
    commandTags =
        [ "TxCmdTxSubmitValidationError"
        , "TxCmdTxSubmitConnectionError"
        , "TxCmdTxReadError"
        , "txcmdtxsubmitvalidationerror"
        ]
    failure outer inner =
        failureWith' outer (Object (KM.fromList [("tag", String inner)]))
    failureWith inner contents =
        failureWith'
            "TxSubmitFail"
            ( Object
                ( KM.fromList
                    [("tag", String inner), ("contents", contents)]
                )
            )
    failureWith' outer contents =
        LBS.toStrict . Aeson.encode . Object $
            KM.fromList
                [(Key.fromText "tag", String outer), ("contents", contents)]

bytes :: Gen ByteString
bytes = BS.pack <$> listOf arbitrary

-- | A status that is neither a success nor 400.
otherStatus :: Gen Int
otherStatus =
    choose (100, 599)
        `suchThat` (\s -> s /= 400 && not (s >= 200 && s < 300))

-- ---------------------------------------------------------------------
-- The submitter over a transport

submitter :: [Recording] -> Spec
submitter recordings = do
    let (txid, cbor) = included recordings
        signed = SignedTransaction cbor
        within answers = do
            (transport, seen) <- replying answers
            built <- koiosSubmitterVia transport configured
            case built of
                Right s -> pure (s, seen)
                Left reason -> fail (T.unpack reason)
    it
        "gets the recorded refusal of preprod for the transaction it was recorded for"
        $ do
            (transport, seen) <- scriptedTransport recordings
            built <- koiosSubmitterVia transport configured
            s <- either (fail . T.unpack) pure built
            let Recording{recordingResponse = response} = recordedRefusal recordings
            result <- submitTx s signed
            result `shouldBe` Rejected (httpResponseBody response)
            sent <- seen
            sent `shouldBe` [submitTxRequest cbor]
    it
        "accepts the written answer (202, a JSON string id) around the real transaction"
        $ do
            (s, seen) <- within (\_ -> pure (acceptedAnswer txid))
            result <- submitTx s signed
            result `shouldBe` Submitted (TxId txid)
            sent <- seen
            sent `shouldBe` [submitTxRequest cbor]
    it
        "does not know the outcome when the answer names another transaction"
        $ do
            let other = case [i | (i, _) <- transactionsOf recordings, i /= txid] of
                    (i : _) -> i
                    [] -> error "one recorded transaction only"
            (s, _) <- within (\_ -> pure (acceptedAnswer other))
            result <- submitTx s signed
            result `shouldSatisfy` isNotKnown
    describe "sends once, whatever the answer"
        $ forM_
            [ ("a connection failure", Left "connection refused", NotKnownOf)
            , ("a timeout", Left "ResponseTimeout", NotKnownOf)
            , ("a redirect", answerOf 307 "", NotKnownOf)
            , ("a rate limit", answerOf 429 "", NotKnownOf)
            , ("a server failure", answerOf 503 "", NotKnownOf)
            ,
                ( "a verdict"
                , answerOf 400 validationBody
                , Exactly (Rejected validationBody)
                )
            , ("a relay failure", answerOf 400 connectionErrorBody, NotKnownOf)
            ,
                ( "a JSON string of the id at status 400"
                , answerOf 400 (jsonString (hexText txid))
                , NotKnownOf
                )
            ,
                ( "an acceptance"
                , acceptedAnswer txid
                , Exactly (Submitted (TxId txid))
                )
            , ("an unreadable acceptance", answerOf 202 "", NotKnownOf)
            ]
        $ \(name, answer, expected) -> it name $ do
            (s, seen) <- within (\_ -> pure answer)
            result <- submitTx s signed
            case expected of
                NotKnownOf -> result `shouldSatisfy` isNotKnown
                Exactly wanted -> result `shouldBe` wanted
            sent <- seen
            length sent `shouldBe` 1
    describe "does not throw for a failure of the service"
        $ forM_
            [
                ( "a synchronous exception of the transport"
                , \_ -> throwIO (ErrorCall "boom")
                )
            ,
                ( "an input-output failure of the transport"
                , \_ -> ioError (userError "socket closed")
                )
            ,
                ( "an answer that is not there when it is forced"
                , \_ -> pure (error "the answer")
                )
            ,
                ( "a response that fails when it is forced"
                , \_ -> pure (Right (error "the response"))
                )
            ,
                ( "a body that fails when it is forced"
                , \_ -> pure (Right (HttpResponse 202 [] (error "the body")))
                )
            ,
                ( "a verdict body that fails when it is forced"
                , \_ -> pure (Right (HttpResponse 400 [] (error "the verdict")))
                )
            ,
                ( "a reason that fails when it is forced"
                , \_ -> pure (Left (error "the reason"))
                )
            ]
        $ \(name, failing) -> it name $ do
            (s, seen) <- within failing
            result <- submitTx s signed
            result `shouldSatisfy` isNotKnown
            sent <- seen
            length sent `shouldBe` 1

-- ---------------------------------------------------------------------
-- The constructors

{- | The constructors refuse a configuration the reads refuse, with the
reason the reads give; the live one does so too.
-}
constructors :: Spec
constructors = do
    let bad =
            [ ("a page size that is not positive", configured{configPageSize = 0})
            ,
                ( "a page ceiling that is not positive"
                , configured{configPageCeiling = -1}
                )
            ,
                ( "a base URL that is not one"
                , configured{configBaseUrl = "not a url"}
                )
            ]
        unused = replying (\_ -> pure (Left "unused"))
        viaTransport config = do
            (transport, _) <- unused
            reads' <- void <$> koiosProviderVia transport config
            submits <- void <$> koiosSubmitterVia transport config
            pure (reads', submits)
    forM_ (take 2 bad) $ \(name, config) ->
        it ("refuses " <> name <> " as the reads do") $ do
            (reads', submits) <- viaTransport config
            reads' `shouldSatisfy` isLeft'
            submits `shouldBe` reads'
    it "accepts the configuration the reads accept" $ do
        (reads', submits) <- viaTransport configured
        reads' `shouldBe` Right ()
        submits `shouldBe` Right ()
    forM_ bad $ \(name, config) ->
        it ("refuses " <> name <> " as the reads do, over the live service") $ do
            reads' <- void <$> Live.koiosProvider config
            submits <- void <$> Public.koiosSubmitter config
            reads' `shouldSatisfy` isLeft'
            submits `shouldBe` reads'
  where
    isLeft' = either (const True) (const False)

-- ---------------------------------------------------------------------
-- Inclusion after a submission

{- | The id an accepted submission returned finds the transaction through the
existing inclusion read, over the recordings of the inclusion read.
-}
inclusion :: [Recording] -> Spec
inclusion recordings =
    it "finds the transaction with the id the submitter returned" $ do
        let (txid, cbor) = included recordings
        (transport, _) <- replying (\_ -> pure (acceptedAnswer txid))
        built <- koiosSubmitterVia transport configured
        s <- either (fail . T.unpack) pure built
        result <- submitTx s (SignedTransaction cbor)
        returned <- case result of
            Submitted i -> pure i
            other -> fail ("not accepted: " <> show other)
        expected <- expectedJson "inclusion.json"
        Opened{openedProvider} <- openOver recordings
        found <-
            providerInclusion
                openedProvider
                (InclusionRequest preprod AtTip (returned :| [txIdZero]))
        fmap (take 1 . foldr (:) [] . answerValue) found
            `shouldBe` Right [recordedInclusion expected]

-- | The included entry of the recorded inclusion answer.
recordedInclusion :: Value -> InclusionResult
recordedInclusion = \case
    Array rows
        | (Object o : _) <- foldr (:) [] rows
        , Just v@(Object _) <- KM.lookup "included" o ->
            Included
                ( ChainPoint
                    (number "slot" v)
                    (BlockHash (hexBytes (textField "block-hash" v)))
                )
                (number "confirmations" v)
    other -> error ("recordedInclusion " <> show other)
