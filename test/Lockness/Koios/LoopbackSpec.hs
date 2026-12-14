{- |
Module      : Lockness.Koios.LoopbackSpec
Description : The live transport and the live submitter against a loopback stand-in
Copyright   : (c) lambdasistemi, 2026
License     : Apache-2.0

The live transport is exercised only against a listener of the test on the
loopback interface: a redirect is the answer and is not followed (a redirect
that is followed sends a submission twice), and a CBOR body is sent as given
with its content type. The service is never reached.
-}
module Lockness.Koios.LoopbackSpec
    ( spec
    ) where

import Control.Monad (forM_)
import Data.Aeson (Value (..))
import Data.Aeson qualified as Aeson
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as LBS
import Data.Text (Text)
import Data.Text qualified as T
import Lockness.Koios (defaultConfig)
import Lockness.Koios qualified as Live
import Lockness.Koios.Harness (preprod)
import Lockness.Koios.Http (httpTransport)
import Lockness.Koios.Loopback
    ( Received (..)
    , closedPort
    , withDroppingLoopback
    , withLoopback
    )
import Lockness.Koios.Oracle (bodyHash, hexBytes)
import Lockness.Koios.Submitter (koiosSubmitter)
import Lockness.Koios.Transport
    ( HttpMethod (..)
    , HttpRequest (..)
    , HttpResponse (..)
    , RequestBody (..)
    , Transport (..)
    )
import Lockness.Koios.Wire (submitTxRequest)
import Lockness.Seam.Objects (TxId (..))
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

spec :: Spec
spec = describe "the live transport against a loopback stand-in (Submit)" $ do
    describe "a redirected submission" $
        forM_ [301, 302, 303, 307, 308] $ \status ->
            it ("is sent once and is not known (" <> show status <> ")") $
                withLoopback (redirecting status) $ \base seen -> do
                    s <- submitterAt base
                    result <- submitTx s (SignedTransaction cbor)
                    result `shouldSatisfy` isNotKnown
                    received <- seen
                    length received `shouldBe` 1
    describe "a redirected read" $
        forM_ [301, 302, 303, 307, 308] $ \status ->
            it
                ( "is answered by the redirect and is not followed ("
                    <> show status
                    <> ")"
                )
                $ withLoopback (redirecting status)
                $ \base seen -> do
                    transport <-
                        either (fail . T.unpack) pure
                            =<< httpTransport (defaultConfig preprod base)
                    answer <-
                        transportSend
                            transport
                            HttpRequest
                                { httpMethod = Get
                                , httpPath = "/tip"
                                , httpQuery = []
                                , httpBody = NoBody
                                }
                    fmap httpStatus answer `shouldBe` Right status
                    received <- seen
                    length received `shouldBe` 1
    describe "a submission" $ do
        it "sends the bytes as given with the content type of CBOR" $
            withLoopback (replying 202 (jsonString txid)) $ \base seen -> do
                s <- submitterAt (base <> "/api/v1")
                result <- submitTx s (SignedTransaction cbor)
                result `shouldBe` Submitted (TxId txid')
                received <- seen
                case received of
                    [Received{receivedLine, receivedHeaders, receivedBody}] -> do
                        receivedLine `shouldBe` "POST /api/v1/submittx HTTP/1.1"
                        lookup "content-type" receivedHeaders
                            `shouldBe` Just "application/cbor"
                        receivedBody `shouldBe` cbor
                    other -> expectationFailure (show other)
        it "gets the verdict as received" $
            withLoopback (replying 400 verdict) $ \base _ -> do
                s <- submitterAt base
                result <- submitTx s (SignedTransaction cbor)
                result `shouldBe` Rejected verdict
        it "does not know the outcome of a relay failure" $
            withLoopback (replying 400 relayFailure) $ \base _ -> do
                s <- submitterAt base
                result <- submitTx s (SignedTransaction cbor)
                result `shouldSatisfy` isNotKnown
        it "does not know the outcome when nothing listens" $ do
            port <- closedPort
            s <- submitterAt ("http://127.0.0.1:" <> T.pack (show port))
            result <- submitTx s (SignedTransaction cbor)
            result `shouldSatisfy` isNotKnown
    describe
        "a submission on a pooled connection that closes before an answer"
        $ it "is sent once and is not known, never resent"
        $ withDroppingLoopback keptAlive
        $ \base seen -> do
            s <- submitterAt base
            first <- submitTx s (SignedTransaction cbor)
            first `shouldBe` Submitted (TxId txid')
            second <- submitTx s (SignedTransaction cbor)
            second `shouldSatisfy` isNotKnown
            received <- seen
            length received `shouldBe` 2
    describe "an answer with a header that is not UTF-8" $ do
        it "is read, and a submission with it is accepted" $
            withLoopback (withBadHeader (replying 202 (jsonString txid))) $ \base _ -> do
                s <- submitterAt base
                result <- submitTx s (SignedTransaction cbor)
                result `shouldBe` Submitted (TxId txid')
        it "gives every header of a read without failing when they are read" $
            withLoopback (withBadHeader (replying 200 "[]")) $ \base _ -> do
                transport <-
                    either (fail . T.unpack) pure
                        =<< httpTransport (defaultConfig preprod base)
                answer <-
                    transportSend
                        transport
                        HttpRequest
                            { httpMethod = Get
                            , httpPath = "/tip"
                            , httpQuery = []
                            , httpBody = NoBody
                            }
                case answer of
                    Right response -> length (show (httpHeaders response)) `shouldSatisfy` (> 0)
                    Left reason -> expectationFailure (T.unpack reason)
    describe "a read" $
        it "keeps the content type of JSON for a body of JSON" $
            withLoopback (replying 200 "[]") $ \base seen -> do
                transport <-
                    either (fail . T.unpack) pure
                        =<< httpTransport (defaultConfig preprod base)
                _ <-
                    transportSend
                        transport
                        HttpRequest
                            { httpMethod = Post
                            , httpPath = "/tx_status"
                            , httpQuery = []
                            , httpBody = JsonBody (Object mempty)
                            }
                received <- seen
                fmap (lookup "content-type" . receivedHeaders) received
                    `shouldBe` [Just "application/json"]
    it "builds the request the wire module makes" $
        withLoopback (replying 202 (jsonString txid)) $ \base seen -> do
            transport <-
                either (fail . T.unpack) pure
                    =<< httpTransport (defaultConfig preprod base)
            _ <- transportSend transport (submitTxRequest cbor)
            received <- seen
            fmap receivedBody received `shouldBe` [cbor]
  where
    submitterAt base =
        either (fail . T.unpack) pure
            =<< koiosSubmitter (Live.defaultConfig preprod base)
    isNotKnown = \case
        NotKnown _ -> True
        _ -> False

-- | A transaction of four items, as bytes; the loopback never reads them.
cbor :: ByteString
cbor = "\x84\xa0\xa0\xf5\xf6"

-- | The hash of the body of that transaction, from the oracle of the tests.
txid :: Text
txid = bodyHash "\xa0"

txid' :: ByteString
txid' = hexBytes txid

jsonString :: Text -> ByteString
jsonString = LBS.toStrict . Aeson.encode . String

verdict :: ByteString
verdict =
    "{\"contents\":{\"contents\":{\"tag\":\"TxValidationErrorInCardanoMode\"},\"tag\":\"TxCmdTxSubmitValidationError\"},\"tag\":\"TxSubmitFail\"}"

relayFailure :: ByteString
relayFailure =
    "{\"contents\":{\"contents\":\"does not exist\",\"tag\":\"TxCmdTxSubmitConnectionError\"},\"tag\":\"TxSubmitFail\"}"

-- | A reply of a status with a body.
replying :: Int -> ByteString -> Int -> ByteString
replying status body _ =
    BC.pack ("HTTP/1.1 " <> show status <> " Status\r\n")
        <> "Content-Length: "
        <> BC.pack (show (BC.length body))
        <> "\r\nConnection: close\r\n\r\n"
        <> body

-- | A reply with a header holding a byte that is not UTF-8 added to it.
withBadHeader :: (Int -> ByteString) -> Int -> ByteString
withBadHeader reply port =
    case BC.breakSubstring "\r\n" (reply port) of
        (statusLine, rest) -> statusLine <> "\r\nX-Bad: \xff\xfe" <> rest

-- | The accepted answer, on a connection that stays open.
keptAlive :: ByteString
keptAlive =
    "HTTP/1.1 202 Accepted\r\nContent-Length: "
        <> BC.pack (show (BC.length body))
        <> "\r\n\r\n"
        <> body
  where
    body = jsonString txid

-- | A redirect to another path of the same listener.
redirecting :: Int -> Int -> ByteString
redirecting status port =
    BC.pack
        ( "HTTP/1.1 "
            <> show status
            <> " Redirect\r\nLocation: http://127.0.0.1:"
            <> show port
            <> "/elsewhere\r\nContent-Length: 0\r\nConnection: close\r\n\r\n"
        )
