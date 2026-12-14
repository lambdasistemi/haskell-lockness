{- |
Module      : Lockness.Koios.TokenSpec
Description : The token file: what a request carries and what the constructors refuse
Copyright   : (c) lambdasistemi, 2026
License     : Apache-2.0

The token of a configuration is read once from its file and sent as
@Authorization: Bearer@ by every request of the reads and of the submission,
against a loopback stand-in that records what it received. The service is
not reached: a recording from the live service needs a real token, which
these tests do not hold, so no test claims what the service answers to one.
-}
module Lockness.Koios.TokenSpec
    ( spec
    ) where

import Control.Exception (bracket)
import Control.Monad (forM_, when)
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as BC
import Data.Text qualified as T
import Lockness.Koios qualified as Live
import Lockness.Koios.Harness (latest, preprod)
import Lockness.Koios.Http (httpTransport)
import Lockness.Koios.Loopback (Received (..), withLoopback)
import Lockness.Koios.Submitter (koiosSubmitter)
import Lockness.Koios.Transport
    ( HttpMethod (..)
    , HttpRequest (..)
    , RequestBody (..)
    , Transport (..)
    )
import Lockness.Seam.Objects (TipRequest (..))
import Lockness.Seam.Provider (Exchange (..), Provider (..))
import Lockness.Submit
    ( SignedTransaction (..)
    , SubmitResult
    , Submitter (..)
    )
import System.Directory
    ( doesFileExist
    , getTemporaryDirectory
    , removeFile
    )
import System.IO (hClose, openBinaryTempFile)
import Test.Hspec
    ( Spec
    , describe
    , expectationFailure
    , it
    , shouldBe
    , shouldSatisfy
    )

spec :: Spec
spec = describe "the token file (Submit)" $ do
    it "is absent from the default configuration" $
        Live.configTokenFile
            (Live.defaultConfig preprod "https://koios.invalid")
            `shouldBe` Nothing
    describe "a configuration with a token file" $ do
        it "sends the token with a read of the transport" $
            withToken "tok3n-of-a-read\n" $ \file ->
                withLoopback answered $ \base seen -> do
                    transport <- liveTransport (withFile file base)
                    _ <- transportSend transport tipRequest
                    received <- seen
                    fmap (authorizationOf) received
                        `shouldBe` [Just "Bearer tok3n-of-a-read"]
        it "sends the token with a read of the provider" $
            withToken "tok3n-of-a-provider" $ \file ->
                withLoopback answered $ \base seen -> do
                    provider <-
                        either (fail . T.unpack) pure
                            =<< Live.koiosProvider (withFile file base)
                    acquired <- providerAcquire provider latest
                    case acquired of
                        Right (_, exchange) -> () <$ exchangeTip exchange TipRequest
                        Left refusal -> expectationFailure (show refusal)
                    received <- seen
                    received `shouldSatisfy` (not . null)
                    fmap authorizationOf received
                        `shouldBe` map (const (Just "Bearer tok3n-of-a-provider")) received
        it "sends the token with a submission" $
            withToken "tok3n-of-a-submission\r\n" $ \file ->
                withLoopback answered $ \base seen -> do
                    submitter <-
                        either (fail . T.unpack) pure =<< koiosSubmitter (withFile file base)
                    _ <- submit submitter
                    received <- seen
                    fmap authorizationOf received
                        `shouldBe` [Just "Bearer tok3n-of-a-submission"]
        it "reads the file once, when the transport is built" $
            withToken "tok3n-read-once" $ \file ->
                withLoopback answered $ \base seen -> do
                    transport <- liveTransport (withFile file base)
                    BC.writeFile file "another-token"
                    _ <- transportSend transport tipRequest
                    removeFile file
                    _ <- transportSend transport tipRequest
                    received <- seen
                    fmap authorizationOf received
                        `shouldBe` replicate 2 (Just "Bearer tok3n-read-once")
        it "does not send the token to another host than the configured one" $
            withToken "tok3n-never-elsewhere" $ \file ->
                withLoopback answered $ \elsewhere elsewhereSeen ->
                    withLoopback (redirectingTo elsewhere) $ \base seen -> do
                        submitter <-
                            either (fail . T.unpack) pure =<< koiosSubmitter (withFile file base)
                        _ <- submit submitter
                        transport <- liveTransport (withFile file base)
                        _ <- transportSend transport tipRequest
                        received <- seen
                        length received `shouldBe` 2
                        fmap authorizationOf received
                            `shouldBe` replicate 2 (Just "Bearer tok3n-never-elsewhere")
                        elsewhereReceived <- elsewhereSeen
                        elsewhereReceived `shouldBe` []
    describe "a configuration without a token file" $ do
        it "sends no authorization with a read" $
            withLoopback answered $ \base seen -> do
                transport <- liveTransport (Live.defaultConfig preprod base)
                _ <- transportSend transport tipRequest
                received <- seen
                fmap authorizationOf received `shouldBe` [Nothing]
        it "sends no authorization with a submission" $
            withLoopback answered $ \base seen -> do
                submitter <-
                    either (fail . T.unpack) pure
                        =<< koiosSubmitter (Live.defaultConfig preprod base)
                _ <- submit submitter
                received <- seen
                fmap authorizationOf received `shouldBe` [Nothing]
    describe "a token file that is refused" $ do
        forM_
            [ ("is missing", Nothing)
            , ("is empty", Just "")
            , ("holds only white space", Just " \r\n\t ")
            , ("holds a newline inside the token", Just "SECRETone\nSECRETtwo")
            , ("holds a space inside the token", Just "SECRETone SECRETtwo")
            , ("holds a character that is not ASCII", Just "SECRET-t\xc3\xb6ken")
            , ("holds a control character", Just "SECRET\x01token")
            , ("holds a delete character", Just "SECRET\x7ftoken")
            ]
            $ \(name, content) -> it ("when it " <> name) $
                withTokenPath content $ \file -> do
                    let config = withFile file "https://koios.invalid/api/v1"
                    provided <- either id (const "built") <$> Live.koiosProvider config
                    submitted <- either id (const "built") <$> koiosSubmitter config
                    transported <- either id (const "built") <$> httpTransport config
                    forM_ [provided, submitted, transported] $ \reason -> do
                        reason `shouldSatisfy` T.isInfixOf (T.pack file)
                        reason `shouldSatisfy` (not . T.isInfixOf "SECRET")
                        reason `shouldSatisfy` (/= "built")
                    submitted `shouldBe` provided
    it
        "refuses a token file whose reason is the reason of the reads for a bad page size too"
        $ withToken "tok3n"
        $ \file -> do
            let config =
                    (withFile file "https://koios.invalid/api/v1")
                        { Live.configPageSize = 0
                        }
            provided <- either id (const "built") <$> Live.koiosProvider config
            submitted <- either id (const "built") <$> koiosSubmitter config
            submitted `shouldBe` provided
            provided `shouldBe` "the page size must be positive"
  where
    answered :: Int -> ByteString
    answered _ =
        "HTTP/1.1 200 OK\r\nContent-Length: 2\r\nConnection: close\r\n\r\n[]"
    redirectingTo target _ =
        "HTTP/1.1 307 Temporary Redirect\r\nLocation: "
            <> BC.pack (T.unpack target)
            <> "/elsewhere\r\nContent-Length: 0\r\nConnection: close\r\n\r\n"
    withFile file base = (Live.defaultConfig preprod base){Live.configTokenFile = Just file}
    liveTransport config = either (fail . T.unpack) pure =<< httpTransport config
    submit :: Submitter -> IO SubmitResult
    submit submitter = submitTx submitter (SignedTransaction "\x84\xa0\xa0\xf5\xf6")
    authorizationOf = lookup "authorization" . receivedHeaders
    tipRequest =
        HttpRequest
            { httpMethod = Get
            , httpPath = "/tip"
            , httpQuery = []
            , httpBody = NoBody
            }

-- | A token file holding the bytes, removed afterwards.
withToken :: ByteString -> (FilePath -> IO a) -> IO a
withToken content = withTokenPath (Just content)

{- | A path to a token file holding the bytes, or to a file that does not
exist, removed afterwards.
-}
withTokenPath :: Maybe ByteString -> (FilePath -> IO a) -> IO a
withTokenPath content action = bracket make removeIfThere action
  where
    make = do
        directory <- getTemporaryDirectory
        (file, handle) <- openBinaryTempFile directory "token"
        hClose handle
        case content of
            Just bytes -> BC.writeFile file bytes
            Nothing -> removeFile file
        pure file
    removeIfThere file = do
        there <- doesFileExist file
        when there (removeFile file)
