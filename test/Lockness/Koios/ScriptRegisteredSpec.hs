{- |
Module      : Lockness.Koios.ScriptRegisteredSpec
Description : Whether the stake credential of a script is registered
Copyright   : (c) lambdasistemi, 2026
License     : Apache-2.0

The expected answers are the recorded account statuses, read with @jq@ into
@expected/script-registered.json@. The script of each case is the hash
inside the recorded stake address, which the oracle reads out of its
bech32 text.
-}
module Lockness.Koios.ScriptRegisteredSpec (spec) where

import Control.Monad (forM_)
import Data.Aeson (Value (..))
import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Text (Text)
import Data.Vector qualified as V
import Lockness.Koios.Harness
import Lockness.Koios.Oracle (bech32Bytes)
import Lockness.Koios.Scripted
import Lockness.Koios.Transport
    ( HttpMethod (..)
    , HttpRequest (..)
    , HttpResponse
    , RequestBody (..)
    , Transport (..)
    )
import Lockness.Seam.Objects
import Lockness.Seam.Provider (Provider (..))
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: [Recording] -> Spec
spec recordings = describe "script registered" $ do
    forM_ [0 .. 2 :: Int] $ \n -> it ("answers the recorded status of case " <> show n) $ do
        Opened{openedProvider, openedRequests} <- openOver recordings
        expected <- expectedJson "script-registered.json"
        let (address, registered) = caseOf n expected
        answer <-
            providerScriptRegistered
                openedProvider
                (ScriptRegisteredRequest preprod AtTip (scriptOf address))
        fmap answerValue answer `shouldBe` Right registered
        roundTrips (AnswerScriptRegistered <$> answer)
        openedRequests >>= (`shouldBe` [accountRequest address])
    describe "an answer that is not one" $ do
        let registeredAddress = "stake_test17zy7ujlley7twgsnlqmpkue5338vgkqucz2uky864020czgktxcpl"
            row status address =
                Object
                    ( KM.fromList
                        [ ("stake_address", String address)
                        , ("status", String status)
                        ]
                    )
            refused (name, part, rows) = it ("is not answered: " <> name) $ do
                koios <-
                    providerAnswering (answering recordings registeredAddress rows)
                answer <-
                    providerScriptRegistered
                        koios
                        (ScriptRegisteredRequest preprod AtTip (scriptOf registeredAddress))
                unavailableWith part answer
        forM_
            [
                ( "a status that is neither"
                , "gives the account the status"
                , [row "deregistered" registeredAddress]
                )
            ,
                ( "a row for another stake address"
                , "answered for the stake address"
                ,
                    [ row
                        "registered"
                        "stake_test17r5ar06gltlpcvvtuv7e7p06x9cn0mqaqsazsllqgwu32jss2sprr"
                    ]
                )
            ,
                ( "two rows"
                , "several accounts"
                ,
                    [ row "registered" registeredAddress
                    , row "registered" registeredAddress
                    ]
                )
            ,
                ( "a row without a status"
                , "status"
                , [Object (KM.fromList [("stake_address", String registeredAddress)])]
                )
            ]
            refused

caseOf :: Int -> Value -> (Text, Bool)
caseOf n (Array rows) = case rows V.! n of
    Object o
        | Just (String a) <- KM.lookup "stake-address" o
        , Just (Bool b) <- KM.lookup "registered" o ->
            (a, b)
    _ -> error "script-registered.json"
caseOf _ _ = error "script-registered.json"

-- | The script of a stake address: the 28 bytes after its header.
scriptOf :: Text -> ScriptHash
scriptOf address = ScriptHash (BS.drop 1 (bech32Bytes address))

accountRequest :: Text -> HttpRequest
accountRequest address =
    HttpRequest
        { httpMethod = Post
        , httpPath = "/account_info"
        , httpQuery = []
        , httpBody =
            JsonBody
                ( Object
                    ( KM.fromList
                        [("_stake_addresses", Array (V.singleton (String address)))]
                    )
                )
        }

-- | The account_info answer replaced by given rows.
answering
    :: [Recording]
    -> Text
    -> [Value]
    -> HttpRequest
    -> IO (Either Text HttpResponse)
answering recordings address rows request
    | request == accountRequest address =
        pure
            ( Right
                (jsonResponse (LBS.toStrict (Aeson.encode (Array (V.fromList rows)))))
            )
    | otherwise = transportSend (transportOver recordings) request
