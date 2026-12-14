{- |
Module      : Lockness.Koios.MintRecordSpec
Description : The mint record of an asset
Copyright   : (c) lambdasistemi, 2026
License     : Apache-2.0

The expected record is read with @jq@ from the recorded @asset_info@ and
@tx_info@ answers into @expected/mint-record.json@: the minting
transaction, the inputs it spent and the current supply. An asset Koios
knows nothing of has no record.
-}
module Lockness.Koios.MintRecordSpec (spec) where

import Control.Monad (forM_)
import Data.Aeson (Value (..))
import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Text (Text)
import Data.Text qualified as T
import Data.Vector qualified as V
import Lockness.Koios.Harness
import Lockness.Koios.Oracle (hexBytes, hexText)
import Lockness.Koios.Scripted
import Lockness.Koios.Transport
    ( HttpMethod (..)
    , HttpRequest (..)
    , HttpResponse (..)
    , RequestBody (..)
    , Transport (..)
    )
import Lockness.Seam.Objects
import Lockness.Seam.Provider (Provider (..))
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: [Recording] -> Spec
spec recordings = describe "mint record" $ do
    it
        "answers the minting transaction, the inputs it spent and the supply"
        $ do
            Opened{openedProvider, openedRequests} <- openOver recordings
            expected <- expectedJson "mint-record.json"
            answer <-
                providerMintRecord
                    openedProvider
                    (MintRecordRequest preprod AtTip minted)
            fmap answerValue answer `shouldBe` Right (Just (recordOf expected))
            roundTrips (AnswerMintRecord <$> answer)
            openedRequests
                >>= (`shouldBe` [assetInfoRequest minted, txInfoRequest mintingTx])
    it
        "answers null for an asset Koios knows nothing of, asking one question"
        $ do
            Opened{openedProvider, openedRequests} <- openOver recordings
            answer <-
                providerMintRecord
                    openedProvider
                    (MintRecordRequest preprod AtTip unknown)
            fmap answerValue answer `shouldBe` Right Nothing
            roundTrips (AnswerMintRecord <$> answer)
            openedRequests >>= (`shouldBe` [assetInfoRequest unknown])
    describe "an answer that is not one" $ do
        let refused (name, part, edit) = it ("is not answered: " <> name) $ do
                koios <- providerAnswering (editing recordings edit)
                answer <-
                    providerMintRecord koios (MintRecordRequest preprod AtTip minted)
                unavailableWith part answer
            infoField key value =
                ( "/asset_info"
                , \case
                    Array rows -> Array (fmap (setField key value) rows)
                    other -> other
                )
            txRows f = ("/tx_info", f)
        forM_
            [
                ( "a supply that is no number"
                , "whole number"
                , infoField "total_supply" (String "many")
                )
            ,
                ( "a negative supply"
                , "64-bit natural"
                , infoField "total_supply" (String "-1")
                )
            ,
                ( "a supply above 2^64 - 1"
                , "64-bit natural"
                , infoField "total_supply" (String "18446744073709551616")
                )
            , ("no supply", "whole number", infoField "total_supply" Null)
            ,
                ( "a minting transaction that is no hash"
                , "hexadecimal"
                , infoField "minting_tx_hash" (String "zz")
                )
            ,
                ( "two rows of asset_info"
                , "several rows"
                ,
                    ( "/asset_info"
                    , \case Array rows -> Array (rows <> rows); other -> other
                    )
                )
            ,
                ( "no row of tx_info for the minting transaction"
                , "minting transaction once"
                , txRows (const (Array V.empty))
                )
            ,
                ( "a row of tx_info for another transaction"
                , "minting transaction once"
                , txRows
                    ( \case
                        Array rows ->
                            Array (fmap (setField "tx_hash" (String (T.replicate 64 "a"))) rows)
                        other -> other
                    )
                )
            ,
                ( "an input that names no transaction"
                , "tx_hash"
                , txRows
                    ( \case
                        Array rows ->
                            Array
                                ( fmap
                                    ( setField
                                        "inputs"
                                        (Array (V.singleton (Object (KM.fromList [("tx_index", Number 0)]))))
                                    )
                                    rows
                                )
                        other -> other
                    )
                )
            ]
            refused
  where
    minted = asset7c58
    unknown =
        Asset
            ( PolicyId
                (hexBytes "7c58a200ab88798562d98e3223dff44d27e2be29b18387c1b1bd450c")
            )
            (AssetName (BS.replicate 32 0))
    mintingTx = "f6176eace63a9ce49e3e71630dd64b7400cc391888539f970b56ffd3b6930551"

recordOf :: Value -> MintRecord
recordOf (Object o)
    | Just (String tx) <- KM.lookup "mint-tx" o
    , Just (Array spent) <- KM.lookup "spent" o
    , Just (Number supply) <- KM.lookup "supply" o =
        MintRecord
            { mintTx = hexTxId tx
            , mintSpent = [inputOf s | String s <- V.toList spent]
            , mintSupply = round supply
            }
  where
    inputOf s =
        let (txid, rest) = T.breakOn "#" s
        in  TxInput (hexTxId txid) (read (T.unpack (T.drop 1 rest)))
recordOf _ = error "mint-record.json"

setField :: Text -> Value -> Value -> Value
setField key new = \case
    Object o -> Object (KM.insert (Key.fromText key) new o)
    other -> other

-- ---------------------------------------------------------------------
-- The requests

assetInfoRequest :: Asset -> HttpRequest
assetInfoRequest (Asset (PolicyId policy) (AssetName name)) =
    HttpRequest
        { httpMethod = Post
        , httpPath = "/asset_info"
        , httpQuery = []
        , httpBody =
            JsonBody
                ( Object
                    ( KM.fromList
                        [
                            ( "_asset_list"
                            , Array
                                ( V.singleton
                                    (Array (V.fromList [String (hexOf policy), String (hexOf name)]))
                                )
                            )
                        ]
                    )
                )
        }
  where
    hexOf = hexText

txInfoRequest :: Text -> HttpRequest
txInfoRequest txid =
    HttpRequest
        { httpMethod = Post
        , httpPath = "/tx_info"
        , httpQuery = []
        , httpBody =
            JsonBody
                ( Object
                    ( KM.fromList
                        [ ("_assets", Bool True)
                        , ("_bytecode", Bool True)
                        , ("_inputs", Bool True)
                        , ("_scripts", Bool True)
                        , ("_tx_hashes", Array (V.singleton (String txid)))
                        ]
                    )
                )
        }

-- | The recorded answer of one path with its body edited.
editing
    :: [Recording]
    -> (Text, Value -> Value)
    -> HttpRequest
    -> IO (Either Text HttpResponse)
editing recordings (path, edit) request = do
    answer <- transportSend (transportOver recordings) request
    pure $
        if httpPath request == path
            then fmap rewrite answer
            else answer
  where
    rewrite response = case Aeson.decodeStrict' (httpResponseBody response) of
        Just value -> jsonResponse (LBS.toStrict (Aeson.encode (edit value)))
        Nothing -> response
