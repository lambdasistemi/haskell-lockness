{- |
Module      : Lockness.Koios.LineageSpec
Description : The first link of a lineage
Copyright   : (c) lambdasistemi, 2026
License     : Apache-2.0

The Koios provider declares that it does not walk a lineage, so an answer
holds at most the first link: the transaction that created the requested
output, as the material its block holds, with no claim that the walk is
complete. A creator the consumer already holds is not answered.
-}
module Lockness.Koios.LineageSpec (spec) where

import Data.Aeson (Value (String))
import Lockness.Koios.Harness
import Lockness.Koios.Oracle (hexText)
import Lockness.Koios.Scripted
import Lockness.Seam.Objects
import Lockness.Seam.Provider (Provider (..))
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: [Recording] -> Spec
spec recordings = describe "lineage" $ do
    it "answers the transaction that created the output, and no more" $ do
        Opened{openedProvider, openedRequests} <- openOver recordings
        answer <-
            providerLineage
                openedProvider
                (LineageRequest preprod (TxInput txIdC8c5 0) [])
        fmap answerValue answer
            `shouldBe` Right (LineageWalk [materialOf recordings txIdC8c5])
        roundTrips (AnswerLineage <$> answer)
        openedRequests >>= (`shouldBe` [cborRequest [idText txIdC8c5]])
    it "answers the creator of an output of another transaction" $ do
        Opened{openedProvider} <- openOver recordings
        answer <-
            providerLineage
                openedProvider
                (LineageRequest preprod (TxInput txIdEc79 0) [txIdC8c5])
        fmap answerValue answer
            `shouldBe` Right (LineageWalk [materialOf recordings txIdEc79])
    it
        "answers nothing for a creator the consumer already holds, and asks nothing"
        $ do
            Opened{openedProvider, openedRequests} <- openOver recordings
            answer <-
                providerLineage
                    openedProvider
                    (LineageRequest preprod (TxInput txIdC8c5 0) [txIdEc79, txIdC8c5])
            fmap answerValue answer `shouldBe` Right (LineageWalk [])
            roundTrips (AnswerLineage <$> answer)
            openedRequests >>= (`shouldBe` [])
    it
        "answers not found for a creator Koios does not know, which proves no absence"
        $ do
            Opened{openedProvider} <- openOver recordings
            answer <-
                providerLineage
                    openedProvider
                    (LineageRequest preprod (TxInput txIdZero 0) [])
            fmap answerValue answer `shouldBe` Right LineageNotFound
            roundTrips (AnswerLineage <$> answer)
    it "refuses an index that names no output of the creator" $ do
        Opened{openedProvider} <- openOver recordings
        answer <-
            providerLineage
                openedProvider
                (LineageRequest preprod (TxInput txIdC8c5 2) [])
        unavailableWith "does not have" answer
    it "does not answer a creator whose body is not the transaction asked" $ do
        let c8c5 = "c8c5be03023b828cffd1dc623b345c3ef061f73b0d7ddb1b8b4d924d2a1c57a3"
            ec79 = "ec79c9dd851e09cd2f93806b414d9f07d2a18562ae745939577377fc40ef02ad"
            swapped = editedRow recordings ec79 (withField "tx_hash" (String c8c5))
        koios <- providerAnswering (answeringCbor recordings c8c5 swapped)
        answer <-
            providerLineage koios (LineageRequest preprod (TxInput txIdC8c5 0) [])
        unavailableWith "Koios returned for transaction" answer
  where
    idText (TxId b) = hexText b
