{- |
Module      : Lockness.Koios.HistorySpec
Description : The history of an asset is not covered by the Koios backend
Copyright   : (c) lambdasistemi, 2026
License     : Apache-2.0

Koios's listing of an asset cannot be shown to name every transaction of a
block that touches the asset, so the backend does not answer a history: it
is refused as not covered, by name, and Koios is not asked.
-}
module Lockness.Koios.HistorySpec (spec) where

import Control.Monad (void)
import Lockness.Koios.Harness
import Lockness.Koios.Scripted
import Lockness.Seam.Objects
import Lockness.Seam.Provider (Provider (..))
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: [Recording] -> Spec
spec recordings = describe "history" $
    it "is refused as not covered, by name, without asking Koios" $ do
        Opened{openedProvider, openedRequests} <- openOver recordings
        answer <-
            providerHistory
                openedProvider
                (HistoryRequest preprod AtTip assetBb41 Nothing Nothing)
        void answer
            `shouldBe` Left (RefuseNotCovered (NotCoveredRefusal OperationHistory))
        openedRequests >>= (`shouldBe` [])
