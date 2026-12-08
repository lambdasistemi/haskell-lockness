module Lockness.SeamSpec (spec) where

import Lockness.Seam ()
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec =
    describe "Lockness.Seam" $
        it "links against the test suite" $
            (1 + 1 :: Int) `shouldBe` 2
