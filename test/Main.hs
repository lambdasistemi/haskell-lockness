module Main (main) where

import Lockness.Seam.CodecSpec qualified as CodecSpec
import Lockness.SeamSpec qualified as SeamSpec
import Test.Hspec (hspec)

main :: IO ()
main = hspec (SeamSpec.spec >> CodecSpec.spec)
