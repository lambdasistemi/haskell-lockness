module Main (main) where

import Lockness.SeamSpec (spec)
import Test.Hspec (hspec)

main :: IO ()
main = hspec spec
