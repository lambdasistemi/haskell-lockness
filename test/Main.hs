module Main (main) where

import Lockness.KoiosSpec qualified as KoiosSpec
import Lockness.Seam.CapabilitySpec qualified as CapabilitySpec
import Lockness.Seam.CodecSpec qualified as CodecSpec
import Lockness.Seam.ReaderSpec qualified as ReaderSpec
import Lockness.SeamSpec qualified as SeamSpec
import Lockness.SubmitSpec qualified as SubmitSpec
import Test.Hspec (hspec)

main :: IO ()
main =
    hspec
        ( SeamSpec.spec
            >> CodecSpec.spec
            >> CapabilitySpec.spec
            >> ReaderSpec.spec
            >> SubmitSpec.spec
            >> KoiosSpec.spec
        )
