module Main (main) where

import Lockness.KoiosSpec qualified as KoiosSpec
import Lockness.Seam.BodySpec qualified as BodySpec
import Lockness.Seam.CapabilitySpec qualified as CapabilitySpec
import Lockness.Seam.CodecSpec qualified as CodecSpec
import Lockness.Seam.ReaderSpec qualified as ReaderSpec
import Lockness.SeamSpec qualified as SeamSpec
import Lockness.SubmitSpec qualified as SubmitSpec
import Lockness.UniqueTokenSpec qualified as UniqueTokenSpec
import Test.Hspec (hspec)

main :: IO ()
main =
    hspec
        ( SeamSpec.spec
            >> CodecSpec.spec
            >> CapabilitySpec.spec
            >> ReaderSpec.spec
            >> BodySpec.spec
            >> UniqueTokenSpec.spec
            >> SubmitSpec.spec
            >> KoiosSpec.spec
        )
