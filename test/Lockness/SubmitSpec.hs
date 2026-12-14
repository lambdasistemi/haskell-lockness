{- |
Module      : Lockness.SubmitSpec
Description : The submission interface of the main library
Copyright   : (c) lambdasistemi, 2026
License     : Apache-2.0

The interface is one record with one function and a result of exactly three
constructors, written without any provider.
-}
module Lockness.SubmitSpec
    ( spec
    ) where

import Data.ByteString (ByteString)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Text (Text)
import Data.Text.Encoding qualified as TE
import Lockness.Seam.Objects (TxId (..))
import Lockness.Submit
    ( SignedTransaction (..)
    , SubmitResult (..)
    , Submitter (..)
    )
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "Lockness.Submit" $ do
    it "hands the bytes to the function as given" $ do
        seen <- newIORef ("" :: ByteString)
        let submitter =
                Submitter
                    { submitTx = \(SignedTransaction bytes) ->
                        writeIORef seen bytes >> pure (NotKnown "not sent")
                    }
        _ <- submitTx submitter (SignedTransaction "\x84\xa0\xff")
        readIORef seen >>= (`shouldBe` "\x84\xa0\xff")
    it "tells each of its three results apart, by type" $
        map describeResult [Submitted (TxId "i"), Rejected "r", NotKnown "n"]
            `shouldBe` ["accepted i", "refused r", "not known n"]

-- | Total over the constructors: a fourth would be a warning, an error here.
describeResult :: SubmitResult -> Text
describeResult = \case
    Submitted (TxId i) -> "accepted " <> TE.decodeLatin1 i
    Rejected r -> "refused " <> TE.decodeLatin1 r
    NotKnown n -> "not known " <> n
