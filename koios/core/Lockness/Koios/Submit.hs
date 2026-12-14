{- |
Module      : Lockness.Koios.Submit
Description : The Koios submitter and the classification of its answer
Copyright   : (c) lambdasistemi, 2026
License     : Apache-2.0

The submission interface over a Koios transport.
-}
module Lockness.Koios.Submit
    ( koiosSubmitterVia
    , classifySubmission
    ) where

import Data.ByteString (ByteString)
import Data.Text (Text)
import Lockness.Koios.Config (Config)
import Lockness.Koios.Transport (HttpResponse, Transport)
import Lockness.Submit (SubmitResult, Submitter)

-- | The Koios submitter over a transport.
koiosSubmitterVia :: Transport -> Config -> IO (Either Text Submitter)
koiosSubmitterVia _ _ = error "koiosSubmitterVia: not written"

-- | What the answer to the submission of a transaction means.
classifySubmission
    :: ByteString -> Either Text HttpResponse -> SubmitResult
classifySubmission _ _ = error "classifySubmission: not written"
