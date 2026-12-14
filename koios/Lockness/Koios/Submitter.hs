{- |
Module      : Lockness.Koios.Submitter
Description : The Koios submitter over the live service
Copyright   : (c) lambdasistemi, 2026
License     : Apache-2.0

The submission interface over the live Koios service.
-}
module Lockness.Koios.Submitter
    ( koiosSubmitter
    ) where

import Data.Text (Text)
import Lockness.Koios.Config (Config)
import Lockness.Submit (Submitter)

-- | The Koios submitter over the live service.
koiosSubmitter :: Config -> IO (Either Text Submitter)
koiosSubmitter _ = error "koiosSubmitter: not written"
