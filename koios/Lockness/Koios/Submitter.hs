{- |
Module      : Lockness.Koios.Submitter
Description : The Koios submitter over the live service
Copyright   : (c) lambdasistemi, 2026
License     : Apache-2.0

The submission interface over the live Koios service, with the
configuration, HTTP client and timeout the reads of "Lockness.Koios" use.
A submission is sent once and never retried; a redirect is not followed.

The answer is one of three results. A transaction is accepted when the
service names, as its id, the hash of the submitted body. It is refused only
when the answer is the node's own validation verdict, carried as received.
Everything else (no answer, a redirect, a rate limit, a server failure, the
relay's failure to reach its node, an answer that does not decode, an id of
another transaction) is not known: the transaction may still land, and the
caller checks inclusion with the id of the body it submitted.
-}
module Lockness.Koios.Submitter
    ( koiosSubmitter
    ) where

import Data.Text (Text)
import Lockness.Koios.Config (Config (..))
import Lockness.Koios.Http (httpTransport)
import Lockness.Koios.Submit (koiosSubmitterVia)
import Lockness.Submit (Submitter)

{- | The submitter over the live Koios service at the configured URL, or the
reason the configuration is refused: the reason the reads give for the same
configuration. Nothing is sent before the first submission.
-}
koiosSubmitter :: Config -> IO (Either Text Submitter)
koiosSubmitter config =
    httpTransport (configBaseUrl config) >>= \case
        Left reason -> pure (Left reason)
        Right transport -> koiosSubmitterVia transport config
