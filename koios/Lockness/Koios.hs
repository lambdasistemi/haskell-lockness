{- |
Module      : Lockness.Koios
Description : A Koios backend reached in process, serving Lockness objects
Copyright   : (c) lambdasistemi, 2026
License     : Apache-2.0

A 'Provider' that reads the chain from a Koios service and answers with
exactly the Lockness objects. It declares layer zero: a session is never
bound to a point, no answer carries a witness, and no lineage is walked.

Every operation of the format but history is served; history is answered
@not-covered@ because Koios's listing of an asset cannot be shown to name every
transaction of a block that touches it. A request Koios cannot cover is
answered @not-covered@ by name: a Byron address query, a transaction or a
creating transaction Koios does not return, and the network time when the
configuration pins no era history. Koios cannot serve a consistent snapshot,
so separate reads of one session may see different tips.

The module exports the constructor and its configuration and nothing else:
the transport that carries a request to Koios, which the tests replace
with recorded answers, is in a private sublibrary.
-}
module Lockness.Koios
    ( koiosProvider
    , Config (..)
    , PinnedNetworkTime (..)
    , defaultConfig
    ) where

import Data.Text (Text)
import Lockness.Koios.Http (httpTransport)
import Lockness.Koios.Provider
    ( Config (..)
    , PinnedNetworkTime (..)
    , defaultConfig
    , koiosProviderVia
    )
import Lockness.Seam.Provider (Provider)

{- | The provider over the live Koios service at the configured URL, or the
reason the configuration is refused: a base URL that is not one, a page
size or a page ceiling that is not positive. Nothing is sent to Koios
before the first read.
-}
koiosProvider :: Config -> IO (Either Text Provider)
koiosProvider config =
    httpTransport (configBaseUrl config) >>= \case
        Left reason -> pure (Left reason)
        Right transport -> koiosProviderVia transport config
