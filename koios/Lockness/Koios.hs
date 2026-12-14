{- |
Module      : Lockness.Koios
Description : A Koios backend reached in process, serving Lockness objects
Copyright   : (c) lambdasistemi, 2026
License     : Apache-2.0

A 'Provider' that reads the chain from a Koios service and answers with
exactly the Lockness objects. It declares layer zero: it holds no named
point, no answer carries a witness, and no lineage is walked. Every state
read stands at the tip and its answer says so; a read at a named point is
refused @unavailable-point@ without a request to Koios, and the points query
answers no point. A @served-network@ read whose genesis names another network
than the configured one is refused @wrong-network@, after the genesis was read.

Every operation of the format but history is served; history is answered
@not-covered@ because Koios's listing of an asset cannot be shown to name every
transaction of a block that touches it. A request Koios cannot cover is
answered @not-covered@ by name: a Byron address query and the network time when the
configuration pins no era history. A transaction or a creating transaction
Koios does not return is answered not found, which proves no absence. Koios
cannot serve a consistent snapshot, so separate reads may see different tips.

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
    httpTransport config >>= \case
        Left reason -> pure (Left reason)
        Right transport -> koiosProviderVia transport config
