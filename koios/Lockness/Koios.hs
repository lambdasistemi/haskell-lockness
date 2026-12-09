{- |
Module      : Lockness.Koios
Description : A Koios backend reached in process, serving Lockness objects
Copyright   : (c) lambdasistemi, 2026
License     : Apache-2.0

A 'Provider' that reads the chain from a Koios service and answers with
exactly the Lockness objects. It declares layer zero: a session is never
bound to a point, no answer carries a witness, and no lineage is walked.

This release serves @outputs@ (every query of the format), @transactions@,
@tip@, @served-network@ and @inclusion@; every other operation answers the
@not-covered@ refusal. Koios cannot serve a consistent snapshot, so separate
reads of one session may see different tips. A Byron address query is
answered @not-covered@.

The module exports the constructor and its configuration and nothing else:
the transport that carries a request to Koios, which the tests replace
with recorded answers, is in a private sublibrary.
-}
module Lockness.Koios
    ( koiosProvider
    , Config (..)
    , defaultConfig
    ) where

import Lockness.Koios.Http (httpTransport)
import Lockness.Koios.Provider
    ( Config (..)
    , defaultConfig
    , koiosProviderVia
    )
import Lockness.Seam.Provider (Provider)

-- | The provider over the live Koios service at the configured URL.
koiosProvider :: Config -> IO Provider
koiosProvider config = do
    transport <- httpTransport (configBaseUrl config)
    koiosProviderVia transport config
