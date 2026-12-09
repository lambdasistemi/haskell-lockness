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

The provider is built over a 'Transport'. 'koiosProvider' uses the live
HTTP transport at the configured base URL; 'koiosProviderVia' takes any
transport, which is how the tests serve recorded answers.
-}
module Lockness.Koios
    ( -- * The provider
      koiosProvider
    , koiosProviderVia

      -- * Configuration
    , Config (..)
    , defaultConfig

      -- * The transport
    , Transport (..)
    , HttpRequest (..)
    , HttpMethod (..)
    , HttpResponse (..)
    ) where

import Lockness.Koios.Http (httpTransport)
import Lockness.Koios.Provider
    ( Config (..)
    , defaultConfig
    , koiosProviderVia
    )
import Lockness.Koios.Transport
    ( HttpMethod (..)
    , HttpRequest (..)
    , HttpResponse (..)
    , Transport (..)
    )
import Lockness.Seam.Provider (Provider)

-- | The provider over the live Koios service at the configured URL.
koiosProvider :: Config -> IO Provider
koiosProvider config = do
    transport <- httpTransport (configBaseUrl config)
    koiosProviderVia transport config
