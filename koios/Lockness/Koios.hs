{- |
Module      : Lockness.Koios
Description : A Koios backend reached in process, serving Lockness objects
Copyright   : (c) lambdasistemi, 2026
License     : Apache-2.0

A 'Provider' that reads the chain from a Koios service and answers with
exactly the Lockness objects. It declares layer zero: a session is never
bound to a point, no answer carries a witness, and no lineage is walked.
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

import Data.Text (Text)
import Lockness.Koios.Transport
    ( HttpMethod (..)
    , HttpRequest (..)
    , HttpResponse (..)
    , Transport (..)
    )
import Lockness.Seam.Objects
    ( Network
    , Refusal (..)
    , UnavailableRefusal (..)
    )
import Lockness.Seam.Provider (Provider (..))

-- | Where the service is, which network it serves and how it is paged.
data Config = Config
    { configNetwork :: Network
    , configBaseUrl :: Text
    , configPageSize :: Int
    -- ^ rows asked for per page
    , configPageCeiling :: Int
    -- ^ most pages one query reads
    }
    deriving stock (Eq, Show)

-- | Pages of 1000 rows, Koios's maximum, and at most 100 pages.
defaultConfig :: Network -> Text -> Config
defaultConfig network url =
    Config
        { configNetwork = network
        , configBaseUrl = url
        , configPageSize = 1000
        , configPageCeiling = 100
        }

-- | The provider over the live Koios service at the configured URL.
koiosProvider :: Config -> IO Provider
koiosProvider =
    koiosProviderVia
        (Transport (\_ -> pure (Left "no transport yet")))

-- | The provider over a given transport.
koiosProviderVia :: Transport -> Config -> IO Provider
koiosProviderVia _ _ =
    pure
        Provider
            { providerAcquire = \_ ->
                pure (Left (RefuseUnavailable (UnavailableRefusal "not yet")))
            }
