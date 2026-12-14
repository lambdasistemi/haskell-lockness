{- |
Module      : Lockness.Koios.Config
Description : Where the Koios service is and how it is read
Copyright   : (c) lambdasistemi, 2026
License     : Apache-2.0

The configuration of the provider and the reasons it is refused.
-}
module Lockness.Koios.Config
    ( Config (..)
    , PinnedNetworkTime (..)
    , defaultConfig
    , configFault
    ) where

import Data.Text (Text)
import Data.Text qualified as T
import Lockness.Koios.Time (pinFault)
import Lockness.Seam.Objects (Network (..), NetworkTime)

-- | Where the service is, which network it serves and how it is paged.
data Config
    = -- | The constructor of the config type.
      Config
      { configNetwork :: Network
    -- ^ the network the service serves
      , configBaseUrl :: Text
    -- ^ the base URL of the service
      , configPageSize :: Int
    -- ^ rows asked for per page
      , configPageCeiling :: Int
    -- ^ most pages one query reads
      , configNetworkTime :: Maybe PinnedNetworkTime
    {- ^ the pinned system start and era summaries that @network-time@ is
    answered from; without it that operation is not covered
    -}
      , configTokenFile :: Maybe FilePath
    {- ^ a file holding the token every request carries as
    @Authorization: Bearer@, read once when a provider or a submitter is
    built; without it no request carries an authorization header
    -}
      }
    deriving stock (Eq, Show)

{- | A system start and era summaries pinned to the network they were taken
from. A pin of another network than the one the provider serves is refused.
-}
data PinnedNetworkTime
    = -- | The constructor of the pinned network time type.
      PinnedNetworkTime
      { pinnedNetwork :: Network
    -- ^ the network the era history was taken from
      , pinnedTime :: NetworkTime
    -- ^ the system start and the era summaries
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
        , configNetworkTime = Nothing
        , configTokenFile = Nothing
        }

-- | Why a configuration is refused.
configFault :: Config -> Maybe Text
configFault
    Config
        { configNetwork
        , configPageSize
        , configPageCeiling
        , configNetworkTime
        }
        | configPageSize <= 0 = Just "the page size must be positive"
        | configPageCeiling <= 0 = Just "the page ceiling must be positive"
        | Just pinned <- configNetworkTime
        , pinnedNetwork pinned /= configNetwork =
            Just
                ( "the pinned era history is of the network "
                    <> showNetwork (pinnedNetwork pinned)
                    <> ", not of the network "
                    <> showNetwork configNetwork
                    <> " the provider serves"
                )
        | Just pinned <- configNetworkTime
        , Just fault <- pinFault (pinnedTime pinned) =
            Just ("the pinned era history is not one: " <> fault)
        | otherwise = Nothing

showNetwork :: Network -> Text
showNetwork (Network magic) = T.pack (show magic)
