{- |
Module      : Lockness.Koios.Config
Description : Where the Koios service is and how it is read
Copyright   : (c) lambdasistemi, 2026
License     : Apache-2.0

The configuration of the provider and the reasons it is refused.
-}
module Lockness.Koios.Config
    ( Config (..)
    , defaultConfig
    , configFault
    ) where

import Data.Text (Text)
import Lockness.Koios.Time (pinFault)
import Lockness.Seam.Objects (Network, NetworkTime)

-- | Where the service is, which network it serves and how it is paged.
data Config = Config
    { configNetwork :: Network
    , configBaseUrl :: Text
    , configPageSize :: Int
    -- ^ rows asked for per page
    , configPageCeiling :: Int
    -- ^ most pages one query reads
    , configNetworkTime :: Maybe NetworkTime
    {- ^ the pinned system start and era summaries that @network-time@ is
    answered from; without it that operation is not covered
    -}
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
        }

-- | Why a configuration is refused.
configFault :: Config -> Maybe Text
configFault Config{configPageSize, configPageCeiling, configNetworkTime}
    | configPageSize <= 0 = Just "the page size must be positive"
    | configPageCeiling <= 0 = Just "the page ceiling must be positive"
    | Just pinned <- configNetworkTime
    , Just fault <- pinFault pinned =
        Just ("the pinned era history is not one: " <> fault)
    | otherwise = Nothing
