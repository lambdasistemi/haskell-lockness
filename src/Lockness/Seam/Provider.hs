{- |
Module      : Lockness.Seam.Provider
Description : What a ledger provider offers the seam, over the Lockness objects
Copyright   : (c) lambdasistemi, 2026
License     : Apache-2.0

A provider as the typed interface sees it: one function per operation of
the data format, and nothing else. Every function takes and returns the
objects of "Lockness.Seam.Objects"; how a provider is reached (a route, an
endpoint, a process) is not part of it, and neither is any state kept
between two calls. A provider is a plain value that a ledger provider
builds in process from its own database and chain follower, and that a
network backend builds from its own transport.

Every request names its network. A state read names the point it reads at,
or the tip, and its answer states the point it was bound to; a read at a
point the provider does not hold is refused @unavailable-point@. The
capability profile and the held points are ordinary operations.
-}
module Lockness.Seam.Provider
    ( Provider (..)
    ) where

import Lockness.Seam.Objects
    ( HistoryAnswer
    , HistoryRequest
    , InclusionAnswer
    , InclusionRequest
    , LineageAnswer
    , LineageRequest
    , MintRecordAnswer
    , MintRecordRequest
    , NetworkTimeAnswer
    , NetworkTimeRequest
    , OutputsAnswer
    , OutputsRequest
    , PointsAnswer
    , PointsRequest
    , ProfileAnswer
    , ProfileRequest
    , ProtocolParametersAnswer
    , ProtocolParametersRequest
    , Refusal
    , ScriptRegisteredAnswer
    , ScriptRegisteredRequest
    , ServedNetworkAnswer
    , ServedNetworkRequest
    , TipAnswer
    , TipRequest
    , TransactionsAnswer
    , TransactionsRequest
    )

{- | A provider: one function per operation of the data format. Each
answers or refuses.
-}
data Provider
    = -- | The constructor of the provider type.
      Provider
      { providerOutputs
            :: OutputsRequest -> IO (Either Refusal OutputsAnswer)
    -- ^ the outputs operation
      , providerProtocolParameters
            :: ProtocolParametersRequest
            -> IO (Either Refusal ProtocolParametersAnswer)
    -- ^ the protocol-parameters operation
      , providerNetworkTime
            :: NetworkTimeRequest -> IO (Either Refusal NetworkTimeAnswer)
    -- ^ the network-time operation
      , providerScriptRegistered
            :: ScriptRegisteredRequest
            -> IO (Either Refusal ScriptRegisteredAnswer)
    -- ^ the script-registered operation
      , providerMintRecord
            :: MintRecordRequest -> IO (Either Refusal MintRecordAnswer)
    -- ^ the mint-record operation
      , providerHistory
            :: HistoryRequest -> IO (Either Refusal HistoryAnswer)
    -- ^ the history operation
      , providerInclusion
            :: InclusionRequest -> IO (Either Refusal InclusionAnswer)
    -- ^ the inclusion operation
      , providerTransactions
            :: TransactionsRequest -> IO (Either Refusal TransactionsAnswer)
    -- ^ the transactions operation
      , providerLineage
            :: LineageRequest -> IO (Either Refusal LineageAnswer)
    -- ^ the lineage operation
      , providerTip :: TipRequest -> IO (Either Refusal TipAnswer)
    -- ^ the tip operation
      , providerServedNetwork
            :: ServedNetworkRequest -> IO (Either Refusal ServedNetworkAnswer)
    -- ^ the served-network operation
      , providerProfile
            :: ProfileRequest -> IO (Either Refusal ProfileAnswer)
    -- ^ the profile operation: what the provider declares it can do
      , providerPoints
            :: PointsRequest -> IO (Either Refusal PointsAnswer)
    -- ^ the points operation: the points the provider holds
      }
