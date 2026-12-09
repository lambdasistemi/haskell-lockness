{- |
Module      : Lockness.Seam.Provider
Description : What a ledger provider offers the seam, over the Lockness objects
Copyright   : (c) lambdasistemi, 2026
License     : Apache-2.0

A provider as the typed interface sees it: one acquisition and, once a
session is acquired, one function per operation. Every function takes and
returns the objects of "Lockness.Seam.Objects" and nothing else; how a
provider is reached (a route, an endpoint, a process) is not part of it.

A provider declares its capabilities in the 'Session' it answers an
acquisition with. The functions of the 'Exchange' it hands back are the
session: the requests carry no session id, the exchange is what they belong
to.
-}
module Lockness.Seam.Provider
    ( Provider (..)
    , Exchange (..)
    ) where

import Lockness.Seam.Objects
    ( Acquisition
    , HistoryAnswer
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
    , ProtocolParametersAnswer
    , ProtocolParametersRequest
    , Refusal
    , ScriptRegisteredAnswer
    , ScriptRegisteredRequest
    , ServedNetworkAnswer
    , ServedNetworkRequest
    , Session
    , TipAnswer
    , TipRequest
    , TransactionsAnswer
    , TransactionsRequest
    )

{- | A provider: the operation that opens a session. The session it answers
with declares what the provider can do.
-}
newtype Provider
    = -- | The constructor of the provider type.
      Provider
      { providerAcquire
            :: Acquisition
            -> IO (Either Refusal (Session, Exchange))
    -- ^ opens a session, or refuses
      }

{- | The operations of one acquired session, and the release of the
session. Each operation answers or refuses.
-}
data Exchange
    = -- | The constructor of the exchange type.
      Exchange
      { exchangeOutputs
            :: OutputsRequest -> IO (Either Refusal OutputsAnswer)
    -- ^ the outputs operation
      , exchangeProtocolParameters
            :: ProtocolParametersRequest
            -> IO (Either Refusal ProtocolParametersAnswer)
    -- ^ the protocol-parameters operation
      , exchangeTip :: TipRequest -> IO (Either Refusal TipAnswer)
    -- ^ the tip operation
      , exchangeNetworkTime
            :: NetworkTimeRequest -> IO (Either Refusal NetworkTimeAnswer)
    -- ^ the network-time operation
      , exchangeServedNetwork
            :: ServedNetworkRequest -> IO (Either Refusal ServedNetworkAnswer)
    -- ^ the served-network operation
      , exchangeScriptRegistered
            :: ScriptRegisteredRequest
            -> IO (Either Refusal ScriptRegisteredAnswer)
    -- ^ the script-registered operation
      , exchangeMintRecord
            :: MintRecordRequest -> IO (Either Refusal MintRecordAnswer)
    -- ^ the mint-record operation
      , exchangeHistory
            :: HistoryRequest -> IO (Either Refusal HistoryAnswer)
    -- ^ the history operation
      , exchangeInclusion
            :: InclusionRequest -> IO (Either Refusal InclusionAnswer)
    -- ^ the inclusion operation
      , exchangeTransactions
            :: TransactionsRequest -> IO (Either Refusal TransactionsAnswer)
    -- ^ the transactions operation
      , exchangeLineage
            :: LineageRequest -> IO (Either Refusal LineageAnswer)
    -- ^ the lineage operation
      , exchangeRelease :: IO ()
    -- ^ called once, when the session is over
      }
