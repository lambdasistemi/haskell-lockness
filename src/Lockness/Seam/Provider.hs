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
newtype Provider = Provider
    { providerAcquire
        :: Acquisition
        -> IO (Either Refusal (Session, Exchange))
    }

{- | The operations of one acquired session, and the release of the
session. Each operation answers or refuses.
-}
data Exchange = Exchange
    { exchangeOutputs
        :: OutputsRequest -> IO (Either Refusal OutputsAnswer)
    , exchangeProtocolParameters
        :: ProtocolParametersRequest
        -> IO (Either Refusal ProtocolParametersAnswer)
    , exchangeTip :: TipRequest -> IO (Either Refusal TipAnswer)
    , exchangeNetworkTime
        :: NetworkTimeRequest -> IO (Either Refusal NetworkTimeAnswer)
    , exchangeServedNetwork
        :: ServedNetworkRequest -> IO (Either Refusal ServedNetworkAnswer)
    , exchangeScriptRegistered
        :: ScriptRegisteredRequest
        -> IO (Either Refusal ScriptRegisteredAnswer)
    , exchangeMintRecord
        :: MintRecordRequest -> IO (Either Refusal MintRecordAnswer)
    , exchangeHistory
        :: HistoryRequest -> IO (Either Refusal HistoryAnswer)
    , exchangeInclusion
        :: InclusionRequest -> IO (Either Refusal InclusionAnswer)
    , exchangeTransactions
        :: TransactionsRequest -> IO (Either Refusal TransactionsAnswer)
    , exchangeLineage
        :: LineageRequest -> IO (Either Refusal LineageAnswer)
    , exchangeRelease :: IO ()
    -- ^ called once, when the session is over
    }
