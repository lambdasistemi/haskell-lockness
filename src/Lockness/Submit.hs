{- |
Module      : Lockness.Submit
Description : Submitting a signed transaction and learning what became of it
Copyright   : (c) lambdasistemi, 2026
License     : Apache-2.0

The submission interface, beside the read seam and outside its data format
and operations. A 'Submitter' is one function: the CBOR bytes of a signed
transaction in, one of three results out. It names no provider, no node and
no ledger type.

A result is a refusal ('Rejected') only when the answer is the node's own
validation verdict on the transaction. Everything else, whether there was
no answer, an answer that is not a verdict, or an answer that does not name
the submitted transaction, is 'NotKnown': the transaction may still land,
and the caller goes on to check inclusion instead of abandoning it.
-}
module Lockness.Submit
    ( SignedTransaction (..)
    , SubmitResult (..)
    , Submitter (..)
    ) where

import Data.ByteString (ByteString)
import Data.Text (Text)
import Lockness.Seam.Objects (TxId)

{- | The CBOR bytes of a signed transaction, as the caller holds them. They
are sent as given and never re-encoded.
-}
newtype SignedTransaction
    = -- | The constructor of the signed transaction type.
      SignedTransaction
      { signedTransactionBytes :: ByteString
    -- ^ the CBOR of the whole transaction
      }
    deriving stock (Eq, Show)

-- | What became of a submission.
data SubmitResult
    = {- | The service accepted the transaction, and the id it named is the
      blake2b-256 hash of the submitted body.
      -}
      Submitted TxId
    | {- | The node's validation verdict on the transaction: the body of the
      answer, as received.
      -}
      Rejected ByteString
    | {- | Anything else, with the reason in words. Never a refusal: no ledger
      judged the transaction, or the answer cannot be trusted to say so.
      -}
      NotKnown Text
    deriving stock (Eq, Show)

{- | A submitter: the function from a signed transaction to a result. It does
not throw for a failure of the service; a synchronous exception of its
transport is 'NotKnown'.
-}
newtype Submitter
    = -- | The constructor of the submitter type.
      Submitter
      { submitTx :: SignedTransaction -> IO SubmitResult
    -- ^ submit the transaction once and report the result
      }
