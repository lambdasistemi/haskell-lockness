{-# OPTIONS_GHC -Wno-unused-top-binds #-}

{- |
Module      : Lockness.Seam.Codec
Description : CBOR codecs of the Lockness seam data format, version one
Copyright   : (c) lambdasistemi, 2026
License     : Apache-2.0

Decoding and encoding of every object of "Lockness.Seam.Objects".

A decoder accepts any valid CBOR of the format and returns the object
together with the bytes it was decoded from; re-emitting a decoded object
returns exactly those bytes. The encoder emits the deterministic form:
shortest integers, definite lengths, map keys in canonical order.
-}
module Lockness.Seam.Codec
    ( -- * Decoding errors
      DecodeError (..)

      -- * Objects with the bytes they were received as
    , Received
    , receivedValue
    , receivedBytes
    , reemit

      -- * Codecs
    , Codec
    , decode
    , encode
    , requestCodec
    , sessionCodec
    , answerCodec
    , refusalCodec
    , outputsAnswerCodec
    , transactionsAnswerCodec

      -- * Objects by rule name
    , AnyObject (..)
    , ruleNames
    , decodeByRule
    , encodeAny
    ) where

import Codec.CBOR.Term (Term)
import Data.ByteString (ByteString)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Lockness.Seam.Objects
    ( Answer
    , OutputsAnswer
    , Refusal
    , Request
    , Session
    , TransactionsAnswer
    )

-- | Why a byte string is not an object of the format.
newtype DecodeError = DecodeError Text
    deriving stock (Eq, Show)

-- | An object with the bytes it was decoded from.
data Received a = Received
    { receivedValue :: a
    , receivedBytes :: ByteString
    }
    deriving stock (Eq, Show)

-- | The bytes a decoded object was received as, unchanged.
reemit :: Received a -> ByteString
reemit = receivedBytes

-- | A decoder and an encoder of one rule of the format.
data Codec a = Codec
    { codecToTerm :: a -> Term
    , codecFromTerm :: Term -> Either DecodeError a
    }

unimplemented :: Codec a
unimplemented =
    Codec
        (const (error "encoding is not implemented"))
        (const (Left (DecodeError "decoding is not implemented")))

requestCodec :: Codec Request
requestCodec = unimplemented

sessionCodec :: Codec Session
sessionCodec = unimplemented

answerCodec :: Codec Answer
answerCodec = unimplemented

refusalCodec :: Codec Refusal
refusalCodec = unimplemented

outputsAnswerCodec :: Codec OutputsAnswer
outputsAnswerCodec = unimplemented

transactionsAnswerCodec :: Codec TransactionsAnswer
transactionsAnswerCodec = unimplemented

-- | Decode a whole byte string as one object.
decode :: Codec a -> ByteString -> Either DecodeError (Received a)
decode _ _ = Left (DecodeError "decoding is not implemented")

-- | The deterministic encoding of an object.
encode :: Codec a -> a -> ByteString
encode _ _ = error "encoding is not implemented"

-- | A decoded object of any rule.
data AnyObject = forall a. AnyObject (Codec a) (Received a)

-- | The rules of the format a decoder can be asked for by name.
ruleNames :: [Text]
ruleNames = Map.keys rules

type RuleDecoder = ByteString -> Either DecodeError AnyObject

rules :: Map Text RuleDecoder
rules =
    Map.fromList
        [ (name, const (Left (DecodeError "decoding is not implemented")))
        | name <-
            [ "request"
            , "session"
            , "answer"
            , "refusal"
            , "acquisition"
            , "outputs-request"
            , "protocol-parameters-request"
            , "tip-request"
            , "network-time-request"
            , "served-network-request"
            , "script-registered-request"
            , "mint-record-request"
            , "history-request"
            , "inclusion-request"
            , "transactions-request"
            , "lineage-request"
            , "outputs-answer"
            , "protocol-parameters-answer"
            , "tip-answer"
            , "network-time-answer"
            , "served-network-answer"
            , "script-registered-answer"
            , "mint-record-answer"
            , "history-answer"
            , "inclusion-answer"
            , "transactions-answer"
            , "lineage-answer"
            , "unavailable-point-refusal"
            , "session-ended-refusal"
            , "wrong-network-refusal"
            , "not-covered-refusal"
            , "unavailable-refusal"
            ]
        ]

-- | The decoder of a rule by its name in the CDDL.
decodeByRule :: Text -> Maybe RuleDecoder
decodeByRule name = Map.lookup name rules

-- | The deterministic encoding of the object of any rule.
encodeAny :: AnyObject -> ByteString
encodeAny (AnyObject codec received) =
    encode codec (receivedValue received)
