{- |
Module      : Lockness.Koios.Submit
Description : The Koios submitter and the classification of its answer
Copyright   : (c) lambdasistemi, 2026
License     : Apache-2.0

The submission interface over a Koios transport. Koios's @submittx@ is the
submission service @cardano-submit-api@: it answers an accepted transaction
with the id as a JSON string, and a transaction it did not accept at status
400 with a JSON body @{"tag":"TxSubmitFail","contents":{"tag":<command
error>,...}}@. Only the command error @TxCmdTxSubmitValidationError@ is the
node's verdict on the transaction; the same status carries the failure of
the relay to reach its node (@TxCmdTxSubmitConnectionError@) and answers
that do not decode, and no ledger judged the transaction then.

The submission is sent once. The classification is a function of the bytes
submitted and the answer of the transport, so each row of the rejection
table is a test over a recorded or a written answer.
-}
module Lockness.Koios.Submit
    ( koiosSubmitterVia
    , classifySubmission
    ) where

import Control.Exception
    ( SomeAsyncException (..)
    , SomeException
    , displayException
    , evaluate
    , fromException
    , throwIO
    , try
    )
import Crypto.Hash (Blake2b_256, Digest, digestFromByteString, hash)
import Data.Aeson (Value (..), eitherDecodeStrict')
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString (ByteString)
import Data.ByteString.Base16 qualified as Base16
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Lockness.Koios.Cbor (Parts (..), splitTransaction)
import Lockness.Koios.Config (Config, configFault)
import Lockness.Koios.Transport
    ( HttpResponse (..)
    , Transport (..)
    )
import Lockness.Koios.Wire (submitTxRequest)
import Lockness.Seam.Objects (TxId (..))
import Lockness.Submit
    ( SignedTransaction (..)
    , SubmitResult (..)
    , Submitter (..)
    )

{- | The Koios submitter over a transport, or the reason the configuration is
refused: the reason the reads give. Nothing is sent before the first
submission, and each submission is sent once.
-}
koiosSubmitterVia :: Transport -> Config -> IO (Either Text Submitter)
koiosSubmitterVia transport config = pure $ case configFault config of
    Just fault -> Left fault
    Nothing -> Right (Submitter (submit transport))

submit :: Transport -> SignedTransaction -> IO SubmitResult
submit transport (SignedTransaction transaction) = do
    -- The result is evaluated inside the boundary: an answer whose failure
    -- is deferred (a header, the body, the response itself) fails here, not
    -- in the caller that inspects the result.
    answered <-
        try
            ( transportSend transport (submitTxRequest transaction)
                >>= evaluate . classifySubmission transaction
            )
    case answered of
        Right result -> pure result
        Left e -> case fromException e of
            Just (SomeAsyncException _) -> throwIO e
            Nothing ->
                pure . NotKnown $
                    "the transport failed: "
                        <> T.pack (displayException (e :: SomeException))

{- | What the answer to the submission of a transaction means. The bytes are
those submitted: an accepted answer is believed only if the id it names is
the hash of their body.
-}
classifySubmission
    :: ByteString -> Either Text HttpResponse -> SubmitResult
classifySubmission _ (Left reason) = NotKnown ("no answer: " <> reason)
classifySubmission transaction (Right HttpResponse{httpStatus, httpResponseBody})
    | httpStatus >= 200 && httpStatus < 300 =
        accepted transaction httpResponseBody
    | httpStatus == 400 =
        if isValidationVerdict httpResponseBody
            then Rejected httpResponseBody
            else
                NotKnown
                    "status 400 whose body is not the validation verdict of the node"
    | httpStatus >= 300 && httpStatus < 400 =
        NotKnown ("a redirect (status " <> status <> ") is not followed")
    | otherwise = NotKnown ("status " <> status)
  where
    status = T.pack (show httpStatus)

-- | An accepted answer: the id it names must be the hash of the body.
accepted :: ByteString -> ByteString -> SubmitResult
accepted transaction body = case splitTransaction transaction of
    Left reason ->
        NotKnown ("the submitted bytes are not a transaction: " <> reason)
    Right parts -> case namedId body of
        Nothing -> NotKnown "the answer names no readable transaction id"
        Just named
            | digestFromByteString named
                == Just (hash (partBody parts) :: Digest Blake2b_256) ->
                Submitted (TxId named)
            | otherwise ->
                NotKnown "the answer names another transaction than the one submitted"

{- | The bytes of the id an accepted answer names: a JSON string of its
hexadecimal text, or the bare hexadecimal text.
-}
namedId :: ByteString -> Maybe ByteString
namedId body = case eitherDecodeStrict' body of
    Right (String text) -> fromHex text
    Right _ -> Nothing
    Left _ -> TE.decodeUtf8' body `orNothing` (fromHex . T.strip)
  where
    orNothing (Right t) f = f t
    orNothing (Left _) _ = Nothing
    fromHex text = case Base16.decode (TE.encodeUtf8 text) of
        Right bytes -> Just bytes
        Left _ -> Nothing

{- | The body of a status 400 is the validation verdict of the node when it is
the failure of the submission service and the command error it carries is
a validation error.
-}
isValidationVerdict :: ByteString -> Bool
isValidationVerdict body = case eitherDecodeStrict' body of
    Right (Object failure)
        | Just (String "TxSubmitFail") <- KM.lookup "tag" failure
        , Just (Object command) <- KM.lookup "contents" failure
        , Just (String "TxCmdTxSubmitValidationError") <-
            KM.lookup "tag" command ->
            True
    _ -> False
