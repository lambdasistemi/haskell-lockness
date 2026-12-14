{- |
Module      : Lockness.Seam.Codec
Description : CBOR codecs of the Lockness seam data format, version two
Copyright   : (c) lambdasistemi, 2026
License     : Apache-2.0

Decoding and encoding of every object of "Lockness.Seam.Objects".

A decoder accepts any valid CBOR of the format (integers in any width,
definite or indefinite lengths, chunked strings, map pairs in any order)
and returns the object together with the bytes it was decoded from;
re-emitting a decoded object returns exactly those bytes. The encoder emits
the deterministic form: shortest integers, definite lengths, map keys in
canonical order (shorter keys first, then bytewise).

Records are closed maps: a key the format does not name is rejected, and so
is a key given twice. The checks the format README lists as beyond what the
CDDL says and that one object can decide are made by the decoder: an
evidence kind is listed once in a profile, a profile that binds no points
lists none, and the ratios that are unit intervals have a numerator not
above their denominator.

Ledger bytes (outputs, transaction bodies, witness sets, auxiliary data and
proofs) are the content of byte strings of the input and are never
re-encoded.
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

      -- ** The rules a decoder starts from
    , requestCodec
    , answerCodec
    , refusalCodec

      -- ** Inputs
    , outputsRequestCodec
    , protocolParametersRequestCodec
    , tipRequestCodec
    , networkTimeRequestCodec
    , servedNetworkRequestCodec
    , scriptRegisteredRequestCodec
    , mintRecordRequestCodec
    , historyRequestCodec
    , inclusionRequestCodec
    , transactionsRequestCodec
    , lineageRequestCodec
    , profileRequestCodec
    , pointsRequestCodec

      -- ** Answers
    , outputsAnswerCodec
    , protocolParametersAnswerCodec
    , tipAnswerCodec
    , networkTimeAnswerCodec
    , servedNetworkAnswerCodec
    , scriptRegisteredAnswerCodec
    , mintRecordAnswerCodec
    , historyAnswerCodec
    , inclusionAnswerCodec
    , transactionsAnswerCodec
    , lineageAnswerCodec
    , profileAnswerCodec
    , pointsAnswerCodec

      -- ** Refusals
    , unavailablePointRefusalCodec
    , wrongNetworkRefusalCodec
    , notCoveredRefusalCodec
    , unavailableRefusalCodec

      -- * Objects by rule name
    , AnyObject (..)
    , ruleNames
    , decodeByRule
    , encodeAny
    ) where

import Codec.CBOR.Decoding
    ( Decoder
    , TokenType (..)
    , decodeBool
    , decodeBreakOr
    , decodeBytes
    , decodeBytesIndef
    , decodeInt
    , decodeListLen
    , decodeListLenIndef
    , decodeMapLen
    , decodeMapLenIndef
    , decodeNegWord64
    , decodeNull
    , decodeString
    , decodeStringIndef
    , decodeWord
    , decodeWord64
    , peekTokenType
    )
import Codec.CBOR.Read (deserialiseFromBytes)
import Codec.CBOR.Term (Term (..), decodeTerm, encodeTerm)
import Codec.CBOR.Write (toLazyByteString)
import Control.Monad
    ( replicateM_
    , unless
    , void
    , when
    , zipWithM
    , (>=>)
    )
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Coerce (Coercible, coerce)
import Data.Int (Int64)
import Data.List (nub, sortOn)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.Lazy qualified as TL
import Data.Word (Word16, Word32, Word64)
import Lockness.Seam.Objects

-- ---------------------------------------------------------------------
-- Errors, codecs and received objects

-- | Why a byte string is not an object of the format.
newtype DecodeError
    = -- | The constructor of the decode error type.
      DecodeError Text
    deriving stock (Eq, Show)

-- | An object with the bytes it was decoded from.
data Received a = Received
    { receivedValue :: a
    -- ^ the value decoded
    , receivedBytes :: ByteString
    -- ^ the bytes it was decoded from, as received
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

-- | Decode a whole byte string as one object.
decode :: Codec a -> ByteString -> Either DecodeError (Received a)
decode codec bytes = do
    term <- parse bytes
    value <- codecFromTerm codec term
    pure (Received value bytes)

parse :: ByteString -> Either DecodeError Term
parse bytes = do
    shape <- run itemShape
    unless (LBS.null (fst shape)) $ failWith "bytes after the object"
    (_, term) <- run decodeTerm
    pure term
  where
    run
        :: (forall s. Decoder s a) -> Either DecodeError (LBS.ByteString, a)
    run decoder =
        first
            (\err -> DecodeError ("not CBOR: " <> T.pack (show err)))
            (deserialiseFromBytes decoder (LBS.fromStrict bytes))

{- | Walk the items of the input token by token and fail on any the format
cannot contain: a tag (so a bignum is not read as an integer), a float, an
undefined or other simple value, a break outside an indefinite item. A
'Term' folds a bignum into an integer and loses the difference, so it is
checked here, where the input is still tokens.
-}
itemShape :: Decoder s ()
itemShape = do
    kind <- peekTokenType
    case kind of
        TypeUInt -> void decodeWord
        TypeUInt64 -> void decodeWord64
        TypeNInt -> void decodeInt
        TypeNInt64 -> void decodeNegWord64
        TypeBytes -> void decodeBytes
        TypeBytesIndef -> decodeBytesIndef *> chunks decodeBytes
        TypeString -> void decodeString
        TypeStringIndef -> decodeStringIndef *> chunks decodeString
        TypeListLen -> decodeListLen >>= times itemShape
        TypeListLen64 -> decodeListLen >>= times itemShape
        TypeListLenIndef -> decodeListLenIndef *> untilBreak itemShape
        TypeMapLen -> decodeMapLen >>= times (itemShape *> itemShape)
        TypeMapLen64 -> decodeMapLen >>= times (itemShape *> itemShape)
        TypeMapLenIndef ->
            decodeMapLenIndef *> untilBreak (itemShape *> itemShape)
        TypeBool -> void decodeBool
        TypeNull -> decodeNull
        _ -> fail ("a CBOR item the format does not use: " <> show kind)
  where
    times body n = replicateM_ n body
    chunks chunk = untilBreak (void chunk)
    untilBreak body = do
        done <- decodeBreakOr
        unless done (body *> untilBreak body)

-- | The deterministic encoding of an object.
encode :: Codec a -> a -> ByteString
encode codec = LBS.toStrict . toLazyByteString . encodeTerm . codecToTerm codec

failWith :: Text -> Either DecodeError a
failWith = Left . DecodeError

inContext :: Text -> Either DecodeError a -> Either DecodeError a
inContext context =
    first (\(DecodeError why) -> DecodeError (context <> ": " <> why))

-- ---------------------------------------------------------------------
-- Building blocks

imap :: (a -> b) -> (b -> a) -> Codec a -> Codec b
imap to from (Codec enc dec) = Codec (enc . from) (fmap to . dec)

newtypeC :: (Coercible a b) => Codec a -> Codec b
newtypeC = imap coerce coerce

-- | Check a decoded value; the encoder is not checked.
validated :: (a -> Either Text a) -> Codec a -> Codec a
validated check (Codec enc dec) =
    Codec enc (dec >=> either failWith pure . check)

asInteger :: Term -> Either DecodeError Integer
asInteger = \case
    TInt n -> Right (toInteger n)
    TInteger n -> Right n
    _ -> failWith "not an integer"

integerWithin :: Integer -> Integer -> Codec Integer
integerWithin low high =
    Codec TInteger $ \term -> do
        n <- asInteger term
        unless (low <= n && n <= high) $
            failWith
                ( "integer "
                    <> T.pack (show n)
                    <> " outside "
                    <> T.pack (show low)
                    <> ".."
                    <> T.pack (show high)
                )
        pure n

-- | An unsigned integer of a bounded type.
unsigned :: forall a. (Integral a, Bounded a) => Codec a
unsigned =
    imap
        fromInteger
        toInteger
        (integerWithin 0 (toInteger (maxBound :: a)))

word64C :: Codec Word64
word64C = unsigned

word32C :: Codec Word32
word32C = unsigned

word16C :: Codec Word16
word16C = unsigned

-- | An unsigned integer up to a bound.
upTo :: Integer -> Codec Word64
upTo high = imap fromInteger toInteger (integerWithin 0 high)

int64C :: Codec Int64
int64C =
    imap
        fromInteger
        toInteger
        ( integerWithin
            (toInteger (minBound :: Int64))
            (toInteger (maxBound :: Int64))
        )

bytesC :: Codec ByteString
bytesC = Codec TBytes $ \case
    TBytes b -> Right b
    TBytesI b -> Right (LBS.toStrict b)
    _ -> failWith "not a byte string"

sizedBytes :: Int -> Codec ByteString
sizedBytes size = validated check bytesC
  where
    check b
        | BS.length b == size = Right b
        | otherwise =
            Left
                ( "byte string of "
                    <> T.pack (show (BS.length b))
                    <> " bytes, expected "
                    <> T.pack (show size)
                )

atMostBytes :: Int -> Codec ByteString
atMostBytes size = validated check bytesC
  where
    check b
        | BS.length b <= size = Right b
        | otherwise =
            Left
                ( "byte string of "
                    <> T.pack (show (BS.length b))
                    <> " bytes, at most "
                    <> T.pack (show size)
                    <> " expected"
                )

textC :: Codec Text
textC = Codec TString $ \case
    TString t -> Right t
    TStringI t -> Right (TL.toStrict t)
    _ -> failWith "not a text string"

boolC :: Codec Bool
boolC = Codec TBool $ \case
    TBool b -> Right b
    _ -> failWith "not a boolean"

nullable :: Codec a -> Codec (Maybe a)
nullable (Codec enc dec) =
    Codec (maybe TNull enc) $ \case
        TNull -> Right Nothing
        term -> Just <$> dec term

-- | A text string among the names of an enumeration.
enumC :: (Bounded a, Enum a) => (a -> Text) -> Codec a
enumC name = Codec (TString . name) $ \term -> do
    given <- codecFromTerm textC term
    case [x | x <- [minBound .. maxBound], name x == given] of
        (x : _) -> Right x
        [] -> failWith ("unknown name " <> given)

items :: Term -> Either DecodeError [Term]
items = \case
    TList xs -> Right xs
    TListI xs -> Right xs
    _ -> failWith "not an array"

listC :: Codec a -> Codec [a]
listC (Codec enc dec) =
    Codec (TList . map enc) $ \term -> do
        xs <- items term
        zipWithM
            (\i x -> inContext (T.pack (show i)) (dec x))
            [0 :: Int ..]
            xs

nonEmptyC :: Codec a -> Codec (NonEmpty a)
nonEmptyC element =
    Codec (codecToTerm (listC element) . NE.toList) $ \term -> do
        xs <- codecFromTerm (listC element) term
        case xs of
            [] -> failWith "empty array"
            (x : rest) -> Right (x :| rest)

-- | A tagged array: its tag and the elements after it.
tagged :: Term -> Either DecodeError (Text, [Term])
tagged term = do
    xs <- items term
    case xs of
        (tag : rest) -> do
            name <- codecFromTerm textC tag
            Right (name, rest)
        [] -> failWith "empty array"

-- ---------------------------------------------------------------------
-- Records: closed maps with text keys

-- | The pairs of a map, keyed by text; a repeated key fails.
asRecord :: Term -> Either DecodeError (Map Text Term)
asRecord term = do
    pairs <- case term of
        TMap kvs -> Right kvs
        TMapI kvs -> Right kvs
        _ -> failWith "not a map"
    foldl step (Right Map.empty) pairs
  where
    step acc (k, v) = do
        m <- acc
        key <- inContext "map key" (codecFromTerm textC k)
        when (Map.member key m) $ failWith ("key " <> key <> " given twice")
        Right (Map.insert key v m)

-- | A map in canonical order: shorter keys first, then bytewise.
mapTerm :: [(Text, Term)] -> Term
mapTerm fields =
    TMap [(TString k, v) | (k, v) <- sortOn order fields]
  where
    order (k, _) = let e = TE.encodeUtf8 k in (BS.length e, e)

newtype Fields a
    = Fields (Map Text Term -> Either DecodeError (a, Map Text Term))

instance Functor Fields where
    fmap f (Fields g) = Fields (fmap (first f) . g)

instance Applicative Fields where
    pure a = Fields (\m -> Right (a, m))
    Fields f <*> Fields g = Fields $ \m -> do
        (h, m') <- f m
        (a, m'') <- g m'
        Right (h a, m'')

{- | The fields of a record of type @i@, read as an @a@. Applicative, so a
record codec is written once for both directions.
-}
data RecordCodec i a
    = RecordCodec (i -> [(Text, Term)]) (Fields a)

instance Functor (RecordCodec i) where
    fmap f (RecordCodec w r) = RecordCodec w (fmap f r)

instance Applicative (RecordCodec i) where
    pure a = RecordCodec (const []) (pure a)
    RecordCodec w r <*> RecordCodec w' r' =
        RecordCodec (\i -> w i <> w' i) (r <*> r')

-- | A key that must be present.
required :: Text -> (i -> a) -> Codec a -> RecordCodec i a
required key get codec =
    RecordCodec (\i -> [(key, codecToTerm codec (get i))]) $
        Fields $ \m -> case Map.lookup key m of
            Nothing -> failWith ("missing key " <> key)
            Just term -> do
                a <- inContext key (codecFromTerm codec term)
                Right (a, Map.delete key m)

-- | A key that may be absent; present, it holds the codec's value.
optional
    :: Text -> (i -> Maybe a) -> Codec a -> RecordCodec i (Maybe a)
optional key get codec =
    RecordCodec
        (\i -> [(key, codecToTerm codec a) | Just a <- [get i]])
        $ Fields
        $ \m -> case Map.lookup key m of
            Nothing -> Right (Nothing, m)
            Just term -> do
                a <- inContext key (codecFromTerm codec term)
                Right (Just a, Map.delete key m)

-- | A key that always holds one given value.
fixed :: (Eq a) => Text -> Codec a -> a -> RecordCodec i ()
fixed key codec value =
    void (required key (const value) (validated check codec))
  where
    check a
        | a == value = Right a
        | otherwise = Left ("not the value this rule names for " <> key)

-- | The fields of a part of the record's value.
focus :: (j -> i) -> RecordCodec i a -> RecordCodec j a
focus f (RecordCodec w r) = RecordCodec (w . f) r

record :: RecordCodec a a -> Codec a
record (RecordCodec write (Fields reader)) =
    Codec (mapTerm . write) $ \term -> do
        fields <- asRecord term
        (a, rest) <- reader fields
        unless (Map.null rest) $
            failWith ("unknown key " <> T.intercalate ", " (Map.keys rest))
        Right a

-- | A rule that is one of several maps told apart by a text key.
union
    :: Text
    -> (a -> Term)
    -> [(Text, Term -> Either DecodeError a)]
    -> Codec a
union key enc table =
    Codec enc $ \term -> do
        fields <- asRecord term
        case Map.lookup key fields of
            Nothing -> failWith ("missing key " <> key)
            Just tagTerm -> do
                tag <- inContext key (codecFromTerm textC tagTerm)
                case lookup tag table of
                    Nothing -> failWith ("unknown " <> key <> " " <> tag)
                    Just handler -> handler term

-- ---------------------------------------------------------------------
-- Shared values

networkC :: Codec Network
networkC = newtypeC word64C

blockHashC :: Codec BlockHash
blockHashC = newtypeC (sizedBytes 32)

txIdC :: Codec TxId
txIdC = newtypeC (sizedBytes 32)

policyIdC :: Codec PolicyId
policyIdC = newtypeC (sizedBytes 28)

scriptHashC :: Codec ScriptHash
scriptHashC = newtypeC (sizedBytes 28)

assetNameC :: Codec AssetName
assetNameC = newtypeC (atMostBytes 32)

addressC :: Codec Address
addressC = newtypeC bytesC

outputC :: Codec Output
outputC = newtypeC bytesC

proofC :: Codec Proof
proofC = newtypeC bytesC

assetC :: Codec Asset
assetC =
    record $
        Asset
            <$> required "policy" assetPolicy policyIdC
            <*> required "name" assetName assetNameC

chainPointC :: Codec ChainPoint
chainPointC =
    record $
        ChainPoint
            <$> required "slot" pointSlot word64C
            <*> required "block-hash" pointBlockHash blockHashC

txInputC :: Codec TxInput
txInputC =
    record $
        TxInput
            <$> required "tx-id" inputTxId txIdC
            <*> required "index" inputIndex word64C

outputEntryC :: Codec OutputEntry
outputEntryC =
    record $
        OutputEntry
            <$> required "input" entryInput txInputC
            <*> required "output" entryOutput outputC

materialFields :: RecordCodec TxMaterial TxMaterial
materialFields =
    TxMaterial
        <$> required "body" txBody (newtypeC bytesC)
        <*> required "witnesses" txWitnesses (newtypeC bytesC)
        <*> optional "auxiliary" txAuxiliary (newtypeC bytesC)
        <*> required "valid" txValid boolC

txMaterialC :: Codec TxMaterial
txMaterialC = record materialFields

historicalTxC :: Codec HistoricalTx
historicalTxC =
    record $
        HistoricalTx
            <$> focus historicalMaterial materialFields
            <*> required "spent" historicalSpent (listC outputEntryC)
            <*> required "references" historicalReferences (listC outputEntryC)

-- ---------------------------------------------------------------------
-- Profile and point selector

evidenceKindName :: EvidenceKind -> Text
evidenceKindName = \case
    AddressMembership -> "address-membership"
    AddressCompleteness -> "address-completeness"
    AssetMembership -> "asset-membership"
    AssetCompleteness -> "asset-completeness"
    ProtocolParametersKind -> "protocol-parameters"
    EraHistoryKind -> "era-history"

treeKindName :: TreeEvidenceKind -> Text
treeKindName = \case
    TreeAddressMembership -> "address-membership"
    TreeAddressCompleteness -> "address-completeness"
    TreeAssetMembership -> "asset-membership"
    TreeAssetCompleteness -> "asset-completeness"

profileC :: Codec CapabilityProfile
profileC =
    validated check . record $
        fixed "version" word64C 2
            *> ( CapabilityProfile
                    <$> required "binds-points" profileBindsPoints boolC
                    <*> required
                        "evidence"
                        profileEvidence
                        (listC (enumC evidenceKindName))
                    <*> required "walks-lineage" profileWalksLineage boolC
               )
  where
    check profile
        | not (profileBindsPoints profile)
            && not (null (profileEvidence profile)) =
            Left "a profile that binds no points lists an evidence kind"
        | length (nub (profileEvidence profile))
            /= length (profileEvidence profile) =
            Left "an evidence kind is listed twice in a profile"
        | otherwise = Right profile

readAtC :: Codec ReadAt
readAtC = Codec enc dec
  where
    enc = \case
        AtPoint point -> TList [TString "point", codecToTerm chainPointC point]
        AtTip -> TList [TString "tip"]
    dec term = do
        (tag, rest) <- tagged term
        case (tag, rest) of
            ("point", [point]) -> AtPoint <$> codecFromTerm chainPointC point
            ("tip", []) -> Right AtTip
            _ -> failWith ("not a read point: " <> tag)

-- ---------------------------------------------------------------------
-- Evidence

treeEvidenceC :: Codec TreeEvidence
treeEvidenceC =
    record $
        TreeEvidence
            <$> required "kind" treeKind (enumC treeKindName)
            <*> required "partner-root" treePartnerRoot (sizedBytes 32)
            <*> required "proof" treeProof proofC

protocolParametersEvidenceC :: Codec ProtocolParametersEvidence
protocolParametersEvidenceC =
    record $
        fixed "kind" textC "protocol-parameters"
            *> ( ProtocolParametersEvidence
                    <$> required
                        "proof"
                        (\(ProtocolParametersEvidence p) -> p)
                        proofC
               )

eraHistoryEvidenceC :: Codec EraHistoryEvidence
eraHistoryEvidenceC =
    record $
        fixed "kind" textC "era-history"
            *> ( EraHistoryEvidence
                    <$> required "proof" (\(EraHistoryEvidence p) -> p) proofC
               )

-- ---------------------------------------------------------------------
-- Requests

outputQueryC :: Codec OutputQuery
outputQueryC = Codec enc dec
  where
    queries = nonEmptyC outputQueryC
    enc = \case
        QueryAddress a -> TList [TString "address", codecToTerm addressC a]
        QueryAsset a -> TList [TString "asset", codecToTerm assetC a]
        QueryPolicy p -> TList [TString "policy", codecToTerm policyIdC p]
        QueryInput i -> TList [TString "input", codecToTerm txInputC i]
        QueryReferenceScript s ->
            TList [TString "reference-script", codecToTerm scriptHashC s]
        QueryAnyOf qs -> TList [TString "any-of", codecToTerm queries qs]
        QueryAllOf qs -> TList [TString "all-of", codecToTerm queries qs]
    dec term = do
        (tag, rest) <- tagged term
        case (tag, rest) of
            ("address", [a]) -> QueryAddress <$> codecFromTerm addressC a
            ("asset", [a]) -> QueryAsset <$> codecFromTerm assetC a
            ("policy", [p]) -> QueryPolicy <$> codecFromTerm policyIdC p
            ("input", [i]) -> QueryInput <$> codecFromTerm txInputC i
            ("reference-script", [s]) ->
                QueryReferenceScript <$> codecFromTerm scriptHashC s
            ("any-of", [qs]) -> QueryAnyOf <$> codecFromTerm queries qs
            ("all-of", [qs]) -> QueryAllOf <$> codecFromTerm queries qs
            _ -> failWith ("not an output query: " <> tag)

-- | the codec of the request of the outputs operation
outputsRequestCodec :: Codec OutputsRequest
outputsRequestCodec =
    record $
        fixed "operation" textC "outputs"
            *> ( OutputsRequest
                    <$> required "network" outputsNetwork networkC
                    <*> required "at" outputsAt readAtC
                    <*> required "query" outputsQuery outputQueryC
               )

-- | the codec of the request of the protocolParameters operation
protocolParametersRequestCodec :: Codec ProtocolParametersRequest
protocolParametersRequestCodec =
    record $
        fixed "operation" textC "protocol-parameters"
            *> ( ProtocolParametersRequest
                    <$> required "network" protocolParametersNetwork networkC
                    <*> required "at" protocolParametersAt readAtC
               )

-- | the codec of the request of the tip operation
tipRequestCodec :: Codec TipRequest
tipRequestCodec =
    record $
        fixed "operation" textC "tip"
            *> (TipRequest <$> required "network" tipRequestNetwork networkC)

-- | the codec of the request of the networkTime operation
networkTimeRequestCodec :: Codec NetworkTimeRequest
networkTimeRequestCodec =
    record $
        fixed "operation" textC "network-time"
            *> ( NetworkTimeRequest
                    <$> required "network" networkTimeNetwork networkC
                    <*> required "at" networkTimeAt readAtC
               )

-- | the codec of the request of the servedNetwork operation
servedNetworkRequestCodec :: Codec ServedNetworkRequest
servedNetworkRequestCodec =
    record $
        fixed "operation" textC "served-network"
            *> ( ServedNetworkRequest
                    <$> required "network" servedNetworkNetwork networkC
               )

-- | the codec of the request of the scriptRegistered operation
scriptRegisteredRequestCodec :: Codec ScriptRegisteredRequest
scriptRegisteredRequestCodec =
    record $
        fixed "operation" textC "script-registered"
            *> ( ScriptRegisteredRequest
                    <$> required "network" scriptRegisteredNetwork networkC
                    <*> required "at" scriptRegisteredAt readAtC
                    <*> required "script" scriptRegisteredScript scriptHashC
               )

-- | the codec of the request of the mintRecord operation
mintRecordRequestCodec :: Codec MintRecordRequest
mintRecordRequestCodec =
    record $
        fixed "operation" textC "mint-record"
            *> ( MintRecordRequest
                    <$> required "network" mintRecordNetwork networkC
                    <*> required "at" mintRecordAt readAtC
                    <*> required "asset" mintRecordAsset assetC
               )

-- | the codec of the request of the history operation
historyRequestCodec :: Codec HistoryRequest
historyRequestCodec =
    record $
        fixed "operation" textC "history"
            *> ( HistoryRequest
                    <$> required "network" historyNetwork networkC
                    <*> required "at" historyAt readAtC
                    <*> required "asset" historyAsset assetC
                    <*> optional "from-height" historyFromHeight word64C
                    <*> optional "through-height" historyThroughHeight word64C
               )

-- | the codec of the request of the inclusion operation
inclusionRequestCodec :: Codec InclusionRequest
inclusionRequestCodec =
    record $
        fixed "operation" textC "inclusion"
            *> ( InclusionRequest
                    <$> required "network" inclusionNetwork networkC
                    <*> required "at" inclusionAt readAtC
                    <*> required "tx-ids" inclusionTxIds (nonEmptyC txIdC)
               )

-- | the codec of the request of the transactions operation
transactionsRequestCodec :: Codec TransactionsRequest
transactionsRequestCodec =
    record $
        fixed "operation" textC "transactions"
            *> ( TransactionsRequest
                    <$> required "network" transactionsNetwork networkC
                    <*> required "tx-ids" transactionsTxIds (nonEmptyC txIdC)
               )

-- | the codec of the request of the lineage operation
lineageRequestCodec :: Codec LineageRequest
lineageRequestCodec =
    record $
        fixed "operation" textC "lineage"
            *> ( LineageRequest
                    <$> required "network" lineageNetwork networkC
                    <*> required "from" lineageFrom txInputC
                    <*> required "frontier" lineageFrontier (listC txIdC)
               )

-- | the codec of the request of the profile operation
profileRequestCodec :: Codec ProfileRequest
profileRequestCodec =
    record $
        fixed "operation" textC "profile"
            *> ( ProfileRequest
                    <$> required "network" profileRequestNetwork networkC
               )

-- | the codec of the request of the points operation
pointsRequestCodec :: Codec PointsRequest
pointsRequestCodec =
    record $
        fixed "operation" textC "points"
            *> ( PointsRequest
                    <$> required "network" pointsRequestNetwork networkC
               )

-- | The input of any operation.
requestCodec :: Codec Request
requestCodec = union "operation" enc table
  where
    enc = \case
        RequestOutputs x -> codecToTerm outputsRequestCodec x
        RequestProtocolParameters x ->
            codecToTerm protocolParametersRequestCodec x
        RequestTip x -> codecToTerm tipRequestCodec x
        RequestNetworkTime x -> codecToTerm networkTimeRequestCodec x
        RequestServedNetwork x -> codecToTerm servedNetworkRequestCodec x
        RequestScriptRegistered x ->
            codecToTerm scriptRegisteredRequestCodec x
        RequestMintRecord x -> codecToTerm mintRecordRequestCodec x
        RequestHistory x -> codecToTerm historyRequestCodec x
        RequestInclusion x -> codecToTerm inclusionRequestCodec x
        RequestTransactions x -> codecToTerm transactionsRequestCodec x
        RequestLineage x -> codecToTerm lineageRequestCodec x
        RequestProfile x -> codecToTerm profileRequestCodec x
        RequestPoints x -> codecToTerm pointsRequestCodec x
    table =
        [ ("outputs", alternativeOf RequestOutputs outputsRequestCodec)
        ,
            ( "protocol-parameters"
            , alternativeOf
                RequestProtocolParameters
                protocolParametersRequestCodec
            )
        , ("tip", alternativeOf RequestTip tipRequestCodec)
        ,
            ( "network-time"
            , alternativeOf RequestNetworkTime networkTimeRequestCodec
            )
        ,
            ( "served-network"
            , alternativeOf RequestServedNetwork servedNetworkRequestCodec
            )
        ,
            ( "script-registered"
            , alternativeOf RequestScriptRegistered scriptRegisteredRequestCodec
            )
        ,
            ( "mint-record"
            , alternativeOf RequestMintRecord mintRecordRequestCodec
            )
        , ("history", alternativeOf RequestHistory historyRequestCodec)
        , ("inclusion", alternativeOf RequestInclusion inclusionRequestCodec)
        ,
            ( "transactions"
            , alternativeOf RequestTransactions transactionsRequestCodec
            )
        , ("lineage", alternativeOf RequestLineage lineageRequestCodec)
        , ("profile", alternativeOf RequestProfile profileRequestCodec)
        , ("points", alternativeOf RequestPoints pointsRequestCodec)
        ]

alternativeOf
    :: (a -> b) -> Codec a -> Term -> Either DecodeError b
alternativeOf wrap codec = fmap wrap . codecFromTerm codec

-- ---------------------------------------------------------------------
-- Answers

{- | An answer: the operation, the network and the point it was read at, the
value and a witness.
-}
answerRecord
    :: Text
    -> Codec v
    -> RecordCodec w w
    -> Codec (OperationAnswer v w)
answerRecord operation valueCodec witnessFields =
    record $
        fixed "operation" textC operation
            *> ( OperationAnswer
                    <$> required "network" answerNetwork networkC
                    <*> required "at" answerAt readAtC
                    <*> required "value" answerValue valueCodec
                    <*> focus answerWitness witnessFields
               )

-- | An answer that admits a witness of the given kind of evidence.
witnessed
    :: Codec e
    -> RecordCodec (Maybe (NonEmpty e)) (Maybe (NonEmpty e))
witnessed evidence = optional "witness" id (nonEmptyC evidence)

{- | A witness appears only on an answer whose point is named: an answer at
the tip carries none.
-}
noWitnessAtTip
    :: OperationAnswer v (Maybe (NonEmpty e))
    -> Either Text (OperationAnswer v (Maybe (NonEmpty e)))
noWitnessAtTip answer = case (answerAt answer, answerWitness answer) of
    (AtTip, Just _) -> Left "a witness on an answer at the tip"
    _ -> Right answer

-- | An answer that admits no witness: the key is an unknown key.
unwitnessed :: RecordCodec () ()
unwitnessed = pure ()

-- | the codec of the answer of the outputs operation
outputsAnswerCodec :: Codec OutputsAnswer
outputsAnswerCodec =
    validated noWitnessAtTip $
        answerRecord "outputs" (listC outputEntryC) (witnessed treeEvidenceC)

-- | the codec of the answer of the protocolParameters operation
protocolParametersAnswerCodec :: Codec ProtocolParametersAnswer
protocolParametersAnswerCodec =
    validated noWitnessAtTip $
        answerRecord
            "protocol-parameters"
            protocolParametersC
            (witnessed protocolParametersEvidenceC)

tipValueC :: Codec TipValue
tipValueC =
    record $
        TipValue
            <$> required "slot" tipSlot word64C
            <*> required "block-hash" tipBlockHash blockHashC
            <*> required "height" tipHeight word64C
            <*> required "block-time" tipBlockTime word64C

-- | the codec of the answer of the tip operation
tipAnswerCodec :: Codec TipAnswer
tipAnswerCodec = answerRecord "tip" tipValueC unwitnessed

eraBoundC :: Codec EraBound
eraBoundC =
    record $
        EraBound
            <$> required "time" boundTime word64C
            <*> required "slot" boundSlot word64C
            <*> required "epoch" boundEpoch word64C

eraSummaryC :: Codec EraSummary
eraSummaryC =
    record $
        EraSummary
            <$> required "start" eraStart eraBoundC
            <*> required "end" eraEnd (nullable eraBoundC)
            <*> required "epoch-size" eraEpochSize word64C
            <*> required "slot-length" eraSlotLength word64C
            <*> required "safe-zone" eraSafeZone word64C

networkTimeC :: Codec NetworkTime
networkTimeC =
    record $
        NetworkTime
            <$> required "system-start" systemStart word64C
            <*> required "eras" systemEras (nonEmptyC eraSummaryC)

-- | the codec of the answer of the networkTime operation
networkTimeAnswerCodec :: Codec NetworkTimeAnswer
networkTimeAnswerCodec =
    validated noWitnessAtTip $
        answerRecord
            "network-time"
            networkTimeC
            (witnessed eraHistoryEvidenceC)

-- | the codec of the answer of the servedNetwork operation
servedNetworkAnswerCodec :: Codec ServedNetworkAnswer
servedNetworkAnswerCodec = answerRecord "served-network" networkC unwitnessed

-- | the codec of the answer of the scriptRegistered operation
scriptRegisteredAnswerCodec :: Codec ScriptRegisteredAnswer
scriptRegisteredAnswerCodec =
    answerRecord "script-registered" boolC unwitnessed

mintRecordC :: Codec MintRecord
mintRecordC =
    record $
        MintRecord
            <$> required "mint-tx" mintTx txIdC
            <*> required "spent" mintSpent (listC txInputC)
            <*> required "supply" mintSupply word64C

-- | the codec of the answer of the mintRecord operation
mintRecordAnswerCodec :: Codec MintRecordAnswer
mintRecordAnswerCodec =
    answerRecord "mint-record" (nullable mintRecordC) unwitnessed

historyBlockC :: Codec HistoryBlock
historyBlockC =
    record $
        HistoryBlock
            <$> required "height" blockHeight word64C
            <*> required "point" blockPoint chainPointC
            <*> required
                "transactions"
                blockTransactions
                (nonEmptyC historicalTxC)

-- | the codec of the answer of the history operation
historyAnswerCodec :: Codec HistoryAnswer
historyAnswerCodec =
    answerRecord "history" (listC historyBlockC) unwitnessed

inclusionResultC :: Codec InclusionResult
inclusionResultC = Codec enc dec
  where
    enc = \case
        Included point confirmations ->
            TList
                [ TString "included"
                , codecToTerm chainPointC point
                , codecToTerm word64C confirmations
                ]
        NotFound -> TList [TString "not-found"]
    dec term = do
        (tag, rest) <- tagged term
        case (tag, rest) of
            ("included", [point, confirmations]) ->
                Included
                    <$> codecFromTerm chainPointC point
                    <*> codecFromTerm word64C confirmations
            ("not-found", []) -> Right NotFound
            _ -> failWith ("not an inclusion result: " <> tag)

-- | the codec of the answer of the inclusion operation
inclusionAnswerCodec :: Codec InclusionAnswer
inclusionAnswerCodec =
    answerRecord "inclusion" (nonEmptyC inclusionResultC) unwitnessed

transactionResultC :: Codec TransactionResult
transactionResultC = Codec enc dec
  where
    enc = \case
        TransactionFound material ->
            TList [TString "found", codecToTerm txMaterialC material]
        TransactionNotFound -> TList [TString "not-found"]
    dec term = do
        (tag, rest) <- tagged term
        case (tag, rest) of
            ("found", [material]) ->
                TransactionFound <$> codecFromTerm txMaterialC material
            ("not-found", []) -> Right TransactionNotFound
            _ -> failWith ("not a transaction result: " <> tag)

-- | the codec of the answer of the transactions operation
transactionsAnswerCodec :: Codec TransactionsAnswer
transactionsAnswerCodec =
    answerRecord "transactions" (nonEmptyC transactionResultC) unwitnessed

lineageResultC :: Codec LineageResult
lineageResultC = Codec enc dec
  where
    enc = \case
        LineageWalk walk ->
            TList [TString "walk", codecToTerm (listC txMaterialC) walk]
        LineageNotFound -> TList [TString "not-found"]
    dec term = do
        (tag, rest) <- tagged term
        case (tag, rest) of
            ("walk", [walk]) ->
                LineageWalk <$> codecFromTerm (listC txMaterialC) walk
            ("not-found", []) -> Right LineageNotFound
            _ -> failWith ("not a lineage result: " <> tag)

-- | the codec of the answer of the lineage operation
lineageAnswerCodec :: Codec LineageAnswer
lineageAnswerCodec =
    answerRecord "lineage" lineageResultC unwitnessed

-- | the codec of the answer of the profile operation
profileAnswerCodec :: Codec ProfileAnswer
profileAnswerCodec = answerRecord "profile" profileC unwitnessed

nextMoveC :: Codec NextMove
nextMoveC =
    record $
        NextMove
            <$> required "blocks" nextMoveBlocks word64C
            <*> required "seconds" nextMoveSeconds word64C

heldPointC :: Codec HeldPoint
heldPointC =
    record $
        HeldPoint
            <$> required "point" heldPoint chainPointC
            <*> required "since-moved" heldSinceMoved word64C
            <*> required "next-move" heldNextMove nextMoveC

-- | the codec of the answer of the points operation
pointsAnswerCodec :: Codec PointsAnswer
pointsAnswerCodec =
    answerRecord "points" (listC heldPointC) unwitnessed

-- | The answer of any operation.
answerCodec :: Codec Answer
answerCodec = union "operation" enc table
  where
    enc = \case
        AnswerOutputs x -> codecToTerm outputsAnswerCodec x
        AnswerProtocolParameters x ->
            codecToTerm protocolParametersAnswerCodec x
        AnswerTip x -> codecToTerm tipAnswerCodec x
        AnswerNetworkTime x -> codecToTerm networkTimeAnswerCodec x
        AnswerServedNetwork x -> codecToTerm servedNetworkAnswerCodec x
        AnswerScriptRegistered x -> codecToTerm scriptRegisteredAnswerCodec x
        AnswerMintRecord x -> codecToTerm mintRecordAnswerCodec x
        AnswerHistory x -> codecToTerm historyAnswerCodec x
        AnswerInclusion x -> codecToTerm inclusionAnswerCodec x
        AnswerTransactions x -> codecToTerm transactionsAnswerCodec x
        AnswerLineage x -> codecToTerm lineageAnswerCodec x
        AnswerProfile x -> codecToTerm profileAnswerCodec x
        AnswerPoints x -> codecToTerm pointsAnswerCodec x
    table =
        [ ("outputs", alternativeOf AnswerOutputs outputsAnswerCodec)
        ,
            ( "protocol-parameters"
            , alternativeOf
                AnswerProtocolParameters
                protocolParametersAnswerCodec
            )
        , ("tip", alternativeOf AnswerTip tipAnswerCodec)
        ,
            ( "network-time"
            , alternativeOf AnswerNetworkTime networkTimeAnswerCodec
            )
        ,
            ( "served-network"
            , alternativeOf AnswerServedNetwork servedNetworkAnswerCodec
            )
        ,
            ( "script-registered"
            , alternativeOf AnswerScriptRegistered scriptRegisteredAnswerCodec
            )
        , ("mint-record", alternativeOf AnswerMintRecord mintRecordAnswerCodec)
        , ("history", alternativeOf AnswerHistory historyAnswerCodec)
        , ("inclusion", alternativeOf AnswerInclusion inclusionAnswerCodec)
        ,
            ( "transactions"
            , alternativeOf AnswerTransactions transactionsAnswerCodec
            )
        , ("lineage", alternativeOf AnswerLineage lineageAnswerCodec)
        , ("profile", alternativeOf AnswerProfile profileAnswerCodec)
        , ("points", alternativeOf AnswerPoints pointsAnswerCodec)
        ]

-- ---------------------------------------------------------------------
-- Protocol parameters

-- | A numerator over a denominator from 1 up.
ratioC :: Codec Ratio
ratioC =
    record $
        Ratio
            <$> required "numerator" ratioNumerator word64C
            <*> required "denominator" ratioDenominator denominatorC
  where
    denominatorC =
        imap
            fromInteger
            toInteger
            (integerWithin 1 (toInteger (maxBound :: Word64)))

-- | A ratio whose numerator is not above its denominator.
unitIntervalC :: Codec Ratio
unitIntervalC = validated check ratioC
  where
    check ratio
        | ratioNumerator ratio <= ratioDenominator ratio = Right ratio
        | otherwise = Left "a unit interval above one"

exUnitsC :: Codec ExUnits
exUnitsC =
    record $
        ExUnits
            <$> required "mem" exMem int63C
            <*> required "steps" exSteps int63C
  where
    int63C = upTo (toInteger (maxBound :: Int64))

costModelsC :: Codec CostModels
costModelsC =
    record $
        CostModels
            <$> required "plutus-v1" costPlutusV1 (listC int64C)
            <*> required "plutus-v2" costPlutusV2 (listC int64C)
            <*> required "plutus-v3" costPlutusV3 (listC int64C)

poolThresholdsC :: Codec PoolVotingThresholds
poolThresholdsC =
    record $
        PoolVotingThresholds
            <$> required
                "motion-no-confidence"
                poolMotionNoConfidence
                unitIntervalC
            <*> required "committee-normal" poolCommitteeNormal unitIntervalC
            <*> required
                "committee-no-confidence"
                poolCommitteeNoConfidence
                unitIntervalC
            <*> required
                "hard-fork-initiation"
                poolHardForkInitiation
                unitIntervalC
            <*> required
                "security-relevant-parameter"
                poolSecurityRelevantParameter
                unitIntervalC

drepThresholdsC :: Codec DrepVotingThresholds
drepThresholdsC =
    record $
        DrepVotingThresholds
            <$> required
                "motion-no-confidence"
                drepMotionNoConfidence
                unitIntervalC
            <*> required "committee-normal" drepCommitteeNormal unitIntervalC
            <*> required
                "committee-no-confidence"
                drepCommitteeNoConfidence
                unitIntervalC
            <*> required
                "update-constitution"
                drepUpdateConstitution
                unitIntervalC
            <*> required
                "hard-fork-initiation"
                drepHardForkInitiation
                unitIntervalC
            <*> required "pp-network-group" drepPpNetworkGroup unitIntervalC
            <*> required "pp-economic-group" drepPpEconomicGroup unitIntervalC
            <*> required
                "pp-technical-group"
                drepPpTechnicalGroup
                unitIntervalC
            <*> required
                "pp-governance-group"
                drepPpGovernanceGroup
                unitIntervalC
            <*> required
                "treasury-withdrawal"
                drepTreasuryWithdrawal
                unitIntervalC

executionPricesC :: Codec ExecutionPrices
executionPricesC =
    record $
        ExecutionPrices
            <$> required "mem" priceMem ratioC
            <*> required "steps" priceSteps ratioC

protocolVersionC :: Codec ProtocolVersion
protocolVersionC =
    record $
        ProtocolVersion
            <$> required "major" versionMajor (upTo 12)
            <*> required "minor" versionMinor word32C

protocolParametersC :: Codec ProtocolParameters
protocolParametersC =
    record $
        ProtocolParameters
            <$> required "min-fee-a" ppMinFeeA word64C
            <*> required "min-fee-b" ppMinFeeB word64C
            <*> required "max-block-body-size" ppMaxBlockBodySize word32C
            <*> required "max-tx-size" ppMaxTxSize word32C
            <*> required "max-block-header-size" ppMaxBlockHeaderSize word16C
            <*> required "key-deposit" ppKeyDeposit word64C
            <*> required "pool-deposit" ppPoolDeposit word64C
            <*> required "max-epoch" ppMaxEpoch word32C
            <*> required "n-opt" ppNOpt word16C
            <*> required "pool-pledge-influence" ppPoolPledgeInfluence ratioC
            <*> required "expansion-rate" ppExpansionRate unitIntervalC
            <*> required
                "treasury-growth-rate"
                ppTreasuryGrowthRate
                unitIntervalC
            <*> required "min-pool-cost" ppMinPoolCost word64C
            <*> required "coins-per-utxo-byte" ppCoinsPerUtxoByte word64C
            <*> required "cost-models" ppCostModels costModelsC
            <*> required "execution-prices" ppExecutionPrices executionPricesC
            <*> required "max-tx-ex-units" ppMaxTxExUnits exUnitsC
            <*> required "max-block-ex-units" ppMaxBlockExUnits exUnitsC
            <*> required "max-value-size" ppMaxValueSize word32C
            <*> required
                "collateral-percentage"
                ppCollateralPercentage
                word16C
            <*> required
                "max-collateral-inputs"
                ppMaxCollateralInputs
                word16C
            <*> required
                "pool-voting-thresholds"
                ppPoolVotingThresholds
                poolThresholdsC
            <*> required
                "drep-voting-thresholds"
                ppDrepVotingThresholds
                drepThresholdsC
            <*> required "min-committee-size" ppMinCommitteeSize word16C
            <*> required "committee-term-limit" ppCommitteeTermLimit word32C
            <*> required
                "gov-action-validity-period"
                ppGovActionValidityPeriod
                word32C
            <*> required "gov-action-deposit" ppGovActionDeposit word64C
            <*> required "drep-deposit" ppDrepDeposit word64C
            <*> required
                "drep-inactivity-period"
                ppDrepInactivityPeriod
                word32C
            <*> required
                "min-fee-ref-script-cost-per-byte"
                ppMinFeeRefScriptCostPerByte
                ratioC
            <*> required "protocol-version" ppProtocolVersion protocolVersionC

-- ---------------------------------------------------------------------
-- Refusals

operationNameText :: OperationName -> Text
operationNameText = \case
    OperationOutputs -> "outputs"
    OperationProtocolParameters -> "protocol-parameters"
    OperationTip -> "tip"
    OperationNetworkTime -> "network-time"
    OperationServedNetwork -> "served-network"
    OperationScriptRegistered -> "script-registered"
    OperationMintRecord -> "mint-record"
    OperationHistory -> "history"
    OperationInclusion -> "inclusion"
    OperationTransactions -> "transactions"
    OperationLineage -> "lineage"
    OperationProfile -> "profile"
    OperationPoints -> "points"

-- | the codec of the unavailablePoint refusal
unavailablePointRefusalCodec :: Codec UnavailablePointRefusal
unavailablePointRefusalCodec =
    record $
        fixed "refusal" textC "unavailable-point"
            *> ( UnavailablePointRefusal
                    <$> required "network" unavailableNetwork networkC
                    <*> required "point" unavailablePoint chainPointC
               )

-- | the codec of the wrongNetwork refusal
wrongNetworkRefusalCodec :: Codec WrongNetworkRefusal
wrongNetworkRefusalCodec =
    record $
        fixed "refusal" textC "wrong-network"
            *> ( WrongNetworkRefusal
                    <$> required "asked" wrongAsked networkC
                    <*> required "served" wrongServed networkC
               )

-- | the codec of the notCovered refusal
notCoveredRefusalCodec :: Codec NotCoveredRefusal
notCoveredRefusalCodec =
    record $
        fixed "refusal" textC "not-covered"
            *> ( NotCoveredRefusal
                    <$> required
                        "operation"
                        notCoveredOperation
                        (enumC operationNameText)
               )

-- | the codec of the unavailable refusal
unavailableRefusalCodec :: Codec UnavailableRefusal
unavailableRefusalCodec =
    record $
        fixed "refusal" textC "unavailable"
            *> ( UnavailableRefusal
                    <$> required "reason" unavailableReason textC
               )

-- | The four provider refusals.
refusalCodec :: Codec Refusal
refusalCodec = union "refusal" enc table
  where
    enc = \case
        RefuseUnavailablePoint x ->
            codecToTerm unavailablePointRefusalCodec x
        RefuseWrongNetwork x -> codecToTerm wrongNetworkRefusalCodec x
        RefuseNotCovered x -> codecToTerm notCoveredRefusalCodec x
        RefuseUnavailable x -> codecToTerm unavailableRefusalCodec x
    table =
        [
            ( "unavailable-point"
            , alternativeOf RefuseUnavailablePoint unavailablePointRefusalCodec
            )
        ,
            ( "wrong-network"
            , alternativeOf RefuseWrongNetwork wrongNetworkRefusalCodec
            )
        ,
            ( "not-covered"
            , alternativeOf RefuseNotCovered notCoveredRefusalCodec
            )
        ,
            ( "unavailable"
            , alternativeOf RefuseUnavailable unavailableRefusalCodec
            )
        ]

-- ---------------------------------------------------------------------
-- Objects by rule name

-- | A decoded object of any rule.
data AnyObject
    = -- | A decoded object with the codec that decoded it.
      forall a.
        AnyObject (Codec a) (Received a)

type RuleDecoder = ByteString -> Either DecodeError AnyObject

rule :: Codec a -> RuleDecoder
rule codec = fmap (AnyObject codec) . decode codec

rules :: Map Text RuleDecoder
rules =
    Map.fromList
        [ ("request", rule requestCodec)
        , ("answer", rule answerCodec)
        , ("refusal", rule refusalCodec)
        , ("outputs-request", rule outputsRequestCodec)
        , ("protocol-parameters-request", rule protocolParametersRequestCodec)
        , ("tip-request", rule tipRequestCodec)
        , ("network-time-request", rule networkTimeRequestCodec)
        , ("served-network-request", rule servedNetworkRequestCodec)
        , ("script-registered-request", rule scriptRegisteredRequestCodec)
        , ("mint-record-request", rule mintRecordRequestCodec)
        , ("history-request", rule historyRequestCodec)
        , ("inclusion-request", rule inclusionRequestCodec)
        , ("transactions-request", rule transactionsRequestCodec)
        , ("lineage-request", rule lineageRequestCodec)
        , ("profile-request", rule profileRequestCodec)
        , ("points-request", rule pointsRequestCodec)
        , ("outputs-answer", rule outputsAnswerCodec)
        , ("protocol-parameters-answer", rule protocolParametersAnswerCodec)
        , ("tip-answer", rule tipAnswerCodec)
        , ("network-time-answer", rule networkTimeAnswerCodec)
        , ("served-network-answer", rule servedNetworkAnswerCodec)
        , ("script-registered-answer", rule scriptRegisteredAnswerCodec)
        , ("mint-record-answer", rule mintRecordAnswerCodec)
        , ("history-answer", rule historyAnswerCodec)
        , ("inclusion-answer", rule inclusionAnswerCodec)
        , ("transactions-answer", rule transactionsAnswerCodec)
        , ("lineage-answer", rule lineageAnswerCodec)
        , ("profile-answer", rule profileAnswerCodec)
        , ("points-answer", rule pointsAnswerCodec)
        , ("unavailable-point-refusal", rule unavailablePointRefusalCodec)
        , ("wrong-network-refusal", rule wrongNetworkRefusalCodec)
        , ("not-covered-refusal", rule notCoveredRefusalCodec)
        , ("unavailable-refusal", rule unavailableRefusalCodec)
        ]

-- | The rules of the format a decoder can be asked for by name.
ruleNames :: [Text]
ruleNames = Map.keys rules

-- | The decoder of a rule by its name in the CDDL.
decodeByRule
    :: Text -> Maybe (ByteString -> Either DecodeError AnyObject)
decodeByRule name = Map.lookup name rules

-- | The deterministic encoding of the object of any rule.
encodeAny :: AnyObject -> ByteString
encodeAny (AnyObject codec received) =
    encode codec (receivedValue received)
