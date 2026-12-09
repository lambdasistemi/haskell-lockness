{- |
Module      : Lockness.Koios.Wire
Description : The Koios requests the backend makes and the rows it reads
Copyright   : (c) lambdasistemi, 2026
License     : Apache-2.0

The request of each Koios call the backend makes, and the decoding of the
rows the answers carry. The rows are read only for what the Lockness
objects need: which transaction and output index to cut out of a
transaction's CBOR, and the values the format carries as values (tip,
network magic, confirmations, the block of a transaction).
-}
module Lockness.Koios.Wire
    ( -- * Requests
      tipRequest
    , cliProtocolParamsRequest
    , genesisRequest
    , addressUtxosRequest
    , assetUtxosRequest
    , policyAssetListRequest
    , referenceScriptUtxosRequest
    , utxoInfoRequest
    , txCborRequest
    , txStatusRequest
    , outputOrder
    , accountInfoRequest
    , assetInfoRequest
    , txInfoRequest
    , assetTxsRequest
    , historyOrder

      -- * Rows
    , UtxoRow (..)
    , decodeUtxoRows
    , decodeAssetNames
    , TipRow (..)
    , decodeTip
    , decodeNetworkMagic
    , CborRow (..)
    , decodeCborRows
    , StatusRow (..)
    , decodeStatusRows
    , AccountRow (..)
    , decodeAccountRows
    , AssetRow (..)
    , decodeAssetRows
    , TxInfoRow (..)
    , decodeTxInfoRows
    , AssetTxRow (..)
    , decodeAssetTxRows
    ) where

import Data.Aeson
    ( Value (..)
    , object
    , withObject
    , (.:)
    , (.:?)
    , (.=)
    )
import Data.Aeson.Types (Parser, parseEither)
import Data.ByteString (ByteString)
import Data.ByteString.Base16 qualified as Base16
import Data.Maybe (fromMaybe)
import Data.Scientific (base10Exponent, isInteger)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Vector qualified as V
import Data.Word (Word64)
import Lockness.Koios.Transport
    ( HttpMethod (..)
    , HttpRequest (..)
    )

get :: Text -> [(Text, Text)] -> HttpRequest
get path query =
    HttpRequest
        { httpMethod = Get
        , httpPath = path
        , httpQuery = query
        , httpBody = Nothing
        }

post :: Text -> Value -> HttpRequest
post path body =
    HttpRequest
        { httpMethod = Post
        , httpPath = path
        , httpQuery = []
        , httpBody = Just body
        }

hex :: ByteString -> Text
hex = TE.decodeUtf8 . Base16.encode

-- | The order of every output listing: by output reference.
outputOrder :: Text
outputOrder = "tx_hash.asc,tx_index.asc"

-- | The chain tip.
tipRequest :: HttpRequest
tipRequest = get "/tip" []

-- | The protocol parameters in force, in the node's own JSON form.
cliProtocolParamsRequest :: HttpRequest
cliProtocolParamsRequest = get "/cli_protocol_params" []

-- | The genesis of the network the service indexes.
genesisRequest :: HttpRequest
genesisRequest = get "/genesis" []

-- | The unspent outputs at an address, given as its bech32 text.
addressUtxosRequest :: Text -> HttpRequest
addressUtxosRequest address =
    post
        "/address_utxos"
        (object ["_addresses" .= [address], "_extended" .= True])

-- | The unspent outputs holding any of the assets.
assetUtxosRequest :: [(ByteString, ByteString)] -> HttpRequest
assetUtxosRequest assets =
    post
        "/asset_utxos"
        ( object
            [ "_asset_list" .= [[hex policy, hex name] | (policy, name) <- assets]
            , "_extended" .= True
            ]
        )

-- | The names of the assets under a policy, in name order.
policyAssetListRequest :: ByteString -> HttpRequest
policyAssetListRequest policy =
    get
        "/policy_asset_list"
        [("_asset_policy", hex policy), ("select", "asset_name")]

-- | The unspent outputs whose reference script has one of the hashes.
referenceScriptUtxosRequest :: [ByteString] -> HttpRequest
referenceScriptUtxosRequest hashes =
    post
        "/reference_script_utxos"
        (object ["_script_hashes" .= map hex hashes])

-- | Whether each named output is spent.
utxoInfoRequest :: [(ByteString, Word64)] -> HttpRequest
utxoInfoRequest references =
    post
        "/utxo_info"
        ( object
            [ "_utxo_refs"
                .= [hex txid <> "#" <> T.pack (show index) | (txid, index) <- references]
            , "_extended" .= False
            ]
        )

-- | The raw transactions.
txCborRequest :: [ByteString] -> HttpRequest
txCborRequest ids =
    post "/tx_cbor" (object ["_tx_hashes" .= map hex ids])

-- | Confirmations of transactions.
txStatusRequest :: [ByteString] -> HttpRequest
txStatusRequest ids =
    post "/tx_status" (object ["_tx_hashes" .= map hex ids])

-- | The account of a stake address, given as its bech32 text.
accountInfoRequest :: Text -> HttpRequest
accountInfoRequest address =
    post "/account_info" (object ["_stake_addresses" .= [address]])

-- | The latest minting transaction and the supply of an asset.
assetInfoRequest :: ByteString -> ByteString -> HttpRequest
assetInfoRequest policy name =
    post
        "/asset_info"
        (object ["_asset_list" .= [[hex policy, hex name]]])

-- | Every transaction that included the asset, with the height of its block.
assetTxsRequest :: ByteString -> ByteString -> HttpRequest
assetTxsRequest policy name =
    get
        "/asset_txs"
        [ ("_asset_policy", hex policy)
        , ("_asset_name", hex name)
        , ("_history", "true")
        ]

-- | The order of the listing of an asset: by block height, then transaction.
historyOrder :: Text
historyOrder = "block_height.asc,tx_hash.asc"

-- | The transactions with their inputs and outputs resolved as JSON.
txInfoRequest :: [ByteString] -> HttpRequest
txInfoRequest ids =
    post
        "/tx_info"
        ( object
            [ "_assets" .= True
            , "_bytecode" .= True
            , "_inputs" .= True
            , "_scripts" .= True
            , "_tx_hashes" .= map hex ids
            ]
        )

-- ---------------------------------------------------------------------
-- Rows

fromHex :: Text -> Parser ByteString
fromHex t = case Base16.decode (TE.encodeUtf8 t) of
    Right b -> pure b
    Left e -> fail ("not hexadecimal: " <> e)

rows :: (Value -> Parser a) -> Value -> Either Text [a]
rows decoder = \case
    Array v ->
        either
            (Left . T.pack)
            Right
            (traverse (parseEither decoder) (V.toList v))
    _ -> Left "not a list"

-- | An output of a listing: its transaction and index, and whether it is spent.
data UtxoRow
    = -- | The constructor of the utxo row type.
      UtxoRow
      { utxoTx :: ByteString
    -- ^ the transaction that created the output
      , utxoIndex :: Word64
    -- ^ the position of the output
      , utxoSpent :: Bool
    -- ^ whether the output is spent
      }
    deriving stock (Eq, Show)

-- | The rows of an output listing.
decodeUtxoRows :: [Value] -> Either Text [UtxoRow]
decodeUtxoRows = traverse (either (Left . T.pack) Right . parseEither row)
  where
    row = withObject "utxo" $ \o ->
        UtxoRow
            <$> (o .: "tx_hash" >>= fromHex)
            <*> o .: "tx_index"
            <*> (fromMaybe False <$> o .:? "is_spent")

-- | The asset names of a policy listing, as bytes.
decodeAssetNames :: [Value] -> Either Text [ByteString]
decodeAssetNames =
    traverse
        ( either (Left . T.pack) Right
            . parseEither (withObject "asset" (\o -> o .: "asset_name" >>= fromHex))
        )

-- | The tip row.
data TipRow
    = -- | The constructor of the tip row type.
      TipRow
      { tipRowHash :: ByteString
    -- ^ the block hash
      , tipRowSlot :: Word64
    -- ^ the absolute slot
      , tipRowHeight :: Word64
    -- ^ the block height
      , tipRowTime :: Word64
    -- ^ the block time, in seconds
      }
    deriving stock (Eq, Show)

-- | The first row of a tip answer.
decodeTip :: Value -> Either Text TipRow
decodeTip body = do
    list <- rows row body
    case list of
        (first : _) -> Right first
        [] -> Left "Koios knows no tip"
  where
    row = withObject "tip" $ \o ->
        TipRow
            <$> (o .: "hash" >>= fromHex)
            <*> o .: "abs_slot"
            <*> o .: "block_height"
            <*> o .: "block_time"

-- | The network magic of the service's own genesis.
decodeNetworkMagic :: Value -> Either Text Word64
decodeNetworkMagic body = do
    list <- rows (withObject "genesis" (.: "networkmagic")) body
    case list of
        (String magic : _) | [(n, "")] <- reads (T.unpack magic) -> Right n
        (Number n : _) -> Right (truncate n)
        _ -> Left "Koios states no network magic"

-- | A transaction as the service holds it: where, and its CBOR.
data CborRow
    = -- | The constructor of the cbor row type.
      CborRow
      { cborTx :: ByteString
    -- ^ the transaction id
      , cborBlock :: ByteString
    -- ^ the block hash
      , cborSlot :: Word64
    -- ^ the absolute slot of the block
      , cborHeight :: Maybe Word64
    -- ^ the height of the block, when stated
      , cborBytes :: ByteString
    -- ^ the CBOR of the transaction
      }
    deriving stock (Eq, Show)

-- | The rows of a @tx_cbor@ answer.
decodeCborRows :: Value -> Either Text [CborRow]
decodeCborRows = rows $ withObject "tx_cbor" $ \o ->
    CborRow
        <$> (o .: "tx_hash" >>= fromHex)
        <*> (o .: "block_hash" >>= fromHex)
        <*> o .: "absolute_slot"
        <*> o .:? "block_height"
        <*> (o .: "cbor" >>= fromHex)

-- | Confirmations of a transaction; none when it is not on the chain.
data StatusRow
    = -- | The constructor of the status row type.
      StatusRow
      { statusTx :: ByteString
    -- ^ the transaction id
      , statusConfirmations :: Maybe Word64
    -- ^ the confirmations, when the transaction is on the chain
      }
    deriving stock (Eq, Show)

-- | The rows of a @tx_status@ answer.
decodeStatusRows :: Value -> Either Text [StatusRow]
decodeStatusRows = rows $ withObject "tx_status" $ \o ->
    StatusRow
        <$> (o .: "tx_hash" >>= fromHex)
        <*> o .:? "num_confirmations"

-- | An account as the service holds it: its address and registration.
data AccountRow
    = -- | The constructor of the account row type.
      AccountRow
      { accountAddress :: Text
    -- ^ the stake address
      , accountStatus :: Text
    -- ^ the registration status as Koios states it
      }
    deriving stock (Eq, Show)

-- | The rows of an @account_info@ answer; none for an unknown address.
decodeAccountRows :: Value -> Either Text [AccountRow]
decodeAccountRows = rows $ withObject "account_info" $ \o ->
    AccountRow <$> o .: "stake_address" <*> o .: "status"

{- | An asset as the service holds it: its identity, its latest minting
transaction and its current supply.
-}
data AssetRow
    = -- | The constructor of the asset row type.
      AssetRow
      { assetRowPolicy :: ByteString
    -- ^ the policy of the asset
      , assetRowName :: ByteString
    -- ^ the name of the asset
      , assetMintingTx :: ByteString
    -- ^ the latest minting transaction
      , assetSupply :: Integer
    -- ^ the current supply
      }
    deriving stock (Eq, Show)

-- | The rows of an @asset_info@ answer; none for an unknown asset.
decodeAssetRows :: Value -> Either Text [AssetRow]
decodeAssetRows = rows $ withObject "asset_info" $ \o ->
    AssetRow
        <$> (o .: "policy_id" >>= fromHex)
        <*> (o .: "asset_name" >>= fromHex)
        <*> (o .: "minting_tx_hash" >>= fromHex)
        <*> (o .: "total_supply" >>= supply)
  where
    supply = \case
        String t | [(n, "")] <- reads (T.unpack t) -> pure n
        Number n | isInteger n, base10Exponent n <= 40 -> pure (truncate n)
        _ -> fail "the supply is not a whole number"

-- | A transaction as @tx_info@ lists it: its id and the outputs it spends.
data TxInfoRow
    = -- | The constructor of the tx info row type.
      TxInfoRow
      { infoTx :: ByteString
    -- ^ the transaction id
      , infoInputs :: [(ByteString, Word64)]
    -- ^ the references of the outputs it spends
      }
    deriving stock (Eq, Show)

-- | The rows of a @tx_info@ answer.
decodeTxInfoRows :: Value -> Either Text [TxInfoRow]
decodeTxInfoRows = rows $ withObject "tx_info" $ \o ->
    TxInfoRow
        <$> (o .: "tx_hash" >>= fromHex)
        <*> (o .: "inputs" >>= traverse input)
  where
    input = withObject "input" $ \i ->
        (,) <$> (i .: "tx_hash" >>= fromHex) <*> i .: "tx_index"

-- | A transaction of an asset's listing and the height of its block.
data AssetTxRow
    = -- | The constructor of the asset tx row type.
      AssetTxRow
      { assetTxId :: ByteString
    -- ^ the transaction id
      , assetTxHeight :: Word64
    -- ^ the height of its block
      }
    deriving stock (Eq, Show)

-- | The rows of an @asset_txs@ listing.
decodeAssetTxRows :: [Value] -> Either Text [AssetTxRow]
decodeAssetTxRows =
    traverse
        ( either (Left . T.pack) Right
            . parseEither
                ( withObject "asset_txs" $ \o ->
                    AssetTxRow
                        <$> (o .: "tx_hash" >>= fromHex)
                        <*> o .: "block_height"
                )
        )
