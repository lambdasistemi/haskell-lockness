{- |
Module      : Lockness.Koios.Parameters
Description : The protocol parameters, read from the node's JSON
Copyright   : (c) lambdasistemi, 2026
License     : Apache-2.0

The answer of Koios's @cli_protocol_params@ is the protocol parameters in the
node's own JSON form. Every parameter of the format is read from it, and
each is checked against the bound the ledger's CDDL gives it before it is
stored in the narrower type of the format: a value outside its bound, a
fraction where an integer is, or a missing parameter refuses the whole
answer. A map with one parameter missing is never returned. The one
exception is the cost model of a language: a network started in Conway has
none for PlutusV2, and a language the answer leaves out of @costModels@ is
read as an empty list of costs, which the format allows. A cost model that is
there must be a list of costs, and @costModels@ itself must be there.
-}
module Lockness.Koios.Parameters
    ( decodeProtocolParameters
    ) where

import Control.Monad ((>=>))
import Data.Aeson (Value (..))
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KM
import Data.Int (Int64)
import Data.Ratio (denominator, numerator)
import Data.Scientific (Scientific, base10Exponent, isInteger)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Vector qualified as V
import Data.Word (Word64)
import Lockness.Seam.Objects

-- | A path of keys, for the reason a value is refused.
type Path = [Text]

-- | The parameters of an answer, or the first reason it is refused.
decodeProtocolParameters :: Value -> Either Text ProtocolParameters
decodeProtocolParameters root = case root of
    Object _ ->
        ProtocolParameters
            <$> coin ["txFeePerByte"]
            <*> coin ["txFeeFixed"]
            <*> sized ["maxBlockBodySize"]
            <*> sized ["maxTxSize"]
            <*> sized ["maxBlockHeaderSize"]
            <*> coin ["stakeAddressDeposit"]
            <*> coin ["stakePoolDeposit"]
            <*> sized ["poolRetireMaxEpoch"]
            <*> sized ["stakePoolTargetNum"]
            <*> nonNegative ["poolPledgeInfluence"]
            <*> unit ["monetaryExpansion"]
            <*> unit ["treasuryCut"]
            <*> coin ["minPoolCost"]
            <*> coin ["utxoCostPerByte"]
            <*> costModels
            <*> ( ExecutionPrices
                    <$> nonNegative ["executionUnitPrices", "priceMemory"]
                    <*> nonNegative ["executionUnitPrices", "priceSteps"]
                )
            <*> exUnits "maxTxExecutionUnits"
            <*> exUnits "maxBlockExecutionUnits"
            <*> sized ["maxValueSize"]
            <*> sized ["collateralPercentage"]
            <*> sized ["maxCollateralInputs"]
            <*> ( PoolVotingThresholds
                    <$> pool "motionNoConfidence"
                    <*> pool "committeeNormal"
                    <*> pool "committeeNoConfidence"
                    <*> pool "hardForkInitiation"
                    <*> pool "ppSecurityGroup"
                )
            <*> ( DrepVotingThresholds
                    <$> drep "motionNoConfidence"
                    <*> drep "committeeNormal"
                    <*> drep "committeeNoConfidence"
                    <*> drep "updateToConstitution"
                    <*> drep "hardForkInitiation"
                    <*> drep "ppNetworkGroup"
                    <*> drep "ppEconomicGroup"
                    <*> drep "ppTechnicalGroup"
                    <*> drep "ppGovGroup"
                    <*> drep "treasuryWithdrawal"
                )
            <*> sized ["committeeMinSize"]
            <*> sized ["committeeMaxTermLength"]
            <*> sized ["govActionLifetime"]
            <*> coin ["govActionDeposit"]
            <*> coin ["dRepDeposit"]
            <*> sized ["dRepActivity"]
            <*> nonNegative ["minFeeRefScriptCostPerByte"]
            <*> version
    _ -> Left "protocol parameters: not an object"
  where
    pool key = unit ["poolVotingThresholds", key]
    drep key = unit ["dRepVotingThresholds", key]
    exUnits key =
        ExUnits
            <$> bounded 0 maxInt64 [key, "memory"]
            <*> bounded 0 maxInt64 [key, "steps"]
    version =
        ProtocolVersion
            <$> bounded 0 12 ["protocolVersion", "major"]
            <*> sized ["protocolVersion", "minor"]
    -- a language the answer leaves out has no cost model: an empty list, which
    -- the seam allows; one that is there must be a list of costs
    costModels = do
        found <- at root ["costModels"]
        case found of
            Object models ->
                CostModels
                    <$> costs models "PlutusV1"
                    <*> costs models "PlutusV2"
                    <*> costs models "PlutusV3"
            _ -> refuse ["costModels"] "is not an object"
    costs models language = do
        let path = ["costModels", language]
        case KM.lookup (Key.fromText language) models of
            Nothing -> Right []
            Just (Array xs) ->
                map fromInteger
                    <$> traverse
                        (integral path >=> inRange minInt64 maxInt64 path)
                        (V.toList xs)
            Just _ -> refuse path "is not a list"
    coin :: (Num a) => Path -> Either Text a
    coin = bounded 0 maxWord64
    sized :: (Num a) => Path -> Either Text a
    sized path = bounded 0 (sizeOf path) path
    sizeOf path
        | path `elem` twoBytes = 2 ^ (16 :: Int) - 1
        | otherwise = 2 ^ (32 :: Int) - 1
    twoBytes =
        [ ["maxBlockHeaderSize"]
        , ["stakePoolTargetNum"]
        , ["collateralPercentage"]
        , ["maxCollateralInputs"]
        , ["committeeMinSize"]
        ]
    bounded :: (Num a) => Integer -> Integer -> Path -> Either Text a
    bounded low high path =
        fromInteger
            <$> (at root path >>= integral path >>= inRange low high path)
    unit path = do
        r <- ratio path
        if ratioNumerator r <= ratioDenominator r
            then Right r
            else refuse path "is above one"
    nonNegative = ratio
    ratio path = do
        n <- at root path >>= number path
        if abs (base10Exponent n) > decimalPlaceLimit
            then refuse path "has more decimal places than are read"
            else
                let r = toRational n
                in  if r < 0
                        then refuse path "is negative"
                        else
                            if numerator r > maxWord64 || denominator r > maxWord64
                                then refuse path "does not fit a ratio of 64-bit integers"
                                else
                                    Right
                                        ( Ratio
                                            (fromInteger (numerator r))
                                            (fromInteger (denominator r))
                                        )

{- | Only a guard on the work of reading one number: a ratio is refused by
its bounds, never by the length of its decimal.
-}
decimalPlaceLimit :: Int
decimalPlaceLimit = 100000

maxWord64, maxInt64, minInt64 :: Integer
maxWord64 = toInteger (maxBound :: Word64)
maxInt64 = toInteger (maxBound :: Int64)
minInt64 = toInteger (minBound :: Int64)

-- | The value at a path of an object.
at :: Value -> Path -> Either Text Value
at root path = go root path
  where
    go value [] = Right value
    go (Object o) (k : ks) = case KM.lookup (Key.fromText k) o of
        Just v -> go v ks
        Nothing -> refuse path "is missing"
    go _ _ = refuse path "is missing"

number :: Path -> Value -> Either Text Scientific
number path = \case
    Number n -> Right n
    _ -> refuse path "is not a number"

-- | A whole number: no fraction, and an exponent that does not blow up.
integral :: Path -> Value -> Either Text Integer
integral path value = do
    n <- number path value
    if not (isInteger n)
        then refuse path "is not a whole number"
        else
            if base10Exponent n > 40
                then refuse path "is out of range"
                else Right (truncate n)

inRange
    :: Integer -> Integer -> Path -> Integer -> Either Text Integer
inRange low high path n
    | n < low || n > high =
        refuse path ("is " <> T.pack (show n) <> ", outside its bound")
    | otherwise = Right n

refuse :: Path -> Text -> Either Text a
refuse path reason =
    Left
        ("protocol parameter " <> T.intercalate "." path <> " " <> reason)
