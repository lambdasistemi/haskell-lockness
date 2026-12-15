{- |
Module      : Lockness.Koios.ProtocolParametersSpec
Description : The protocol parameters, as the recorded answer states them
Copyright   : (c) lambdasistemi, 2026
License     : Apache-2.0

The expected parameters are read from a plain JSON file that @expected.sh@
writes from the recorded answer with @jq@; the ratios in it are typed from
the recorded decimals and checked against them here. A value outside its
bound, or a missing parameter, is never answered, and never half of a map.
-}
module Lockness.Koios.ProtocolParametersSpec (spec) where

import Control.Monad (forM_)
import Data.Aeson (ToJSON (..), Value (..))
import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Int (Int64)
import Data.Maybe (fromMaybe)
import Data.Ratio ((%))
import Data.Scientific (toBoundedInteger)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Vector qualified as V
import Data.Word (Word64)
import Lockness.Koios.Harness
import Lockness.Koios.Scripted
import Lockness.Koios.Transport
    ( HttpMethod (..)
    , HttpRequest (..)
    , HttpResponse
    , RequestBody (..)
    , Transport (..)
    )
import Lockness.Seam.Objects
import Lockness.Seam.Provider (Provider (..))
import Test.Hspec (Spec, describe, it, shouldBe, shouldNotBe)

spec :: [Recording] -> Spec
spec recordings = describe "protocol parameters" $ do
    it "answers the parameters the recorded answer states" $ do
        Opened{openedProvider, openedRequests} <- openOver recordings
        expected <- expectedJson "protocol-parameters.json"
        answer <-
            providerProtocolParameters
                openedProvider
                (ProtocolParametersRequest preprod AtTip)
        fmap answerValue answer `shouldBe` Right (parametersOf expected)
        roundTrips (AnswerProtocolParameters <$> answer)
        openedRequests >>= (`shouldBe` [cliRequest])
    it "has every typed ratio equal to the recorded decimal" $ do
        expected <- expectedJson "protocol-parameters.json"
        let recorded = recordedObject recordings
        forM_ ratioPaths $ \(from, to) ->
            ratioAt to expected `shouldBe` Just (decimalAt from recorded)
    describe "a value outside its bound" $
        forM_ outOfBounds $ \(name, path, bad) ->
            it ("is not answered: " <> name) $ do
                koios <- providerAnswering (editing recordings (setAt path bad))
                answer <-
                    providerProtocolParameters
                        koios
                        (ProtocolParametersRequest preprod AtTip)
                unavailableWith (T.intercalate "." path) answer
    describe "a missing parameter"
        $ forM_
            ( filter
                ((/= ["costModels"]) . take 1)
                (leafPaths (recordedObject recordings))
            )
        $ \path ->
            it ("is not answered: " <> T.unpack (T.intercalate "." path)) $ do
                koios <- providerAnswering (editing recordings (deleteAt path))
                answer <-
                    providerProtocolParameters
                        koios
                        (ProtocolParametersRequest preprod AtTip)
                unavailableWith (T.intercalate "." path <> " is missing") answer
    costModelsSpec recordings
    edgeSpec recordings
    it "does not answer a body that is not an object" $ do
        koios <-
            providerAnswering (editing recordings (const (Array V.empty)))
        answer <-
            providerProtocolParameters
                koios
                (ProtocolParametersRequest preprod AtTip)
        unavailableWith "not an object" answer

-- ---------------------------------------------------------------------
-- The request and the recorded answer

cliRequest :: HttpRequest
cliRequest =
    HttpRequest
        { httpMethod = Get
        , httpPath = "/cli_protocol_params"
        , httpQuery = []
        , httpBody = NoBody
        }

recordedObject :: [Recording] -> Value
recordedObject recordings =
    case recordedBody recordings cliRequest >>= Aeson.decodeStrict' of
        Just value -> value
        Nothing -> error "no recorded protocol parameters"

{- | The recorded answer with its body edited, the other requests answered
from the recordings.
-}
editing
    :: [Recording]
    -> (Value -> Value)
    -> HttpRequest
    -> IO (Either Text HttpResponse)
editing recordings edit request
    | request == cliRequest =
        pure
            ( Right
                ( jsonResponse
                    (LBS.toStrict (Aeson.encode (edit (recordedObject recordings))))
                )
            )
    | otherwise = transportSend (transportOver recordings) request

setAt :: [Text] -> Value -> Value -> Value
setAt [] new _ = new
setAt (k : ks) new (Object o) =
    Object
        ( KM.insert
            (Key.fromText k)
            (setAt ks new (fromMaybe Null (KM.lookup (Key.fromText k) o)))
            o
        )
setAt _ _ other = other

deleteAt :: [Text] -> Value -> Value
deleteAt [k] (Object o) = Object (KM.delete (Key.fromText k) o)
deleteAt (k : ks) (Object o) =
    Object
        ( maybe
            o
            (\v -> KM.insert (Key.fromText k) (deleteAt ks v) o)
            (KM.lookup (Key.fromText k) o)
        )
deleteAt _ other = other

-- | The path of every parameter of the object: a number, or a list.
leafPaths :: Value -> [[Text]]
leafPaths = \case
    Object o ->
        [ Key.toText k : rest
        | (k, v) <- KM.toList o
        , rest <- case v of
            Object _ -> leafPaths v
            _ -> [[]]
        ]
    _ -> []

-- ---------------------------------------------------------------------
-- Values outside their bounds

int :: Integer -> Value
int = toJSON

{- | A value each of which the ledger's own CDDL does not admit:
@uint .size 4@ is below 2^32, @uint .size 2@ below 2^16, a coin is a
@uint@, an int64 and an execution unit are signed 64-bit, the major
protocol version is 0 to 12 and a ratio has a positive denominator.
-}
outOfBounds :: [(String, [Text], Value)]
outOfBounds =
    [
        ( "max block body size 2^32"
        , ["maxBlockBodySize"]
        , int (2 ^ (32 :: Int))
        )
    , ("max tx size 2^32", ["maxTxSize"], int (2 ^ (32 :: Int)))
    ,
        ( "max block header size 2^16"
        , ["maxBlockHeaderSize"]
        , int (2 ^ (16 :: Int))
        )
    , ("max epoch 2^32", ["poolRetireMaxEpoch"], int (2 ^ (32 :: Int)))
    , ("n-opt 2^16", ["stakePoolTargetNum"], int (2 ^ (16 :: Int)))
    , ("max value size 2^32", ["maxValueSize"], int (2 ^ (32 :: Int)))
    ,
        ( "collateral percentage 2^16"
        , ["collateralPercentage"]
        , int (2 ^ (16 :: Int))
        )
    ,
        ( "max collateral inputs 2^16"
        , ["maxCollateralInputs"]
        , int (2 ^ (16 :: Int))
        )
    ,
        ( "min committee size 2^16"
        , ["committeeMinSize"]
        , int (2 ^ (16 :: Int))
        )
    ,
        ( "committee term limit 2^32"
        , ["committeeMaxTermLength"]
        , int (2 ^ (32 :: Int))
        )
    ,
        ( "gov action validity period 2^32"
        , ["govActionLifetime"]
        , int (2 ^ (32 :: Int))
        )
    ,
        ( "drep inactivity period 2^32"
        , ["dRepActivity"]
        , int (2 ^ (32 :: Int))
        )
    , ("negative min fee a", ["txFeePerByte"], int (-1))
    , ("negative key deposit", ["stakeAddressDeposit"], int (-1))
    , ("a coin above 2^64 - 1", ["utxoCostPerByte"], int (2 ^ (64 :: Int)))
    , ("a fractional coin", ["minPoolCost"], Number 1.5)
    , ("major protocol version 13", ["protocolVersion", "major"], int 13)
    ,
        ( "minor protocol version 2^32"
        , ["protocolVersion", "minor"]
        , int (2 ^ (32 :: Int))
        )
    ,
        ( "tx memory 2^63"
        , ["maxTxExecutionUnits", "memory"]
        , int (2 ^ (63 :: Int))
        )
    ,
        ( "block steps negative"
        , ["maxBlockExecutionUnits", "steps"]
        , int (-1)
        )
    ,
        ( "a cost 2^63"
        , ["costModels", "PlutusV3"]
        , Array (V.fromList [int (2 ^ (63 :: Int))])
        )
    ,
        ( "a cost below -2^63"
        , ["costModels", "PlutusV1"]
        , Array (V.fromList [int (-(2 ^ (63 :: Int)) - 1)])
        )
    ,
        ( "a fractional cost"
        , ["costModels", "PlutusV2"]
        , Array (V.fromList [Number 1.5])
        )
    , ("a string where a number is", ["maxTxSize"], String "16384")
    ,
        ( "a negative price"
        , ["executionUnitPrices", "priceMemory"]
        , Number (-0.1)
        )
    , ("a unit interval above one", ["monetaryExpansion"], Number 1.5)
    , ("a treasury cut above one", ["treasuryCut"], Number 2)
    ,
        ( "a pool threshold above one"
        , ["poolVotingThresholds", "committeeNormal"]
        , Number 1.2
        )
    ,
        ( "a drep threshold above one"
        , ["dRepVotingThresholds", "ppGovGroup"]
        , Number 3
        )
    ,
        ( "a negative pledge influence"
        , ["poolPledgeInfluence"]
        , Number (-0.3)
        )
    ,
        ( "a denominator past 2^64"
        , ["executionUnitPrices", "priceSteps"]
        , Number 1.0e-20
        )
    ]

-- ---------------------------------------------------------------------
-- The expected object, read from the plain JSON

ratioPaths :: [([Text], [Text])]
ratioPaths =
    [ (["poolPledgeInfluence"], ["pool-pledge-influence"])
    , (["monetaryExpansion"], ["expansion-rate"])
    , (["treasuryCut"], ["treasury-growth-rate"])
    , (["executionUnitPrices", "priceMemory"], ["execution-prices", "mem"])
    , (["executionUnitPrices", "priceSteps"], ["execution-prices", "steps"])
    , (["minFeeRefScriptCostPerByte"], ["min-fee-ref-script-cost-per-byte"])
    ]
        <> [ (["poolVotingThresholds", from], ["pool-voting-thresholds", to])
           | (from, to) <-
                [ ("motionNoConfidence", "motion-no-confidence")
                , ("committeeNormal", "committee-normal")
                , ("committeeNoConfidence", "committee-no-confidence")
                , ("hardForkInitiation", "hard-fork-initiation")
                , ("ppSecurityGroup", "security-relevant-parameter")
                ]
           ]
        <> [ (["dRepVotingThresholds", from], ["drep-voting-thresholds", to])
           | (from, to) <-
                [ ("motionNoConfidence", "motion-no-confidence")
                , ("committeeNormal", "committee-normal")
                , ("committeeNoConfidence", "committee-no-confidence")
                , ("updateToConstitution", "update-constitution")
                , ("hardForkInitiation", "hard-fork-initiation")
                , ("ppNetworkGroup", "pp-network-group")
                , ("ppEconomicGroup", "pp-economic-group")
                , ("ppTechnicalGroup", "pp-technical-group")
                , ("ppGovGroup", "pp-governance-group")
                , ("treasuryWithdrawal", "treasury-withdrawal")
                ]
           ]

valueAt :: [Text] -> Value -> Maybe Value
valueAt [] v = Just v
valueAt (k : ks) (Object o) = KM.lookup (Key.fromText k) o >>= valueAt ks
valueAt _ _ = Nothing

decimalAt :: [Text] -> Value -> Rational
decimalAt path value = case valueAt path value of
    Just (Number n) -> toRational n
    _ -> error ("no decimal at " <> show path)

ratioAt :: [Text] -> Value -> Maybe Rational
ratioAt path value = do
    r <- valueAt path value
    n <- field "numerator" r
    d <- field "denominator" r
    Just (n % d)
  where
    field key = \case
        Object o
            | Just (Number x) <- KM.lookup key o ->
                toInteger <$> (toBoundedInteger x :: Maybe Word64)
        _ -> Nothing

parametersOf :: Value -> ProtocolParameters
parametersOf v =
    ProtocolParameters
        { ppMinFeeA = word ["min-fee-a"]
        , ppMinFeeB = word ["min-fee-b"]
        , ppMaxBlockBodySize = fromIntegral (word ["max-block-body-size"])
        , ppMaxTxSize = fromIntegral (word ["max-tx-size"])
        , ppMaxBlockHeaderSize = fromIntegral (word ["max-block-header-size"])
        , ppKeyDeposit = word ["key-deposit"]
        , ppPoolDeposit = word ["pool-deposit"]
        , ppMaxEpoch = fromIntegral (word ["max-epoch"])
        , ppNOpt = fromIntegral (word ["n-opt"])
        , ppPoolPledgeInfluence = ratio ["pool-pledge-influence"]
        , ppExpansionRate = ratio ["expansion-rate"]
        , ppTreasuryGrowthRate = ratio ["treasury-growth-rate"]
        , ppMinPoolCost = word ["min-pool-cost"]
        , ppCoinsPerUtxoByte = word ["coins-per-utxo-byte"]
        , ppCostModels =
            CostModels
                { costPlutusV1 = costs "plutus-v1"
                , costPlutusV2 = costs "plutus-v2"
                , costPlutusV3 = costs "plutus-v3"
                }
        , ppExecutionPrices =
            ExecutionPrices
                { priceMem = ratio ["execution-prices", "mem"]
                , priceSteps = ratio ["execution-prices", "steps"]
                }
        , ppMaxTxExUnits = units "max-tx-ex-units"
        , ppMaxBlockExUnits = units "max-block-ex-units"
        , ppMaxValueSize = fromIntegral (word ["max-value-size"])
        , ppCollateralPercentage = fromIntegral (word ["collateral-percentage"])
        , ppMaxCollateralInputs = fromIntegral (word ["max-collateral-inputs"])
        , ppPoolVotingThresholds =
            PoolVotingThresholds
                { poolMotionNoConfidence = pool "motion-no-confidence"
                , poolCommitteeNormal = pool "committee-normal"
                , poolCommitteeNoConfidence = pool "committee-no-confidence"
                , poolHardForkInitiation = pool "hard-fork-initiation"
                , poolSecurityRelevantParameter = pool "security-relevant-parameter"
                }
        , ppDrepVotingThresholds =
            DrepVotingThresholds
                { drepMotionNoConfidence = drep "motion-no-confidence"
                , drepCommitteeNormal = drep "committee-normal"
                , drepCommitteeNoConfidence = drep "committee-no-confidence"
                , drepUpdateConstitution = drep "update-constitution"
                , drepHardForkInitiation = drep "hard-fork-initiation"
                , drepPpNetworkGroup = drep "pp-network-group"
                , drepPpEconomicGroup = drep "pp-economic-group"
                , drepPpTechnicalGroup = drep "pp-technical-group"
                , drepPpGovernanceGroup = drep "pp-governance-group"
                , drepTreasuryWithdrawal = drep "treasury-withdrawal"
                }
        , ppMinCommitteeSize = fromIntegral (word ["min-committee-size"])
        , ppCommitteeTermLimit = fromIntegral (word ["committee-term-limit"])
        , ppGovActionValidityPeriod =
            fromIntegral (word ["gov-action-validity-period"])
        , ppGovActionDeposit = word ["gov-action-deposit"]
        , ppDrepDeposit = word ["drep-deposit"]
        , ppDrepInactivityPeriod =
            fromIntegral (word ["drep-inactivity-period"])
        , ppMinFeeRefScriptCostPerByte =
            ratio ["min-fee-ref-script-cost-per-byte"]
        , ppProtocolVersion =
            ProtocolVersion
                { versionMajor = word ["protocol-version", "major"]
                , versionMinor = fromIntegral (word ["protocol-version", "minor"])
                }
        }
  where
    word :: [Text] -> Word64
    word path = case valueAt path v of
        Just (Number n) | Just w <- toBoundedInteger n -> w
        _ -> error ("no number at " <> show path)
    ratio path = case valueAt path v of
        Just r -> Ratio (fieldOf "numerator" r) (fieldOf "denominator" r)
        Nothing -> error ("no ratio at " <> show path)
    fieldOf key = \case
        Object o
            | Just (Number n) <- KM.lookup key o
            , Just w <- toBoundedInteger n ->
                w
        _ -> error ("no number " <> show key)
    pool name = ratio ["pool-voting-thresholds", name]
    drep name = ratio ["drep-voting-thresholds", name]
    units name = ExUnits (word [name, "mem"]) (word [name, "steps"])
    costs name = case valueAt ["cost-models", name] v of
        Just (Array xs) ->
            [ fromMaybe (error "cost") (toBoundedInteger n)
            | Number n <- V.toList xs
            ]
        _ -> error ("no costs " <> show name)

-- ---------------------------------------------------------------------
-- Ratios at the edge of their bounds

{- | A decimal is converted exactly and refused only when its reduced ratio
does not fit the field: never by the length of the decimal.
-}
ratioEdges :: [(String, Value, Either () Ratio)]
ratioEdges =
    [
        ( "one over 2^41"
        , decimal (1 % 2 ^ (41 :: Int))
        , Right (Ratio 1 (2 ^ (41 :: Int)))
        )
    ,
        ( "one over 2^63, a long exact binary fraction"
        , decimal (1 % 2 ^ (63 :: Int))
        , Right (Ratio 1 (2 ^ (63 :: Int)))
        )
    ,
        ( "one over 2^64, just past the largest denominator"
        , decimal (1 % 2 ^ (64 :: Int))
        , Left ()
        )
    ,
        ( "one over 5^27, a long exact decimal fraction"
        , decimal (1 % 5 ^ (27 :: Int))
        , Right (Ratio 1 (5 ^ (27 :: Int)))
        )
    ,
        ( "2^64 - 1 over one, the largest numerator"
        , int (2 ^ (64 :: Int) - 1)
        , Right (Ratio (2 ^ (64 :: Int) - 1) 1)
        )
    ,
        ( "2^64 over one, just past the largest numerator"
        , int (2 ^ (64 :: Int))
        , Left ()
        )
    ]
  where
    decimal :: Rational -> Value
    decimal = Number . fromRational

edgeSpec :: [Recording] -> Spec
edgeSpec recordings = describe "an execution price at the edge of its bound" $
    forM_ ratioEdges $ \(name, value, expected) ->
        it name $ do
            koios <-
                providerAnswering
                    ( editing
                        recordings
                        (setAt ["executionUnitPrices", "priceMemory"] value)
                    )
            answer <-
                providerProtocolParameters
                    koios
                    (ProtocolParametersRequest preprod AtTip)
            case expected of
                Right ratio ->
                    fmap (priceMem . ppExecutionPrices . answerValue) answer
                        `shouldBe` Right ratio
                Left () -> unavailableWith "priceMemory" answer

-- ---------------------------------------------------------------------
-- The cost models

{- | A language the answer omits from @costModels@ is read as an empty list,
which the seam allows: a network started in Conway has no PlutusV2 cost
model, and the parameters it answers are still its parameters. A cost
model that is there and is not a list of costs, and an answer with no
@costModels@ at all, are still refused.
-}
costModelsSpec :: [Recording] -> Spec
costModelsSpec recordings = describe "a cost model the answer omits" $ do
    it
        "is read as an empty list: the answer of the development network, which has none for PlutusV2"
        $ do
            body <-
                BS.readFile "test/fixtures/koios/devnet/cli_protocol_params.json"
            let facade = either error id (Aeson.eitherDecodeStrict' body) :: Value
            koios <- providerAnswering (serving recordings (const body))
            answer <-
                providerProtocolParameters
                    koios
                    (ProtocolParametersRequest preprod AtTip)
            let models = ppCostModels . answerValue <$> answer
            fmap costPlutusV2 models `shouldBe` Right []
            fmap costPlutusV1 models `shouldBe` Right (costsOf "PlutusV1" facade)
            fmap costPlutusV3 models `shouldBe` Right (costsOf "PlutusV3" facade)
            fmap costPlutusV1 models `shouldNotBe` Right []
            fmap costPlutusV3 models `shouldNotBe` Right []
            fmap (ppMinFeeA . answerValue) answer
                `shouldBe` Right (fromInteger (integerAt ["txFeePerByte"] facade))
            fmap (ppMinFeeB . answerValue) answer
                `shouldBe` Right (fromInteger (integerAt ["txFeeFixed"] facade))
            fmap (ppCoinsPerUtxoByte . answerValue) answer
                `shouldBe` Right (fromInteger (integerAt ["utxoCostPerByte"] facade))
    forM_ languages $ \(language, field) ->
        it
            ("is read as empty whichever language it is: " <> T.unpack language)
            $ do
                baseline <- answerOf recordings id
                answer <- answerOf recordings (deleteAt ["costModels", language])
                fmap (field . ppCostModels . answerValue) answer `shouldBe` Right []
                fmap (otherModels language) answer
                    `shouldBe` fmap (otherModels language) baseline
    describe "a cost model that is there and is no list is refused"
        $ forM_
            [ ("a string", String "x")
            , ("null", Null)
            , ("a number", int 1)
            , ("an object", Object mempty)
            ]
        $ \(name, bad) ->
            it name $ do
                answer <- answerOf recordings (setAt ["costModels", "PlutusV2"] bad)
                unavailableWith "costModels.PlutusV2 is not a list" answer
    it "is refused when the answer has no costModels at all" $ do
        answer <- answerOf recordings (deleteAt ["costModels"])
        unavailableWith "costModels" answer
    it "is refused when costModels is not an object" $ do
        answer <- answerOf recordings (setAt ["costModels"] (Array V.empty))
        unavailableWith "costModels" answer
  where
    languages =
        [ ("PlutusV1", costPlutusV1)
        , ("PlutusV2", costPlutusV2)
        , ("PlutusV3", costPlutusV3)
        ]
    -- the models of the other two languages
    otherModels language answer =
        [ field (ppCostModels (answerValue answer))
        | (other, field) <- languages
        , other /= language
        ]

-- | The answer of the provider when the recorded answer is edited.
answerOf
    :: [Recording]
    -> (Value -> Value)
    -> IO (Either Refusal ProtocolParametersAnswer)
answerOf recordings edit = do
    koios <- providerAnswering (editing recordings edit)
    providerProtocolParameters
        koios
        (ProtocolParametersRequest preprod AtTip)

-- | The recorded requests answered from the recordings, the cli request with the body.
serving
    :: [Recording]
    -> (() -> ByteString)
    -> HttpRequest
    -> IO (Either Text HttpResponse)
serving recordings body request
    | request == cliRequest = pure (Right (jsonResponse (body ())))
    | otherwise = transportSend (transportOver recordings) request

-- | The costs a facade answer states for a language.
costsOf :: Text -> Value -> [Int64]
costsOf language value = case valueAt ["costModels", language] value of
    Just (Array xs) ->
        [ n
        | Number x <- V.toList xs
        , Just n <- [toBoundedInteger x :: Maybe Int64]
        ]
    _ -> error ("no cost model " <> T.unpack language)

-- | A whole number of a facade answer.
integerAt :: [Text] -> Value -> Integer
integerAt path value = case valueAt path value of
    Just (Number x) | Just n <- toBoundedInteger x -> toInteger (n :: Int64)
    _ -> error ("no whole number at " <> show path)
