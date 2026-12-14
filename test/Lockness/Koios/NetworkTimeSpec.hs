{- |
Module      : Lockness.Koios.NetworkTimeSpec
Description : The network time, answered from pinned material
Copyright   : (c) lambdasistemi, 2026
License     : Apache-2.0

The era history is pinned in the configuration (a plain JSON file of the
fixtures, read here without the code under test). Koios is asked for its
genesis only to refuse a pin that does not describe the network it serves.
-}
module Lockness.Koios.NetworkTimeSpec
    ( spec
    , loadPinned
    , providerEditedWith
    , setGenesis
    ) where

import Control.Monad (forM_, unless, void)
import Data.Aeson (Value (..), eitherDecodeFileStrict')
import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString.Lazy qualified as LBS
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Vector qualified as V
import Data.Word (Word64)
import Lockness.Koios.Harness
import Lockness.Koios.Provider
    ( Config (..)
    , PinnedNetworkTime (..)
    , koiosProviderVia
    )
import Lockness.Koios.Scripted
import Lockness.Koios.Transport
    ( HttpMethod (..)
    , HttpRequest (..)
    , RequestBody (..)
    , Transport (..)
    )
import Lockness.Seam.Objects
import Lockness.Seam.Provider (Provider (..))
import System.FilePath ((</>))
import Test.Hspec
    ( Spec
    , describe
    , expectationFailure
    , it
    , runIO
    , shouldBe
    )

spec :: [Recording] -> Spec
spec recordings = describe "network time" $ do
    pinned <- runIO loadPinned
    let pin = PinnedNetworkTime preprod
        pinnedConfig = configured{configNetworkTime = Just (pin pinned)}
    it "answers the pinned material, without a witness" $ do
        Opened{openedProvider, openedRequests} <-
            openWith pinnedConfig recordings
        answer <-
            providerNetworkTime openedProvider (NetworkTimeRequest preprod AtTip)
        fmap answerValue answer `shouldBe` Right pinned
        fmap answerWitness answer `shouldBe` Right Nothing
        roundTrips (AnswerNetworkTime <$> answer)
        openedRequests >>= (`shouldBe` [genesisRequest])
    it "answers a pin whose last era is open" $ do
        let open = onLast (\era -> era{eraEnd = Nothing}) pinned
        Opened{openedProvider} <-
            openWith configured{configNetworkTime = Just (pin open)} recordings
        answer <-
            providerNetworkTime openedProvider (NetworkTimeRequest preprod AtTip)
        fmap answerValue answer `shouldBe` Right open
    it "is not covered when no era history is pinned, and asks nothing" $ do
        Opened{openedProvider, openedRequests} <- openOver recordings
        answer <-
            providerNetworkTime openedProvider (NetworkTimeRequest preprod AtTip)
        void answer
            `shouldBe` Left (RefuseNotCovered (NotCoveredRefusal OperationNetworkTime))
        openedRequests >>= (`shouldBe` [])
    describe "a pin that disagrees with the genesis of Koios" $ do
        let refusing (name, part, edited) = it ("is refused: " <> name) $ do
                koios <-
                    providerEditedWith
                        recordings
                        pinnedConfig{configNetworkTime = Just (pin edited)}
                        id
                answer <- providerNetworkTime koios (NetworkTimeRequest preprod AtTip)
                unavailableWith part answer
        forM_
            [
                ( "the system start"
                , "system start"
                , pinned{systemStart = systemStart pinned + 1000}
                )
            ,
                ( "the system start by a second before"
                , "system start"
                , pinned{systemStart = systemStart pinned - 1000}
                )
            ,
                ( "the epoch size of the current era"
                , "epoch size"
                , onLast (resized 216000) pinned
                )
            ,
                ( "the slot length of the current era"
                , "slot length"
                , onLast (slowed 2000) pinned
                )
            ]
            refusing
    describe "a genesis of Koios that disagrees with the pin" $ do
        let refusing (name, part, edit) = it ("is refused: " <> name) $ do
                koios <- providerEditedWith recordings pinnedConfig edit
                answer <- providerNetworkTime koios (NetworkTimeRequest preprod AtTip)
                unavailableWith part answer
        forM_
            [ ("another network", "network", setGenesis "networkmagic" (String "2"))
            ,
                ( "a later system start"
                , "system start"
                , setGenesis "systemstart" (Number 1654041601)
                )
            ,
                ( "a longer epoch"
                , "epoch size"
                , setGenesis "epochlength" (String "432001")
                )
            ,
                ( "a shorter slot"
                , "slot length"
                , setGenesis "slotlength" (String "0.5")
                )
            ,
                ( "a slot length that is no number"
                , "slot length"
                , setGenesis "slotlength" (String "one")
                )
            , ("no system start", "system start", dropGenesis "systemstart")
            , ("no epoch length", "epoch size", dropGenesis "epochlength")
            , ("no slot length", "slot length", dropGenesis "slotlength")
            , ("no network magic", "network", dropGenesis "networkmagic")
            ]
            refusing
    it "checks the pin against Koios at every read" $ do
        Opened{openedProvider, openedRequests} <-
            openWith pinnedConfig recordings
        _ <-
            providerNetworkTime openedProvider (NetworkTimeRequest preprod AtTip)
        _ <-
            providerNetworkTime openedProvider (NetworkTimeRequest preprod AtTip)
        openedRequests >>= (`shouldBe` [genesisRequest, genesisRequest])
    describe "the network a pin is taken from" $ do
        let earlierDiffer = onNth 0 (\e -> e{eraSafeZone = 1}) pinned
        it "is refused when it is not the network the provider serves" $ do
            (transport, _) <- scriptedTransport recordings
            built <-
                koiosProviderVia
                    transport
                    configured
                        { configNetworkTime = Just (PinnedNetworkTime (Network 2) pinned)
                        }
            fault <- either pure (const (fail "the pin was accepted")) built
            unless
                ("network" `T.isInfixOf` fault)
                (expectationFailure (T.unpack fault))
        it
            "is refused for a network with other earlier eras and the same current era"
            $ do
                (transport, _) <- scriptedTransport recordings
                built <-
                    koiosProviderVia
                        transport
                        ( configured
                            { configNetwork = Network 2
                            , configNetworkTime = Just (PinnedNetworkTime preprod earlierDiffer)
                            }
                        )
                fault <- either pure (const (fail "the pin was accepted")) built
                unless
                    ("network" `T.isInfixOf` fault)
                    (expectationFailure (T.unpack fault))
        it "is refused by name when Koios serves another network than the pin" $ do
            let other = Network 2
            (transport, _) <- scriptedTransport recordings
            provider <-
                providerWith
                    configured
                        { configNetwork = other
                        , configNetworkTime = Just (PinnedNetworkTime other pinned)
                        }
                    transport
            answer <-
                providerNetworkTime provider (NetworkTimeRequest other AtTip)
            unavailableWith "network" answer
    describe "eras of no length before the active one" $ do
        let empty = EraSummary (EraBound 0 0 0) (Just (EraBound 0 0 0)) 21600 20000 0
            skipped =
                pinned{systemEras = empty :| (empty : NE.toList (systemEras pinned))}
        it "are part of a pin that is accepted and answered" $ do
            Opened{openedProvider} <-
                openWith configured{configNetworkTime = Just (pin skipped)} recordings
            answer <-
                providerNetworkTime openedProvider (NetworkTimeRequest preprod AtTip)
            fmap answerValue answer `shouldBe` Right skipped
        let faulty (name, bad, part) = it name $ do
                (transport, _) <- scriptedTransport recordings
                built <-
                    koiosProviderVia
                        transport
                        configured{configNetworkTime = Just (pin bad)}
                case built of
                    Left fault ->
                        unless
                            (part `T.isInfixOf` fault)
                            (expectationFailure (T.unpack fault))
                    Right _ -> expectationFailure "the pin was accepted"
            eras = NE.toList (systemEras pinned)
            atBoundary = fromMaybe (EraBound 0 0 0) (eraEnd (eras !! 1))
            emptyAt b = empty{eraStart = b, eraEnd = Just b}
        forM_
            [
                ( "are refused when they are all there is"
                , pinned{systemEras = empty :| [empty]}
                , "active era"
                )
            ,
                ( "are refused after the active era"
                , pinned
                    { systemEras =
                        NE.fromList
                            (eras <> [emptyAt (fromMaybe (EraBound 0 0 0) (eraEnd (last eras)))])
                    }
                , "active era"
                )
            ,
                ( "are refused between two eras of length"
                , pinned
                    { systemEras =
                        NE.fromList (take 2 eras <> [emptyAt atBoundary] <> drop 2 eras)
                    }
                , "no length"
                )
            ]
            faulty
        it "are refused when their end is not their start" $ do
            (transport, _) <- scriptedTransport recordings
            let late =
                    pinned
                        { systemEras =
                            empty{eraEnd = Just (EraBound 1 0 0)} :| NE.toList (systemEras pinned)
                        }
            built <-
                koiosProviderVia
                    transport
                    configured{configNetworkTime = Just (pin late)}
            case built of
                Left _ -> pure ()
                Right _ -> expectationFailure "the pin was accepted"
    describe "a pin that is not an era history" $
        forM_ (malformed pinned) $ \(name, bad) ->
            it ("is refused when the provider is built: " <> name) $ do
                (transport, _) <- scriptedTransport recordings
                built <-
                    koiosProviderVia
                        transport
                        configured{configNetworkTime = Just (pin bad)}
                case built of
                    Left _ -> pure ()
                    Right _ -> expectationFailure "the pin was accepted"

-- | Pins that no era history is: each is the fixture with one fault.
malformed :: NetworkTime -> [(String, NetworkTime)]
malformed pinned =
    [
        ( "the first era does not start at the origin"
        , onNth 0 (\e -> e{eraStart = (eraStart e){boundSlot = 1}}) pinned
        )
    ,
        ( "a gap between two eras"
        , onNth
            2
            ( \e -> e{eraStart = (eraStart e){boundSlot = boundSlot (eraStart e) + 1}}
            )
            pinned
        )
    ,
        ( "an era that is open before the last"
        , onNth 0 (\e -> e{eraEnd = Nothing}) pinned
        )
    ,
        ( "an era that ends before it starts"
        , onNth
            2
            (\e -> e{eraEnd = fmap (\b -> b{boundTime = 0}) (eraEnd e)})
            pinned
        )
    , ("an epoch size of zero", onNth 1 (\e -> e{eraEpochSize = 0}) pinned)
    , ("a slot length of zero", onNth 3 (\e -> e{eraSlotLength = 0}) pinned)
    ,
        ( "an end epoch that does not follow from the slots"
        , onLast
            ( \e ->
                e{eraEnd = fmap (\b -> b{boundEpoch = boundEpoch b + 1}) (eraEnd e)}
            )
            pinned
        )
    ,
        ( "an end time that does not follow from the slots"
        , onLast
            ( \e -> e{eraEnd = fmap (\b -> b{boundTime = boundTime b + 1}) (eraEnd e)}
            )
            pinned
        )
    ]

-- ---------------------------------------------------------------------
-- The pinned material, read from the fixture

loadPinned :: IO NetworkTime
loadPinned =
    eitherDecodeFileStrict'
        ("test/fixtures/network-time" </> "preprod.json")
        >>= either fail (pure . networkTimeOf)

networkTimeOf :: Value -> NetworkTime
networkTimeOf v =
    NetworkTime
        { systemStart = number "system-start" v
        , systemEras = case [eraOf e | e <- listAt "eras" v] of
            first : rest -> first :| rest
            [] -> error "no eras"
        }
  where
    listAt key (Object o) | Just (Array xs) <- KM.lookup (Key.fromText key) o = V.toList xs
    listAt key _ = error ("no list " <> T.unpack key)
    eraOf e =
        EraSummary
            { eraStart = boundOf (field "start" e)
            , eraEnd = case field "end" e of
                Null -> Nothing
                b -> Just (boundOf b)
            , eraEpochSize = number "epoch-size" e
            , eraSlotLength = number "slot-length" e
            , eraSafeZone = number "safe-zone" e
            }
    boundOf b =
        EraBound
            { boundTime = number "time" b
            , boundSlot = number "slot" b
            , boundEpoch = number "epoch" b
            }
    field key (Object o) | Just x <- KM.lookup (Key.fromText key) o = x
    field key _ = error ("no field " <> T.unpack key)

-- | The pin with its last era edited.
onLast :: (EraSummary -> EraSummary) -> NetworkTime -> NetworkTime
onLast f time = onNth (NE.length (systemEras time) - 1) f time

-- | The pin with one era edited, counting from zero.
onNth
    :: Int -> (EraSummary -> EraSummary) -> NetworkTime -> NetworkTime
onNth n f time =
    time
        { systemEras =
            NE.fromList (zipWith pick [0 ..] (NE.toList (systemEras time)))
        }
  where
    pick i e = if i == n then f e else e

-- ---------------------------------------------------------------------
-- The genesis of Koios, edited

genesisRequest :: HttpRequest
genesisRequest =
    HttpRequest
        { httpMethod = Get
        , httpPath = "/genesis"
        , httpQuery = []
        , httpBody = NoBody
        }

-- | An koios over the recordings with the genesis answer edited.
providerEditedWith
    :: [Recording]
    -> Config
    -> (Value -> Value)
    -> IO Provider
providerEditedWith recordings config edit = do
    providerAnsweringWith config $ \request ->
        if request == genesisRequest
            then case recordedBody recordings genesisRequest >>= Aeson.decodeStrict' of
                Just rows ->
                    pure (Right (jsonResponse (LBS.toStrict (Aeson.encode (edit rows)))))
                Nothing -> error "no recorded genesis"
            else transportSend (transportOver recordings) request

setGenesis :: Text -> Value -> Value -> Value
setGenesis key new = onGenesis (KM.insert (Key.fromText key) new)

dropGenesis :: Text -> Value -> Value
dropGenesis key = onGenesis (KM.delete (Key.fromText key))

onGenesis :: (KM.KeyMap Value -> KM.KeyMap Value) -> Value -> Value
onGenesis f = \case
    Array rows -> Array (fmap row rows)
    other -> other
  where
    row = \case
        Object o -> Object (f o)
        other -> other

{- | An era with another epoch size and an end that still follows from its
slots: a different network, not a broken pin.
-}
resized :: Word64 -> EraSummary -> EraSummary
resized size era =
    era
        { eraEpochSize = size
        , eraEnd =
            fmap
                (\b -> b{boundEpoch = boundEpoch (eraStart era) + slots `div` size})
                (eraEnd era)
        }
  where
    slots = maybe 0 (\b -> boundSlot b - boundSlot (eraStart era)) (eraEnd era)

-- | An era with another slot length and an end that still follows from it.
slowed :: Word64 -> EraSummary -> EraSummary
slowed millis era =
    era
        { eraSlotLength = millis
        , eraEnd =
            fmap
                (\b -> b{boundTime = boundTime (eraStart era) + slots * millis})
                (eraEnd era)
        }
  where
    slots = maybe 0 (\b -> boundSlot b - boundSlot (eraStart era)) (eraEnd era)
