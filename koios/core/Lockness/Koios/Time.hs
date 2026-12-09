{- |
Module      : Lockness.Koios.Time
Description : A pinned era history, and the genesis it must agree with
Copyright   : (c) lambdasistemi, 2026
License     : Apache-2.0

The network time is answered from an era history pinned in the
configuration, because Koios has no answer for it. Two checks keep that
from being a guess. 'pinFault' says whether the pinned eras are an era
history at all: they start at the origin, follow one another without a gap,
and each era's end follows from its start, its slots, its slot length and
its epoch size. 'genesisFault' says whether the pin describes the network
the service serves: its network, its system start and the slot length and
epoch size of the current era must be those of the genesis Koios states.
-}
module Lockness.Koios.Time
    ( pinFault
    , genesisFault
    ) where

import Control.Applicative ((<|>))
import Data.Aeson (Value (..))
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KM
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE
import Data.Scientific (Scientific, base10Exponent)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Vector qualified as V
import Lockness.Seam.Objects

{- | Why a pinned era history is not one, or nothing when it is. Checked when
the provider is built.
-}
pinFault :: NetworkTime -> Maybe Text
pinFault NetworkTime{systemEras = first :| rest} =
    firstFault (originFault : activeFault : eraFaults)
  where
    eras = first : rest
    -- an era of no length is part of a pin only before the active era
    noLength era = eraEnd era == Just (eraStart era)
    activeFault
        | noLength (last eras) =
            Just "the last era has no length: a pin needs an active era"
        | or
            (zipWith (\a b -> noLength b && not (noLength a)) eras (drop 1 eras)) =
            Just "an era of no length comes after an era with length"
        | otherwise = Nothing
    originFault
        | eraStart first /= EraBound 0 0 0 =
            Just "the first era does not start at the origin"
        | otherwise = Nothing
    eraFaults =
        zipWith joinFault eras (drop 1 eras)
            <> map shapeFault eras
    joinFault era next = case eraEnd era of
        Just end
            | end == eraStart next -> Nothing
            | otherwise -> Just "an era does not end where the next one starts"
        Nothing -> Just "an era other than the last has no end"
    shapeFault era
        | eraEpochSize era == 0 = Just "an era has an epoch size of zero"
        | eraSlotLength era == 0 = Just "an era has a slot length of zero"
        | Just end <- eraEnd era =
            let slots = toInteger (boundSlot end) - toInteger (boundSlot (eraStart era))
                millis = toInteger (boundTime end) - toInteger (boundTime (eraStart era))
                epochs = toInteger (boundEpoch end) - toInteger (boundEpoch (eraStart era))
                size = toInteger (eraEpochSize era)
            in  if slots < 0
                    then Just "an era ends before it starts"
                    else
                        if millis /= slots * toInteger (eraSlotLength era)
                            then Just "the end time of an era does not follow from its slots"
                            else
                                if slots `mod` size /= 0 || epochs /= slots `div` size
                                    then Just "the end epoch of an era does not follow from its slots"
                                    else Nothing
        | otherwise = Nothing
    firstFault = foldr (<|>) Nothing

{- | Why the genesis Koios states disagrees with the pin, or nothing when it
agrees. The body is the answer of @\/genesis@.
-}
genesisFault :: Network -> NetworkTime -> Value -> Maybe Text
genesisFault (Network magic) pinned body = case body of
    Array rows | (Object o : _) <- V.toList rows -> check o
    _ -> Just "Koios states no genesis"
  where
    current = NE.last (systemEras pinned)
    check o =
        case number o "networkmagic" of
            Nothing -> Just "Koios states no network magic"
            Just m
                | m /= fromIntegral magic ->
                    Just
                        ( "Koios serves the network "
                            <> shown m
                            <> ", not the network "
                            <> T.pack (show magic)
                        )
                | otherwise -> case number o "systemstart" of
                    Nothing -> Just "Koios states no system start"
                    Just s
                        | s * 1000 /= fromIntegral (systemStart pinned) ->
                            Just "the pinned system start differs from the genesis of Koios"
                        | otherwise -> case number o "slotlength" of
                            Nothing -> Just "Koios states no slot length"
                            Just l
                                | l * 1000 /= fromIntegral (eraSlotLength current) ->
                                    Just "the pinned slot length differs from the genesis of Koios"
                                | otherwise -> case number o "epochlength" of
                                    Nothing -> Just "Koios states no epoch size"
                                    Just e
                                        | e /= fromIntegral (eraEpochSize current) ->
                                            Just "the pinned epoch size differs from the genesis of Koios"
                                        | otherwise -> Nothing
    shown :: Scientific -> Text
    shown = T.pack . show

{- | A number the genesis states, as a number or as the text of one. Nothing
when it is absent or is neither, or has an exponent no genesis has.
-}
number :: KM.KeyMap Value -> Text -> Maybe Scientific
number o key = case KM.lookup (Key.fromText key) o of
    Just (Number n) -> bounded n
    Just (String t) | [(n, "")] <- reads (T.unpack t) -> bounded n
    _ -> Nothing
  where
    bounded n
        | abs (base10Exponent n) > 100 = Nothing
        | otherwise = Just n
