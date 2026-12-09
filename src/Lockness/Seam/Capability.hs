{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}
{-# OPTIONS_GHC -Wno-redundant-constraints #-}

{- |
Module      : Lockness.Seam.Capability
Description : The capability profile of a session, at the type level
Copyright   : (c) lambdasistemi, 2026
License     : Apache-2.0

A provider declares a capability profile (a point binding, the evidence
kinds it serves and whether it walks a lineage). This module reflects that
declaration into a type: a session is typed by the profile its provider
declared, so code written for any provider cannot assume a snapshot or
evidence, and code that requires either states it in its type.

The declaration arrives as data. It becomes a type through the singletons
of this module ('SProfile'), never through knowing which provider it came
from. Whether a provider covers a request is not part of the profile; it is
the run-time @not-covered@ refusal.

The evidence kinds of a profile are a set, one flag per kind, so that a
declared set is a type and a membership test is a type family
('Declared') that is a type error, with a message, when the kind is not
declared.
-}
module Lockness.Seam.Capability
    ( -- * The profile as a type
      Profile (..)
    , Kinds (..)
    , NoKinds
    , LayerZero

      -- * Singletons
    , SBool (..)
    , SKind (..)
    , SKinds (..)
    , SProfile (..)
    , kindValue
    , declaredKinds

      -- * What a profile declares
    , Flag
    , Declared
    , Declares

      -- * Evidence of a declared kind
    , Evidence (..)
    , evidenceKind
    , evidencePayload
    , witnessOfKind
    , declare

      -- * Requirements
    , Requirement (..)
    , SRequirement (..)
    , Satisfies
    , needNothing
    , needSnapshot
    , andSnapshot
    , andEvidence
    , SetSnapshot
    , SetEvidence
    , SomeRequirement (..)
    , someRequirement
    , Capability (..)
    , Dict (..)
    , satisfy
    , noKinds

      -- * Reflecting a declaration
    , DeclarationFault (..)
    , BindingOf
    , Declaration (..)
    , reflectSession
    ) where

import Data.Kind (Constraint, Type)
import Data.List.NonEmpty (NonEmpty (..))
import GHC.TypeLits (ErrorMessage (..), TypeError)
import Lockness.Seam.Objects
    ( Binding (..)
    , CapabilityProfile (..)
    , ChainPoint
    , EvidenceKind (..)
    , Session (..)
    )

-- ---------------------------------------------------------------------
-- The profile as a type

{- | The set of evidence kinds a profile declares: one flag per kind, in
the order of 'EvidenceKind'.
-}
data Kinds
    = -- | A set of evidence kinds, as a type.
      Kinds Bool Bool Bool Bool Bool Bool

{- | A capability profile: whether sessions are bound to a point, and the
evidence kinds served. A profile that does not bind points serves none.
-}
data Profile
    = -- | A profile of a provider, as a type: whether it binds points and the evidence kinds it serves.
      Profile Bool Kinds

-- | No evidence kind.
type NoKinds = 'Kinds 'False 'False 'False 'False 'False 'False

-- | The profile of a provider that binds nothing and serves no evidence.
type LayerZero = 'Profile 'False NoKinds

-- ---------------------------------------------------------------------
-- Singletons

-- | The value of a type-level boolean.
data SBool (b :: Bool) where
    -- | the value of the type-level true
    STrue :: SBool 'True
    -- | the value of the type-level false
    SFalse :: SBool 'False

-- | The value of a type-level evidence kind.
data SKind (k :: EvidenceKind) where
    -- | address membership
    SAddressMembership :: SKind 'AddressMembership
    -- | address completeness
    SAddressCompleteness :: SKind 'AddressCompleteness
    -- | asset membership
    SAssetMembership :: SKind 'AssetMembership
    -- | asset completeness
    SAssetCompleteness :: SKind 'AssetCompleteness
    -- | the protocol parameters
    SProtocolParameters :: SKind 'ProtocolParametersKind
    -- | the era history
    SEraHistory :: SKind 'EraHistoryKind

-- | The value of a set of evidence kinds.
data SKinds (ks :: Kinds) where
    -- | a flag for each evidence kind, in the order of the kinds
    SKinds
        :: SBool a
        -> SBool b
        -> SBool c
        -> SBool d
        -> SBool e
        -> SBool f
        -> SKinds ('Kinds a b c d e f)

{- | The value of a profile. A profile that binds no point has no evidence
kind: the type has no other inhabitant.
-}
data SProfile (p :: Profile) where
    -- | a profile that binds no point
    SUnbound :: SProfile ('Profile 'False NoKinds)
    -- | a profile that binds points and declares the given kinds
    SBound :: SKinds ks -> SProfile ('Profile 'True ks)

-- | The evidence kind a singleton stands for.
kindValue :: SKind k -> EvidenceKind
kindValue = \case
    SAddressMembership -> AddressMembership
    SAddressCompleteness -> AddressCompleteness
    SAssetMembership -> AssetMembership
    SAssetCompleteness -> AssetCompleteness
    SProtocolParameters -> ProtocolParametersKind
    SEraHistory -> EraHistoryKind

-- ---------------------------------------------------------------------
-- What a profile declares

-- | Whether a set of kinds holds a kind.
type family Flag (k :: EvidenceKind) (ks :: Kinds) :: Bool where
    Flag 'AddressMembership ('Kinds a _ _ _ _ _) = a
    Flag 'AddressCompleteness ('Kinds _ b _ _ _ _) = b
    Flag 'AssetMembership ('Kinds _ _ c _ _ _) = c
    Flag 'AssetCompleteness ('Kinds _ _ _ d _ _) = d
    Flag 'ProtocolParametersKind ('Kinds _ _ _ _ e _) = e
    Flag 'EraHistoryKind ('Kinds _ _ _ _ _ f) = f

{- | 'True' when the profile declares the kind. For a profile that does not
declare it the family is a type error naming the kind.
-}
type family Declared (k :: EvidenceKind) (p :: Profile) :: Bool where
    Declared k ('Profile _ ks) = DeclaredFlag k (Flag k ks)

type family DeclaredFlag (k :: EvidenceKind) (flag :: Bool) :: Bool where
    DeclaredFlag _ 'True = 'True
    DeclaredFlag k 'False =
        TypeError
            ( 'Text "the profile does not declare evidence of kind "
                ':<>: 'ShowType k
            )

{- | The constraint of code that uses evidence of a kind: the profile of the
session declares it. Code written for any profile, or for a profile that
does not declare the kind, does not satisfy it.
-}
type Declares (k :: EvidenceKind) (p :: Profile) =
    Declared k p ~ 'True

-- ---------------------------------------------------------------------
-- Evidence of a declared kind

{- | Evidence of one kind, of a kind the profile declares. There is no value
of a kind the profile does not declare, so there is none at all for a
profile that declares no evidence.
-}
data Evidence (p :: Profile) (a :: Type) where
    -- | evidence of a kind the profile declares, with its payload
    Evidence :: (Declares k p) => SKind k -> a -> Evidence p a

-- | The kind of the evidence.
evidenceKind :: Evidence p a -> EvidenceKind
evidenceKind (Evidence kind _) = kindValue kind

-- | The evidence as the provider served it.
evidencePayload :: Evidence p a -> a
evidencePayload (Evidence _ payload) = payload

instance (Eq a) => Eq (Evidence p a) where
    left == right =
        evidenceKind left == evidenceKind right
            && evidencePayload left == evidencePayload right

instance (Show a) => Show (Evidence p a) where
    showsPrec precedence evidence =
        showParen (precedence > 10) $
            showString "Evidence "
                . showsPrec 11 (evidenceKind evidence)
                . showChar ' '
                . showsPrec 11 (evidencePayload evidence)

{- | The evidence of a declared kind, from a witness. Written for a session
whose profile declares the kind; for any other it does not type-check.
-}
witnessOfKind
    :: (Declares k p)
    => SKind k
    -> Maybe (NonEmpty (Evidence p a))
    -> [a]
witnessOfKind kind =
    foldMap
        ( foldMap
            ( \evidence ->
                [ evidencePayload evidence
                | evidenceKind evidence == kindValue kind
                ]
            )
        )

{- | Evidence of a kind given as data, when the profile declares it. The
profile is a value here, so this is the run-time side of 'Evidence'.
-}
declare :: SProfile p -> EvidenceKind -> a -> Maybe (Evidence p a)
declare profile kind payload = case profile of
    SUnbound -> Nothing
    SBound (SKinds a b c d e f) -> case kind of
        AddressMembership -> only a (Evidence SAddressMembership payload)
        AddressCompleteness -> only b (Evidence SAddressCompleteness payload)
        AssetMembership -> only c (Evidence SAssetMembership payload)
        AssetCompleteness -> only d (Evidence SAssetCompleteness payload)
        ProtocolParametersKind -> only e (Evidence SProtocolParameters payload)
        EraHistoryKind -> only f (Evidence SEraHistory payload)
  where
    only :: SBool flag -> ((flag ~ 'True) => x) -> Maybe x
    only STrue x = Just x
    only SFalse _ = Nothing

-- ---------------------------------------------------------------------
-- Requirements

{- | What a consumer requires of a session: a snapshot (a binding to a
point) and evidence kinds.
-}
data Requirement
    = -- | A requirement on a provider, as a type.
      Requirement Bool Kinds

-- | The value of a requirement.
data SRequirement (r :: Requirement) where
    -- | a snapshot flag and the kinds required
    SRequirement
        :: SBool snapshot -> SKinds ks -> SRequirement ('Requirement snapshot ks)

-- | The requirement of nothing: any provider satisfies it.
needNothing :: SRequirement ('Requirement 'False NoKinds)
needNothing = SRequirement SFalse noKinds

-- | The requirement of a snapshot.
needSnapshot :: SRequirement ('Requirement 'True NoKinds)
needSnapshot = SRequirement STrue noKinds

-- | no evidence kind
noKinds :: SKinds NoKinds
noKinds = SKinds SFalse SFalse SFalse SFalse SFalse SFalse

-- | The requirement with a snapshot as well.
type family SetSnapshot (r :: Requirement) :: Requirement where
    SetSnapshot ('Requirement _ ks) = 'Requirement 'True ks

-- | the requirement with a snapshot required as well
andSnapshot :: SRequirement r -> SRequirement (SetSnapshot r)
andSnapshot (SRequirement _ ks) = SRequirement STrue ks

-- | The requirement with evidence of a kind as well.
type family SetEvidence (k :: EvidenceKind) (r :: Requirement) :: Requirement where
    SetEvidence k ('Requirement s ks) = 'Requirement s (SetKind k ks)

type family SetKind (k :: EvidenceKind) (ks :: Kinds) :: Kinds where
    SetKind 'AddressMembership ('Kinds _ b c d e f) =
        'Kinds 'True b c d e f
    SetKind 'AddressCompleteness ('Kinds a _ c d e f) =
        'Kinds a 'True c d e f
    SetKind 'AssetMembership ('Kinds a b _ d e f) = 'Kinds a b 'True d e f
    SetKind 'AssetCompleteness ('Kinds a b c _ e f) =
        'Kinds a b c 'True e f
    SetKind 'ProtocolParametersKind ('Kinds a b c d _ f) =
        'Kinds a b c d 'True f
    SetKind 'EraHistoryKind ('Kinds a b c d e _) = 'Kinds a b c d e 'True

-- | the requirement with one more evidence kind required
andEvidence
    :: SKind k -> SRequirement r -> SRequirement (SetEvidence k r)
andEvidence kind (SRequirement snapshot (SKinds a b c d e f)) =
    SRequirement snapshot $ case kind of
        SAddressMembership -> SKinds STrue b c d e f
        SAddressCompleteness -> SKinds a STrue c d e f
        SAssetMembership -> SKinds a b STrue d e f
        SAssetCompleteness -> SKinds a b c STrue e f
        SProtocolParameters -> SKinds a b c d STrue f
        SEraHistory -> SKinds a b c d e STrue

-- | A requirement given as data.
data SomeRequirement where
    -- | a requirement whose type is hidden
    SomeRequirement :: SRequirement r -> SomeRequirement

{- | A requirement from data: whether a snapshot is required and the
evidence kinds required.
-}
someRequirement :: Bool -> [EvidenceKind] -> SomeRequirement
someRequirement snapshot kinds =
    withSBool snapshot $ \s ->
        withKinds kinds $ \ks -> SomeRequirement (SRequirement s ks)

{- | The constraint a profile must meet for code that requires what the
requirement names: the point binding when a snapshot is required, and each
evidence kind required.
-}
type family Satisfies (r :: Requirement) (p :: Profile) :: Constraint where
    Satisfies ('Requirement s ns) ('Profile b ds) =
        ( Cover s b
        , Cover (Flag 'AddressMembership ns) (Flag 'AddressMembership ds)
        , Cover (Flag 'AddressCompleteness ns) (Flag 'AddressCompleteness ds)
        , Cover (Flag 'AssetMembership ns) (Flag 'AssetMembership ds)
        , Cover (Flag 'AssetCompleteness ns) (Flag 'AssetCompleteness ds)
        , Cover
            (Flag 'ProtocolParametersKind ns)
            (Flag 'ProtocolParametersKind ds)
        , Cover (Flag 'EraHistoryKind ns) (Flag 'EraHistoryKind ds)
        )

type family Cover (needed :: Bool) (offered :: Bool) :: Constraint where
    Cover 'False _ = ()
    Cover 'True offered = (offered ~ 'True)

-- | A capability a requirement names and a declaration lacks.
data Capability
    = -- | the profile does not bind points
      SnapshotNotDeclared
    | -- | the profile does not serve the kind
      EvidenceNotDeclared EvidenceKind
    deriving stock (Eq, Show)

-- | A constraint held as a value.
data Dict (c :: Constraint) where
    -- | a constraint that holds, as a value
    Dict :: (c) => Dict c

-- | Every capability that is missing, or nothing missing.
data Missing a
    = Lacking (NonEmpty Capability)
    | Holds a

instance Functor Missing where
    fmap f = \case
        Lacking missing -> Lacking missing
        Holds a -> Holds (f a)

instance Applicative Missing where
    pure = Holds
    Lacking left <*> Lacking right = Lacking (left <> right)
    Lacking left <*> Holds _ = Lacking left
    Holds _ <*> Lacking right = Lacking right
    Holds f <*> Holds a = Holds (f a)

{- | Decide a requirement against a declaration: the proof that the profile
satisfies it, or every capability that is missing, snapshot first and then
the evidence kinds in the order of 'EvidenceKind'.
-}
satisfy
    :: SRequirement r
    -> SBool b
    -> SKinds ks
    -> Either (NonEmpty Capability) (Dict (Satisfies r ('Profile b ks)))
satisfy
    (SRequirement snapshot (SKinds n1 n2 n3 n4 n5 n6))
    binds
    (SKinds d1 d2 d3 d4 d5 d6) =
        case combine
            <$> cover SnapshotNotDeclared snapshot binds
            <*> cover (missing AddressMembership) n1 d1
            <*> cover (missing AddressCompleteness) n2 d2
            <*> cover (missing AssetMembership) n3 d3
            <*> cover (missing AssetCompleteness) n4 d4
            <*> cover (missing ProtocolParametersKind) n5 d5
            <*> cover (missing EraHistoryKind) n6 d6 of
            Lacking lacking -> Left lacking
            Holds dict -> Right dict
      where
        missing = EvidenceNotDeclared

combine
    :: Dict c0
    -> Dict c1
    -> Dict c2
    -> Dict c3
    -> Dict c4
    -> Dict c5
    -> Dict c6
    -> Dict (c0, c1, c2, c3, c4, c5, c6)
combine Dict Dict Dict Dict Dict Dict Dict = Dict

cover
    :: Capability
    -> SBool needed
    -> SBool offered
    -> Missing (Dict (Cover needed offered))
cover _ SFalse _ = Holds Dict
cover _ STrue STrue = Holds Dict
cover capability STrue SFalse = Lacking (capability :| [])

-- ---------------------------------------------------------------------
-- Reflecting a declaration

-- | A declaration that contradicts itself.
data DeclarationFault
    = -- | the profile lists a kind more than once
      EvidenceListedTwice EvidenceKind
    | -- | the profile binds no point and lists evidence kinds
      EvidenceWithoutBinding
    | -- | the session is bound exactly when its profile binds points
      BindingContradictsProfile
    deriving stock (Eq, Show)

{- | What a bound session holds: the point it is bound to, and nothing when
the profile binds none.
-}
type family BindingOf (p :: Profile) :: Type where
    BindingOf ('Profile 'True _) = ChainPoint
    BindingOf ('Profile 'False _) = ()

-- | The declaration of a session: its profile as a type, and its binding.
data Declaration where
    -- | a profile and the binding that agrees with it
    Declaration :: SProfile p -> BindingOf p -> Declaration

{- | The profile a session declares, as a type, or why the declaration is
not one: a kind listed twice, evidence without a binding, a binding that
does not agree with the profile.
-}
reflectSession :: Session -> Either DeclarationFault Declaration
reflectSession Session{sessionBinding, sessionProfile} =
    case [k | k <- profileEvidence, count k > (1 :: Int)] of
        k : _ -> Left (EvidenceListedTwice k)
        [] -> case (profileBindsPoints, sessionBinding) of
            (True, Bound point) ->
                Right $
                    withKinds profileEvidence $
                        \kinds -> Declaration (SBound kinds) point
            (False, Unbound)
                | null profileEvidence -> Right (Declaration SUnbound ())
                | otherwise -> Left EvidenceWithoutBinding
            _ -> Left BindingContradictsProfile
  where
    CapabilityProfile{profileBindsPoints, profileEvidence} = sessionProfile
    count k = length (filter (== k) profileEvidence)

withSBool :: Bool -> (forall b. SBool b -> r) -> r
withSBool True k = k STrue
withSBool False k = k SFalse

withKinds :: [EvidenceKind] -> (forall ks. SKinds ks -> r) -> r
withKinds kinds k =
    withSBool (AddressMembership `elem` kinds) $ \a ->
        withSBool (AddressCompleteness `elem` kinds) $ \b ->
            withSBool (AssetMembership `elem` kinds) $ \c ->
                withSBool (AssetCompleteness `elem` kinds) $ \d ->
                    withSBool (ProtocolParametersKind `elem` kinds) $ \e ->
                        withSBool (EraHistoryKind `elem` kinds) $ \f ->
                            k (SKinds a b c d e f)

-- | The value of a type-level boolean.
sBool :: SBool b -> Bool
sBool = \case
    STrue -> True
    SFalse -> False

-- | The evidence kinds a profile declares, in the order of 'EvidenceKind'.
declaredKinds :: SProfile p -> [EvidenceKind]
declaredKinds = \case
    SUnbound -> []
    SBound (SKinds a b c d e f) ->
        [ kind
        | (kind, flag) <-
            [ (AddressMembership, sBool a)
            , (AddressCompleteness, sBool b)
            , (AssetMembership, sBool c)
            , (AssetCompleteness, sBool d)
            , (ProtocolParametersKind, sBool e)
            , (EraHistoryKind, sBool f)
            ]
        , flag
        ]
