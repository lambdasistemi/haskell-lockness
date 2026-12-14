{-# LANGUAGE DataKinds #-}
{-# OPTIONS_GHC -fdefer-type-errors -Wno-deferred-type-errors #-}

{- |
Module      : Lockness.Seam.TypeErrors
Description : Code the typed interface must refuse to compile
Copyright   : (c) lambdasistemi, 2026
License     : Apache-2.0

Every definition of this module is compiled with deferred type errors: the
code an application must not be able to write is written here, and a type
error becomes an exception raised when the definition is evaluated. A test
evaluates each one and requires the type error, with its message; a
definition that evaluates without one is code the interface lets through.

Each refused definition has a control beside it, of the same shape and
without the fault, that must evaluate. A control that raised would mean the
module is refused for another reason.
-}
module Lockness.Seam.TypeErrors
    ( -- * Named points
      namedPointForAnyProfile
    , namedPointForLayerZero
    , namedPointForBinding
    , tipForAnyProfile
    , namedPointWithoutSnapshot
    , namedPointWithSnapshot

      -- * Evidence kinds
    , undeclaredKind
    , declaredKind
    , layerZeroKind
    , anyProfileKind
    , forgedEvidence
    , declaredEvidence
    , completenessWhenMembershipRequired
    , membershipWhenMembershipRequired
    , membershipWhenNothingRequired
    ) where

import Data.List.NonEmpty (NonEmpty)
import Lockness.Seam.Capability
import Lockness.Seam.Objects
import Lockness.Seam.Provider (Provider)
import Lockness.Seam.Reader

-- ---------------------------------------------------------------------
-- Named points

-- | Code written for a provider of any profile names a point to stand at.
namedPointForAnyProfile :: ChainPoint -> At p
namedPointForAnyProfile = atPoint

-- | Code written for a provider that reads at no named point names one.
namedPointForLayerZero :: ChainPoint -> At LayerZero
namedPointForLayerZero = atPoint

-- | Control: code written for a provider that reads at named points names one.
namedPointForBinding :: ChainPoint -> At ('Profile 'True ks)
namedPointForBinding = atPoint

-- | Control: code written for a provider of any profile stands at the tip.
tipForAnyProfile :: At p
tipForAnyProfile = atTip

-- | Code that required nothing reads at a named point.
namedPointWithoutSnapshot
    :: Provider
    -> Network
    -> ChainPoint
    -> OutputQuery
    -> IO (Either ProfileRefusal (Either ReadRefusal [OutputEntry]))
namedPointWithoutSnapshot provider network point query =
    withProvider needNothing network provider $ \reader ->
        fmap answerValue <$> outputs reader (atPoint point) query

-- | Control: code that required a snapshot reads at a named point.
namedPointWithSnapshot
    :: Provider
    -> Network
    -> ChainPoint
    -> OutputQuery
    -> IO (Either ProfileRefusal (Either ReadRefusal [OutputEntry]))
namedPointWithSnapshot provider network point query =
    withProvider needSnapshot network provider $ \reader ->
        fmap answerValue <$> outputs reader (atPoint point) query

-- ---------------------------------------------------------------------
-- Evidence kinds

type OnlyAddressMembership =
    'Profile 'True ('Kinds 'True 'False 'False 'False 'False 'False)

-- | Evidence of a kind the profile does not declare.
undeclaredKind
    :: Maybe (NonEmpty (Evidence OnlyAddressMembership Int)) -> [Int]
undeclaredKind = witnessOfKind SAddressCompleteness

-- | Control: evidence of the kind the profile declares.
declaredKind
    :: Maybe (NonEmpty (Evidence OnlyAddressMembership Int)) -> [Int]
declaredKind = witnessOfKind SAddressMembership

-- | Evidence of any kind from a profile that declares none.
layerZeroKind :: Maybe (NonEmpty (Evidence LayerZero Int)) -> [Int]
layerZeroKind = witnessOfKind SAddressMembership

-- | Evidence of a kind from a profile that is any profile.
anyProfileKind :: Maybe (NonEmpty (Evidence p Int)) -> [Int]
anyProfileKind = witnessOfKind SAddressMembership

-- | Evidence made out of nothing, for a profile that declares none.
forgedEvidence :: Evidence LayerZero Int
forgedEvidence = Evidence SAddressMembership 0

-- | Control: evidence made of a declared kind.
declaredEvidence :: Evidence OnlyAddressMembership Int
declaredEvidence = Evidence SAddressMembership 0

{- | Code that required address membership reads the witness of another
kind.
-}
completenessWhenMembershipRequired
    :: Provider
    -> Network
    -> OutputQuery
    -> IO (Either ProfileRefusal [TreeEvidence])
completenessWhenMembershipRequired provider network query =
    withProvider required network provider $ \reader ->
        either (const []) (witnessOfKind SAddressCompleteness . answerWitness)
            <$> outputs reader atTip query
  where
    required = andEvidence SAddressMembership needNothing

-- | Control: code that required address membership reads that witness.
membershipWhenMembershipRequired
    :: Provider
    -> Network
    -> OutputQuery
    -> IO (Either ProfileRefusal [TreeEvidence])
membershipWhenMembershipRequired provider network query =
    withProvider required network provider $ \reader ->
        either (const []) (witnessOfKind SAddressMembership . answerWitness)
            <$> outputs reader atTip query
  where
    required = andEvidence SAddressMembership needNothing

-- | Code that required nothing reads a witness.
membershipWhenNothingRequired
    :: Provider
    -> Network
    -> OutputQuery
    -> IO (Either ProfileRefusal [TreeEvidence])
membershipWhenNothingRequired provider network query =
    withProvider needNothing network provider $ \reader ->
        either (const []) (witnessOfKind SAddressMembership . answerWitness)
            <$> outputs reader atTip query
