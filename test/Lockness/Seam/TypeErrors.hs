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
    ( -- * Point binding
      pointOfAnySession
    , pointOfUnbound
    , pointOfBound
    , pointWithoutSnapshot
    , pointWithSnapshot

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
import Lockness.Seam.Session

-- ---------------------------------------------------------------------
-- Point binding

-- | Code written for a session of any profile reads its bound point.
pointOfAnySession :: Seam p -> ChainPoint
pointOfAnySession = boundPoint

-- | Code written for a session that binds no point reads its bound point.
pointOfUnbound :: Seam LayerZero -> ChainPoint
pointOfUnbound = boundPoint

-- | Control: code written for a session that binds points reads its point.
pointOfBound :: Seam ('Profile 'True ks) -> ChainPoint
pointOfBound = boundPoint

-- | Code that required nothing reads the bound point.
pointWithoutSnapshot
    :: Provider -> Acquisition -> IO (Either OpenRefusal ChainPoint)
pointWithoutSnapshot provider acquisition =
    openSession needNothing provider acquisition $ \seam ->
        pure (boundPoint seam)

-- | Control: code that required a snapshot reads the bound point.
pointWithSnapshot
    :: Provider -> Acquisition -> IO (Either OpenRefusal ChainPoint)
pointWithSnapshot provider acquisition =
    openSession needSnapshot provider acquisition $ \seam ->
        pure (boundPoint seam)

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
    -> Acquisition
    -> OutputsRequest
    -> IO (Either OpenRefusal [TreeEvidence])
completenessWhenMembershipRequired provider acquisition request =
    openSession required provider acquisition $ \seam ->
        either (const []) (witnessOfKind SAddressCompleteness . answerWitness)
            <$> outputs seam request
  where
    required = andEvidence SAddressMembership needNothing

-- | Control: code that required address membership reads that witness.
membershipWhenMembershipRequired
    :: Provider
    -> Acquisition
    -> OutputsRequest
    -> IO (Either OpenRefusal [TreeEvidence])
membershipWhenMembershipRequired provider acquisition request =
    openSession required provider acquisition $ \seam ->
        either (const []) (witnessOfKind SAddressMembership . answerWitness)
            <$> outputs seam request
  where
    required = andEvidence SAddressMembership needNothing

-- | Code that required nothing reads a witness.
membershipWhenNothingRequired
    :: Provider
    -> Acquisition
    -> OutputsRequest
    -> IO (Either OpenRefusal [TreeEvidence])
membershipWhenNothingRequired provider acquisition request =
    openSession needNothing provider acquisition $ \seam ->
        either (const []) (witnessOfKind SAddressMembership . answerWitness)
            <$> outputs seam request
