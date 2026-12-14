{-# LANGUAGE TemplateHaskell #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

{- |
This module imports every exposed module of the library, of its public Koios
sublibrary and of its private Koios implementation, and nothing else of the
library. While it is compiled, the compiler is asked two things.

First, which modules this module imports: the answer is a value the spec
compares with the exposed modules of the Cabal file, so a module that becomes
exposed without being imported here fails the comparison, and a probe of the
wrong modules cannot pass for a probe of the right ones.

Second, whether each name of two lists is in scope through those imports: a
name that none of the exposed modules exports is not found. The first list
holds the names of the sessions version one of the format had: none is in
scope. The second is the control: names the library is meant to export, all
in scope, so that a lookup that finds nothing because it is broken cannot pass
for the absence of a session.

Limit: the compiler is asked about the names listed here. A name of a session
that is missing from the list and leaks through an exposed module is not found
by this check.
-}
module Lockness.SeamSpec (spec) where

import Data.List (isSuffixOf, sort)
import Language.Haskell.TH
    ( lookupTypeName
    , lookupValueName
    , thisModule
    )
import Language.Haskell.TH.Syntax
    ( Module (..)
    , ModuleInfo (..)
    , lift
    , modString
    , reifyModule
    )
import Lockness.Koios
import Lockness.Koios.Address
import Lockness.Koios.Cbor
import Lockness.Koios.Client
import Lockness.Koios.Config
import Lockness.Koios.Http
import Lockness.Koios.Parameters
import Lockness.Koios.Provider
import Lockness.Koios.Read
import Lockness.Koios.Submit
import Lockness.Koios.Submitter
import Lockness.Koios.Time
import Lockness.Koios.Transport
import Lockness.Koios.Wire
import Lockness.KoiosSpec (exposedModules, stanzaNamed, stanzasOf)
import Lockness.Seam
import Lockness.Seam.Body
import Lockness.Seam.Capability
import Lockness.Seam.Codec
import Lockness.Seam.Objects
import Lockness.Seam.Provider
import Lockness.Seam.Reader
import Lockness.Seam.UniqueToken
import Lockness.Submit
import Test.Hspec (Spec, describe, it, runIO, shouldBe, shouldSatisfy)

{- | The modules of the library this module imports, as the compiler says,
sorted. The spec of the Koios backend is a module of the test suite, imported
for its reading of the Cabal file, and is not one of the library.
-}
imported :: [String]
imported =
    $( do
        ModuleInfo imports <- thisModule >>= reifyModule
        lift
            ( sort
                [ modString name
                | Module _ name <- imports
                , take 9 (modString name) == "Lockness."
                , not ("Spec" `isSuffixOf` modString name)
                ]
            )
     )

-- | Each name, as a value or as a type, and whether the compiler found it.
inScope :: [(String, Bool)]
inScope =
    $( do
        let ask name = do
                value <- lookupValueName name
                type' <- lookupTypeName name
                pure (name, not (null value) || not (null type'))
        found <-
            mapM
                ask
                [ -- the session of version one
                  "Acquisition"
                , "AcquireAt"
                , "AtLatest"
                , "RequestAcquire"
                , "acquireNetwork"
                , "acquireAt"
                , "acquisitionCodec"
                , "providerAcquire"
                , "Session"
                , "sessionId"
                , "sessionNetwork"
                , "sessionBinding"
                , "sessionProfile"
                , "sessionCodec"
                , "reflectSession"
                , "Binding"
                , "BindingOf"
                , "Bound"
                , "Unbound"
                , "SessionEndedRefusal"
                , "RefuseSessionEnded"
                , "sessionEndedRefusalCodec"
                , "endedSessionId"
                , "ForeignSession"
                , "Exchange"
                , "exchangeRelease"
                , "exchangeOutputs"
                , "openSession"
                , "OpenRefusal"
                , "RefusedAcquisition"
                , "AcquiredElsewhere"
                , "Seam"
                , "seamId"
                , "seamNetwork"
                , "seamPoint"
                , "boundPoint"
                , "answerSession"
                , "withSession"
                , "releaseSession"
                , -- the control
                  "withProvider"
                , "Provider"
                , "providerOutputs"
                , "providerProfile"
                , "providerPoints"
                , "Reader"
                , "ReadAt"
                , "AtPoint"
                , "AtTip"
                , "atPoint"
                , "atTip"
                , "OperationAnswer"
                , "profileRequestCodec"
                , "refusalCodec"
                , "koiosProvider"
                , "koiosProviderVia"
                ]
        lift found
     )

-- | The names of a session of version one.
sessionNames :: [String]
sessionNames = takeWhile (/= "withProvider") (map fst inScope)

-- | The names the library exports.
controlNames :: [String]
controlNames = dropWhile (/= "withProvider") (map fst inScope)

spec :: Spec
spec =
    describe "Lockness.Seam" $ do
        it "links against the test suite" $
            (1 + 1 :: Int) `shouldBe` 2
        describe "surface" $ do
            cabal <- runIO (lines <$> readFile "haskell-lockness.cabal")
            let stanzas = stanzasOf cabal
                exposed =
                    sort
                        ( concatMap
                            (exposedModules . (`stanzaNamed` stanzas))
                            ["library", "library koios", "library koios-core"]
                        )
            it "the probe imports exactly the exposed modules of the Cabal file" $
                imported `shouldBe` exposed
            it
                "the exposed modules are the three libraries and more than the root module"
                $ length exposed `shouldSatisfy` (> 15)
            it "no name of a session is in scope through any exposed module" $
                [name | (name, True) <- inScope, name `elem` sessionNames]
                    `shouldBe` []
            it "every name of the control is in scope through the exposed modules" $
                [name | (name, False) <- inScope, name `elem` controlNames]
                    `shouldBe` []
            it
                "the lists are not empty, so a lookup that finds nothing cannot pass"
                $ do
                    length sessionNames `shouldSatisfy` (> 30)
                    length controlNames `shouldSatisfy` (> 10)
