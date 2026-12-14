{-# LANGUAGE TemplateHaskell #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

{- |
Module      : Lockness.Koios.Surface
Description : Which names the public Koios module brings into scope
Copyright   : (c) lambdasistemi, 2026
License     : Apache-2.0

This module imports @Lockness.Koios@ and nothing else of the Koios backend.
While it is compiled, the compiler is asked whether each name of a list is
in scope: a name that the public module does not export is not found. The
answers are a value the spec reads.

Limit: the compiler is asked about the names listed here, those the public
module is meant to export and those of the private implementation. A name
of the private implementation that is missing from the list and leaks
through the public module is not found by this check.
-}
module Lockness.Koios.Surface
    ( inScope
    ) where

import Data.Maybe (isJust)
import Language.Haskell.TH (lookupTypeName, lookupValueName)
import Language.Haskell.TH.Syntax (lift)
import Lockness.Koios

{- | Each name of the list, as a value or as a type, and whether the compiler
found it in scope through @import Lockness.Koios@.
-}
inScope :: [(String, Bool)]
inScope =
    $( do
        let ask name = do
                value <- lookupValueName name
                type' <- lookupTypeName name
                pure (name, any isJust [value, type'])
        found <-
            mapM
                ask
                [ "koiosProvider"
                , "defaultConfig"
                , "Config"
                , "configNetwork"
                , "configBaseUrl"
                , "configPageSize"
                , "configPageCeiling"
                , "configNetworkTime"
                , "configTokenFile"
                , "PinnedNetworkTime"
                , "pinnedNetwork"
                , "pinnedTime"
                , "koiosProviderVia"
                , "Transport"
                , "transportSend"
                , "HttpRequest"
                , "HttpResponse"
                , "HttpMethod"
                , "httpMethod"
                , "httpPath"
                , "httpQuery"
                , "httpBody"
                , "RequestBody"
                , "JsonBody"
                , "CborBody"
                , "httpStatus"
                , "httpHeaders"
                , "httpResponseBody"
                , "httpTransport"
                , "renderAddress"
                , "splitTransaction"
                , "bodyOutputs"
                , "single"
                , "paged"
                ]
        lift found
     )
