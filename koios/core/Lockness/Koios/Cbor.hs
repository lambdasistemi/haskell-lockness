{- |
Module      : Lockness.Koios.Cbor
Description : Cutting a transaction's CBOR into the bytes of its parts
Copyright   : (c) lambdasistemi, 2026
License     : Apache-2.0

The bytes of a transaction's parts and of a body's outputs, exactly as the
received CBOR holds them. The reading itself is "Lockness.Seam.Body"; this
module is the name the Koios backend imports it by.
-}
module Lockness.Koios.Cbor
    ( Parts (..)
    , splitTransaction
    , Outputs (..)
    , bodyOutputs
    ) where

import Lockness.Seam.Body
    ( Outputs (..)
    , Parts (..)
    , bodyOutputs
    , splitTransaction
    )
