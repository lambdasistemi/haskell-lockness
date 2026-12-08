{- |
Module      : Lockness.Seam
Description : Root of the Lockness chain-reading seam in Haskell
Copyright   : (c) lambdasistemi, 2026
License     : Apache-2.0

Root module of the Haskell encoding of the Lockness seam: the typed
interface an application uses to read the Cardano chain at a selected
point, whatever ledger provider serves it.

The seam itself is defined by Lockness. This module re-exports the objects
of its data format and their codecs.
-}
module Lockness.Seam
    ( module Lockness.Seam.Objects
    , module Lockness.Seam.Codec
    ) where

import Lockness.Seam.Codec
import Lockness.Seam.Objects
