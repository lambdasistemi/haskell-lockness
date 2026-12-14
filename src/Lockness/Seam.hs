{- |
Module      : Lockness.Seam
Description : Root of the Lockness chain-reading seam in Haskell
Copyright   : (c) lambdasistemi, 2026
License     : Apache-2.0

Root module of the Haskell encoding of the Lockness seam: the typed
interface an application uses to read the Cardano chain at a selected
point or at the tip, whatever ledger provider serves it. The seam keeps no
session: every read names its network and, for a state read, its point.

The seam itself is defined by Lockness. This module re-exports the objects
of its data format and their codecs, the capability profile a provider
declares, the provider interface and the reader typed by that profile, the
reading of a transaction body and the walk of the history of a unique token.
-}
module Lockness.Seam
    ( module Lockness.Seam.Objects
    , module Lockness.Seam.Body
    , module Lockness.Seam.UniqueToken
    , module Lockness.Seam.Codec
    , module Lockness.Seam.Capability
    , module Lockness.Seam.Provider
    , module Lockness.Seam.Reader
    ) where

import Lockness.Seam.Body
import Lockness.Seam.Capability
import Lockness.Seam.Codec
import Lockness.Seam.Objects
import Lockness.Seam.Provider
import Lockness.Seam.Reader
import Lockness.Seam.UniqueToken
