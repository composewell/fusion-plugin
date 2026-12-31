{-# LANGUAGE TemplateHaskellQuotes #-}

-- | With -g1 and verbose=2, the plugin prints the source notes of each hit
-- that an entry of a Permit list permits. The hits come from the code that
-- is inlined from "SrcNotesLib", so the notes point to that module.
module SrcNotes where

import Fusion.Plugin.Types
import SrcNotesLib (wrapped, describe)

{-# ANN viaLib (PermitConstructions [''Maybe]) #-}
{-# NOINLINE viaLib #-}
viaLib :: Int -> Int
viaLib n = wrapped n * 2

{-# ANN viaClass (PermitTypeClasses [''Show]) #-}
{-# NOINLINE viaClass #-}
viaClass :: Int -> Int
viaClass x = describe x * 2
