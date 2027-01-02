{-# LANGUAGE MagicHash #-}
{-# LANGUAGE TemplateHaskellQuotes #-}

-- | An unboxed type in a Permit list without the inspect-unboxed option.
module BadUnboxed where

import GHC.Exts (Int#)

import Fusion.Plugin.Types

{-# ANN badUnboxed (PermitConstructions [''Int#]) #-}
badUnboxed :: Int -> Int
badUnboxed n = n + 1
