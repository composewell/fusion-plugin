{-# LANGUAGE TemplateHaskellQuotes #-}

-- | A type listed twice in an IgnoreFuse list.
module BadFuseDuplicate where

import Fusion.Plugin.Types
import Types

{-# ANN bad (IgnoreFuse [''Sum, ''Sum]) #-}
bad :: Sum -> Int
bad (Sum1 a b) = a + b
bad (Sum2 a) = a
