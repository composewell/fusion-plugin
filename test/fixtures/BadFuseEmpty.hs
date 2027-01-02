{-# LANGUAGE TemplateHaskellQuotes #-}

-- | An AddFuse annotation without any types.
module BadFuseEmpty where

import Fusion.Plugin.Types
import Types

{-# ANN bad (AddFuse []) #-}
bad :: Sum -> Int
bad (Sum1 a b) = a + b
bad (Sum2 a) = a
