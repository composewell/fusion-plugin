{-# LANGUAGE TemplateHaskellQuotes #-}

-- | Two ModifyFuse annotations on one binding.
module BadFuseTwo where

import Fusion.Plugin.Types
import Types

{-# ANN bad (AddFuse [''Sum]) #-}
{-# ANN bad (IgnoreFuse [''Step]) #-}
bad :: Sum -> Int
bad (Sum1 a b) = a + b
bad (Sum2 a) = a
