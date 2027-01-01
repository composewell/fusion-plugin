{-# LANGUAGE TemplateHaskellQuotes #-}

-- | A PermitCalls annotation without a Permit list.
module BadCallsForbid where

import Fusion.Plugin.Types

{-# NOINLINE useInt #-}
useInt :: Int -> Int
useInt = (+ 1)

{-# ANN badCalls (ForbidConstructions [''Maybe]) #-}
{-# ANN badCalls (PermitCalls ['useInt]) #-}
badCalls :: Int -> Int
badCalls n = useInt (n * 2)
