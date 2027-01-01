{-# LANGUAGE TemplateHaskellQuotes #-}

-- | A function name in a Permit list.
module BadPermitFunction where

import Fusion.Plugin.Types

{-# NOINLINE useInt #-}
useInt :: Int -> Int
useInt = (+ 1)

{-# ANN badCalls (PermitConstructions ['useInt]) #-}
badCalls :: Int -> Int
badCalls n = useInt (n * 2)
