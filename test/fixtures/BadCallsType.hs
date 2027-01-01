{-# LANGUAGE TemplateHaskellQuotes #-}

-- | A type name in a PermitCalls annotation.
module BadCallsType where

import Fusion.Plugin.Types

{-# NOINLINE useInt #-}
useInt :: Int -> Int
useInt = (+ 1)

{-# ANN badCalls (PermitConstructions []) #-}
{-# ANN badCalls (PermitCalls [''Int]) #-}
badCalls :: Int -> Int
badCalls n = useInt (n * 2)
