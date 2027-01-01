{-# LANGUAGE TemplateHaskellQuotes #-}

-- | A PermitCalls annotation without any function.
module BadCallsEmpty where

import Fusion.Plugin.Types

{-# NOINLINE useInt #-}
useInt :: Int -> Int
useInt = (+ 1)

{-# ANN badCalls (PermitConstructions []) #-}
{-# ANN badCalls (PermitCalls []) #-}
badCalls :: Int -> Int
badCalls n = useInt (n * 2)
