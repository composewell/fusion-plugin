{-# LANGUAGE TemplateHaskellQuotes #-}

-- | A function name in a Forbid list.
module BadFunction where

import Fusion.Plugin.Types

{-# NOINLINE useInt #-}
useInt :: Int -> Int
useInt = (+ 1)

{-# ANN badFunction (ForbidConstructions ['useInt]) #-}
badFunction :: Int -> Int
badFunction n = useInt (n * 2)
