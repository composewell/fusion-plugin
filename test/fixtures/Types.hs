-- | Types imported by the other fixtures.
module Types where

import Fusion.Plugin.Types

data Step s a = Yield a s | Stop
{-# ANN type Step Fuse #-}

data Sum = Sum1 Int Int | Sum2 Int
{-# ANN type Sum Fuse #-}
