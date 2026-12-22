{-# LANGUAGE CPP #-}
{-# LANGUAGE ExistentialQuantification #-}
{-# LANGUAGE TemplateHaskellQuotes #-}

-- | Types and functions imported by the other fixtures.
module Types where

import Fusion.Plugin.Types

data A = A Int Int
{-# ANN type A Fuse #-}

data B = B Int Int
{-# ANN type B Fuse #-}

data Pair a = Pair a a
{-# ANN type Pair Fuse #-}

data Step s a = Yield a s | Stop
{-# ANN type Step Fuse #-}

data Sum = Sum1 Int Int | Sum2 Int
{-# ANN type Sum Fuse #-}

-- Not annotated, only the Step in it is.
data Stream m a = forall s. Stream (s -> m (Step s a)) s

impNone, impInline, impNoInline, impOpaque :: A -> Int
impNone (A x _) = x + 1

{-# INLINE impInline #-}
impInline (A x _) = x + 2

{-# NOINLINE impNoInline #-}
impNoInline (A x _) = x + 3

#if __GLASGOW_HASKELL__ >= 904
{-# OPAQUE impOpaque #-}
#else
{-# NOINLINE impOpaque #-}
#endif
impOpaque (A x _) = x + 4

-- Used in the ModifiedFuse fixture
impShared, impRestricted, impFuseNothing :: A -> Int
impShared (A x _) = x + 5
impRestricted (A x _) = x + 6

{-# ANN impFuseNothing (FuseOnly []) #-}
impFuseNothing (A x _) = x + 7

impAB, impIgnoreA :: A -> B -> Int
impAB (A x _) (B y _) = x + y

{-# ANN impIgnoreA (IgnoreFuse [''A]) #-}
impIgnoreA (A x _) (B y _) = x * y
