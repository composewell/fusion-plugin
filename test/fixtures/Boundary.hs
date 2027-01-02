{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE TemplateHaskellQuotes #-}

-- | The result of a binding is its output boundary, which is reported only
-- with inspect-boundaries.
module Boundary where

import Fusion.Plugin.Types

-- The result is built in the tail of the binding.
{-# ANN wrap (PermitConstructions []) #-}
{-# ANN wrap (ForbidPatternMatches []) #-}
{-# ANN wrap (ForbidTypeClasses []) #-}
{-# NOINLINE wrap #-}
wrap :: Int -> Maybe Int
wrap n = Just (n + 1)

-- GHC defines wrapIO as a cast of a generated binding.
{-# ANN wrapIO (PermitConstructions []) #-}
{-# ANN wrapIO (ForbidPatternMatches []) #-}
{-# ANN wrapIO (ForbidTypeClasses []) #-}
{-# NOINLINE wrapIO #-}
wrapIO :: Int -> IO (Maybe Int)
wrapIO n = return (Just (n + 1))

-- The result is built in the join point at the exit of the loop. The state
-- of the loop is boxed and passed to the jump, which is not the result.
{-# ANN lastOf (PermitConstructions []) #-}
{-# ANN lastOf (ForbidPatternMatches []) #-}
{-# ANN lastOf (ForbidTypeClasses []) #-}
{-# NOINLINE lastOf #-}
lastOf :: Int -> Maybe Int
lastOf n = go 0 0

    where

    go !i !x
        | i > n = if i == 0 then Nothing else Just x
        | otherwise = go (i + 1) (x + i)

-- The permitted types occur only in the result, so they are redundant.
{-# ANN staleResult (PermitConstructions [''Maybe, ''Int]) #-}
{-# ANN staleResult (ForbidPatternMatches []) #-}
{-# ANN staleResult (ForbidTypeClasses []) #-}
{-# NOINLINE staleResult #-}
staleResult :: Int -> Maybe Int
staleResult n = Just (n * 2)
