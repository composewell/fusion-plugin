{-# LANGUAGE TemplateHaskellQuotes #-}

-- | Function names in the Permit lists.
module Callees where

import Data.IORef (IORef, readIORef)

import Fusion.Plugin.Types
import Types

-------------------------------------------------------------------------------
-- Functions that the fixtures call, GHC does not inline them
-------------------------------------------------------------------------------

{-# NOINLINE lookupRef #-}
lookupRef :: IORef Int -> Int -> IO (Maybe Int)
lookupRef ref n = do
    x <- readIORef ref
    return (if x > n then Just x else Nothing)

{-# NOINLINE useMaybe #-}
useMaybe :: Maybe Int -> Int
useMaybe = maybe 0 (+ 1)

{-# NOINLINE useAny #-}
useAny :: a -> Int
useAny x = x `seq` 1

-- GHC calls the worker $wsumPair
{-# NOINLINE sumPair #-}
sumPair :: (Int, Int) -> Maybe Int -> Int
sumPair (a, b) m = a + b + maybe 0 id m

{-# NOINLINE useMaybe2 #-}
useMaybe2 :: Maybe Int -> Int -> Int
useMaybe2 m k = maybe k (+ k) m

-------------------------------------------------------------------------------
-- Call boundaries
-------------------------------------------------------------------------------

-- The matches on the result of the IO call are at its call boundary.
{-# ANN ioCall (PermitPatternMatches []) #-}
ioCall :: IORef Int -> Int -> IO Int
ioCall ref n = do
    r <- lookupRef ref n
    case r of
        Just x -> return (x + 1)
        Nothing -> return 0

{-# ANN ioCallPermitted (PermitPatternMatches ['lookupRef]) #-}
ioCallPermitted :: IORef Int -> Int -> IO Int
ioCallPermitted ref n = do
    r <- lookupRef ref n
    case r of
        Just x -> return (x + 2)
        Nothing -> return 1

-- The Int is a field of the Just passed to useMaybe.
{-# ANN pureCall (PermitConstructions ['useMaybe]) #-}
pureCall :: Int -> Int
pureCall n = useMaybe (Just (n + 1))

-- The Just is passed to the worker of sumPair.
{-# ANN workerCall (PermitConstructions ['sumPair]) #-}
workerCall :: Int -> Int
workerCall n = sumPair (n, n) (Just n)

-- m is passed only to useMaybe2.
{-# ANN letBound (PermitConstructions ['useMaybe2]) #-}
letBound :: Int -> Int
letBound n =
    let m = Just (n * 2)
    in useMaybe2 m 1 + useMaybe2 m 2

-- Step has a Fuse annotation.
{-# ANN fusibleCall (PermitConstructions ['useAny]) #-}
fusibleCall :: Int -> Int
fusibleCall n = useAny (Stop :: Step Int Int) * n

{-# ANN staleFunction (PermitConstructions ['useAny]) #-}
staleFunction :: Int -> Int
staleFunction n = n * 3 + 1
