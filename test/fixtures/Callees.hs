{-# LANGUAGE TemplateHaskellQuotes #-}

-- | PermitCalls annotations.
module Callees where

import Data.IORef (IORef, readIORef)
import Data.Word (Word8)
import Foreign.Ptr (Ptr)
import System.IO (Handle, hGetBufSome)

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
{-# ANN ioCall (ForbidConstructions []) #-}
{-# ANN ioCall (ForbidTypeClasses []) #-}
ioCall :: IORef Int -> Int -> IO Int
ioCall ref n = do
    r <- lookupRef ref n
    case r of
        Just x -> return (x + 1)
        Nothing -> return 0

{-# ANN ioCallPermitted (PermitPatternMatches []) #-}
{-# ANN ioCallPermitted (PermitCalls ['lookupRef]) #-}
{-# ANN ioCallPermitted (ForbidConstructions []) #-}
{-# ANN ioCallPermitted (ForbidTypeClasses []) #-}
ioCallPermitted :: IORef Int -> Int -> IO Int
ioCallPermitted ref n = do
    r <- lookupRef ref n
    case r of
        Just x -> return (x + 2)
        Nothing -> return 1

-- The Int is a field of the Just passed to useMaybe.
{-# ANN pureCall (PermitConstructions []) #-}
{-# ANN pureCall (PermitCalls ['useMaybe]) #-}
{-# ANN pureCall (ForbidPatternMatches []) #-}
{-# ANN pureCall (ForbidTypeClasses []) #-}
pureCall :: Int -> Int
pureCall n = useMaybe (Just (n + 1))

-- The Just is passed to the worker of sumPair.
{-# ANN workerCall (PermitConstructions []) #-}
{-# ANN workerCall (PermitCalls ['sumPair]) #-}
{-# ANN workerCall (ForbidPatternMatches []) #-}
{-# ANN workerCall (ForbidTypeClasses []) #-}
workerCall :: Int -> Int
workerCall n = sumPair (n, n) (Just n)

-- m is passed only to useMaybe2.
{-# ANN letBound (PermitConstructions []) #-}
{-# ANN letBound (PermitCalls ['useMaybe2]) #-}
{-# ANN letBound (ForbidPatternMatches []) #-}
{-# ANN letBound (ForbidTypeClasses []) #-}
letBound :: Int -> Int
letBound n =
    let m = Just (n * 2)
    in useMaybe2 m 1 + useMaybe2 m 2

-- The code calls hGetBufSome1, which hGetBufSome renames with a cast.
{-# ANN readHandle (PermitConstructions []) #-}
{-# ANN readHandle (PermitPatternMatches []) #-}
{-# ANN readHandle (PermitCalls ['hGetBufSome]) #-}
{-# ANN readHandle (ForbidTypeClasses []) #-}
readHandle :: Handle -> Ptr Word8 -> Int -> IO Int
readHandle h buf n = do
    k <- hGetBufSome h buf (n + 1)
    return (k + n)

-- The same hits without the PermitCalls annotation.
{-# ANN readHandleForbidden (PermitConstructions []) #-}
{-# ANN readHandleForbidden (PermitPatternMatches []) #-}
{-# ANN readHandleForbidden (ForbidTypeClasses []) #-}
readHandleForbidden :: Handle -> Ptr Word8 -> Int -> IO Int
readHandleForbidden h buf n = do
    k <- hGetBufSome h buf (n + 2)
    return (k + n)

-- Step has a Fuse annotation.
{-# ANN fusibleCall (PermitConstructions []) #-}
{-# ANN fusibleCall (PermitCalls ['useAny]) #-}
{-# ANN fusibleCall (ForbidPatternMatches []) #-}
{-# ANN fusibleCall (ForbidTypeClasses []) #-}
fusibleCall :: Int -> Int
fusibleCall n = useAny (Stop :: Step Int Int) * n

{-# ANN staleFunction (PermitConstructions []) #-}
{-# ANN staleFunction (PermitCalls ['useAny]) #-}
{-# ANN staleFunction (ForbidPatternMatches []) #-}
{-# ANN staleFunction (ForbidTypeClasses []) #-}
staleFunction :: Int -> Int
staleFunction n = n * 3 + 1

-- A forbidden type is allowed at the permitted calls.
{-# ANN forbidCall (ForbidConstructions [''Maybe]) #-}
{-# ANN forbidCall (PermitCalls ['useMaybe]) #-}
{-# ANN forbidCall (ForbidPatternMatches []) #-}
{-# ANN forbidCall (ForbidTypeClasses []) #-}
forbidCall :: Int -> Int
forbidCall n = useMaybe (Just (n + 2))

-- No forbidden type occurs at the calls to useAny.
{-# ANN forbidStale (ForbidConstructions [''Maybe]) #-}
{-# ANN forbidStale (ForbidPatternMatches []) #-}
{-# ANN forbidStale (ForbidTypeClasses []) #-}
{-# ANN forbidStale (PermitCalls ['useAny]) #-}
forbidStale :: Int -> Int
forbidStale n = useAny (n + 7)

-- A PermitCalls annotation without a Permit list does not permit anything.
{-# ANN callsOnly (PermitCalls ['useMaybe]) #-}
callsOnly :: Int -> Int
callsOnly n = useMaybe (Just (n + 3))

-- The constructions are checked without an annotation for them.
{-# ANN defaultKinds (PermitPatternMatches []) #-}
defaultKinds :: Int -> Int
defaultKinds n = useAny (Just (n + 4))

-- All kinds are checked, and nothing is permitted.
{-# ANN checkOnly CheckFusion #-}
checkOnly :: Int -> Int
checkOnly n = useAny (Just (n + 5))

{-# ANN checkPermitted CheckFusion #-}
{-# ANN checkPermitted (PermitCalls ['useAny]) #-}
checkPermitted :: Int -> Int
checkPermitted n = useAny (Just (n + 6))

