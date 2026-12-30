{-# LANGUAGE TemplateHaskellQuotes #-}

-- | Hits that cost nothing at run time, and similar hits that cost time.
module ZeroCost where

import Control.Exception (try, throwIO, ErrorCall(..), SomeException)
import Data.IORef (IORef, writeIORef)
import GHC.Stack (HasCallStack)
import Unsafe.Coerce (unsafeCoerce)

import Fusion.Plugin.Types
import Types

-------------------------------------------------------------------------------
-- Functions that the fixtures call, GHC does not inline them
-------------------------------------------------------------------------------

{-# NOINLINE useMaybe #-}
useMaybe :: Maybe Int -> Int
useMaybe = maybe 0 (+ 1)

{-# NOINLINE addMaybe #-}
addMaybe :: Int -> Maybe Int -> Int
addMaybe n = maybe n (+ n)

{-# NOINLINE useAny #-}
useAny :: a -> Int
useAny x = x `seq` 1

{-# NOINLINE getBool #-}
getBool :: Int -> Bool
getBool = (> 5)

{-# NOINLINE withStack #-}
withStack :: HasCallStack => Int -> Int
withStack n = if n > 1000 then error "too big" else n + 1

{-# NOINLINE applyTo #-}
applyTo :: (Int -> Int) -> Int -> Int
applyTo f = f

-------------------------------------------------------------------------------
-- Constructors without fields
-------------------------------------------------------------------------------

-- A construction of Nothing is not reported.
{-# ANN nullary (PermitConstructions []) #-}
nullary :: Int -> Int
nullary n = useMaybe Nothing + n

-- The permitted Maybe covers only a construction without fields.
{-# ANN staleMaybe (PermitConstructions [''Maybe]) #-}
staleMaybe :: Int -> Int
staleMaybe n = useMaybe Nothing * n

-- A Forbid list reports it.
{-# ANN forbidMaybe (ForbidConstructions [''Maybe]) #-}
forbidMaybe :: Int -> Int
forbidMaybe n = useMaybe Nothing - n

-- Stop does not allocate, but Step has a Fuse annotation.
{-# ANN fusible (PermitConstructions []) #-}
fusible :: Int -> Int
fusible n = useAny (Stop :: Step Int Int) + n

-- GHC floats the constant Just 5 to a top-level binding, which is a static
-- closure, so its constructions are not reported.
{-# ANN staticJust (PermitConstructions []) #-}
staticJust :: Int -> Int
staticJust n = addMaybe n (Just 5)

-- The constructions in a top-level thunk are reported.
{-# ANN cafJust (PermitConstructions []) #-}
cafJust :: Int -> Int
cafJust n = useMaybe (Just 5) + n

-- A match is reported.
{-# ANN matchBool (PermitPatternMatches []) #-}
matchBool :: Int -> Int
matchBool n = if getBool n then 1 else 2

-------------------------------------------------------------------------------
-- UnsafeEquality
-------------------------------------------------------------------------------

{-# ANN coerce (PermitPatternMatches []) #-}
{-# ANN coerce (PermitConstructions []) #-}
coerce :: Int -> Word
coerce x = unsafeCoerce x + 1

-------------------------------------------------------------------------------
-- Cold code
-------------------------------------------------------------------------------

-- The error branch is cold.
{-# ANN coldError (PermitConstructions []) #-}
{-# ANN coldError (PermitTypeClasses []) #-}
coldError :: Int -> Int
coldError n =
    if n > 100 then error ("too big: " ++ show n) else useMaybe (Just n)

-- The call stack is a static closure, but the IP dictionary is passed at
-- every call, so the IP class is reported.
{-# ANN hotStack (PermitConstructions []) #-}
{-# ANN hotStack (PermitTypeClasses []) #-}
hotStack :: Int -> Int
hotStack n = withStack (n + 1)

-- The exception is caught for every element, so the throw is not cold.
{-# ANN caught (PermitConstructions []) #-}
caught :: Int -> IO Int
caught n = go 0 0

    where

    go :: Int -> Int -> IO Int
    go i acc
        | i >= n = return acc
        | otherwise = do
            r <- try (if even i then throwIO (ErrorCall "odd") else return i)
            go (i + 1) (acc + either (\(_ :: SomeException) -> 0) id r)

-- applyTo may catch the exception, so the throw is not cold.
{-# ANN lambdaArg (PermitConstructions []) #-}
lambdaArg :: Int -> Int
lambdaArg n = applyTo (\x -> if x > n then error "big" else x + 1) n

-- A loop without an exit is not cold.
{-# ANN noExit (PermitConstructions []) #-}
noExit :: IORef Int -> IO a
noExit ref = go 0

    where

    go i = writeIORef ref i >> go (i + 1)
