{-# LANGUAGE RankNTypes #-}

-- | Which types in a signature are reported.
module Signatures where

import Data.Functor.Identity (Identity)
import Types

newtype StateT s m a = StateT (s -> m (a, s))

-- Mutually recursive types. A walk that visits all the paths through these
-- does not finish in a reasonable time.
data R0 = R0 R1 R2 R3 R4 R5 R6 R7 R8 R9 R10 R11
data R1 = R1 R0 R2 R3 R4 R5 R6 R7 R8 R9 R10 R11
data R2 = R2 R0 R1 R3 R4 R5 R6 R7 R8 R9 R10 R11
data R3 = R3 R0 R1 R2 R4 R5 R6 R7 R8 R9 R10 R11
data R4 = R4 R0 R1 R2 R3 R5 R6 R7 R8 R9 R10 R11
data R5 = R5 R0 R1 R2 R3 R4 R6 R7 R8 R9 R10 R11
data R6 = R6 R0 R1 R2 R3 R4 R5 R7 R8 R9 R10 R11
data R7 = R7 R0 R1 R2 R3 R4 R5 R6 R8 R9 R10 R11
data R8 = R8 R0 R1 R2 R3 R4 R5 R6 R7 R9 R10 R11
data R9 = R9 R0 R1 R2 R3 R4 R5 R6 R7 R8 R10 R11
data R10 = R10 R0 R1 R2 R3 R4 R5 R6 R7 R8 R9 R11
data R11 = R11 R0 R1 R2 R3 R4 R5 R6 R7 R8 R9 R10

-- Reported

consumeM :: Monad m => Stream m a -> m Int
consumeM _ = return 1

consumeIO :: Stream IO a -> IO Int
consumeIO _ = return 1

produce :: Monad m => a -> Stream m a
produce _ = Stream (\_ -> return Stop) ()

transform :: Monad m => Stream m a -> Stream m a
transform s = s

nestedMaybe :: Maybe (Maybe A) -> Int
nestedMaybe _ = 1

nestedTuple :: Int -> (Int, (Int, A))
nestedTuple n = (n, (n, A n n))

stateIdentity :: Int -> StateT Int Identity A
stateIdentity n = StateT (\s -> return (A n n, s))

nestedForall :: Int -> (forall a. Show a => a -> A -> Int)
nestedForall n = \_ _ -> n

-- Not reported, the type is only the result of an effect

effectIO :: Int -> IO A
effectIO n = return (A n n)

effectM :: Monad m => Int -> m A
effectM n = return (A n n)

effectStateT :: Monad m => Int -> StateT Int m A
effectStateT n = StateT (\s -> return (A n n, s))

effectArg :: IO A -> Int
effectArg _ = 1

-- Not reported, no fusible type

recursiveTypes :: R0 -> Int
recursiveTypes _ = 1
