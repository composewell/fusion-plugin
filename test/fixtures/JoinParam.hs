{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE TemplateHaskellQuotes #-}
-- Without worker/wrapper, GHC passes a partial application of getNext to
-- the join point of the loop, as it does for a specialization.
{-# OPTIONS_GHC -fno-worker-wrapper #-}

-- | An action passed to the join point of a loop, which only calls it.
module JoinParam where

import Fusion.Plugin.Types

{-# NOINLINE getNext #-}
getNext :: Int -> Int -> IO Int
getNext lim x =
    if x > lim then error ("too big: " ++ show x) else return (x + 1)

{-# NOINLINE runAction #-}
runAction :: (Int -> IO Int) -> Int -> IO Int
runAction f = f

-- | GHC makes go a join point, with the action as a parameter.
{-# INLINE loop #-}
loop
    :: ((Int -> IO Int) -> Int -> IO Int)
    -> (Int -> IO Int) -> Int -> IO Int
loop call act n = go act n 0

    where

    go f !i !acc
        | i <= n - 1000 = return acc
        | otherwise = do
            r <- call f i
            go f (i - 1) (acc + r)

-- The loop calls the partial application of getNext, so the throw in
-- getNext is cold.
{-# ANN calledPap (PermitConstructions [''Int]) #-}
{-# ANN calledPap (PermitTypeClasses []) #-}
{-# ANN calledPap (ForbidPatternMatches []) #-}
calledPap :: Int -> IO Int
calledPap n = loop id (getNext n) n

-- The loop calls the lambda, so the throw in getNext is cold.
{-# ANN calledLambda (PermitConstructions [''Int]) #-}
{-# ANN calledLambda (PermitTypeClasses []) #-}
{-# ANN calledLambda (ForbidPatternMatches []) #-}
calledLambda :: Int -> IO Int
calledLambda n = loop id (\x -> getNext n (x * 2)) n

-- The loop passes the action to runAction, which may catch the exception,
-- so the throw is not cold.
{-# ANN escaped (PermitConstructions [''Int]) #-}
{-# ANN escaped (PermitTypeClasses []) #-}
{-# ANN escaped (ForbidPatternMatches []) #-}
escaped :: Int -> IO Int
escaped n = loop runAction (getNext n) n
