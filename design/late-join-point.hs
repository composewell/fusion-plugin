-- Example 2 of README.md in this directory. Compile with:
--
-- ghc -O2 -fdicts-strict -fspec-constr-recursive=16 -fmax-worker-args=16
--     -fplugin=Fusion.Plugin late-join-point.hs
--
-- and run "./late-join-point 1000000 +RTS -s", with and without
-- -fplugin-opt=Fusion.Plugin:fuse-late.
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ExistentialQuantification #-}
{-# LANGUAGE MonoLocalBinds #-}
module Main (main) where

import System.Environment (getArgs)
import GHC.Types (SPEC(..))
import Fusion.Plugin.Types (Fuse(..))

data Step s a = Yield a s | Skip s | Stop
{-# ANN type Step Fuse #-}

data Stream m a = forall s. Stream (() -> s -> m (Step s a)) s

data FStep s b = Partial !s | Done !b
{-# ANN type FStep Fuse #-}

data Fold m a b =
    forall s. Fold
        (s -> a -> m (FStep s b)) (m (FStep s b)) (s -> m b) (s -> m b)

data EnumToState a = EnumToInit | EnumToYield !a | EnumToStop
{-# ANN type EnumToState Fuse #-}

{-# INLINE [1] enumFromTo' #-}
enumFromTo' :: Monad m => Int -> Int -> Stream m Int
enumFromTo' from to = Stream step EnumToInit

    where

    {-# INLINE [0] step #-}
    step _ EnumToInit =
        return $
            if to <= from
            then if to < from then Stop else Yield from EnumToStop
            else
                let !next = from + 1
                 in if next > to
                    then Yield from EnumToStop
                    else Skip $ EnumToYield from
    step _ (EnumToYield x) =
        return $
            if x <= to - 1
            then Yield x (EnumToYield (x + 1))
            else Yield x EnumToStop
    step _ EnumToStop = return Stop

{-# INLINE [1] fold #-}
fold :: Monad m => Fold m a b -> Stream m a -> m b
fold (Fold fstep begin _ final) (Stream step state) = do
    res <- begin
    case res of
        Partial fs -> go SPEC fs state
        Done b -> return b

    where

    go !_ !fs st = do
        r <- step () st
        case r of
            Yield x s -> do
                res <- fstep fs x
                case res of
                    Done b -> return b
                    Partial fs1 -> go SPEC fs1 s
            Skip s -> go SPEC fs s
            Stop -> final fs

{-# INLINE plainSum #-}
plainSum :: Monad m => Fold m Int Int
plainSum =
    Fold (\s x -> return (Partial (s + x))) (return (Partial 0)) return return

{-# INLINE [1] groupsWhile #-}
data GroupByState st fs a
    = GroupingInit st
    | GroupingDo st !fs
    | GroupingInitWith st !a
    | GroupingDoWith st !fs !a
    | GroupingDone
{-# ANN type GroupByState Fuse #-}

groupsWhile :: Monad m
    => (a -> a -> Bool)
    -> Fold m a b
    -> Stream m a
    -> Stream m b
groupsWhile cmp (Fold fstep initial _ final) (Stream step state) =
    Stream stepOuter (GroupingInit state)

    where

    {-# INLINE [0] stepOuter #-}
    stepOuter _ (GroupingInit st) = do
        res <- initial
        return
            $ case res of
                  Partial s -> Skip $ GroupingDo st s
                  Done b -> Yield b $ GroupingInit st
    stepOuter gst (GroupingDo st fs) = do
        res <- step (gst) st
        case res of
            Yield x s -> do
                r <- fstep fs x
                case r of
                    Partial fs1 -> go SPEC x s fs1
                    Done b -> return $ Yield b (GroupingInit s)
            Skip s -> return $ Skip $ GroupingDo s fs
            Stop -> final fs >> return Stop

        where

        go !_ prev stt !acc = do
            res <- step (gst) stt
            case res of
                Yield x s -> do
                    if cmp prev x
                    then do
                        r <- fstep acc x
                        case r of
                            Partial fs1 -> go SPEC prev s fs1
                            Done b -> return $ Yield b (GroupingInit s)
                    else do
                        r <- final acc
                        return $ Yield r (GroupingInitWith s x)
                Skip s -> go SPEC prev s acc
                Stop -> do
                    r <- final acc
                    return $ Yield r GroupingDone
    stepOuter _ (GroupingInitWith st x) = do
        res <- initial
        return
            $ case res of
                  Partial s -> Skip $ GroupingDoWith st s x
                  Done b -> Yield b $ GroupingInitWith st x
    stepOuter gst (GroupingDoWith st fs prev) = do
        res <- fstep fs prev
        case res of
            Partial fs1 -> go SPEC st fs1
            Done b -> return $ Yield b (GroupingInit st)

        where

        go !_ stt !acc = do
            res <- step (gst) stt
            case res of
                Yield x s -> do
                    if cmp prev x
                    then do
                        r <- fstep acc x
                        case r of
                            Partial fs1 -> go SPEC s fs1
                            Done b -> return $ Yield b (GroupingInit s)
                    else do
                        r <- final acc
                        return $ Yield r (GroupingInitWith s x)
                Skip s -> go SPEC s acc
                Stop -> do
                    r <- final acc
                    return $ Yield r GroupingDone
    stepOuter _ GroupingDone = return Stop


{-# NOINLINE groups #-}
groups :: Int -> IO Int
groups n = fold plainSum $ groupsWhile (==) plainSum $ enumFromTo' 1 n

main :: IO ()
main = do
    [ns] <- getArgs
    r <- groups (read ns)
    print r
