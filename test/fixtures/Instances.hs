{-# LANGUAGE DeriveFunctor #-}
{-# LANGUAGE StandaloneDeriving #-}

-- | Instance methods and recursive bindings.
module Instances where

import Types

-- Derived methods are not reported.
deriving instance Functor Pair
deriving instance Eq a => Eq (Pair a)
data Clause a = Clause (Pair a) deriving (Eq, Functor)

-- The methods that are written here are reported, the ones filled in from the
-- class defaults are not.
newtype W a = W (Int -> Pair a)

instance Functor W where
    fmap f w = w >>= (return . f)

instance Applicative W where
    pure x = W (\_ -> Pair x x)
    (<*>) = apW

instance Monad W where
    W g >>= k = W (\i -> case g i of Pair a _ -> let W h = k a in h i)

-- Not recursive, but the instances above refer to it.
apW :: W (a -> b) -> W a -> W b
apW mf mx = do { f <- mf; x <- mx; return (f x) }

class Size f where
    size :: f a -> Int
    size2 :: f a -> Int
    size2 x = size x + size x

instance Size W where
    size (W g) = case g 1 of Pair _ _ -> 2

-- Recursive, not reported.
data Tree a = Leaf (Pair a) | Node (Tree a) (Tree a)

instance Functor Tree where
    fmap f (Leaf (Pair a b)) = Leaf (Pair (f a) (f b))
    fmap f (Node l r) = Node (fmap f l) (fmap f r)

instance Size Tree where
    size (Leaf _) = 1
    size (Node l r) = size l + size r

withSignature :: Pair Int -> Int -> Int
withSignature (Pair a b) n =
    if n > 0 then withSignature (Pair b a) (n - 1) else a

mutual1, mutual2 :: Pair Int -> Int -> Int
mutual1 p n = if n == 0 then 1 else mutual2 p (n - 1)
mutual2 p n = if n == 0 then 0 else mutual1 p (n - 1)

-- Reported, INLINE works for a recursive function without a signature.
noSignature (Pair a b) n =
    if n > (0 :: Int) then noSignature (Pair b a) (n - 1) else (a :: Int)
