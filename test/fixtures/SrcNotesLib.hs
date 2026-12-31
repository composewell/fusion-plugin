-- | The functions that "SrcNotes" inlines. Compiled with -g1, so that their
-- unfoldings keep the source notes.
module SrcNotesLib (wrapped, describe) where

{-# NOINLINE total #-}
total :: Maybe Int -> Int
total = maybe 0 (+ 1)

{-# INLINE wrapped #-}
wrapped :: Int -> Int
wrapped n = total (Just n) + 1

{-# NOINLINE render #-}
render :: Show a => a -> a -> String
render x y = show x ++ show y

{-# INLINE describe #-}
describe :: Show a => a -> Int
describe x = length (render x x)
