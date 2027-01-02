{-# LANGUAGE TemplateHaskellQuotes #-}
{-# LANGUAGE TypeFamilies #-}

-- | A data family in a Forbid list matches the constructors of its
-- instances.
module DataFamily where

import Fusion.Plugin.Types

data family Pair a

data instance Pair Int = PairInt Int Int

-- Lazy in the pair, so that GHC passes the pair and does not unbox it.
{-# NOINLINE usePair #-}
usePair :: Pair Int -> Int -> Int
usePair p k = if k > 0 then (case p of PairInt a b -> a + b) else 0

{-# ANN familyCons (ForbidConstructions [''Pair]) #-}
{-# ANN familyCons (ForbidPatternMatches []) #-}
{-# ANN familyCons (ForbidTypeClasses []) #-}
familyCons :: Int -> Int
familyCons n = usePair (PairInt n (n + 1)) n
