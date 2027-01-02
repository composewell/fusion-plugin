{-# LANGUAGE TemplateHaskellQuotes #-}

-- | The local functions are too big for GHC to inline on its own, and it does
-- not unbox the arguments because the types have two constructors. The types
-- are eliminated only if the plugin inlines the functions.
module Fused where

import Fusion.Plugin.Types
import Types

{-# ANN fused (ForbidPatternMatches [''Sum]) #-}
{-# ANN fused (ForbidConstructions [''Sum]) #-}
{-# ANN fused (ForbidTypeClasses []) #-}
fused :: Int -> Int -> Int
fused x y = consume (Sum1 x y) + consume (Sum2 y) + consume (Sum1 y x)

    where

    consume (Sum1 a b) = sum [a..b] * product [b..a] + sum [a..x]
    consume (Sum2 a) = product [a..x] * sum [y..a] + product [a..y]

-- Fusible only in the annotated function
data Local = Local1 Int Int | Local2 Int

{-# ANN addFuse (AddFuse [''Local]) #-}
{-# ANN addFuse (ForbidPatternMatches [''Local]) #-}
{-# ANN addFuse (ForbidConstructions [''Local]) #-}
{-# ANN addFuse (ForbidTypeClasses []) #-}
addFuse :: Int -> Int -> Int
addFuse x y =
    consume (Local1 x y) + consume (Local2 y) + consume (Local1 y x)

    where

    consume (Local1 a b) = sum [a..b] * product [b..a] + sum [a..x]
    consume (Local2 a) = product [a..x] * sum [y..a] + product [a..y]
