{-# LANGUAGE TemplateHaskellQuotes #-}

-- | The functions of the Fused fixture without fusion.
module Unfused where

import Fusion.Plugin.Types
import Types

{-# ANN noFuse NoFuse #-}
{-# ANN noFuse (ForbidConstructions [''Sum]) #-}
noFuse :: Int -> Int -> Int
noFuse x y = consume (Sum1 x y) + consume (Sum2 y) + consume (Sum1 y x)

    where

    consume (Sum1 a b) = sum [a..b] * product [b..a] + sum [a..x]
    consume (Sum2 a) = product [a..x] * sum [y..a] + product [a..y]

{-# ANN noFuseTypes (NoFuseTypes [''Sum]) #-}
{-# ANN noFuseTypes (ForbidConstructions [''Sum]) #-}
noFuseTypes :: Int -> Int -> Int
noFuseTypes x y = consume (Sum1 x y) + consume (Sum2 y) + consume (Sum1 y x)

    where

    consume (Sum1 a b) = sum [a..b] * product [b..a] + sum [a..x]
    consume (Sum2 a) = product [a..x] * sum [y..a] + product [a..y]

data Local = Local1 Int Int | Local2 Int

-- The type is not annotated, and there is no FuseTypes annotation.
{-# ANN notFusible (ForbidConstructions [''Local]) #-}
notFusible :: Int -> Int -> Int
notFusible x y =
    consume (Local1 x y) + consume (Local2 y) + consume (Local1 y x)

    where

    consume (Local1 a b) = sum [a..b] * product [b..a] + sum [a..x]
    consume (Local2 a) = product [a..x] * sum [y..a] + product [a..y]
