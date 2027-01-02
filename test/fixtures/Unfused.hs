{-# LANGUAGE TemplateHaskellQuotes #-}

-- | The functions of the Fused fixture without fusion.
module Unfused where

import Fusion.Plugin.Types
import Types

{-# ANN fuseNothing (FuseOnly []) #-}
{-# ANN fuseNothing (ForbidConstructions [''Sum]) #-}
{-# ANN fuseNothing (ForbidPatternMatches []) #-}
{-# ANN fuseNothing (ForbidTypeClasses []) #-}
fuseNothing :: Int -> Int -> Int
fuseNothing x y = consume (Sum1 x y) + consume (Sum2 y) + consume (Sum1 y x)

    where

    consume (Sum1 a b) = sum [a..b] * product [b..a] + sum [a..x]
    consume (Sum2 a) = product [a..x] * sum [y..a] + product [a..y]

{-# ANN ignoreFuse (IgnoreFuse [''Sum]) #-}
{-# ANN ignoreFuse (ForbidConstructions [''Sum]) #-}
{-# ANN ignoreFuse (ForbidPatternMatches []) #-}
{-# ANN ignoreFuse (ForbidTypeClasses []) #-}
ignoreFuse :: Int -> Int -> Int
ignoreFuse x y = consume (Sum1 x y) + consume (Sum2 y) + consume (Sum1 y x)

    where

    consume (Sum1 a b) = sum [a..b] * product [b..a] + sum [a..x]
    consume (Sum2 a) = product [a..x] * sum [y..a] + product [a..y]

data Local = Local1 Int Int | Local2 Int

-- The type is not annotated, and there is no AddFuse annotation.
{-# ANN notFusible (ForbidConstructions [''Local]) #-}
{-# ANN notFusible (ForbidPatternMatches []) #-}
{-# ANN notFusible (ForbidTypeClasses []) #-}
notFusible :: Int -> Int -> Int
notFusible x y =
    consume (Local1 x y) + consume (Local2 y) + consume (Local1 y x)

    where

    consume (Local1 a b) = sum [a..b] * product [b..a] + sum [a..x]
    consume (Local2 a) = product [a..x] * sum [y..a] + product [a..y]

-- FuseOnly does not use the Fuse annotation of Sum, so only Local is
-- eliminated.
{-# ANN onlyLocal (FuseOnly [''Local]) #-}
{-# ANN onlyLocal (ForbidConstructions [''Sum, ''Local]) #-}
{-# ANN onlyLocal (ForbidPatternMatches []) #-}
{-# ANN onlyLocal (ForbidTypeClasses []) #-}
onlyLocal :: Int -> Int -> Int
onlyLocal x y =
    consume (Sum1 x y) + consume (Sum2 y) + consume (Sum1 y x)
        + consumeL (Local1 x y) + consumeL (Local2 y) + consumeL (Local1 y x)

    where

    consume (Sum1 a b) = sum [a..b] * product [b..a] + sum [a..x]
    consume (Sum2 a) = product [a..x] * sum [y..a] + product [a..y]

    consumeL (Local1 a b) = sum [a..b] * product [b..a] + sum [a..y]
    consumeL (Local2 a) = product [a..y] * sum [x..a] + product [a..x]
