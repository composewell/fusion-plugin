{-# LANGUAGE TemplateHaskellQuotes #-}

-- | ModifyFuse annotations that remove types from fusion.
module ModifiedFuse where

import Fusion.Plugin.Types
import Types

plain :: A -> B -> Int
plain _ _ = 1

-- impRestricted is used only here. impShared is also used below.
{-# ANN fuseNothing (FuseOnly []) #-}
fuseNothing :: A -> Int
fuseNothing a = impRestricted a + impShared a

useShared :: Int -> Int
useShared n = impShared (A n n)

{-# ANN ignoreA (IgnoreFuse [''A]) #-}
ignoreA :: A -> B -> Int
ignoreA a b = impAB a b + impRestricted a

{-# ANN ignoreAB (IgnoreFuse [''A, ''B]) #-}
ignoreAB :: A -> B -> Int
ignoreAB _ _ = 2

-- These are annotated in their own module.
useAnnotated :: Int -> Int
useAnnotated n = impFuseNothing (A n n) + impIgnoreA (A n n) (B n n)
