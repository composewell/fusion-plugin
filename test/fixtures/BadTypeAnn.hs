{-# LANGUAGE TemplateHaskellQuotes #-}

-- | An inspection annotation on a type.
module BadTypeAnn where

import Fusion.Plugin.Types

data T = T Int

{-# ANN type T (PermitConstructions []) #-}

badTypeAnn :: T -> Int
badTypeAnn (T n) = n + 1
