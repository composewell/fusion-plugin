{-# LANGUAGE TemplateHaskellQuotes #-}

-- | A pattern match on a value whose type is a type synonym matches the type
-- that the synonym stands for.
module Synonym where

import Fusion.Plugin.Types

data T = A | B Int

type Alias = T

{-# NOINLINE alias #-}
alias :: Int -> Alias
alias n = if n > 0 then B n else A

-- The case that forces the result of alias has only a default alternative,
-- and its binder has the type Alias.
{-# ANN forceAlias (ForbidPatternMatches [''T]) #-}
{-# ANN forceAlias (ForbidConstructions []) #-}
{-# ANN forceAlias (ForbidTypeClasses []) #-}
forceAlias :: Int -> Int
forceAlias n = alias n `seq` n + 1
