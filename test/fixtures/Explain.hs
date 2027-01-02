{-# LANGUAGE TemplateHaskellQuotes #-}

-- | With verbose=2, the plugin prints why each redundant entry of a Permit
-- list is redundant.
module Explain where

import Fusion.Plugin.Types

data Big = Big Int deriving Show

{-# NOINLINE useMaybe #-}
useMaybe :: Maybe Int -> Int
useMaybe = maybe 0 (+ 1)

{-# NOINLINE failShow #-}
failShow :: Show a => a -> b
failShow x = error (show x)

-- Maybe occurs only in a nullary construction, Big only in cold code, and
-- Char does not occur. Show occurs only in cold code, and Eq does not occur.
{-# ANN explained (PermitConstructions [''Int, ''Maybe, ''Big, ''Char]) #-}
{-# ANN explained (PermitTypeClasses [''Show, ''Eq]) #-}
{-# ANN explained (ForbidPatternMatches []) #-}
explained :: Int -> Int
explained n = if n > 100 then failShow (Big n) else useMaybe Nothing + n
