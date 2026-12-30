{-# LANGUAGE TemplateHaskellQuotes #-}

-- | A data constructor name in a Forbid list.
module BadForbid where

import Fusion.Plugin.Types

{-# ANN badForbid (ForbidPatternMatches ['Just]) #-}
badForbid :: Maybe Int -> Int
badForbid m = maybe 0 (+ 1) m
