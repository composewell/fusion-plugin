{-# LANGUAGE TemplateHaskellQuotes #-}

-- | A type that is not a class in a type class list.
module BadClass where

import Fusion.Plugin.Types

{-# ANN badClass (PermitTypeClasses [''Ord, ''Int]) #-}
badClass :: Int -> Int
badClass n = n + 1
