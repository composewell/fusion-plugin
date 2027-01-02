{-# LANGUAGE TemplateHaskellQuotes #-}

-- | A type of this module that is not a class in a type class list.
module BadLocalClass where

import Fusion.Plugin.Types

data Local = Local Int

{-# ANN badLocalClass (ForbidTypeClasses [''Local]) #-}
badLocalClass :: Int -> Int
badLocalClass n = n + 1
