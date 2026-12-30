{-# LANGUAGE TemplateHaskellQuotes #-}

-- | A class of this module in a type class list.
module LocalClass where

import Fusion.Plugin.Types

class Size a where
    size :: a -> Int

instance Size Int where
    size = id

{-# ANN localClass (ForbidTypeClasses [''Size]) #-}
localClass :: Int -> Int
localClass n = size n + 1
