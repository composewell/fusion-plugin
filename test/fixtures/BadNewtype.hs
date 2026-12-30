{-# LANGUAGE TemplateHaskellQuotes #-}

-- | A newtype of this module in a list of constructions.
module BadNewtype where

import Fusion.Plugin.Types

newtype Wrap = Wrap Int

{-# NOINLINE useWrap #-}
useWrap :: Wrap -> Int
useWrap (Wrap n) = n + 1

{-# ANN badNewtype (ForbidConstructions [''Wrap]) #-}
badNewtype :: Int -> Int
badNewtype n = useWrap (Wrap n)
