{-# LANGUAGE TemplateHaskellQuotes #-}

-- | An inspection annotation on the module.
module BadModuleAnn where

import Fusion.Plugin.Types

{-# ANN module (ForbidConstructions [''Maybe]) #-}

badModuleAnn :: Int -> Int
badModuleAnn n = n + 1
