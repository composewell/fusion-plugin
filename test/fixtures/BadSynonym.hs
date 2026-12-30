{-# LANGUAGE TemplateHaskellQuotes #-}

-- | A type synonym in a Forbid list.
module BadSynonym where

import Fusion.Plugin.Types

{-# ANN badSynonym (ForbidConstructions [''String]) #-}
badSynonym :: Int -> String
badSynonym n = show n
