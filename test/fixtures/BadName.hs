{-# LANGUAGE TemplateHaskellQuotes #-}

-- | A data constructor name in a Permit list.
module BadName where

import Fusion.Plugin.Types

{-# ANN badName (PermitConstructions ['Just]) #-}
badName :: Int -> Maybe Int
badName n = Just (n + 1)
