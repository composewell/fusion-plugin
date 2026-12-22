{-# LANGUAGE TemplateHaskellQuotes #-}

-- | Find out how this test-suite is being compiled, so that the tests can
-- compile the fixtures with the same compiler and the same packages.
module CompilerArgs
    ( compilerPath
    , packageArgs
    )
where

import Data.List (isPrefixOf)
import GHC.ResponseFile (expandResponse)
import Language.Haskell.TH (Exp, Q, listE, litE, runIO, stringL)
import System.Environment (getArgs, getExecutablePath)

-- | The path of the GHC executable that compiles the splice.
compilerPath :: Q Exp
compilerPath = runIO getExecutablePath >>= litE . stringL

-- | Select the arguments that specify the libdir and the packages.
selectArgs :: [String] -> [String]
selectArgs (opt : val : args)
    | opt `elem` ["-package-db", "-package-id"] = opt : val : selectArgs args
selectArgs (arg : args)
    | any (`isPrefixOf` arg) ["-B", "-package-db", "-package-id"] =
        arg : selectArgs args
    | arg `elem`
        [ "-hide-all-packages"
        , "-clear-package-db"
        , "-global-package-db"
        , "-no-user-package-db"
        , "-no-user-package-conf"
        ] = arg : selectArgs args
    | otherwise = selectArgs args
selectArgs [] = []

-- | The package related arguments of the GHC process that compiles the splice.
-- Cabal may pass the arguments in a response file.
packageArgs :: Q Exp
packageArgs = do
    args <- runIO (getArgs >>= expandResponse)
    listE (map (litE . stringL) (selectArgs args))
