{-# LANGUAGE TemplateHaskell #-}

-- | Compile the modules in @test/fixtures@ with the plugin and check the
-- messages that the plugin prints.
module Main (main) where

import Control.Monad (unless)
import Data.List (isInfixOf, isPrefixOf, sort, (\\))
import System.Directory (createDirectoryIfMissing)
import System.Environment (getExecutablePath)
import System.Exit (ExitCode(..), exitFailure)
import System.FilePath (takeDirectory, (<.>), (</>))
import System.Process (readProcessWithExitCode)
import System.Timeout (timeout)

import CompilerArgs (compilerPath, packageArgs)

-------------------------------------------------------------------------------
-- Compiling the fixtures
-------------------------------------------------------------------------------

-- | Whether to use the plugin, and with which plugin options.
data Plugin = NoPlugin | Plugin [String]

-- | Compile a fixture and return the output of the compiler. The interface and
-- object files are placed in, and imported from, the given directory.
compile :: FilePath -> Plugin -> [String] -> String -> IO (ExitCode, [String])
compile outDir plugin opts name = do
    createDirectoryIfMissing True outDir
    res <-
        timeout (120 * 1000000)
            $ readProcessWithExitCode $(compilerPath) args ""
    case res of
        Nothing -> return (ExitFailure 1, ["timed out"])
        Just (code, out, err) -> return (code, lines out ++ lines err)

    where

    pluginArgs =
        case plugin of
            NoPlugin -> []
            Plugin popts ->
                "-fplugin=Fusion.Plugin"
                    : map ("-fplugin-opt=Fusion.Plugin:" ++) popts

    args =
        $(packageArgs)
            ++ ["-v0", "-O1", "-fforce-recomp", "-outputdir", outDir]
            ++ pluginArgs
            ++ opts
            ++ ["-c", "test" </> "fixtures" </> name <.> "hs"]
            ++ ["+RTS", "-M1G", "-RTS"]

-------------------------------------------------------------------------------
-- Checking the messages
-------------------------------------------------------------------------------

prefix :: String
prefix = "fusion-plugin: "

isMessage :: String -> Bool
isMessage line =
    prefix `isPrefixOf` line && not ("Checking bindings" `isInfixOf` line)

-- | Check that the compilation succeeds and that exactly the given messages
-- are printed, in any order.
expectMessages :: [String] -> (ExitCode, [String]) -> [String]
expectMessages expected (code, output) =
    ["compilation failed:\n" ++ unlines output | code /= ExitSuccess]
        ++ map ("missing:    " ++) (wanted \\ actual)
        ++ map ("unexpected: " ++) (actual \\ wanted)

    where

    wanted = sort (map (prefix ++) expected)
    actual = sort (filter isMessage output)

-- | Check that the compilation fails and prints a message that contains the
-- given text.
expectFailure :: String -> (ExitCode, [String]) -> [String]
expectFailure text (code, output) =
    ["compilation succeeded" | code == ExitSuccess]
        ++ ["missing: " ++ text | not (any (text `isInfixOf`) output)]

-------------------------------------------------------------------------------
-- Tests
-------------------------------------------------------------------------------

-- | A test is a name and an action that returns the list of failures.
type Test = (String, IO [String])

tests :: FilePath -> [Test]
tests root =
    [ ( "Fuse and FuseTypes eliminate the types"
      , expectMessages [] <$> run "Fused" ["werror"]
      )
    , ( "The types are not eliminated with fuse-ignore"
      , expectFailure "fused: found forbidden"
            <$> run "Fused" ["werror", "fuse-ignore"]
      )
    , ( "NoFuse and NoFuseTypes keep the types"
      , expectFailure "noFuse: found forbidden" <$> run "Unfused" ["werror"]
      )
    , ( "Violations do not fail the build without werror"
      , expectMessages unfused <$> run "Unfused" []
      )
    ]

    where

    run name popts = compile (root </> "O1") (Plugin popts) [] name

    unfused =
        [ "noFuse: found forbidden constructions [Types.Sum]"
        , "noFuse: " ++ consumedVar
        , "noFuseTypes: found forbidden constructions [Types.Sum]"
        , "noFuseTypes: " ++ consumedVar
        , "notFusible: found forbidden constructions [Unfused.Local]"
        ]

    consumedVar =
        "note: fusible type(s) consumed as var references, not constructed:"
            ++ " [Types.Sum]"

runTest :: Test -> IO Bool
runTest (name, action) = do
    failures <- action
    putStrLn $ (if null failures then "ok      " else "FAILED  ") ++ name
    mapM_ (putStrLn . ("    " ++)) failures
    return (null failures)

main :: IO ()
main = do
    exe <- getExecutablePath
    let root = takeDirectory exe </> "fixtures"
        -- The other fixtures import this module. It is compiled without the
        -- plugin.
        setup (dir, opt) = do
            res <- compile (root </> dir) NoPlugin [opt] "Types"
            runTest
                ("Compile Types with " ++ opt, return (expectMessages [] res))
    ready <- mapM setup [("O1", "-O1")]
    results <- mapM runTest (tests root)
    unless (and (ready ++ results)) exitFailure
