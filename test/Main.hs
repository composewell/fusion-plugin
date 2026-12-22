{-# LANGUAGE CPP #-}
{-# LANGUAGE TemplateHaskell #-}

-- | Compile the modules in @test/fixtures@ with the plugin and check the
-- messages that the plugin prints.
module Main (main) where

import Control.Monad (unless)
import Data.List
    (intercalate, isInfixOf, isPrefixOf, isSuffixOf, sort, (\\))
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

-- | The path of a fixture, relative to the root of the package. GHC prints
-- the spans of the source notes with this path, which uses the path
-- separator of the system.
fixturePath :: String -> FilePath
fixturePath name = "test" </> "fixtures" </> name <.> "hs"

-- | Compile a fixture and return the output of the compiler. The interface and
-- object files are placed in, and imported from, the given directory. GHC 9.2
-- and older do not look for the interfaces of imported modules in the
-- @-outputdir@ with @-c@, so the directory is also an import path.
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
            ++ ["-i" ++ outDir]
            ++ pluginArgs
            ++ opts
            ++ ["-c", fixturePath name]
            ++ ["+RTS", "-M1G", "-RTS"]

-------------------------------------------------------------------------------
-- Checking the messages
-------------------------------------------------------------------------------

prefix :: String
prefix = "fusion-plugin: "

isMessage :: String -> Bool
isMessage line =
    prefix `isPrefixOf` line && not ("Checking bindings" `isInfixOf` line)

-- | Sort the items of each list in a message, such as the types in "found
-- forbidden constructions [A, B]". The plugin does not print them in a fixed
-- order.
sortLists :: String -> String
sortLists msg =
    case break (== '[') msg of
        (start, '[' : rest) ->
            case break (== ']') rest of
                (list, ']' : more) ->
                    start ++ "[" ++ intercalate ", " (sort (items list)) ++ "]"
                        ++ sortLists more
                _ -> msg
        _ -> msg

    where

    items str =
        case break (== ',') str of
            (item, ',' : ' ' : more) -> item : items more
            (item, _) -> [item]

-- | Check that the compilation succeeds and that exactly the given messages
-- are printed, in any order.
expectMessages :: [String] -> (ExitCode, [String]) -> [String]
expectMessages expected (code, output) =
    ["compilation failed:\n" ++ unlines output | code /= ExitSuccess]
        ++ map ("missing:    " ++) (wanted \\ actual)
        ++ map ("unexpected: " ++) (actual \\ wanted)

    where

    wanted = sort (map (sortLists . (prefix ++)) expected)
    actual = sort (map sortLists (filter isMessage output))

-- | Check that each pair of a start and an end matches a line of the output.
-- A detail line of the verbose output contains the names of generated
-- binders, which change, so only its start and its end are checked.
expectLines :: [(String, String)] -> (ExitCode, [String]) -> [String]
expectLines expected (_, output) =
    [ "missing line: " ++ start ++ "..." ++ end
    | (start, end) <- expected
    , not (any (\l -> start `isPrefixOf` l && end `isSuffixOf` l) output)
    ]

-- | Check that the compilation fails and prints a message that contains the
-- given text.
expectFailure :: String -> (ExitCode, [String]) -> [String]
expectFailure text (code, output) =
    ["compilation succeeded" | code == ExitSuccess]
        ++ ["missing: " ++ text | not (any (text `isInfixOf`) output)]

data Use = Consumes | Returns | Both

describe :: Use -> [String] -> String
describe use types = what ++ " [" ++ intercalate ", " types ++ "]"

    where

    what =
        case use of
            Consumes -> "consumes fusible argument(s)"
            Returns -> "returns a fusible result"
            Both -> "consumes fusible argument(s) and returns a fusible result"

-- | The note for a function defined in the module being compiled.
note :: String -> Use -> [String] -> String
note name use types =
    name ++ ": note: " ++ describe use types
        ++ " but has no INLINE/INLINABLE pragma -- add INLINE or INLINABLE so"
        ++ " it can fuse."

data Import = NoPragma | NeverInline | NoUnfolding

-- | The note for an imported function.
importNote :: Import -> String -> Use -> [String] -> String
importNote kind name use types =
    name ++ ": note: imported function " ++ describe use types ++ " " ++ why

    where

    why =
        case kind of
            NoPragma ->
                "but has no INLINE/INLINABLE pragma -- GHC may not inline it"
                    ++ " here. Add INLINE or INLINABLE at its definition so it"
                    ++ " can fuse."
            NeverInline ->
                "but is marked NOINLINE or OPAQUE -- it cannot be inlined"
                    ++ " here, so this boundary will not fuse."
            NoUnfolding ->
                "but its interface has no INLINE/INLINABLE pragma and no"
                    ++ " unfolding -- it cannot be inlined here, so this"
                    ++ " boundary will not fuse. Add INLINE or INLINABLE at"
                    ++ " its definition. If it already has the pragma, compile"
                    ++ " its module with optimization (-O)."

-------------------------------------------------------------------------------
-- Tests
-------------------------------------------------------------------------------

-- | A test is a name and an action that returns the list of failures.
type Test = (String, IO [String])

-- | Skip a test with the versions of GHC before the given one, such as 906
-- for GHC 9.6. The hits in these tests depend on the Core that GHC and base
-- generate, and older versions have other hits. For example, before GHC 9.6
-- the strings of the error messages are constructed where they are used,
-- and before GHC 9.4 hGetBufSome is not a cast of hGetBufSome1. With GHC
-- 8.10, the plugin reports nothing for the Fuse types of the imported
-- module Types.
since :: Int -> Test -> Test
since version test@(name, _)
    | (__GLASGOW_HASKELL__ :: Int) >= version = test
    | otherwise =
        ( name ++ " (skipped before GHC " ++ show major ++ "." ++ show minor
            ++ ")"
        , return []
        )

    where

    (major, minor) = version `divMod` 100

tests :: FilePath -> [Test]
tests root =
    [ ( "INLINE notes: signatures"
      , expectMessages signatures <$> run "Signatures" []
      )
    , ( "INLINE notes: pragmas and generated bindings"
      , expectMessages pragmas <$> run "Pragmas" []
      )
    , ( "INLINE notes: instances and recursion"
      , expectMessages instances <$> run "Instances" []
      )
    , ( "INLINE notes: ModifyFuse"
      , expectMessages modifiedFuse <$> run "ModifiedFuse" []
      )
    , ( "INLINE notes: ignore-fuse"
      , expectMessages [] <$> run "ModifiedFuse" ["ignore-fuse"]
      )
    , ( "INLINE notes: imported functions"
      , expectMessages imports <$> run "Imports" []
      )
    , ( "INLINE notes: imported module compiled with -O0"
      , expectMessages importsO0
            <$> compile (root </> "O0") (Plugin []) [] "Imports"
      )
    , ( "Fuse and AddFuse eliminate the types"
      , expectMessages [] <$> run "Fused" ["werror"]
      )
    , since 900
        ( "The types are not eliminated with ignore-fuse"
        , expectFailure "fused: found forbidden"
              <$> run "Fused" ["werror", "ignore-fuse"]
        )
    , since 900
        ( "FuseOnly [] and IgnoreFuse keep the types"
        , expectFailure "fuseNothing: found forbidden"
              <$> run "Unfused" ["werror"]
        )
    , since 900
        ( "Violations do not fail the build without werror"
        , expectMessages unfused <$> run "Unfused" []
        )
    , since 906
        ( "Permit lists ignore the hits that cost nothing at run time"
        , expectMessages zeroCost <$> run "ZeroCost" []
        )
    , since 904
        ( "PermitCalls allows the call boundaries of its functions"
        , expectMessages callees <$> run "Callees" []
        )
    , since 910
        ( "A function name in PermitCalls stands for the function it wraps"
        , expectMessages wrapper <$> run "Wrapper" []
        )
    , ( "A type listed twice in IgnoreFuse is an error"
      , expectFailure "lists Types.Sum more than once in its IgnoreFuse"
            <$> run "BadFuseDuplicate" []
      )
    , ( "An AddFuse annotation without any types is an error"
      , expectFailure "has an AddFuse annotation without any types"
            <$> run "BadFuseEmpty" []
      )
    , ( "Two ModifyFuse annotations on one binding are an error"
      , expectFailure "has more than one ModifyFuse annotation"
            <$> run "BadFuseTwo" []
      )
    , ( "A data constructor name in a Permit list is an error"
      , expectFailure "lists data constructor(s)" <$> run "BadName" []
      )
    , ( "A data constructor name in a Forbid list is an error"
      , expectFailure "ForbidPatternMatches lists data constructor(s)"
            <$> run "BadForbid" []
      )
    , ( "A function name in a Forbid list is an error"
      , expectFailure "ForbidConstructions lists function(s)"
            <$> run "BadFunction" []
      )
    , ( "A function name in a Permit list is an error"
      , expectFailure "PermitConstructions lists function(s)"
            <$> run "BadPermitFunction" []
      )
    , ( "A type name in PermitCalls is an error"
      , expectFailure "PermitCalls lists type(s)" <$> run "BadCallsType" []
      )
    , ( "A PermitCalls annotation without any function is an error"
      , expectFailure "PermitCalls does not list any function"
            <$> run "BadCallsEmpty" []
      )
    , ( "A type that is not a class in a type class list is an error"
      , expectFailure "PermitTypeClasses lists type(s) that are not classes"
            <$> run "BadClass" []
      )
    , ( "A local type that is not a class in a type class list is an error"
      , expectFailure "ForbidTypeClasses lists type(s) that are not classes"
            <$> run "BadLocalClass" []
      )
    , ( "A local class in a type class list is accepted"
      , expectMessages [] <$> run "LocalClass" ["werror"]
      )
    , ( "A type synonym in a list is an error"
      , expectFailure "ForbidConstructions lists type synonym(s)"
            <$> run "BadSynonym" []
      )
    , ( "A newtype in a list of constructions is an error"
      , expectFailure "ForbidConstructions lists newtype(s)"
            <$> run "BadNewtype" []
      )
    , ( "An unboxed type in a list without inspect-unboxed is an error"
      , expectFailure "PermitConstructions lists unboxed type(s)"
            <$> run "BadUnboxed" []
      )
    , ( "An inspection annotation on the module is an error"
      , expectFailure "annotation is on the module"
            <$> run "BadModuleAnn" []
      )
    , ( "An inspection annotation on a type is an error"
      , expectFailure "annotation is on 'T'" <$> run "BadTypeAnn" []
      )
    , ( "A data family in a list matches the constructors of its instances"
      , expectMessages dataFamily <$> run "DataFamily" []
      )
    , since 906
        ( "With verbose=2 the reason for each redundant entry is printed"
        , (\r -> expectMessages explain r ++ expectLines explainLines r)
              <$> run "Explain" ["verbose=2"]
        )
    , ( "A type synonym in Core matches the type that it stands for"
      , expectMessages synonym <$> run "Synonym" []
      )
    , since 906
        ( "An action that a join point only calls is not deferred"
        , expectMessages joinParam <$> run "JoinParam" []
        )
    , since 904
        ( "The result of a binding is not reported"
        , expectMessages boundary <$> run "Boundary" []
        )
    , ( "The result of a binding is reported with inspect-boundaries"
      , expectMessages boundaryAll <$> run "Boundary" ["inspect-boundaries"]
      )
    , ( "With verbose=2 a redundant entry for the result is explained"
      , expectLines boundaryLines <$> run "Boundary" ["verbose=2"]
      )
    , since 906
        ( "With -g1 and verbose=2 the permitted hits show their source notes"
        , do
              lib <- compile (root </> "G1") NoPlugin ["-g1"] "SrcNotesLib"
              res <-
                  compile (root </> "G1") (Plugin ["verbose=2"]) ["-g1"]
                      "SrcNotes"
              return
                  $ expectMessages [] lib
                      ++ expectMessages srcNotes res
                      ++ expectLines srcNoteLines res
        )
    ]

    where

    run name popts = compile (root </> "O1") (Plugin popts) [] name

    signatures =
        [ note "consumeM" Consumes ["Types.Step"]
        , note "consumeIO" Consumes ["Types.Step"]
        , note "produce" Returns ["Types.Step"]
        , note "transform" Both ["Types.Step"]
        , note "nestedMaybe" Consumes ["Types.A"]
        , note "nestedTuple" Returns ["Types.A"]
        , note "stateIdentity" Returns ["Types.A"]
        , note "nestedForall" Consumes ["Types.A"]
        ]

    pragmas =
        [ note "none" Consumes ["Types.A"]
        , note "phased" Consumes ["Types.A"]
        , note "specialized" Consumes ["Types.A"]
        , note "notExported" Consumes ["Types.A"]
        , note "left" Returns ["Types.A"]
        , note "right" Returns ["Types.A"]
        ]

    instances =
        [ note "$cfmap" Both ["Types.Pair"]
        , note "$cpure" Returns ["Types.Pair"]
        , note "$c>>=" Both ["Types.Pair"]
        , note "apW" Both ["Types.Pair"]
        , note "$csize" Consumes ["Types.Pair"]
        , note "noSignature" Consumes ["Types.Pair"]
        ]

    modifiedFuse =
        [ note "plain" Consumes ["Types.A", "Types.B"]
        , note "ignoreA" Consumes ["Types.B"]
        , importNote NoPragma "Types.impShared" Consumes ["Types.A"]
        , importNote NoPragma "Types.impAB" Consumes ["Types.B"]
        , importNote NoPragma "Types.impIgnoreA" Consumes ["Types.B"]
        ]

    imports =
        [ importNote NoPragma "Types.impNone" Consumes ["Types.A"]
        , importNote NeverInline "Types.impNoInline" Consumes ["Types.A"]
        , importNote NeverInline "Types.impOpaque" Consumes ["Types.A"]
        ]

    importsO0 =
        [ importNote NoUnfolding ("Types." ++ name) Consumes ["Types.A"]
        | name <- ["impNone", "impNoInline", "impOpaque", "impInline"]
        ]

    unfused =
        [ "fuseNothing: found forbidden constructions [Types.Sum]"
        , "fuseNothing: " ++ consumedVar
        , "ignoreFuse: found forbidden constructions [Types.Sum]"
        , "ignoreFuse: " ++ consumedVar
        , "onlyLocal: found forbidden constructions [Types.Sum]"
        , "onlyLocal: " ++ consumedVar
        , "notFusible: found forbidden constructions [Unfused.Local]"
        ]

    zeroCost =
        [ "nullary: " ++ constructions [intType]
        , "staleMaybe: redundant PermitConstructions entries (safe to"
            ++ " remove): [" ++ maybeType ++ "]"
        , "staleMaybe: " ++ constructions [intType]
        , "forbidMaybe: found forbidden constructions at the calls to"
            ++ " ZeroCost.useMaybe: [" ++ maybeType ++ "]"
        , "fusible: " ++ constructions [intType]
            ++ "; at the calls to ZeroCost.useAny: [Types.Step]"
        , "matchBool: found forbidden pattern matches at the calls to"
            ++ " ZeroCost.getBool: [" ++ boolType ++ "]"
        , "coldError: found forbidden constructions at the calls to"
            ++ " ZeroCost.useMaybe: [" ++ maybeType ++ "]"
        , "hotStack: found forbidden type classes [" ++ ipClass ++ "]"
        , "caught: "
            ++ constructions [eitherType, intType]
            ++ ipAt "GHC.Internal.IO.throwIO"
        , "lambdaArg: " ++ constructions [intType]
            ++ ipAt "GHC.Internal.Err.error"
        , "cafJust: " ++ constructions [intType]
        , "noExit: found forbidden constructions at the calls to "
            ++ primModule ++ ".writeMutVar#: [" ++ intType ++ "]"
        ]
            ++ ipCalls "hotStack" "ZeroCost.withStack"

    dataFamily =
        [ "familyCons: found forbidden constructions at the calls to"
            ++ " DataFamily.usePair: [DataFamily.Pair]"
        ]

    explain =
        [ "Check unfused (final)..."
        , "explained: redundant PermitConstructions entries (safe to"
            ++ " remove): [" ++ maybeType ++ ", Explain.Big, " ++ charType
            ++ "]"
        , "explained: " ++ maybeType ++ " " ++ notReported
        , "explained: Explain.Big " ++ notReported
        , "explained: " ++ charType ++ " does not occur in the Core"
        , "explained: the PermitConstructions entry " ++ intType
            ++ " permits:"
        , "explained: redundant PermitTypeClasses entries (safe to"
            ++ " remove): [" ++ showClass ++ ", " ++ eqClass ++ "]"
        , "explained: " ++ showClass ++ " occurs only in cold code"
        , "explained: " ++ eqClass ++ " does not occur in the Core"
        ]

    notReported = "occurs only where it is not reported:"

    explainLines =
        [ ("    nullary construction: ", ": Nothing :: " ++ maybeType)
        , ("    in cold code: ", ": Big :: Explain.Big")
        , ("    ", ": I# :: " ++ intType)
        ]

    -- GHC before 9.10 has no source notes for the plugin (see
    -- 'tickSrcSpan'), so the plugin does not print the class.
    srcNotes =
        [ "Check unfused (final)..."
        , "viaLib: the PermitConstructions entry " ++ maybeType
            ++ " permits:"
        ]
            ++ srcNotesClass

    srcNoteLines =
        [ ("    ", ": Just :: " ++ maybeType ++ justNotes)
        ]
            ++ srcNoteClassLines

    synonym =
        [ "forceAlias: found forbidden pattern matches at the calls to"
            ++ " Synonym.alias: [Synonym.T]"
        ]

    joinParam =
        [ "escaped: found forbidden type classes [" ++ ipClass ++ "]"
        ]
            ++ ipCalls "escaped" "GHC.Internal.Err.error"

    boundary =
        [ "lastOf: " ++ constructions [intType]
        , "staleResult: redundant PermitConstructions entries (safe to"
            ++ " remove): [" ++ maybeType ++ ", " ++ intType ++ "]"
        ]

    boundaryAll =
        [ "wrap: " ++ constructions [intType, maybeType]
        , "wrapIO: " ++ constructions [intType, maybeType]
        , "lastOf: " ++ constructions [intType, maybeType]
        ]

    boundaryLines =
        [ ( prefix ++ "staleResult: " ++ maybeType ++ " " ++ notReported
          , ""
          )
        , ("    at the boundary of the binding: ", ": Just :: " ++ maybeType)
        , ( prefix ++ "staleResult: " ++ intType ++ " " ++ notReported
          , ""
          )
        , ("    at the boundary of the binding: ", ": I# :: " ++ intType)
        ]

    callees =
        [ "fusibleCall: " ++ constructions [intType]
            ++ "; at the calls to Callees.useAny: [Types.Step]"
        , "ioCall: " ++ patternMatches [intType]
            ++ "; at the calls to Callees.lookupRef: ["
            ++ maybeType ++ ", " ++ intType ++ "]"
            ++ readMutVar
        , "readHandleForbidden: found forbidden constructions at the calls"
            ++ " to " ++ hGetBufSome1 ++ ": [" ++ intType ++ "]"
        , "readHandleForbidden: found forbidden pattern matches at the calls"
            ++ " to " ++ hGetBufSome1 ++ ": [" ++ intType ++ "]"
        , "staleFunction: redundant PermitCalls entries (safe to remove):"
            ++ " [Callees.useAny]"
        , "forbidStale: redundant PermitCalls entries (safe to remove):"
            ++ " [Callees.useAny]"
        , "defaultKinds: found forbidden constructions at the calls to"
            ++ " Callees.useAny: [" ++ maybeType ++ ", " ++ intType ++ "]"
        , "checkOnly: found forbidden constructions at the calls to"
            ++ " Callees.useAny: [" ++ maybeType ++ ", " ++ intType ++ "]"
        ]

    wrapper =
        [ "writeHandleForbidden: found forbidden constructions at the calls"
            ++ " to " ++ hPutBuf2 ++ ": [" ++ intType ++ "]"
        ]

    readMutVar =
        "; at the calls to " ++ primModule ++ ".readMutVar#: [" ++ intType
            ++ "]"

    patternMatches types =
        "found forbidden pattern matches [" ++ intercalate ", " types ++ "]"

    constructions types =
        "found forbidden constructions [" ++ intercalate ", " types ++ "]"

    -- The names of the types depend on the version of GHC. The modules of
    -- base that define them moved to ghc-internal in GHC 9.10, and those of
    -- ghc-prim in GHC 9.14. GHC 9.14 also constructs the IP dictionary that
    -- it passes to a function.
#if __GLASGOW_HASKELL__ >= 914
    intType = "GHC.Internal.Types.Int"
    charType = "GHC.Internal.Types.Char"
    eqClass = "GHC.Internal.Classes.Eq"
    boolType = "GHC.Internal.Types.Bool"
    ipClass = "GHC.Internal.Classes.IP"
    primModule = "GHC.Internal.Prim"
    ipAt f = "; at the calls to " ++ f ++ ": [" ++ ipClass ++ "]"
    ipCalls name f =
        [ name ++ ": found forbidden constructions at the calls to " ++ f
            ++ ": [" ++ ipClass ++ "]"
        ]
#else
    intType = "GHC.Types.Int"
    charType = "GHC.Types.Char"
    eqClass = "GHC.Classes.Eq"
    boolType = "GHC.Types.Bool"
    ipClass = "GHC.Classes.IP"
    primModule = "GHC.Prim"
    ipAt _ = ""
    ipCalls _ _ = []
#endif
#if __GLASGOW_HASKELL__ >= 910
    maybeType = "GHC.Internal.Maybe.Maybe"
    hGetBufSome1 = "GHC.Internal.IO.Handle.Text.hGetBufSome1"
    hPutBuf2 = "GHC.Internal.IO.Handle.Text.hPutBuf2"
    showClass = "GHC.Internal.Show.Show"
    eitherType = "GHC.Internal.Data.Either.Either"
    srcNotesClass =
        [ "viaClass: the PermitTypeClasses entry " ++ showClass
            ++ " permits:"
        ]
    justNotes =
        " at " ++ fixturePath "SrcNotesLib" ++ ":11:1-30, "
            ++ fixturePath "SrcNotes" ++ ":16:1-24"
    srcNoteClassLines =
        [ ( "    " ++ showClass ++ " at " ++ fixturePath "SrcNotesLib"
                ++ ":19:1-32,"
          , ""
          )
        ]
#else
    maybeType = "GHC.Maybe.Maybe"
    hGetBufSome1 = "GHC.IO.Handle.Text.hGetBufSome1"
    hPutBuf2 = "GHC.IO.Handle.Text.hPutBuf2"
    showClass = "GHC.Show.Show"
    eitherType = "Data.Either.Either"
    srcNotesClass = []
    justNotes = ""
    srcNoteClassLines = []
#endif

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
        -- plugin because the plugin adds INLINE to some of its functions.
        setup (dir, opt) = do
            res <- compile (root </> dir) NoPlugin [opt] "Types"
            runTest
                ("Compile Types with " ++ opt, return (expectMessages [] res))
    ready <- mapM setup [("O1", "-O1"), ("O0", "-O0")]
    results <- mapM runTest (tests root)
    unless (and (ready ++ results)) exitFailure
