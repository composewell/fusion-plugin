{-# LANGUAGE CPP #-}

module Fusion.Plugin.Inspect
    ( fusionReport
    , adviseInlinePragmas
    )
where

#include "Fusion/Plugin/Common.h"

#if MIN_VERSION_ghc(8,6,0)
import Control.Monad (when, unless)
import Data.Data (Data)
import Data.Maybe (catMaybes, isJust, listToMaybe, mapMaybe)
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>), takeDirectory)
import qualified Data.List as DL
import qualified Data.Map.Strict as Map
import qualified Language.Haskell.TH.Syntax as TH
#endif

-- Implicit imports
#if MIN_VERSION_ghc(9,0,0)
import GHC.Plugins
#else
import GhcPlugins
#endif

#if MIN_VERSION_ghc(9,0,0) && !MIN_VERSION_ghc(9,2,0)
import GHC.Utils.Panic (throwGhcExceptionIO, GhcException(ProgramError))
#elif !MIN_VERSION_ghc(9,0,0)
import Panic (throwGhcExceptionIO, GhcException(ProgramError))
#endif

-- Functions that a permitted function renames. GHC.Plugins of older GHC
-- versions exports them.
#if MIN_VERSION_ghc(9,2,0)
import GHC.Types.TyThing (TyThing(ATyCon), lookupId, lookupThing)
#endif

-- Cold code. GHC.Plugins of older GHC versions exports exprIsDeadEnd, or
-- exprIsBottom before GHC 9.0.
#if MIN_VERSION_ghc(9,6,0)
import GHC.Core.Opt.Arity (exprIsDeadEnd)
#endif

-- Core size reporting
#if MIN_VERSION_ghc(9,0,0)
import GHC.Core.Stats (exprStats, CoreStats(cs_tm))
#else
import CoreStats (exprStats, CoreStats(cs_tm))
#endif

-- Source notes
#if MIN_VERSION_ghc(9,10,0)
import GHC.Types.Tickish (CoreTickish, GenTickish(SourceNote))
#endif

#if MIN_VERSION_ghc(9,0,0)
import GHC.Core.Class (classAllSelIds)
#else
import Class (classAllSelIds)
#endif

-- Linear-types multiplicity on function args and data-con fields (GHC 9.0+)
#if MIN_VERSION_ghc(9,0,0)
import GHC.Core.Multiplicity (scaledThing)
#endif

import Fusion.Plugin.Types

import Fusion.Plugin.Common
    ( Options(..)
    , ReportMode(..)
    , altsContainsAnn
    , binderAnnKeys
    , binderClosure
    , binderDisplayName
    , constrTyCon
    , familyTyCon
    , dumpBindCore
    , exprVarOccs
    , getAnnotationsByStableName
    , getNonRecBinder
    , isVerbose
    , listPath
    , lookupBinderAnn
    , modulePackageName
    , pluginDumpDir
    , pluginDumpStem
    , qualifiedName
    , qualifiedTyConName
    , applyFuseChanges
    , getFuseChanges
    , modifyFuse
    , resolveFuseChanges
    , resolveTHNames
    , showDetailsCaseMatch
    , showDetailsConstr
    , showInfo
    , subsumedBySameName
    )

-- Keyed by 'OccName' string rather than by 'Name'/'Unique'. A top-level Id's
-- Unique -- and even its 'NameSort' -- is not guaranteed to survive the
-- Core-to-core passes while OccName stays the same.
#define INSPECT_PM_FM Map.Map String InspectPatternMatches
#define INSPECT_CONSTR_FM Map.Map String InspectConstructions
#define INSPECT_CLASSES_FM Map.Map String InspectTypeClasses
#define MAX_CORE_SIZE_FM Map.Map String MaxCoreSize
#define DUMP_CORE_FM Map.Map String DumpCore
#define PERMIT_CALLS_FM Map.Map String PermitCalls
#define CHECK_FUSION_FM Map.Map String CheckFusion

#if MIN_VERSION_ghc(8,6,0)

-------------------------------------------------------------------------------
-- Core hits: locating and classifying interesting types in a binding
-------------------------------------------------------------------------------

-- | A hit found in the Core of a binding.
-- 1. 'CaseAlt' is a scrutiny that matched a specific data constructor;
-- 2. 'CaseScrut' is a scrutiny with no matched constructor -- a default-only
-- (or literal) @case@ that merely forces a value, e.g. @case s of _ -> ...@
-- where @s :: SPEC@ -- whose type comes from the case binder;
-- 3. 'Constr' is a construction or bare boxed use.
--
-- The 'Bool' each constructor carries is the /boundary/ flag -- 'True' for an
-- unavoidable crossing of the binding's boundary, not a fusion failure. The two
-- sides are dual:
--
-- * Pattern match ('CaseAlt', 'CaseScrut') -- the /input/ boundary: 'True' when
--   the scrutinized value is one of an eligible binding's own top-level
--   parameters (the leading lambda binders of its RHS), input handed in from
--   outside, so an unavoidable unpack.
--
-- * Construction ('Constr') -- the /output/ boundary: 'True' when the
--   construction sits in the binding's return\/tail position, output handed back
--   to the caller, so an unavoidable repack.
--
-- Excluded on the input side (flag 'False', so reported): lambdas nested below
-- the top-level parameters (stepper functions, join points, continuations),
-- and the parameters of any binding that is not the annotated function itself
-- or that takes part in a recursion cycle (see 'boundaryEligibleBinder'); the
-- annotated function's direct @$w@ worker /is/ included. Excluded on the
-- output side: any construction not in the direct tail spine -- one fed into a
-- call\/jump, let-bound, or built inside a nested lambda -- since it is
-- consumed within the binding. The tail of the body of a join point is in the
-- tail spine if the let that defines it is. Anything excluded is a real
-- fusion hit.
--
-- The 'Maybe Id' is the callee of a call boundary (see 'CallEnv'). It is the
-- function that a construction is passed to, or whose result a match takes
-- apart.
--
-- The 'SrcNotes' are the source notes around the hit (see 'ceNotes'). They
-- are used only in the messages.
data Context
    = CaseAlt Bool (Maybe Id) SrcNotes (Alt CoreBndr)
    | CaseScrut Bool (Maybe Id) SrcNotes CoreBndr
    | Constr Bool (Maybe Id) SrcNotes Id

-- Inspection detects everything detectable: it looks for interesting types
-- everywhere in a binding, in every subexpression including case scrutinees.
-- (Force-inlining is deliberately narrower; those choices are documented in
-- Fusion.Plugin.Fuse)
--
-- | Whether the leading parameters of a binding in the annotated function's
-- closure are a genuine argument /boundary/ (see 'Context'). Two conditions
-- must both hold:
--
-- 1. The binding /is/ the annotated function: its display name (which strips a
--    @$w@ worker prefix, see 'binderDisplayName') equals the annotated binder's.
--    This admits the user function and its direct @$w@ worker -- whose leading
--    lambdas carry the user's actual arguments (e.g. @$wfinallyIO size start@)
--    -- while rejecting internal helpers and specializations that the optimizer
--    named differently (e.g. a SpecConstr @$s$wgo@), whose parameters are loop
--    state, not arguments.
--
-- 2. The binding takes part in no recursion cycle -- direct /or/ mutual (see
--    'participatesInCycle'). A binding in a cycle is a loop, and a parameter it
--    threads back around the cycle is loop state, not a once-per-entry argument
--    unpack.
--
-- Any binding failing either test contributes no boundaries, so all its matches
-- are reported.
boundaryEligibleBinder
    :: [(CoreBndr, CoreExpr)] -> CoreBndr -> CoreBndr -> CoreExpr -> Bool
boundaryEligibleBinder allBinds root v e =
       binderDisplayName v == binderDisplayName root
    -- The commented check is cheaper, but a direct self-reference check would
    -- miss a loop routed through a same-named helper (@$wf -> $s$wgo -> $wf@);
    -- the reachability check does not, so a real fusion hit can never be
    -- hidden in a recursive worker.
    -- && not (v `elemVarSet` exprVarOccs e)
    && not (participatesInCycle allBinds v e)

-- | True if 'v' can be reached from its own RHS 'e' by following term-level
-- references transitively within 'allBinds' -- i.e. 'v' takes part in a
-- recursion cycle, whether direct (@v@'s RHS mentions @v@) or mutual (through
-- one or more other bindings that lead back to @v@).
--
-- TODO(perf): called per closure member with an O(n) list 'lookup' and a
-- rebuilt 'topSet'. For huge modules, precompute the cyclic members once from
-- 'binderClosure' and make eligibility an O(1) set lookup.
participatesInCycle :: [(CoreBndr, CoreExpr)] -> CoreBndr -> CoreExpr -> Bool
participatesInCycle allBinds v e0 = reach (refsOf e0) emptyVarSet

    where

    topSet = mkVarSet (map fst allBinds)

    -- The top-level binders directly referenced by an expression.
    refsOf e = nonDetEltsUniqSet (intersectVarSet (exprVarOccs e) topSet)

    reach [] _ = False
    reach (w : ws) seen
        | w == v               = True
        | w `elemVarSet` seen  = reach ws seen
        | otherwise            =
            case lookup w allBinds of
                Just e  -> reach (refsOf e ++ ws) (extendVarSet seen w)
                Nothing -> reach ws (extendVarSet seen w)

-------------------------------------------------------------------------------
-- Cold code
-------------------------------------------------------------------------------

#if !MIN_VERSION_ghc(9,0,0)
exprIsDeadEnd :: CoreExpr -> Bool
exprIsDeadEnd = exprIsBottom
#endif

-------------------------------------------------------------------------------
-- Source notes
-------------------------------------------------------------------------------

-- | The spans of the source notes that GHC puts around an expression when the
-- code is compiled with @-g1@ or above, outermost first. GHC keeps them in the
-- unfoldings, so the code that is inlined from another module keeps the
-- spans of that module. GHC floats and merges the ticks, so the innermost
-- note is not always the origin of the expression.
type SrcNotes = [RealSrcSpan]

-- | The span of a source note. With GHC before 9.10, the source notes are
-- not used, so that the code does not depend on how these versions define
-- them.
#if MIN_VERSION_ghc(9,10,0)
tickSrcSpan :: CoreTickish -> Maybe RealSrcSpan
tickSrcSpan (SourceNote sp _) = Just sp
tickSrcSpan _ = Nothing
#else
tickSrcSpan :: a -> Maybe RealSrcSpan
tickSrcSpan _ = Nothing
#endif

-- | The source notes in the ticks directly around an expression, and the
-- expression under them.
collectSrcNotes :: CoreExpr -> (SrcNotes, CoreExpr)
collectSrcNotes (Tick t e) =
    let (ns, e1) = collectSrcNotes e
    in (maybe ns (: ns) (tickSrcSpan t), e1)
collectSrcNotes e = ([], e)

-- | The source notes of an expression: the notes directly around it, or the
-- notes of the enclosing expression if it has none.
nestSrcNotes :: SrcNotes -> SrcNotes -> SrcNotes
nestSrcNotes outer [] = outer
nestSrcNotes _ ns = ns

-- | Show the source notes, innermost first, for a message. A span that
-- contains another span of the list, such as the span of a whole definition,
-- says less about the origin of the hit, so it is left out.
showSrcNotes :: SrcNotes -> String
showSrcNotes [] = ""
showSrcNotes ns =
    " at " ++ DL.intercalate ", " (map showSpan (reverse specific))

    where

    distinct = DL.nub ns
    specific =
        filter
            (\a -> not (any (\b -> b /= a && containsSpan a b) distinct))
            distinct

    -- In the form that GHC uses: file:line:col-col for a span on one line,
    -- file:(line,col)-(line,col) for a span on several lines.
    showSpan sp =
        let l1 = srcSpanStartLine sp
            l2 = srcSpanEndLine sp
            c1 = srcSpanStartCol sp
            c2 = srcSpanEndCol sp
            -- The end column is one past the last character.
            pos
                | l1 /= l2 =
                    "(" ++ show l1 ++ "," ++ show c1 ++ ")-("
                        ++ show l2 ++ "," ++ show (c2 - 1) ++ ")"
                | c2 - c1 <= 1 = show l1 ++ ":" ++ show c1
                | otherwise =
                    show l1 ++ ":" ++ show c1 ++ "-" ++ show (c2 - 1)
        in unpackFS (srcSpanFile sp) ++ ":" ++ pos

-------------------------------------------------------------------------------
-- Join point parameters that are only called
-------------------------------------------------------------------------------

-- | Remove the casts and ticks around an expression.
stripCastsTicks :: CoreExpr -> CoreExpr
stripCastsTicks (Cast e _) = stripCastsTicks e
stripCastsTicks (Tick _ e) = stripCastsTicks e
stripCastsTicks e = e

-- | Remove the casts, ticks and lambdas around an expression.
stripLams :: CoreExpr -> CoreExpr
stripLams (Lam _ e) = stripLams e
stripLams (Cast e _) = stripLams e
stripLams (Tick _ e) = stripLams e
stripLams e = e

-- | Like 'collectArgs', but also through the casts and ticks around the head
-- of a call, as in @(f x `cast` co) s@.
collectCallArgs :: CoreExpr -> (CoreExpr, [CoreExpr])
collectCallArgs = go []

    where

    go args (App f a) = go (a : args) f
    go args (Cast e _) = go args e
    go args (Tick _ e) = go args e
    go args e = (e, args)

-- | For each argument of a call with the given head, whether the argument is
-- passed to a join point parameter that is only called. The first argument
-- is the result of 'calledJoinParams'.
calledArgs :: VarEnv [Bool] -> CoreExpr -> [Bool]
calledArgs env fun =
    case fun of
        Var j | Just flags <- lookupVarEnv env j -> flags ++ repeat False
        _ -> repeat False

-- | The join points in an expression and their parameters, type parameters
-- included.
joinParams :: CoreExpr -> [(Id, [Var])]
joinParams = go

    where

    go (Let b e) = concatMap goBind (flattenBinds [b]) ++ go e
    go (App f a) = go f ++ go a
    go (Lam _ e) = go e
    go (Case e _ _ alts) =
        go e ++ concatMap (\(ALT_CONSTR(_,_,rhs)) -> go rhs) alts
    go (Cast e _) = go e
    go (Tick _ e) = go e
    go _ = []

    goBind (b, rhs)
        | isJoinId b =
            let (ps, body) = collectNBinders (idJoinArity b) rhs
            in (b, ps) : go body
        | otherwise = go rhs

-- | The given variables whose value may escape in an expression, assuming
-- that the join point parameters that the first argument marks as only
-- called are only called. A variable does not escape at a saturated call of
-- it outside deferred code (see 'csDeferred'), and where it is passed as an
-- argument of a jump to a parameter that is only called. The call is
-- saturated if its type is not a function type. Any other occurrence lets
-- the value escape, for example to a function that may call it inside
-- @catch#@, or as the result.
escapingVars :: VarEnv [Bool] -> VarSet -> CoreExpr -> VarSet
escapingVars env cands = go False

    where

    var v
        | v `elemVarSet` cands = unitVarSet v
        | otherwise = emptyVarSet

    partial t = isFunTy t || isForAllTy t

    go _ (Var v) = var v
    go d e@(App _ _) =
        let (fun, args) = collectCallArgs e
            headVars =
                case fun of
                    Var v
                        | d || partial (exprType e) -> var v
                        | otherwise -> emptyVarSet
                    _ -> go d fun
        in unionVarSets
            (headVars : zipWith (goArg d) (calledArgs env fun) args)
    go d (Lam b e) = go (d || isId b) e
    go d (Let b e) = unionVarSets (go d e : map (goBind d) (flattenBinds [b]))
    go d (Case e _ _ alts) =
        unionVarSets (go d e : [go d rhs | ALT_CONSTR(_,_,rhs) <- alts])
    go d (Cast e _) = go d e
    go d (Tick _ e) = go d e
    go _ _ = emptyVarSet

    goBind d (b, rhs)
        | isJoinId b = go d (snd (collectNBinders (idJoinArity b) rhs))
        | otherwise = go True rhs

    -- The body of a lambda passed to a parameter that is only called runs
    -- where the parameter is called.
    goArg d called a
        | called && not d =
            case stripCastsTicks a of
                Var _ -> emptyVarSet
                _ -> go False (stripLams a)
        | otherwise = go True a

-- | For each join point in an expression, whether each of its parameters is
-- only called (see 'escapingVars'). A join point is a part of the binding in
-- which it is defined, so a parameter that is only called runs at the call,
-- where no function can catch its exception. A parameter passed in a jump to
-- a parameter that is only called, as in a loop, is also only called. The
-- result is the greatest set of parameters with this property.
calledJoinParams :: CoreExpr -> VarEnv [Bool]
calledJoinParams expr
    | null joins = emptyVarEnv
    | otherwise = loop emptyVarSet

    where

    joins = joinParams expr
    cands = mkVarSet (concatMap snd joins)

    envOf esc =
        mkVarEnv [(j, map (not . (`elemVarSet` esc)) ps) | (j, ps) <- joins]

    loop esc =
        let esc1 = esc `unionVarSet` escapingVars (envOf esc) cands expr
        in if sizeVarSet esc1 == sizeVarSet esc
           then envOf esc
           else loop esc1

-- | The state of a traversal that finds cold code. Cold code runs at most
-- once before the computation ends, for example a call to 'error', so its
-- cost does not grow with the number of elements. With a @Permit...@
-- annotation, the hits in cold code are not reported, except the hits on a
-- 'Fuse' type.
--
-- An expression is cold if GHC considers it a dead end ('exprIsDeadEnd'),
-- it is not deferred (see 'csDeferred'), and it cannot be a loop (see
-- 'csLoops'). Everything below a cold expression is cold.
data ColdState = ColdState
    { csActive :: Bool
    -- ^ Whether to find cold code at all.
    , csCold :: Bool
    -- ^ The current expression is cold.
    , csDeferred :: Bool
    -- ^ The current expression may be evaluated later, possibly for every
    -- element. This is the case for an argument of a call, the body of a
    -- value lambda, and the RHS of a let binding that is not a join point.
    -- The function that receives it may catch the exception, as @catch#@
    -- does with its action, so it is never cold. However, an argument of a
    -- jump to a join point parameter that is only called is not deferred,
    -- and neither is the body of a lambda there (see 'csCalled').
    , csCalled :: VarEnv [Bool]
    -- ^ For each join point, whether each of its parameters is only called
    -- (see 'calledJoinParams').
    , csLoops :: VarSet
    -- ^ The recursive binders in scope. A loop without an exit is a dead
    -- end, but it is the hot path, so an expression that refers to one of
    -- these binders is not cold.
    }

-- | The state at the start of the body of a binding.
coldStart :: Bool -> Bool -> Bool -> VarSet -> ColdState
coldStart active cold deferred loops =
    ColdState
        { csActive = active
        , csCold = cold
        , csDeferred = deferred
        , csCalled = emptyVarEnv
        , csLoops = loops
        }

-- | The state for the whole body of a binding, with the join point parameters
-- in it that are only called.
coldBody :: ColdState -> CoreExpr -> ColdState
coldBody cs e
    | csActive cs = cs { csCalled = calledJoinParams e }
    | otherwise = cs

-- | True if the expression contains a recursive binding, which may be a loop
-- without an exit.
hasRecBind :: CoreExpr -> Bool
hasRecBind (Let (Rec _) _) = True
hasRecBind (Let (NonRec _ e1) e2) = hasRecBind e1 || hasRecBind e2
hasRecBind (App e1 e2) = hasRecBind e1 || hasRecBind e2
hasRecBind (Lam _ e) = hasRecBind e
hasRecBind (Case e _ _ alts) =
    hasRecBind e || any (\(ALT_CONSTR(_,_,e1)) -> hasRecBind e1) alts
hasRecBind (Cast e _) = hasRecBind e
hasRecBind (Tick _ e) = hasRecBind e
hasRecBind _ = False

-- | The state for the given expression, which is a subexpression of the
-- expression of the given state.
coldEnter :: ColdState -> CoreExpr -> ColdState
coldEnter cs e
    | csActive cs
    , not (csCold cs)
    , not (csDeferred cs)
    , exprIsDeadEnd e
    , not (hasRecBind e)
    , disjointVarSet (exprFreeVars e) (csLoops cs) = cs { csCold = True }
    | otherwise = cs

-- | The state for an expression that may be evaluated later (see
-- 'csDeferred').
coldDefer :: ColdState -> ColdState
coldDefer cs = cs { csDeferred = True }

-- | The state in the scope of recursive binders (see 'csLoops').
coldLoops :: [Var] -> ColdState -> ColdState
coldLoops vs cs = cs { csLoops = extendVarSetList (csLoops cs) vs }

-- | The variables, both occurrences and binders, and the types that occur in
-- an expression outside cold code. The 'Bool' is 'True' for an item in
-- deferred code (see 'csDeferred'). The 'SrcNotes' are the source notes
-- around the item (see 'nestSrcNotes').
nonColdItems
    :: ColdState -> CoreExpr -> [(Bool, SrcNotes, Either Var Type)]
nonColdItems cs0 e0 = go [] (coldBody cs0 e0) e0

    where

    go ns cs e =
        let cs1 = coldEnter cs e
        in if csCold cs1 then [] else goE ns cs1 e

    item ns cs x = (csDeferred cs, ns, x)

    goE ns cs (Var v) = [item ns cs (Left v)]
    goE _ _ (Lit _) = []
    goE ns cs e@(App _ _) =
        let (fun, args) = collectArgs e
        in go ns cs fun
            ++ concat
                (zipWith (goArg ns cs) (calledArgs (csCalled cs) fun) args)
    goE ns cs (Lam b e) =
        item ns cs (Left b) : go ns (if isId b then coldDefer cs else cs) e
    goE ns cs (Let b e) =
        let cs1 =
                case b of
                    Rec bs -> coldLoops (map fst bs) cs
                    NonRec _ _ -> cs
        in goBind ns cs1 b ++ go ns cs1 e
    goE ns cs (Case e b t alts) =
        go ns cs e
            ++ [item ns cs (Left b), item ns cs (Right t)]
            ++ concatMap (goAlt ns cs) alts
    goE ns cs (Cast e _) = go ns cs e
    goE ns cs e@(Tick _ _) =
        let (ns1, e1) = collectSrcNotes e
        in go (nestSrcNotes ns ns1) cs e1
    goE ns cs (Type t) = [item ns cs (Right t)]
    goE _ _ (Coercion _) = []

    goAlt ns cs (ALT_CONSTR(_,bs,e)) =
        map (item ns cs . Left) bs ++ go ns cs e

    goArg ns cs called a
        | called = goCalled ns cs a
        | otherwise = go ns (coldDefer cs) a

    -- An argument passed to a join point parameter that is only called
    -- (see 'csCalled').
    goCalled ns cs (Lam b e) = item ns cs (Left b) : goCalled ns cs e
    goCalled ns cs (Cast e _) = goCalled ns cs e
    goCalled ns cs e@(Tick _ _) =
        let (ns1, e1) = collectSrcNotes e
        in goCalled (nestSrcNotes ns ns1) cs e1
    goCalled ns cs e = go ns cs e

    goBind ns cs (NonRec b e) = item ns cs (Left b) : goRhs ns cs b e
    goBind ns cs (Rec bs) =
        concatMap (\(b, e) -> item ns cs (Left b) : goRhs ns cs b e) bs

    goRhs ns cs b e
        | isJoinId b =
            let (bs, body) = collectNBinders (idJoinArity b) e
            in map (item ns cs . Left) bs ++ go ns cs body
        | otherwise = go ns (coldDefer cs) e

-- | The recursive members of the closure of a binding (see 'csLoops').
closureLoops :: [(CoreBndr, CoreExpr)] -> CoreBndr -> VarSet
closureLoops allBinds root =
    mkVarSet
        [ v
        | (v, e) <- binderClosure allBinds root
        , participatesInCycle allBinds v e
        ]

-- | The members of the closure of a binding that run outside cold code.
data HotMembers = HotMembers
    { hmHot :: VarSet
    -- ^ The members that the binding uses outside cold code, directly or
    -- through other such members. The other members, for example a floated
    -- @lvl@ binding that only calls 'error', are cold.
    , hmDeferred :: VarSet
    -- ^ The hot members that are used in deferred code (see 'csDeferred'),
    -- directly or through other such members. All their code is deferred.
    }

-- | Find the hot members of the closure of a binding (see 'HotMembers').
hotMembers :: [(CoreBndr, CoreExpr)] -> CoreBndr -> HotMembers
hotMembers allBinds root = go [(root, False)] emptyVarSet emptyVarSet

    where

    closure = binderClosure allBinds root
    topSet = mkVarSet (map fst closure)
    loops = closureLoops allBinds root

    refs deferred e =
        [ (v, d)
        | (d, _, Left v) <- nonColdItems (coldStart True False deferred loops)
                            (snd (collectBinders e))
        , v `elemVarSet` topSet
        ]

    -- A member is visited again if it is first reached from code that is not
    -- deferred, and later from deferred code.
    go [] hot deferred = HotMembers hot deferred
    go ((v, d) : vs) hot deferred
        | v `elemVarSet` deferred = go vs hot deferred
        | v `elemVarSet` hot && not d = go vs hot deferred
        | otherwise =
            let hot1 = extendVarSet hot v
                deferred1 = if d then extendVarSet deferred v else deferred
            in case lookup v closure of
                Just e -> go (refs d e ++ vs) hot1 deferred1
                Nothing -> go vs hot1 deferred1

-- | The state at the start of the body of a member of the closure of a
-- binding. The first argument is 'True' if cold code is to be found.
memberColdState
    :: Bool -> HotMembers -> VarSet -> CoreBndr -> ColdState
memberColdState active hm loops v =
    coldStart
        active
        (active && not (v `elemVarSet` hmHot hm))
        (v `elemVarSet` hmDeferred hm)
        loops

-------------------------------------------------------------------------------
-- Call boundaries
-------------------------------------------------------------------------------

-- | True for the head of a call. A data constructor builds a value, and a
-- jump to a join point passes the state of a loop, so neither is a call
-- boundary.
isCallHead :: Id -> Bool
isCallHead v = not (isJust (isDataConId_maybe v)) && not (isJoinId v)

-- | True for the head of a data constructor application.
isDataConHead :: CoreExpr -> Bool
isDataConHead (Var v) = isJust (isDataConId_maybe v)
isDataConHead _ = False

-- | The function that an expression calls, if the expression is a call with
-- at least one value argument.
callHead :: CoreExpr -> Maybe Id
callHead e =
    case collectArgs (stripCastsTicks e) of
        (Var v, args) | isCallHead v, any isValArg args -> Just v
        _ -> Nothing

-- | The function that an argument of the given application is passed to. The
-- fields of a constructor application are passed to the function that the
-- application itself is passed to.
argCallee :: Maybe Id -> CoreExpr -> Maybe Id
argCallee outer fun
    | isDataConHead fun = outer
    | Var v <- fun, isCallHead v = Just v
    | otherwise = Nothing

-- | The function that a variable is passed to, if every occurrence of the
-- variable in the expression is an argument of a call to that function. An
-- occurrence in the RHS of a let binding counts as an argument of the
-- function that the binder is passed to, for example in
-- @let x = I# y; m = Just x in f m@.
soleCallee :: Var -> CoreExpr -> Maybe Id
soleCallee y body =
    case go Nothing body of
        Just g : rest | all (== Just g) rest -> Just g
        _ -> Nothing

    where

    go argOf (Var v) = [argOf | v == y]
    go argOf e@(App _ _) =
        let (fun, args) = collectArgs e
        in go Nothing fun ++ concatMap (go (argCallee argOf fun)) args
    go _ (Lam _ e) = go Nothing e
    go argOf (Let (NonRec b rhs) e) = go (soleCallee b e) rhs ++ go argOf e
    go argOf (Let b e) = concatMap (go Nothing) (rhssOfBind b) ++ go argOf e
    go argOf (Case e _ _ alts) =
        go Nothing e ++ concatMap (go argOf) (rhssOfAlts alts)
    go argOf (Cast e _) = go argOf e
    go argOf (Tick _ e) = go argOf e
    go _ _ = []

-- | The calls that the current expression of a traversal belongs to.
data CallEnv = CallEnv
    { ceArgOf :: Maybe Id
    -- ^ The function that the value of the current expression is passed to as
    -- an argument. The value can be passed directly, as a field of a
    -- constructor application, or through a let binding that is passed only
    -- to that function. The alternatives of a case and the body of a let
    -- produce the value of the case or the let.
    , ceResults :: VarEnv Id
    -- ^ The variables that hold the result of a call, or a field of such a
    -- result, with the function called. In IO code the result comes in an
    -- unboxed tuple.
    , ceNotes :: SrcNotes
    -- ^ The source notes around the current expression (see
    -- 'nestSrcNotes'). They are not related to the calls, but the
    -- traversal carries them in this environment too.
    }

-- | The 'CallEnv' at the start of the body of a binding.
callEnvStart :: CallEnv
callEnvStart =
    CallEnv { ceArgOf = Nothing, ceResults = emptyVarEnv, ceNotes = [] }

-- | The function whose result a @case@ on the given scrutinee takes apart.
scrutCallee :: CallEnv -> CoreExpr -> Maybe Id
scrutCallee ce scrut =
    case callHead scrut of
        Just g -> Just g
        Nothing ->
            case stripCastsTicks scrut of
                Var r -> lookupVarEnv (ceResults ce) r
                _ -> Nothing

-- | A generated binding, such as a worker @$wfoo@ or a specialization
-- @$sfoo@, without the prefixes that GHC adds to the name of @foo@.
stripGenerated :: String -> String
stripGenerated ('$' : 'w' : rest) = stripGenerated rest
stripGenerated ('$' : 's' : rest) = stripGenerated rest
stripGenerated name = name

-- | True if a call to the first function is a call to the second, permitted
-- one. A worker or a specialization of a function stands for the function.
-- A specialization of an imported function is defined in the current module,
-- so the modules are compared only for a name without generated prefixes.
isCallTo :: Id -> Name -> Bool
isCallTo g n =
    stripped == getOccString n
        && (stripped /= occ
                || nameModule_maybe (getName g) == nameModule_maybe n)

    where

    occ = getOccString g
    stripped = stripGenerated occ

-- | The function that a definition only renames, for example @hGetBufSome1@
-- in @hGetBufSome = hGetBufSome1 `cast` co@. GHC defines an IO function in
-- this way, and the callers call the renamed function.
aliasOf :: CoreExpr -> Maybe Id
aliasOf (Lam v e) | isTyVar v = aliasOf e
aliasOf (Cast e _) = aliasOf e
aliasOf (Tick _ e) = aliasOf e
aliasOf (App e (Type _)) = aliasOf e
aliasOf (Var v) | isCallHead v = Just v
aliasOf _ = Nothing

-- | The function that a definition only wraps, for example @hPutBuf2@ in
-- the unfolding of @hPutBuf1@:
--
-- > \h ptr n s -> case hPutBuf2 h ptr n True s of (# s1, _ #) -> (# s1, () #)
--
-- A wrapper calls the function and returns its result, or a constructor
-- application whose arguments are variables or literals. GHC inlines such a
-- definition, and the callers call the wrapped function.
wrappedCallee :: CoreExpr -> Maybe Id
wrappedCallee (Lam _ e) = wrappedCallee e
wrappedCallee (Cast e _) = wrappedCallee e
wrappedCallee (Tick _ e) = wrappedCallee e
wrappedCallee (Case scrut _ _ [ALT_CONSTR(_,_,rhs)])
    | isTrivialResult rhs = externalCallHead scrut
wrappedCallee e = externalCallHead e

-- | True if an expression is a variable, a literal or a constructor
-- application whose arguments are variables or literals.
isTrivialResult :: CoreExpr -> Bool
isTrivialResult e =
    exprIsTrivial e
        || case collectArgs (stripCastsTicks e) of
            (Var v, args) ->
                isJust (isDataConWorkId_maybe v) && all exprIsTrivial args
            _ -> False

-- | The function that an expression calls, if it is a top-level function.
externalCallHead :: CoreExpr -> Maybe Id
externalCallHead e =
    case callHead e of
        Just g | isExternalName (getName g) -> Just g
        _ -> Nothing

-- | The names that stand for a function in a Permit list: its own name, and
-- the function that its definition renames (see 'aliasOf'). The definition of
-- a function of the current module is its binding, that of an imported
-- function is its unfolding. For an imported function, the names also
-- include the function that the definition wraps (see 'wrappedCallee'), and
-- the functions that these rename or wrap in turn. For example, @hPutBuf@
-- renames @hPutBuf1@, which wraps @hPutBuf2@. The arguments are the
-- top-level bindings and the module of the current module.
permittedNames
    :: [(CoreBndr, CoreExpr)] -> Maybe Module -> Name -> CoreM [Name]
permittedNames allBinds thisModule n =
    case [e | (v, e) <- allBinds, getName v == n] of
        e : _ -> return (n : aliasNames e)
        []
            | nameModule_maybe n == thisModule -> return [n]
            | otherwise -> (n :) <$> definedBy [n] n

    where

    aliasNames = maybe [] (\g -> [getName g]) . aliasOf

    renamedOrWrapped e =
        case aliasOf e of
            Just g -> Just g
            Nothing -> wrappedCallee e

    -- The functions that an imported function renames or wraps, and those
    -- that they rename or wrap in turn. The names already visited stop a
    -- cycle.
    definedBy seen m = do
        i <- lookupId m
        case maybeUnfoldingTemplate (realIdUnfolding i)
                >>= renamedOrWrapped of
            Just g | getName g `notElem` seen ->
                (getName g :) <$> definedBy (getName g : seen) (getName g)
            _ -> return []

-- | The names that stand for the functions of the 'PermitCalls' annotation
-- of a binding (see 'permittedNames'). The names that are not functions are
-- left out; 'reportInspected' reports them as errors.
permittedCallNames
    :: [(CoreBndr, CoreExpr)] -> PERMIT_CALLS_FM -> CoreBndr -> CoreM [Name]
permittedCallNames allBinds callAnns b =
    case lookupBinderAnn b callAnns of
        Nothing -> return []
        Just (PermitCalls thNames) -> do
            names <- resolveTHNames thNames
            let thisModule = nameModule_maybe (getName b)
            concat
                <$> mapM (permittedNames allBinds thisModule)
                        (filter isVarName names)

-- | The top-level bindings without the functions that a binding permits the
-- calls to. Such a function is not inlined, so its body is not a part of the
-- binding, and the closure of the binding (see 'binderClosure') stops at it.
-- The binding itself is kept, even if it permits the calls to itself.
closureBindings
    :: [(CoreBndr, CoreExpr)] -> CoreBndr -> [Name] -> [(CoreBndr, CoreExpr)]
closureBindings allBinds b names =
    filter (\(v, _) -> v == b || not (any (isCallTo v) names)) allBinds

-- | The callee of a call boundary as shown in a report: a function that a
-- Permit list can name, qualified with its module, without generated
-- prefixes. Only such a function is shown. A binder that GHC generates has
-- an internal name, which has no module. Such a binder is shown only if it is
-- a worker or a specialization of a function of the current module, such as
-- @$wfoo@ for @foo@, or the function that such a function renames (see
-- 'aliasOf'). Other generated binders, such as a floated @lvl@ or a local
-- function floated to the top level, cannot be named. The arguments are the
-- external top-level binders that rename a generated binder, the names of the
-- external top-level binders and the module of the current module.
calleeDisplayName
    :: VarEnv Id -> [String] -> Maybe Module -> Id -> Maybe String
calleeDisplayName renamedBy externalTop thisModule g
    | Just v <- lookupVarEnv renamedBy g =
        calleeDisplayName emptyVarEnv externalTop thisModule v
    | isExternalName name = Just (qualify (nameModule_maybe name))
    | stripped /= occ && stripped `elem` externalTop =
        Just (qualify thisModule)
    | otherwise = Nothing

    where

    name = getName g
    occ = getOccString g
    stripped = stripGenerated occ
    qualify m =
        maybe "" ((++ ".") . moduleNameString . moduleName) m
            ++ stripped

-- | Report whether data constructors of interest are case matched or returned
-- anywhere in the binders, not just case match on entry or construction on
-- return.
--
containsAnns
    :: DynFlags -> (Name -> Bool) -> Bool -> (Context -> Bool) -> ColdState
    -> CoreBind -> [([CoreBind], Context)]
containsAnns dflags isInteresting boundaryEligible dropCold cs0 bind =
    -- 'parents' is the current binder's let-parent chain (extended on entry to
    -- each let). 'lams' holds the binding's own top-level parameters: a @case@
    -- on one of them is a boundary unpack (see 'Context'). It is seeded once,
    -- from the leading lambdas of the RHS, and never extended -- lambdas nested
    -- deeper (steppers, join points) bind values produced within the binding.
    goBind bind

    where

    -- Split a binding's RHS into its leading lambda binders (the function's own
    -- parameters) and the body under them.
    collectLams :: CoreExpr -> ([CoreBndr], CoreExpr)
    collectLams (Lam b e) = let (bs, body) = collectLams e in (b : bs, body)
    collectLams e         = ([], e)

    goBind :: CoreBind -> [([CoreBind], Context)]
    goBind b@(NonRec _ e) =
        let (bndrs, body) = collectLams e
            -- A boundary exists only at a user function's signature. In a
            -- compiler-generated binding (a @$w@ worker, a @$s@ specialization,
            -- etc.) the leading lambdas are internal plumbing -- loop state or
            -- specialized arguments the optimizer invented -- not external
            -- input, so we seed no boundary here and report all its matches.
            lams | boundaryEligible = mkVarSet (filter isId bndrs)
                 | otherwise        = emptyVarSet
            -- The body is in return position only for an eligible binding;
            -- there its tail constructions are the unavoidable output repack.
        in go boundaryEligible lams [b] (coldBody cs0 body) callEnvStart body
    goBind (Rec bs) = bs >>= (\(v, e) -> goBind (NonRec v e))

    -- A @case@ scrutinee is a boundary unpack when, after peeling any 'Cast' or
    -- 'Tick' wrappers, it is a bare reference to a top-level parameter. An
    -- application head (e.g. @step s@) is deliberately not peeled: that is a
    -- computed value, not a parameter, so it is not a boundary.
    scrutVar :: CoreExpr -> Maybe Id
    scrutVar (Var v)    = Just v
    scrutVar (Cast e _) = scrutVar e
    scrutVar (Tick _ e) = scrutVar e
    scrutVar _          = Nothing

    -- We exclude by boundary rather than positively selecting let-bound
    -- scrutinees: a leftover `case step s of Yield/..` has an /application/
    -- scrutinee (not a let binder), and that is the main failure to catch.
    isBoundaryScrut :: VarSet -> CoreExpr -> Bool
    isBoundaryScrut lams scrut =
        maybe False (`elemVarSet` lams) (scrutVar scrut)

    -- A data-constructor 'Id' of an interesting type is a construction hit,
    -- whether applied to its fields (head of an 'App' spine, e.g. `Yield x y`)
    -- or nullary (a bare 'Var', e.g. `Nothing`, `[]`). An ordinary variable is
    -- not: even at a boxed type like `Int` it only references a value boxed
    -- elsewhere, so it allocates nothing.
    dataConHit
        :: Bool -> CallEnv -> [CoreBind] -> Id -> [([CoreBind], Context)]
    dataConHit inRet ce parents i
        | Just dcon <- isDataConId_maybe i
        , isInteresting (getName (familyTyCon (dataConTyCon dcon))) =
            [(parents, Constr inRet (ceArgOf ce) (ceNotes ce) i)]
        | otherwise = []

    -- Like 'dataConHit' but keyed on a binder's /type/ rather than a data
    -- constructor: a scrutiny hit when the case binder's type is an
    -- interesting TyCon. Used for a default-only (or literal) case, which
    -- matches no data constructor, so the type must come from the scrutinee.
    -- The type of the binder can be a type synonym, such as @String@.
    -- 'tyConAppTyCon_maybe' expands it, so the hit names the type that the
    -- synonym stands for, which is the type that a list can name.
    scrutHit
        :: [CoreBind] -> Bool -> Maybe Id -> SrcNotes -> CoreBndr
        -> [([CoreBind], Context)]
    scrutHit parents boundary callee notes bndr =
        case tyConAppTyCon_maybe (varType bndr) of
            Just tycon | isInteresting (getName (familyTyCon tycon)) ->
                [(parents, CaseScrut boundary callee notes bndr)]
            _ -> []

    -- Drop the hits in cold code that the caller does not want reported (see
    -- 'ColdState').
    emit :: ColdState -> [([CoreBind], Context)] -> [([CoreBind], Context)]
    emit cs hits
        | csCold cs = filter (not . dropCold . snd) hits
        | otherwise = hits

    -- The 'Bool' is 'inRet': whether the current position is the binding's
    -- return/tail position, used to flag a construction as an output boundary.
    go
        :: Bool -> VarSet -> [CoreBind] -> ColdState -> CallEnv -> CoreExpr
        -> [([CoreBind], Context)]
    go inRet lams parents cs ce e =
        goE inRet lams parents (coldEnter cs e) ce e

    goE
        :: Bool -> VarSet -> [CoreBind] -> ColdState -> CallEnv -> CoreExpr
        -> [([CoreBind], Context)]

    -- Match and record the case alternative if it contains a constructor
    -- annotated with "Fuse", and traverse both the scrutinee and the Alt
    -- expressions to discover more hits and let bindings. Traversing the
    -- scrutinee ('scrut') matters for matches buried there -- e.g. a stream
    -- stepper lambda passed to an un-inlined imported combinator (such as
    -- 'foldBreak'), which lands in the scrutinee of the outer result-unpacking
    -- @case (# _, _ #)@. The scrutinee is not in return position; each alt
    -- inherits the case's return position. If the scrutinee is the result of
    -- a call, the case binder and the fields that the alternatives bind are
    -- results of that call too.
    goE inRet lams parents cs ce (Case scrut caseBndr _ alts) =
        let callee = scrutCallee ce scrut
            altCe =
                case callee of
                    Just g ->
                        ce { ceResults =
                                extendVarEnvList (ceResults ce)
                                    [ (v, g)
                                    | v <- caseBndr
                                        : concatMap
                                            (\(ALT_CONSTR(_,bs,_)) -> bs)
                                            alts
                                    ]
                           }
                    Nothing -> ce
            binders =
                   go False lams parents cs ce { ceArgOf = Nothing } scrut
                ++ (alts >>= (\(ALT_CONSTR(_,_,expr1)) ->
                                  go inRet lams parents cs altCe expr1))
            boundary = isBoundaryScrut lams scrut
            hit =
                case altsContainsAnn familyTyCon dflags isInteresting alts of
                    Just x ->
                        [(parents, CaseAlt boundary callee (ceNotes ce) x)]
                    -- 'altsContainsAnn' recognizes an interesting type only
                    -- through a matched data constructor. A default-only (or
                    -- literal) case has none, so fall back to the scrutinee's
                    -- type -- otherwise e.g. `case s of _ -> ...` with `s ::
                    -- SPEC` would go unreported.
                    Nothing ->
                        scrutHit parents boundary callee (ceNotes ce) caseBndr
        in emit cs hit ++ binders

    -- A construction's fields stay in return position; the arguments of an
    -- ordinary call/jump are consumed inputs, so they leave return position.
    -- An argument may be evaluated later, so it is never cold, unless it is
    -- passed to a join point parameter that is only called (see
    -- 'ColdState').
    goE inRet lams parents cs ce e@(App _ _) =
        let (fun, args) = collectArgs e
            hit = case fun of
                Var i -> dataConHit inRet ce parents i
                _ -> []
            argRet = inRet && isDataConHead fun
            argCe = ce { ceArgOf = argCallee (ceArgOf ce) fun }
            goArg called a
                | called = goCalled lams parents cs argCe a
                | otherwise = go argRet lams parents (coldDefer cs) argCe a
        in emit cs hit
            ++ go inRet lams parents cs ce fun
            ++ concat (zipWith goArg (calledArgs (csCalled cs) fun) args)

    goE inRet _ parents cs ce (Var i) =
        emit cs (dataConHit inRet ce parents i)

    -- Recursive traversal. A variable bound to the result of a call holds a
    -- result of that call.
    goE inRet lams parents cs ce (Let bndr expr1) =
        let cs1 =
                case bndr of
                    Rec bs -> coldLoops (map fst bs) cs
                    NonRec _ _ -> cs
            bodyCe =
                case bndr of
                    NonRec v rhs | Just g <- callHead rhs ->
                        ce { ceResults = extendVarEnv (ceResults ce) v g }
                    _ -> ce
        in goLet inRet lams parents cs1 ce expr1 bndr
            ++ go inRet lams parents cs1 bodyCe expr1
    -- A lambda nested below the top-level parameters (a stepper, join point or
    -- continuation) binds a value produced within the binding, not one handed in
    -- from outside, so it does /not/ extend 'lams'; nor is its body the outer
    -- binding's return, so 'inRet' drops to 'False'. Only the RHS's leading
    -- lambdas, seeded in 'goBind', are boundary parameters. The body of a
    -- value lambda may run later, so it is never cold (see 'ColdState').
    goE _ lams parents cs ce (Lam b expr1) =
        go False lams parents (if isId b then coldDefer cs else cs)
            ce { ceArgOf = Nothing } expr1
    goE inRet lams parents cs ce (Cast expr1 _) =
        go inRet lams parents cs ce expr1

    -- A 'Tick' (cost-centre, HPC, or debug/source note, present under -prof,
    -- -fhpc, or -g) wraps a sub-expression, which may itself contain matches or
    -- constructions, so descend into it. The source notes in the ticks are
    -- the notes of the hits in the sub-expression.
    goE inRet lams parents cs ce e@(Tick _ _) =
        let (notes, expr1) = collectSrcNotes e
            ce1 = ce { ceNotes = nestSrcNotes (ceNotes ce) notes }
        in go inRet lams parents cs ce1 expr1

    -- These carry no sub-expression to traverse.
    goE _ _ _ _ _ (Lit _) = []
    goE _ _ _ _ _ (Type _) = []
    goE _ _ _ _ _ (Coercion _) = []

    -- An argument passed to a join point parameter that is only called is
    -- not deferred, and neither is the body of a lambda there (see
    -- 'csCalled').
    goCalled
        :: VarSet -> [CoreBind] -> ColdState -> CallEnv -> CoreExpr
        -> [([CoreBind], Context)]
    goCalled lams parents cs ce (Lam _ e) =
        goCalled lams parents cs ce { ceArgOf = Nothing } e
    goCalled lams parents cs ce (Cast e _) = goCalled lams parents cs ce e
    goCalled lams parents cs ce (Tick _ e) = goCalled lams parents cs ce e
    goCalled lams parents cs ce e = go False lams parents cs ce e

    -- A let-bound RHS is not the binding's return value (conservatively: we do
    -- not chase a let-bound construction that is later returned through its
    -- binder), so it is traversed with 'inRet' = 'False'. However, a join
    -- point is always in tail position, so the result of its body is the
    -- result of the let, and the body is in return position if the let is.
    -- For example, a loop returns its result from the body of a join point
    -- at its exit. The RHS of a join point runs when it is jumped to, but any
    -- other RHS may be evaluated later, so it is never cold (see
    -- 'ColdState'). The constructions in a non-recursive RHS are passed to a
    -- function if the binder is passed only to that function in the body of
    -- the let.
    goLet
        :: Bool -> VarSet -> [CoreBind] -> ColdState -> CallEnv -> CoreExpr
        -> CoreBind -> [([CoreBind], Context)]
    goLet inRet lams parents cs ce body lbind =
        case lbind of
            NonRec b expr1 -> goRhs b expr1 (soleCallee b body)
            Rec bs -> bs >>= (\(b, expr1) -> goRhs b expr1 Nothing)

        where

        goRhs b expr1 argOf
            | isJoinId b =
                let (_, jbody) = collectNBinders (idJoinArity b) expr1
                in go inRet lams (NonRec b expr1 : parents) cs
                    ce { ceArgOf = Nothing } jbody
            | otherwise =
                go False lams (NonRec b expr1 : parents) (coldDefer cs)
                    ce { ceArgOf = argOf } expr1

contextTyConName :: Context -> Maybe Name
contextTyConName (CaseAlt _ _ _ (ALT_CONSTR(DataAlt dcon,_,_))) =
    Just (getName $ familyTyCon $ dataConTyCon dcon)
contextTyConName (CaseAlt _ _ _ _) = Nothing
contextTyConName (CaseScrut _ _ _ bndr) =
    getName . familyTyCon <$> tyConAppTyCon_maybe (varType bndr)
contextTyConName (Constr _ _ _ con) = getName <$> constrTyCon con

-- | Like 'contextTyConName' but yields the fully-qualified @Module.Type@ name
-- (via 'qualifiedTyConName') used in reports rather than the raw 'Name'.
contextQualifiedName :: Context -> Maybe String
contextQualifiedName (CaseAlt _ _ _ (ALT_CONSTR(DataAlt dcon,_,_))) =
    Just (qualifiedTyConName (familyTyCon (dataConTyCon dcon)))
contextQualifiedName (CaseAlt _ _ _ _) = Nothing
contextQualifiedName (CaseScrut _ _ _ bndr) =
    qualifiedTyConName . familyTyCon
        <$> tyConAppTyCon_maybe (varType bndr)
contextQualifiedName (Constr _ _ _ con) =
    qualifiedTyConName <$> constrTyCon con

-- | The callee of the call boundary of a hit, if any (see 'Context').
contextCallee :: Context -> Maybe Id
contextCallee (CaseAlt _ callee _ _) = callee
contextCallee (CaseScrut _ callee _ _) = callee
contextCallee (Constr _ callee _ _) = callee

-- | The source notes of a hit (see 'Context').
contextSrcNotes :: Context -> SrcNotes
contextSrcNotes (CaseAlt _ _ notes _) = notes
contextSrcNotes (CaseScrut _ _ notes _) = notes
contextSrcNotes (Constr _ _ notes _) = notes

-- | Drop any hit whose TyCon 'Name' is in the given exclusion list.
filterExcluded
    :: [Name] -> [([CoreBind], Context)] -> [([CoreBind], Context)]
filterExcluded excl =
    filter (\(_, ctx) -> maybe True (`notElem` excl) (contextTyConName ctx))

-- | True when the type occurs in a scrutinizing (pattern-match, i.e. @case@)
-- position -- a value being deconstructed. Note this is a /use/ of the value,
-- not an allocation: the box was allocated elsewhere (see 'isBoxedHit').
isPatternMatch :: Context -> Bool
isPatternMatch (CaseAlt _ _ _ _)   = True
isPatternMatch (CaseScrut _ _ _ _) = True
isPatternMatch (Constr _ _ _ _)    = False

-- | True when the hit is an unavoidable boundary pattern deconstruction.
isBoundary :: Context -> Bool
isBoundary (CaseAlt b _ _ _)   = b
isBoundary (CaseScrut b _ _ _) = b
isBoundary (Constr b _ _ _)    = b

-- | True when the type occurs in a constructing (allocating) position -- a
-- value being built here.
isConstruction :: Context -> Bool
isConstruction (Constr _ _ _ _)    = True
isConstruction (CaseAlt _ _ _ _)   = False
isConstruction (CaseScrut _ _ _ _) = False

-- | True for unboxed TyCons: unboxed primitives (e.g. 'Int#', 'State#'),
-- unboxed tuples and unboxed sums.
--
-- Note enumeration types (e.g. '()', 'Bool', 'SPEC') are /not/ included here.
-- Even though GHC allocates their values as global staic closures rather than
-- on the heap, they are still boxed -- deconstructing or using one goes
-- through a pointer indirection.
isUnboxedTyCon :: TyCon -> Bool
isUnboxedTyCon tycon =
    isPrimTyCon tycon
    || isUnboxedTupleTyCon tycon
    || isUnboxedSumTyCon tycon

-- | False for hits that can never represent boxing: a case match or
-- construction of an unboxed type (see 'isUnboxedTyCon'), or a bare reference
-- to something of function type (e.g. a primop like \"+#\", or a specialized
-- worker) which is not a data construction at all.
--
-- This covers all usage including case scrutiny as well as construction.
isBoxedHit :: Context -> Bool
isBoxedHit (CaseAlt _ _ _ (ALT_CONSTR(DataAlt dcon,_,_))) =
    not (isUnboxedTyCon (dataConTyCon dcon))
isBoxedHit (CaseAlt _ _ _ _) = True
isBoxedHit (CaseScrut _ _ _ bndr) =
    maybe True (not . isUnboxedTyCon)
        (tyConAppTyCon_maybe (varType bndr))
isBoxedHit (Constr _ _ _ con) =
    case isDataConId_maybe con of
        -- A genuine data-constructor 'Id' is never itself the "bare
        -- reference to something of function type" this guards against
        -- (that's a primop/worker, never a 'DataCon'), so the 'isFunTy'
        -- exclusion below does not apply here -- it would wrongly drop
        -- every non-nullary constructor (e.g. @(:)@), whose own type is a
        -- function over its fields.
        Just dcon -> not (isUnboxedTyCon (dataConTyCon dcon))
        Nothing ->
            not (isFunTy (varType con))
            && maybe True (not . isUnboxedTyCon)
                     (tyConAppTyCon_maybe (varType con))

-- | Drop the hits that can never represent boxing (see 'isBoxedHit').
keepBoxedOnly
    :: [([CoreBind], Context)] -> [([CoreBind], Context)]
keepBoxedOnly = filter (isBoxedHit . snd)

-- | True for a construction of a constructor without fields, such as @True@
-- or @Nothing@. Such a constructor is a static closure, so building it does
-- not allocate. A match on such a type still costs a branch, so a match is
-- not included.
isNullaryConstruction :: Context -> Bool
isNullaryConstruction (Constr _ _ _ con) =
    case isDataConId_maybe con of
        Just dcon -> dataConRepArity dcon == 0
        Nothing -> False
isNullaryConstruction _ = False

-- | True if an expression is a saturated data constructor application whose
-- arguments are variables, literals, types, coercions or such applications,
-- under any type lambdas, casts and ticks.
isStaticConApp :: CoreExpr -> Bool
isStaticConApp e0 =
    case collectArgs (stripCastsTicks (snd (collectTyBinders e0))) of
        (Var v, args)
            | Just dcon <- isDataConWorkId_maybe v
            , length (filter isValArg args) == dataConRepArity dcon ->
                all staticArg args
        _ -> False

    where

    staticArg a =
        case stripCastsTicks a of
            Var _ -> True
            Lit _ -> True
            Type _ -> True
            Coercion _ -> True
            a1 -> isStaticConApp a1

-- | True for a construction in a top-level binding whose RHS is a static
-- constructor application (see 'isStaticConApp'), such as @lvl = Right ()@
-- or a call stack, @lvl = PushCallStack name loc EmptyCallStack@. Its free
-- variables are top-level bindings, so GHC allocates it statically, once
-- for the program, and a reference to it does not allocate. The RHS has no
-- other code, so every construction in it is static.
isStaticConstruction :: ([CoreBind], Context) -> Bool
isStaticConstruction ([NonRec _ rhs], Constr _ _ _ _) = isStaticConApp rhs
isStaticConstruction _ = False

-- | True for a hit on @UnsafeEquality@. CorePrep removes the matches on
-- @unsafeEqualityProof@, so no code remains for them.
isUnsafeEqualityHit :: Context -> Bool
isUnsafeEqualityHit ctx =
    case contextTyConName ctx of
        Just n ->
            getOccString n == "UnsafeEquality"
                && maybe False
                    (DL.isSuffixOf "Unsafe.Coerce" . moduleNameString
                        . moduleName)
                    (nameModule_maybe n)
        Nothing -> False

forbidding :: Bool -> UNIQ_FM -> [Name] -> Name -> Bool
forbidding inspectFused anns names n =
    n `elem` names || (inspectFused && isJust (lookupUFM anns n))

-- | Show a scrutinizing hit for the detailed report. A 'Left' is a scrutiny
-- that matched a data constructor (delegated to 'showDetailsCaseMatch'); a
-- 'Right' is a constructor-less scrutiny (a default-only\/literal @case@) whose
-- type is taken from the case binder.
showDetailsScrutinize
    :: DynFlags
    -> ReportMode
    -> ([CoreBind], Either (Alt CoreBndr) CoreBndr)
    -> String
showDetailsScrutinize dflags reportMode (binds, Left alt) =
    showDetailsCaseMatch dflags reportMode (binds, alt)
showDetailsScrutinize dflags reportMode (binds, Right bndr) =
    let vstr =
            case reportMode of
                ReportVerbose -> showSDoc dflags (ppr bndr)
                ReportVerbose1 -> showSDoc dflags (ppr bndr)
                ReportVerbose2 -> showSDoc dflags (ppr $ head binds)
                _ -> error "showDetailsScrutinize: unreachable"
        tstr =
            case tyConAppTyCon_maybe (varType bndr) of
                Just tc -> " :: " ++ qualifiedTyConName (familyTyCon tc)
                Nothing -> ""
    in listPath dflags binds ++ ": " ++ vstr ++ tstr

-- | Show a hit for the detailed report, followed by its source notes.
showHitDetails :: DynFlags -> ReportMode -> ([CoreBind], Context) -> String
showHitDetails dflags reportMode (bs, ctx) =
    let details =
            case ctx of
                CaseAlt _ _ _ alt ->
                    showDetailsScrutinize dflags reportMode (bs, Left alt)
                CaseScrut _ _ _ v ->
                    showDetailsScrutinize dflags reportMode (bs, Right v)
                Constr _ _ _ con ->
                    showDetailsConstr dflags reportMode (bs, con)
    in details ++ showSrcNotes (contextSrcNotes ctx)

-------------------------------------------------------------------------------
-- Inspect pattern matches and constructions
-------------------------------------------------------------------------------

-- | The position-normalized form of an inspection directive. Both
-- 'InspectPatternMatches' and 'InspectConstructions' are reduced to this common
-- shape so that the reporting machinery need not know which one it came from;
-- the two differ only in the position filter, the report labels, and the
-- banner text captured here.
data NormInspect = NormInspect
    { niInteresting :: Name -> Bool
    -- ^ The "isInteresting" predicate: which type 'Name's the directive cares
    -- about.
    , niExclusion   :: [Name]
    -- ^ Names to exclude from the reported hits (the allow list).
    , niExplicit    :: [Name]
    -- ^ Types the directive names explicitly (the forbid list for a "forbid"
    -- directive, the allow list for a "permit" one).
    , niPosition    :: Context -> Bool
    -- ^ Position filter: keep only scrutinizing or only constructing hits.
    , niPermit      :: Maybe (String, [TH.Name])
    -- ^ For "permit" (allowlist) directives, the display name and allow list
    -- used to warn about stale entries; 'Nothing' for "forbid" directives.
    , niForbidLabel :: String
    -- ^ Label used in the terse "found ..." report line.
    , niBanner      :: String
    -- ^ The directive rendered for the detailed report banner.
    }

-- | Throw an exception if a list names a data constructor or a function. Such
-- a name would match nothing, so the list would not forbid or permit what the
-- reader expects. The arguments are the name of the annotated binder, the
-- annotation and the names of the list.
checkNames :: String -> String -> [Name] -> CoreM ()
checkNames bndrName label names = do
    rejectNames bndrName label "data constructor(s)"
        "list the type instead, for example ''Int, not 'I#."
        (filter isDataConName names)
    rejectNames bndrName label "function(s)"
        ("list the functions in a PermitCalls annotation, which permits "
            ++ "the pattern matches and the constructions at their calls.")
        (filter isVarName names)

-- | Throw an exception for the names of a list that match nothing, if there
-- are any. The arguments are the name of the annotated binder, the
-- annotation, what the names are, a hint to fix the list, and the names.
rejectNames :: String -> String -> String -> String -> [Name] -> CoreM ()
rejectNames _ _ _ _ [] = return ()
rejectNames bndrName label what hint bad =
    liftIO $ throwGhcExceptionIO $ ProgramError $
        "fusion-plugin: " ++ bndrName ++ ": " ++ label ++ " lists "
            ++ what ++ " ["
            ++ DL.intercalate ", " (map qualifiedName bad)
            ++ "]; " ++ hint

-- | The type constructors of type names, 'Nothing' for a name that does not
-- name a type constructor. The plugin looks up an imported name in the
-- interfaces, and a name of the current module in its type constructors,
-- which are the first argument.
lookupTyCons :: [TyCon] -> [Name] -> CoreM [(Name, Maybe TyCon)]
lookupTyCons localTyCons names = do
    thisModule <- getModule
    mapM (look thisModule) names

    where

    look thisModule n
        | nameIsLocalOrFrom thisModule n =
            return (n, DL.find ((== n) . getName) localTyCons)
        | otherwise = do
            thing <- lookupThing n
            return
                ( n
                , case thing of
                    ATyCon tc -> Just tc
                    _ -> Nothing
                )

-- | 'checkNames' for a list of pattern matches or constructions, and also
-- throw an exception if the list names a type that never occurs in the
-- positions that the plugin inspects:
--
-- * a type synonym or a type family, because the Core has the type that it
--   stands for;
-- * a newtype in a list of constructions, because constructing it is a cast
--   in the Core. A list of pattern matches can name a newtype, because a
--   @case@ that only evaluates a value of the newtype, such as an IO action,
--   is a match on it. A class is not rejected, because GHC represents the
--   dictionary of a class with one method as a newtype in some versions and
--   not in others, for example 'IP';
-- * an unboxed type without the @inspect-unboxed@ option, because the
--   report leaves out the unboxed types.
--
-- The arguments are the type constructors of the current module, whether
-- @inspect-unboxed@ is on, the name of the annotated binder, the annotation,
-- whether the list is a list of constructions, and the names of the list.
checkTypeNames
    :: [TyCon] -> Bool -> String -> String -> Bool -> [Name] -> CoreM ()
checkTypeNames
        localTyCons inspectUnboxed bndrName label constructions names = do
    checkNames bndrName label names
    found <-
        lookupTyCons localTyCons
            (filter (\n -> not (isVarName n || isDataConName n)) names)
    let with p = [n | (n, Just tc) <- found, p tc]
    rejectNames bndrName label "type synonym(s) or type family(s)"
        "list the type that it stands for, for example ''[] for String."
        (with (\tc -> isTypeSynonymTyCon tc || isTypeFamilyTyCon tc))
    when constructions $
        rejectNames bndrName label "newtype(s)"
            ("constructing a newtype is a cast in Core; list the type that "
                ++ "it wraps.")
            (with (\tc -> isNewTyCon tc && not (isClassTyCon tc)))
    unless inspectUnboxed $
        rejectNames bndrName label "unboxed type(s)"
            ("the report includes the unboxed types only with the "
                ++ "inspect-unboxed option.")
            (with isUnboxedTyCon)

-- | 'checkNames' for a type class list, and also throw an exception if the
-- list names a type that is not a class, which would match nothing. The
-- first argument is the type constructors of the current module.
checkClassNames :: [TyCon] -> String -> String -> [Name] -> CoreM ()
checkClassNames localTyCons bndrName label names = do
    checkNames bndrName label names
    found <- lookupTyCons localTyCons names
    rejectNames bndrName label "type(s) that are not classes"
        "list a class, for example ''Num."
        [n | (n, tc) <- found, not (maybe False isClassTyCon tc)]

-- | Normalize an 'InspectPatternMatches' directive. All of its constructors
-- act on the scrutinizing (pattern-match) position.
normPatternMatches
    :: [TyCon] -> Bool -> String -> Bool -> UNIQ_FM -> InspectPatternMatches
    -> CoreM NormInspect
normPatternMatches localTyCons inspectUnboxed bndrName inspectFused anns d = do
    (interesting, excl, explicit, permit, banner) <- case d of
        ForbidPatternMatches thNames -> do
            names <- resolveTHNames thNames
            checkTypeNames localTyCons inspectUnboxed bndrName
                "ForbidPatternMatches" False names
            return
                ( forbidding inspectFused anns names
                , []
                , names
                , Nothing
                , "ForbidPatternMatches " ++ show thNames
                )
        PermitPatternMatches thAllow -> do
            types <- resolveTHNames thAllow
            checkTypeNames localTyCons inspectUnboxed bndrName
                "PermitPatternMatches" False types
            return
                ( const True
                , types
                , types
                , Just ("PermitPatternMatches", thAllow)
                , "PermitPatternMatches " ++ show thAllow
                )
    return NormInspect
        { niInteresting = interesting
        , niExclusion = excl
        , niExplicit = explicit
        , niPosition = isPatternMatch
        , niPermit = permit
        , niForbidLabel = "forbidden pattern matches"
        , niBanner = banner
        }

-- | Normalize an 'InspectConstructions' directive. All of its constructors act
-- on the constructing (allocating) position.
normConstructions
    :: [TyCon] -> Bool -> String -> Bool -> UNIQ_FM -> InspectConstructions
    -> CoreM NormInspect
normConstructions localTyCons inspectUnboxed bndrName inspectFused anns d = do
    (interesting, excl, explicit, permit, banner) <- case d of
        ForbidConstructions thNames -> do
            names <- resolveTHNames thNames
            checkTypeNames localTyCons inspectUnboxed bndrName
                "ForbidConstructions" True names
            return
                ( forbidding inspectFused anns names
                , []
                , names
                , Nothing
                , "ForbidConstructions " ++ show thNames
                )
        PermitConstructions thAllow -> do
            types <- resolveTHNames thAllow
            checkTypeNames localTyCons inspectUnboxed bndrName
                "PermitConstructions" True types
            return
                ( const True
                , types
                , types
                , Just ("PermitConstructions", thAllow)
                , "PermitConstructions " ++ show thAllow
                )
    return NormInspect
        { niInteresting = interesting
        , niExclusion = excl
        , niExplicit = explicit
        , niPosition = isConstruction
        , niPermit = permit
        , niForbidLabel = "forbidden constructions"
        , niBanner = banner
        }

-- | Collect the fusible ('Fuse'-annotated) 'TyCon's that occur as the type of
-- a bare 'Var' /reference/ -- not a data constructor -- anywhere in the Core
-- of an expression. These are consumers of a fusible value: force-inlining
-- deliberately targets the enclosing binder so that case-of-case can eliminate
-- the value (see 'constructingBinders' item 5 in Fusion.Plugin.Fuse). A bare
-- Var reference is not an allocation, so 'containsAnns' does not record it as
-- a 'Constr' hit and it is not verified through 'PermitConstructions'; it is
-- only reported as an advisory note (see 'warnConsumedFusible'). Actual
-- constructors (nullary or applied) are excluded here -- those are already
-- reported as constructions.
--
consumedFusibleTyCons :: UNIQ_FM -> CoreExpr -> [TyCon]
consumedFusibleTyCons fuseAnns e0 =
    nonDetEltsUniqSet (go e0)

    where

    fusibleRef i
        | Nothing <- isDataConId_maybe i
        , Just tc <- tyConAppTyCon_maybe (varType i)
        , isJust (lookupUFM fuseAnns (getName tc)) = unitUniqSet tc
        | otherwise = emptyUniqSet

    go (Var i) = fusibleRef i
    go (Lit _) = emptyUniqSet
    go (App e1 e2) = go e1 `unionUniqSets` go e2
    go (Lam _ e) = go e
    go (Let b e) = goBind b `unionUniqSets` go e
    go (Case scrut _ _ alts) =
        go scrut
            `unionUniqSets`
                unionManyUniqSets (map (\(ALT_CONSTR(_,_,e)) -> go e) alts)
    go (Cast e _) = go e
    go (Tick _ e) = go e
    go (Type _) = emptyUniqSet
    go (Coercion _) = emptyUniqSet

    goBind (NonRec _ e) = go e
    goBind (Rec bs) = unionManyUniqSets (map (go . snd) bs)

-- | If the given top level bind's own binder carries an 'InspectPatternMatches'
-- and/or an 'InspectConstructions' annotation, print a report of interesting
-- types case-matched or constructed anywhere in its RHS, per the annotation's
-- rules. A binding may carry one of each; both are processed. No-op if the
-- binder is not annotated, or if the binding has no offending types.
--
-- The output honours the module-wide verbosity: at the default (or
-- @verbose=1@) a single terse @found forbidden types@ line is printed; at
-- @verbose=2@ and above the full "Inspecting ..." banner plus per-hit
-- @SCRUTINIZE@/@CONSTRUCT@ breakdown is printed.
-- Returns the number of directives (0, 1 or 2) that reported a violation, and
-- a flag that is 'True' when the (non-violation) consumed-fusible advisory
-- fired -- so the caller can dump the Core for it without counting it as a
-- violation.
reportInspected
    :: DynFlags -> ReportMode -> Bool -> Bool -> Bool -> [TyCon] -> UNIQ_FM
    -> INSPECT_PM_FM -> INSPECT_CONSTR_FM -> PERMIT_CALLS_FM
    -> [(CoreBndr, CoreExpr)] -> [(CoreBndr, CoreExpr)] -> CoreBind
    -> CoreM (Int, Bool)
reportInspected
        dflags reportMode inspectFused inspectUnboxed inspectBoundaries
        localTyCons anns pmAnns constrAnns callAnns allBinds closureBinds
        (NonRec b _)
    | subsumedBySameName allBinds b = return (0, False)
    | otherwise = do
        calls <- permitCalls (lookupBinderAnn b callAnns)
        (n1, used1) <- maybe (return (0, []))
                (\d ->
                    normPatternMatches localTyCons inspectUnboxed
                        (binderDisplayName b) inspectFused anns d
                        >>= go calls)
                (lookupBinderAnn b pmAnns)
        ((n2, used2), advised) <- maybe (return ((0, []), False))
                (\d -> do
                    ni <- normConstructions localTyCons inspectUnboxed
                            (binderDisplayName b) inspectFused anns d
                    r <- go calls ni
                    adv <- warnConsumedFusible ni
                    return (r, adv))
                (lookupBinderAnn b constrAnns)
        warnStaleCalls (filter (`notElem` (used1 ++ used2)) calls)
        return (n1 + n2, advised)

    where

    bndrName = binderDisplayName b

    -- The functions of the 'PermitCalls' annotation of the binding. Throw an
    -- exception if the annotation does not list any function, or if it lists
    -- a name that is not a function.
    permitCalls Nothing = return []
    permitCalls (Just (PermitCalls thNames)) = do
        names <- resolveTHNames thNames
        let hint = "list a function, for example 'hGetBuf."
            failWith problem =
                liftIO $ throwGhcExceptionIO $ ProgramError $
                    "fusion-plugin: " ++ bndrName ++ ": " ++ problem
        when (null names) $
            failWith "PermitCalls does not list any function."
        rejectNames bndrName "PermitCalls" "data constructor(s)" hint
            (filter isDataConName names)
        rejectNames bndrName "PermitCalls" "type(s)" hint
            (filter (\n -> not (isVarName n || isDataConName n)) names)
        return names

    -- Warn about the functions of the 'PermitCalls' annotation without any
    -- hit at their calls, in pattern matches or in constructions.
    warnStaleCalls stale =
        unless (null stale) $
            putMsgS $ "fusion-plugin: " ++ bndrName
                ++ ": redundant PermitCalls entries (safe to remove): ["
                ++ DL.intercalate ", " (map qualifiedName stale)
                ++ "]"

    -- Returns the number of violations, 0 or 1, and the functions of
    -- 'calls' that have a hit at their calls. The functions apply to a
    -- Forbid list too, so that a forbidden type is allowed at their calls.
    go calls ni = do
        functions <-
            mapM (\n -> (,) n <$> permittedNames allBinds thisModule n) calls
        let isInteresting = niInteresting ni
            exclusion = niExclusion ni
            explicit = niExplicit ni
            inPosition = niPosition ni
            keep (_, ctx) =
                   inspectUnboxed
                || isBoxedHit ctx
                || maybe False (`elem` explicit) (contextTyConName ctx)
            -- With a Permit list, the hits that cost nothing at run time are
            -- not reported, except the Fuse types.
            permit = isJust (niPermit ni)
            isFuseHit ctx =
                maybe False (isJust . lookupUFM anns) (contextTyConName ctx)
            dropZeroCost ctx = permit && not (isFuseHit ctx)
            isZeroCost hit@(_, ctx) =
                dropZeroCost ctx
                    && (isNullaryConstruction ctx
                            || isStaticConstruction hit
                            || isUnsafeEqualityHit ctx)
            -- The hits to report. The hits in cold code are left out if
            -- 'cold' is 'True', the other hits that cost nothing at run time
            -- if 'zeroCost' is 'True', and the hits at the boundary of the
            -- binding if 'boundary' is 'True'. The explanation of the
            -- redundant entries uses the hits that are not left out.
            hitsWith cold zeroCost boundary =
                filter (inPosition . snd)
                    $ filter (\hit -> not (zeroCost && isZeroCost hit))
                    $ filter keep
                    $ filter (\(_, ctx) ->
                                  not (boundary && isLeftOutBoundary ctx))
                    -- Boundary detection runs on every closure member, worker
                    -- included -- not just the wrapper. A sum-typed argument is
                    -- not W/W-unpacked, so its boundary unpack lands in the
                    -- worker, and an inlined-away wrapper leaves the worker as
                    -- the only binder holding the arg unpacks.
                    $ concatMap
                        (\(v, e) ->
                            containsAnns dflags isInteresting
                                (boundaryEligibleBinder closureBinds b v e)
                                dropZeroCost
                                (memberColdState (cold && permit) hot loops v)
                                (NonRec v e))
                        (binderClosure closureBinds b)
        let allHits = hitsWith True True True
            -- The hits at the call boundaries of the permitted functions are
            -- allowed, except the Fuse types. The types at the boundary of a
            -- polymorphic function, such as 'lazy', depend on the caller. If
            -- fusion fails before the call, a Step can be passed to 'lazy',
            -- and it must not be hidden by an entry that was added for
            -- another type (see design/inspection-annotations.md).
            permittedCall (_, ctx) =
                not (isFuseHit ctx)
                    && maybe False
                        (\g -> any (isCallTo g) (concatMap snd functions))
                        (contextCallee ctx)
            results =
                filter (not . permittedCall) (filterExcluded exclusion allHits)
            boxedHits =
                if inspectUnboxed then allHits else keepBoxedOnly allHits
            callsTo names (_, ctx) =
                not (isFuseHit ctx)
                    && maybe False (\g -> any (isCallTo g) names)
                        (contextCallee ctx)
        warnStalePermitted ni allHits (hitsWith False False False)
        when (isVerbose reportMode) $
            mapM_
                (\(n, names) ->
                    explainPermitted "PermitCalls" n
                        (filter (callsTo names) boxedHits))
                functions
        case niPermit ni of
            Just (label, _) | isVerbose reportMode ->
                mapM_
                    (\n ->
                        explainPermitted label n
                            (filter ((== Just n) . contextTyConName . snd)
                                boxedHits))
                    explicit
            _ -> return ()
        let callees = mapMaybe (contextCallee . snd) boxedHits
            used =
                [ n
                | (n, names) <- functions
                , or [isCallTo c m | c <- callees, m <- names]
                ]
        if null results
        then return (0, used)
        else do
            case reportMode of
                ReportSilent -> terse ni results
                ReportWarn -> terse ni results
                _ -> detailed ni results
            return (1, used)

    thisModule = nameModule_maybe (getName b)

    -- A hit at the boundary of the binding, which is not reported without
    -- the inspect-boundaries option (see 'Context').
    isLeftOutBoundary ctx = not inspectBoundaries && isBoundary ctx

    -- Evaluated only with a Permit list.
    hot = hotMembers closureBinds b
    loops = closureLoops closureBinds b

    -- Warn about "permit" (allowlist) entries that never occur in the
    -- binding, so that stale types can be pruned from the permit list. The
    -- predicate for these directives is @const True@, so 'allHits' holds
    -- every (allocating) type occurrence in the relevant position(s).
    -- With verbose=2 and above, the reason is printed for each stale type
    -- (see 'explainStale'). 'everyHit' holds the hits that are not left out
    -- as cold, as costing nothing at run time or as at the boundary of the
    -- binding.
    warnStalePermitted ni allHits everyHit =
        case niPermit ni of
            Nothing -> return ()
            Just (label, _) -> do
                let boxed hs =
                        if inspectUnboxed then hs else keepBoxedOnly hs
                    hits = boxed allHits
                    present = mapMaybe (contextTyConName . snd) hits
                    stale = filter (`notElem` present) (niExplicit ni)
                unless (null stale) $
                    putMsgS $ "fusion-plugin: "
                            ++ binderDisplayName b
                            ++ ": redundant " ++ label
                            ++ " entries (safe to remove): ["
                            ++ DL.intercalate ", " (map qualifiedName stale)
                            ++ "]"
                when (isVerbose reportMode) $
                    mapM_ (explainStale (boxed everyHit)) stale

    -- With verbose=2 and above, print the hits that an entry of a Permit
    -- list permits, with their source notes, so that the user can find the
    -- code that needs the entry. A function entry permits the hits at the
    -- calls to the function.
    explainPermitted label n hits =
        unless (null hits) $ do
            putMsgS $ "fusion-plugin: " ++ binderDisplayName b
                ++ ": the " ++ label ++ " entry " ++ qualifiedName n
                ++ " permits:"
            putMsgS $ DL.intercalate "\n" $ DL.nub
                $ map (("    " ++) . showHitDetails dflags reportMode) hits

    -- Print why a type in a Permit list is redundant. Either it does not
    -- occur, or it occurs only in hits that are not reported, which are
    -- listed with the reason that each is left out.
    explainStale everyHit n =
        let ofType = filter ((== Just n) . contextTyConName . snd) everyHit
            reason hit@(_, ctx)
                | isLeftOutBoundary ctx = "at the boundary of the binding"
                | isUnsafeEqualityHit ctx = "UnsafeEquality"
                | isNullaryConstruction ctx = "nullary construction"
                | isStaticConstruction hit = "static closure"
                | otherwise = "in cold code"
            showHit hit =
                "    " ++ reason hit ++ ": "
                    ++ showHitDetails dflags reportMode hit
            start = "fusion-plugin: " ++ binderDisplayName b ++ ": "
                    ++ qualifiedName n
        in if null ofType
           then putMsgS $ start ++ " does not occur in the Core"
           else do
                putMsgS $ start
                    ++ " occurs only where it is not reported:"
                putMsgS $ DL.intercalate "\n" $ DL.nub $ map showHit ofType

    -- See consumedFusibleTyCons.
    warnConsumedFusible ni = do
        let excluded = niExclusion ni
            tycons = DL.nub
                   $ concatMap (consumedFusibleTyCons anns . snd)
                               (binderClosure closureBinds b)
            reported = filter ((`notElem` excluded) . getName) tycons
        unless (null reported) $
            putMsgS $ "fusion-plugin: "
                    ++ binderDisplayName b
                    ++ ": note: fusible type(s) consumed as var references,"
                    ++ " not constructed:"
                    ++ " [" ++ DL.intercalate ", " (map qualifiedTyConName reported)
                    ++ "]"
        return (not (null reported))

    -- The hits at the call boundaries of top-level and imported functions are
    -- listed for each function, so that the user can see which call causes
    -- them, and permit the function if the call cannot be inlined.
    terse ni results =
        let externalTop =
                [ getOccString v
                | (v, _) <- allBinds
                , isExternalName (getName v)
                ]
            renamedBy =
                mkVarEnv
                    [ (g, v)
                    | (v, e) <- allBinds
                    , isExternalName (getName v)
                    , Just g <- [aliasOf e]
                    , not (isExternalName (getName g))
                    ]
            calleeOf =
                (>>= calleeDisplayName renamedBy externalTop thisModule)
                    . contextCallee . snd
            names hits =
                "[" ++ DL.intercalate ", "
                    (DL.nub (mapMaybe (contextQualifiedName . snd) hits))
                    ++ "]"
            plain = filter (not . isJust . calleeOf) results
            callees = DL.sort (DL.nub (mapMaybe calleeOf results))
            atCalls c =
                "at the calls to " ++ c ++ ": "
                    ++ names (filter ((== Just c) . calleeOf) results)
            parts = [names plain | not (null plain)] ++ map atCalls callees
        in putMsgS $ "fusion-plugin: "
                   ++ binderDisplayName b
                   ++ ": found " ++ niForbidLabel ni ++ " "
                   ++ DL.intercalate "; " parts

    detailed ni results = do
        putMsgS $ "fusion-plugin: "
                ++ binderDisplayName b
                ++ ": inspecting (" ++ niBanner ni ++ ")..."
        let patternMatches = filter (isPatternMatch . snd) results
            uniqBinders =
                DL.nub (map (getNonRecBinder . head . fst) patternMatches)
            constrs = filter (isConstruction . snd) results
            uniqConstr = DL.nub (map (getNonRecBinder . head . fst) constrs)

        showInfo b dflags reportMode "SCRUTINIZE"
            uniqBinders patternMatches showHitDetails
        showInfo b dflags reportMode "CONSTRUCT"
            uniqConstr constrs showHitDetails
reportInspected _ _ _ _ _ _ _ _ _ _ _ _ (Rec _) =
    error "reportInspected: expecting only NonRec binders"

-------------------------------------------------------------------------------
-- Inspect the presence/absence of type classes in a binding's Core
-------------------------------------------------------------------------------

-- | Collect the class 'TyCon's appearing in the Core of a binding outside
-- cold code (see 'ColdState'). A type class manifests in Core as a
-- dictionary; its type has the class 'TyCon' at the head (see
-- 'isClassTyCon'). We gather the 'TyCon's mentioned by the type of every
-- 'Var', binder, case scrutinee and 'Type' node in the RHS and keep those
-- that are classes.
classTyConsInBind :: ColdState -> CoreBind -> [TyCon]
classTyConsInBind cs bind =
    nonDetEltsUniqSet (mkUniqSet (map fst (classUsesInBind cs bind)))

-- | Like 'classTyConsInBind', but each class 'TyCon' comes with the source
-- notes of the place where it occurs (see 'nestSrcNotes'), once for each
-- occurrence.
classUsesInBind :: ColdState -> CoreBind -> [(TyCon, SrcNotes)]
classUsesInBind cs bind = goBind bind

    where

    fromType ns t =
        [ (tc, ns)
        | tc <- nonDetEltsUniqSet (tyConsOfType t)
        , isClassTyCon tc
        ]

    fromItem (_, ns, Left v) = fromType ns (varType v)
    fromItem (_, ns, Right t) = fromType ns t

    goRhs b e
        | csCold cs = []
        | otherwise =
            let (bs, body) = collectBinders e
            in concatMap (fromType [] . varType) (b : bs)
                ++ concatMap fromItem (nonColdItems cs body)

    goBind (NonRec b e) = goRhs b e
    goBind (Rec bs) = concatMap (uncurry goRhs) bs

-- | Build the "isInteresting" predicate over class 'Name's for a given
-- 'InspectTypeClasses' directive.
inspectClassPredicate
    :: [TyCon] -> String -> InspectTypeClasses -> CoreM (Name -> Bool)
inspectClassPredicate localTyCons bndrName (ForbidTypeClasses thNames) = do
    names <- resolveTHNames thNames
    checkClassNames localTyCons bndrName "ForbidTypeClasses" names
    return (\n -> n `elem` names)
inspectClassPredicate localTyCons bndrName (PermitTypeClasses thAllow) = do
    allowed <- resolveTHNames thAllow
    checkClassNames localTyCons bndrName "PermitTypeClasses" allowed
    return (\n -> n `notElem` allowed)

-- | If the given top level bind's own binder carries an 'InspectTypeClasses'
-- annotation, print a report of the type classes present in its Core that the
-- directive flags as forbidden. No-op if the binder is not annotated, or if no
-- offending class is present.
-- Returns 0 on no violations and 1 otherwise.
reportInspectedClasses
    :: DynFlags
    -> ReportMode
    -> [TyCon]
    -> INSPECT_CLASSES_FM
    -> [(CoreBndr, CoreExpr)]
    -> CoreBind
    -> CoreM Int
reportInspectedClasses
        dflags reportMode localTyCons classAnns allBinds (NonRec b _) =
    case lookupBinderAnn b classAnns of
        Just ispec | not (subsumedBySameName allBinds b) -> go ispec
        _ -> return 0

    where

    go ispec = do
        isInteresting <-
            inspectClassPredicate localTyCons (binderDisplayName b) ispec
        -- With a Permit list, the classes in cold code are not reported.
        let permit =
                case ispec of
                    PermitTypeClasses _ -> True
                    ForbidTypeClasses _ -> False
            coldState = memberColdState permit hot loops
            classUses = concatMap
                         (\(v, e) ->
                             classUsesInBind (coldState v) (NonRec v e))
                         (binderClosure allBinds b)
            allClasses = nonDetEltsUniqSet (mkUniqSet (map fst classUses))
            hits = filter (isInteresting . getName) allClasses
        warnStalePermitted ispec allClasses
        case ispec of
            PermitTypeClasses _ | isVerbose reportMode ->
                mapM_
                    (\tc ->
                        explainUses classUses tc
                            $ "the PermitTypeClasses entry "
                                ++ qualifiedTyConName tc ++ " permits:")
                    (filter (not . isInteresting . getName) allClasses)
            _ -> return ()
        if null hits
        then return 0
        else do
            case reportMode of
                ReportSilent -> report ispec hits
                ReportWarn -> report ispec hits
                _ -> do
                    putMsgS $ "fusion-plugin: "
                            ++ binderDisplayName b
                            ++ ": inspecting (" ++ showSDoc dflags (ppr ispec) ++ ")..."
                    report ispec hits
                    mapM_
                        (\tc ->
                            explainUses classUses tc
                                $ qualifiedTyConName tc ++ " occurs:")
                        hits
            return 1

    hot = hotMembers allBinds b
    loops = closureLoops allBinds b

    -- With verbose=2 and above, print the source notes of the places where a
    -- class occurs, if the Core has source notes.
    explainUses classUses tc header =
        let notes = DL.nub [ns | (t, ns) <- classUses, t == tc, not (null ns)]
        in unless (null notes) $ do
            putMsgS $ "fusion-plugin: " ++ binderDisplayName b ++ ": "
                ++ header
            putMsgS $ DL.intercalate "\n"
                $ map (\ns -> "    " ++ qualifiedTyConName tc
                                ++ showSrcNotes ns) notes

    report _ hits =
        let names = DL.nub (map qualifiedTyConName hits)
        in putMsgS $ "fusion-plugin: "
                   ++ binderDisplayName b
                   ++ ": found forbidden type classes ["
                   ++ DL.intercalate ", " names ++ "]"

    -- Warn about 'PermitTypeClasses' entries that never occur in the binding,
    -- so that stale classes can be pruned from the permit list. With
    -- verbose=2 and above, print for each whether it occurs in cold code.
    warnStalePermitted (PermitTypeClasses thAllow) allClasses = do
        allowed <- resolveTHNames thAllow
        let present = map getName allClasses
            stale = filter (`notElem` present) allowed
            everyClass =
                map getName
                    $ concatMap
                        (\(v, e) ->
                            classTyConsInBind
                                (memberColdState False hot loops v)
                                (NonRec v e))
                        (binderClosure allBinds b)
            explain n =
                putMsgS $ "fusion-plugin: " ++ binderDisplayName b ++ ": "
                    ++ qualifiedName n
                    ++ if n `elem` everyClass
                       then " occurs only in cold code"
                       else " does not occur in the Core"
        unless (null stale) $
            putMsgS $ "fusion-plugin: "
                    ++ binderDisplayName b
                    ++ ": redundant PermitTypeClasses entries (safe to remove): ["
                    ++ DL.intercalate ", " (map qualifiedName stale) ++ "]"
        when (isVerbose reportMode) $ mapM_ explain stale
    warnStalePermitted _ _ = return ()
reportInspectedClasses _ _ _ _ _ (Rec _) =
    error "reportInspectedClasses: expecting only NonRec binders"

-------------------------------------------------------------------------------
-- Inspect core size
-------------------------------------------------------------------------------

-- | Path of the CSV file that 'dumpCoreSize' appends core sizes to when the
-- @dump-core-sizes@ option is set: @\<module-name\>.core-sizes.csv@ under
-- 'pluginDumpDir'.
coreSizesFile :: DynFlags -> String -> String -> FilePath
coreSizesFile dflags pkgName modName =
    pluginDumpStem dflags pkgName modName ++ "core-sizes.csv"

-- | The optimized Core size, in terms, of a binding: the sum of the term
-- counts of every binding in its closure (see 'binderClosure').
binderCoreSize :: [(CoreBndr, CoreExpr)] -> CoreBndr -> Int
binderCoreSize allBinds b =
    sum (map (cs_tm . exprStats . snd) (binderClosure allBinds b))

-- | Append a @name,core-size@ row for the given binding to the per-module CSV
-- file (see 'coreSizesFile').
dumpCoreSize
    :: DynFlags -> String -> String -> [(CoreBndr, CoreExpr)] -> CoreBndr
    -> CoreM ()
dumpCoreSize dflags pkgName modName allBinds b = liftIO $ do
    let path = coreSizesFile dflags pkgName modName
    createDirectoryIfMissing True (takeDirectory path)
    appendFile path
        (binderDisplayName b ++ "," ++ show (binderCoreSize allBinds b) ++ "\n")

-- Returns 0 on no violations and 1 otherwise.
reportCoreSize
    :: ReportMode -> MAX_CORE_SIZE_FM
    -> [(CoreBndr, CoreExpr)] -> CoreBind -> CoreM Int
reportCoreSize reportMode sizeAnns allBinds (NonRec b _) =
    case lookupBinderAnn b sizeAnns of
        Just ann | not (subsumedBySameName allBinds b) -> go ann
        _ -> return 0

    where

    clSet = binderClosure allBinds b
    terms = sum (map (cs_tm . exprStats . snd) clSet)

    go (MaxCoreSize maxSize) = do
        case reportMode of
            ReportSilent -> return ()
            ReportWarn -> return ()
            _ ->
                putMsgS $ "fusion-plugin: "
                        ++ binderDisplayName b
                        ++ ": core size "
                        ++ show terms
                        ++ " terms (set of " ++ show (length clSet)
                        ++ " bindings)"
        if terms > maxSize
        then do
            putMsgS $ "fusion-plugin: "
                    ++ binderDisplayName b
                    ++ ": core size (" ++ show terms
                    ++ " terms) exceeds the specified size ("
                    ++ show maxSize ++ " terms)."
            return 1
        else return 0
reportCoreSize _ _ _ (Rec _) =
    error "reportCoreSize: expecting only NonRec binders"

-------------------------------------------------------------------------------
-- Reporting entry point
-------------------------------------------------------------------------------

dumpAllBindsCore :: DynFlags -> String -> String -> [CoreBind] -> CoreM ()
dumpAllBindsCore dflags pkgName modName binds = do
    let dir = pluginDumpDir dflags pkgName
        fileName = modName ++ ".dump-simpl"
        path = dir </> fileName
    liftIO $ do
        createDirectoryIfMissing True dir
        writeFile path (showSDoc dflags (vcat (map ppr binds)) ++ "\n")
    putMsgS $ "fusion-plugin: " ++ modName ++ ": dumped core to " ++ path

-- | The set of top level binders that are reachable from an exported
-- binder, and therefore guaranteed to survive into the final program.
--
-- This plugin's final check runs as the very last 'CoreToDo', but GHC's
-- "CoreTidy" runs even after that, it changes the Core and there is no way to
-- run a hook after that in the plugin. We approximate CoreTidy's reachability
-- analysis here so we can skip unreachable bindings, seeding it from the same
-- 'isExportedId' flag CoreTidy itself relies on.
--
liveTopLevelBinders :: ModGuts -> VarSet
liveTopLevelBinders guts = go initial initial

    where

    flattenBind (NonRec b e) = [(b, e)]
    flattenBind (Rec bs) = bs

    topBinds = mg_binds guts >>= flattenBind
    topBndrSet = mkVarSet (map fst topBinds)

    adjacency :: VarEnv VarSet
    adjacency = mkVarEnv
        [ (b, intersectVarSet topBndrSet (exprFreeVars rhs))
        | (b, rhs) <- topBinds
        ]

    initial = mkVarSet (filter isExportedId (map fst topBinds))

    go frontier visited
        | isEmptyVarSet frontier = visited
        | otherwise =
            let next = unionVarSets
                     $ mapMaybe (lookupVarEnv adjacency)
                     $ nonDetEltsUniqSet frontier
                newVisited = unionVarSet visited next
                newFrontier = next `minusVarSet` visited
            in go newFrontier newVisited

data InspectAnns = InspectAnns
    { iaPatternMatches :: INSPECT_PM_FM
    , iaConstructions  :: INSPECT_CONSTR_FM
    , iaClasses        :: INSPECT_CLASSES_FM
    , iaSizes          :: MAX_CORE_SIZE_FM
    , iaDumps          :: DUMP_CORE_FM
    , iaCalls          :: PERMIT_CALLS_FM
    , iaChecks         :: CHECK_FUSION_FM
    }

-- binderAnnKeys is shared with lookupBinderAnn and this function so that both
-- are consistent with each other.
failOnUnmatchedAnns
    :: DynFlags -> String -> String
    -> [CoreBind] -> [(CoreBndr, CoreExpr)]
    -> InspectAnns
    -> CoreM ()
failOnUnmatchedAnns dflags pkgName modName allTopBinds allBinds anns = do
    let candidateKeys = DL.nub (concatMap (binderAnnKeys . fst) allBinds)
        unmatched =
            filter (`notElem` candidateKeys) $ DL.nub
                ( Map.keys (iaPatternMatches anns)
               ++ Map.keys (iaConstructions anns) ++ Map.keys (iaClasses anns)
               ++ Map.keys (iaSizes anns) ++ Map.keys (iaDumps anns)
               ++ Map.keys (iaCalls anns) ++ Map.keys (iaChecks anns) )
    mapM_
        (\k ->
            putMsgS $ "fusion-plugin: " ++ k
                ++ ": annotated but no such binding in " ++ modName
                ++ " (inlined away -- try NOINLINE or IgnoreFuse on it).")
        unmatched
    when (not (null unmatched)) $ do
        -- Dump whatever Core we do have before failing: the annotated binding
        -- is gone, so there is no single 'CoreBind' left to hand to
        -- 'dumpBindCore', therefore a 'DumpCore' annotation will also not
        -- work, do a whole-module dump so we can still diagnose the problem.
        dumpAllBindsCore dflags pkgName modName allTopBinds
        liftIO $ throwGhcExceptionIO
            (ProgramError
                ("fusion-plugin: " ++ show (length unmatched)
                  ++ " inspection annotation(s) matched no binding in "
                  ++ modName ++ "; failing the build."))

-- | @runInspect@ controls whether the per-binding inspection annotations are
-- also processed. When @werror@ is set, the build is failed (after all
-- annotation violations in the module have been reported) if any
-- annotation-check violation ('InspectPatternMatches', 'InspectConstructions',
-- 'InspectTypeClasses' or 'MaxCoreSize') was found.
fusionReport
    :: String -> ReportMode -> Bool -> Options
    -> ModGuts -> CoreM ModGuts
fusionReport mesg reportMode runInspect opts guts = do
    let getAnns name =
            if runInspect
            then getAnnotationsByStableName name deserializeWithData guts
            else return Map.empty
    pmAnns0    <- getAnns "InspectPatternMatches"
    constrAnns0 <- getAnns "InspectConstructions"
    sizeAnns  <- getAnns "MaxCoreSize"
    dumpAnns  <- getAnns "DumpCore"
    classAnns0 <- getAnns "InspectTypeClasses"
    callAnns  <- getAnns "PermitCalls"
    checkAnns <- getAnns "CheckFusion"
    -- A binding with any inspection annotation, or with 'CheckFusion', is
    -- inspected for the pattern matches, the constructions and the type
    -- classes. A kind without an annotation on the binding gets an empty
    -- Permit list, so that all of its occurrences are reported.
    let inspected =
            Map.unions
                [ () <$ pmAnns0, () <$ constrAnns0, () <$ classAnns0
                , () <$ callAnns, () <$ (checkAnns :: CHECK_FUSION_FM) ]
        withDefault :: a -> Map.Map String a -> Map.Map String a
        withDefault d m = Map.union m (d <$ inspected)
        pmAnns = withDefault (PermitPatternMatches []) pmAnns0
        constrAnns = withDefault (PermitConstructions []) constrAnns0
        classAnns = withDefault (PermitTypeClasses []) classAnns0
    let inspectAnns = InspectAnns
            { iaPatternMatches = pmAnns
            , iaConstructions  = constrAnns
            , iaClasses        = classAnns
            , iaSizes          = sizeAnns
            , iaDumps          = dumpAnns
            , iaCalls          = callAnns
            , iaChecks         = checkAnns
            }
    let anyInspect =
            runInspect
                && (not (Map.null pmAnns) || not (Map.null constrAnns))
        anyInspectClasses = runInspect && not (Map.null classAnns)
        anyMaxCoreSize = runInspect && not (Map.null sizeAnns)
        anyDumpCore = runInspect && not (Map.null dumpAnns)
        anyViolationAnn = anyInspect || anyInspectClasses || anyMaxCoreSize
        anyReport = anyViolationAnn || anyDumpCore
    case reportMode of
        ReportSilent | not anyReport -> return guts
        _ -> do
            when (reportMode /= ReportSilent) $
                putMsgS $ "fusion-plugin: " ++ mesg ++ "..."
            dflags <- getDynFlags
            anns <- FMAP_SND getAnnotations deserializeWithData guts
            let liveBndrs = liveTopLevelBinders guts
            let pkgName = modulePackageName (mg_module guts)
            let modName = moduleNameString (moduleName (mg_module guts))
            let allBinds = flattenBinds (mg_binds guts)
            when (optionsDumpCoreSizes opts && anyViolationAnn) $ liftIO $ do
                let path = coreSizesFile dflags pkgName modName
                    writeHeader =
                        if optionsCsvAppend opts then appendFile else writeFile
                createDirectoryIfMissing True (takeDirectory path)
                writeHeader path "name,core-size\n"
            violations <-
                if anyUFM (any (== Fuse)) anns || anyReport
                then fmap sum
                        $ mapM
                            (transformBind
                                dflags anns inspectAnns
                                pkgName modName liveBndrs allBinds)
                        $ mg_binds guts
                else return 0
            -- Fail on any inspection annotation whose target has no
            -- corresponding binding in the final core.
            failOnUnmatchedAnns
                dflags pkgName modName (mg_binds guts) allBinds inspectAnns
            when (optionsWError opts && violations > 0) $ do
                putMsgS $ "fusion-plugin: " ++ show violations
                        ++ " annotation violation(s) reported in " ++ modName
                        ++ "; failing the build (werror)."
                liftIO $ throwGhcExceptionIO
                    (ProgramError
                        "fusion-plugin: annotation violations found (werror)")
            return guts

    where

    -- Returns the number of annotation-check violations reported for this
    -- binding (the module-wide unfused report below is not counted).
    transformBind
        :: DynFlags -> UNIQ_FM -> InspectAnns
        -> String -> String -> VarSet -> [(CoreBndr, CoreExpr)]
        -> CoreBind -> CoreM Int
    transformBind dflags anns iAnns
            pkgName modName liveBndrs allBinds bind@(NonRec b rhs) = do
        let pmAnns    = iaPatternMatches iAnns
            constrAnns = iaConstructions iAnns
            classAnns = iaClasses iAnns
            sizeAnns  = iaSizes iAnns
            dumpAnns  = iaDumps iAnns
            callAnns  = iaCalls iAnns
        closureBinds <-
            closureBindings allBinds b
                <$> permittedCallNames allBinds callAnns b
        (n1, advised) <- if runInspect
              then reportInspected
                       dflags reportMode (optionsInspectFused opts)
                       (optionsInspectUnboxed opts)
                       (optionsInspectBoundaries opts)
                       (mg_tcs guts) anns pmAnns constrAnns callAnns
                       allBinds closureBinds bind
              else return (0, False)
        n2 <- if runInspect
              then reportInspectedClasses
                       dflags reportMode (mg_tcs guts) classAnns closureBinds
                       bind
              else return 0
        n3 <- if runInspect
              then reportCoreSize reportMode sizeAnns allBinds bind
              else return 0
        let hasViolationAnn =
                   isJust (lookupBinderAnn b pmAnns)
                || isJust (lookupBinderAnn b constrAnns)
                || isJust (lookupBinderAnn b classAnns)
                || isJust (lookupBinderAnn b sizeAnns)
            hasDumpAnn = isJust (lookupBinderAnn b dumpAnns)
            notSubsumed = not (subsumedBySameName allBinds b)
        when (runInspect && optionsDumpCoreSizes opts
                  && hasViolationAnn && notSubsumed) $
            dumpCoreSize dflags pkgName modName allBinds b
        let shouldDump
                | hasDumpAnn = True
                | otherwise =
                       (optionsDumpCoreIfAnnotated opts && hasViolationAnn)
                    || (optionsDumpCoreIfViolated opts
                            && (n1 + n2 + n3 > 0 || advised))
        when (shouldDump && notSubsumed) $
            dumpBindCore dflags pkgName modName allBinds b
        when (b `elemVarSet` liveBndrs) $ do
            -- Drop boundary unpacks here too (unless overridden), just as the
            -- annotated report does. With no annotated root, 'b' is its own
            -- root, so eligibility reduces to the cycle check (see
            -- 'boundaryEligibleBinder'): 'b's own arguments are boundaries
            -- unless 'b' is a loop.
            let inspectBoundaries = optionsInspectBoundaries opts
                results = filter (\(_, ctx) ->
                                      inspectBoundaries || not (isBoundary ctx))
                        $ keepBoxedOnly
                        $ containsAnns dflags (isJust . lookupUFM anns)
                              (boundaryEligibleBinder allBinds b b rhs)
                              (const False)
                              (coldStart False False False emptyVarSet)
                              bind

            let isCaseAlt x =
                    case x of
                        CaseAlt _ _ _ _ -> True
                        _ -> False
            let patternMatches = filter (isCaseAlt . snd) results
            let uniqBinders = DL.nub (map (getNonRecBinder . head . fst)
                                          patternMatches)

            -- let constrs = constructingBinders anns bind
            let constrs = filter (isConstruction . snd) results
            let uniqConstr = DL.nub (map (getNonRecBinder. head . fst) constrs)

            -- TBD: For ReportWarn level prepare a single consolidated list of
            -- paths with one entry for each binder and giving one example of
            -- what it scrutinizes and/or constructs, for example:
            --
            -- \$sconcat_s8wu/step5_s8M4: Scrutinizes ConcatOuter, Constructs Yield
            --
            case reportMode of
                ReportSilent -> return ()
                ReportWarn -> do
                    let allBnds = map fst patternMatches ++ map fst constrs
                    when (not $ null allBnds) $ do
                        putMsgS "Unfused bindings:"
                        putMsgS
                            $ DL.unlines
                            $ DL.nub
                            $ map (listPath dflags) allBnds
                _ -> do
                    showInfo b dflags reportMode "SCRUTINIZE"
                        uniqBinders patternMatches showHitDetails
                    showInfo b dflags reportMode "CONSTRUCT"
                        uniqConstr constrs showHitDetails
        return (n1 + n2 + n3)

    transformBind dflags anns iAnns
            pkgName modName liveBndrs allBinds (Rec bs) =
        fmap sum
            $ mapM
                (\(b, expr) ->
                    transformBind
                        dflags anns iAnns
                        pkgName modName liveBndrs allBinds (NonRec b expr))
                bs

-------------------------------------------------------------------------------
-- Advise INLINE/INLINABLE from the type signature (early, pre-simplifier)
-------------------------------------------------------------------------------

-- | Split a binding's type into its argument types and the final result type,
-- dropping the @forall@s, including the ones nested after an argument. For
-- example, the type of an instance method such as @$cfmap@ is
--
-- @forall m. Monad m => forall a b. (a -> b) -> Stream m a -> Stream m b@
--
-- and its arguments include the ones after the inner @forall@.
--
-- Dictionary (constraint) arguments are left in the argument list, the callers
-- exclude them.
sigArgsRes :: Type -> ([Type], Type)
sigArgsRes ty =
    case splitArgs (dropForAlls ty) of
        ([], res) -> ([], res)
        (args, res) ->
            let (args1, res1) = sigArgsRes res
            in (args ++ args1, res1)

    where

#if MIN_VERSION_ghc(9,0,0)
    splitArgs t =
        let (args, res) = splitFunTys t
        in (map scaledThing args, res)
#else
    splitArgs = splitFunTys
#endif

-- | A data constructor's value field types as plain 'Type's, dropping the
-- linear-types multiplicity that GHC 9.0+ attaches to 'dataConOrigArgTys'.
dataConFieldTypes :: DataCon -> [Type]
dataConFieldTypes dc =
#if MIN_VERSION_ghc(9,0,0)
    map scaledThing (dataConOrigArgTys dc)
#else
    dataConOrigArgTys dc
#endif

-- | A constraint\/dictionary type -- its head is a class 'TyCon'. A dictionary
-- is never a fusion value, so such types are excluded from the signature
-- analysis: this drops the desugarer's dictionary bindings (e.g. @$dFunctor@,
-- instance dfuns) whose result is a class predicate, and dictionary /arguments/
-- (e.g. a @Functor (Stream m)@ dict) that would otherwise look fusible only
-- because the class's methods structurally mention a fusible type.
isDictType :: Type -> Bool
isDictType t =
    case tyConAppTyConPicky_maybe t of
        Just tc -> isClassTyCon tc
        Nothing -> False

-- | Whether a type is an /effect/, i.e. an action that has to be run to obtain
-- its result. A type is an effect if it is a newtype, not necessarily a direct
-- one, over a value or a function whose result is one of the following:
--
-- * a state token @State#@, or an unboxed tuple that contains one: 'IO', @ST@,
--   @STM@, and @ReaderT r IO a@.
--
-- * an application of a type variable: @StateT s m a@, whose representation
--   @s -> m (a, s)@ returns a value in the monad @m@.
--
-- @StateT s Identity a@ is not an effect because its representation returns a
-- plain tuple.
isEffectType :: Type -> Bool
isEffectType = go emptyUniqSet . splitTyConApp_maybe

    where

    go seen (Just (tc, args))
        | isNewTyCon tc
        , not (tc `elementOfUniqSet` seen)
        -- newTyConInstRhs requires a saturated newtype
        , length args == tyConArity tc =
            goRep (addOneToUniqSet seen tc) (newTyConInstRhs tc args)
    go _ _ = False

    goRep seen ty =
        let (_, res) = sigArgsRes ty
        in case splitTyConApp_maybe res of
            Nothing -> isJust (splitAppTy_maybe res)
            app@(Just (tc, args)) ->
                isStateToken tc
                    || (isUnboxedTupleTyCon tc
                            && any (maybe False isStateToken
                                        . tyConAppTyCon_maybe) args)
                    || go seen app

    isStateToken tc = getOccString tc == "State#"

-- | The 'TyCon's that a type in a signature mentions, excluding those that are
-- only the result of an effect.
--
-- In @Int -> IO (Stream Identity Int)@ the function returns an action, and the
-- caller has to run the action to get the stream. Inlining the function does
-- not fuse the stream, so @Stream@ is not included. @Stream@ is not included
-- for @m (Stream Identity Int)@, where @m@ is a type variable, for the same
-- reason. The type constructor of the effect itself is included, but its type
-- arguments are not.
--
-- Class 'TyCon's are not included because a dictionary does not carry a
-- fusible value.
signatureTyCons :: Type -> [TyCon]
signatureTyCons ty =
    case sigArgsRes ty of
        ([], res) -> goTyConApp res
        (args, res) -> concatMap signatureTyCons args ++ signatureTyCons res

    where

    goTyConApp t =
        case splitTyConApp_maybe t of
            Nothing -> []
            Just (tc, args)
                | isClassTyCon tc -> []
                | isEffectType t -> [tc]
                | otherwise -> tc : concatMap signatureTyCons args

-- | The 'Fuse'-annotated 'TyCon's reachable from a type: those that the type
-- mentions (see 'signatureTyCons'), and those that appear in the field types
-- of the data constructors of a non-annotated 'TyCon', transitively.
--
-- A type is therefore fusible if it is directly 'Fuse'-annotated, if it boxes
-- a fusible type (@Maybe (Stream m a)@), or if it boxes a function that
-- consumes or returns a fusible type.
--
-- The effect rule of 'signatureTyCons' applies only to the signature, not to
-- the field types. For example, @Stream m a@ may not be annotated itself, but
-- have a stepper field of type @s -> m (Step s a)@ where @Step@ is annotated.
-- A function on such a stream has to be inlined to fuse the @Step@, even
-- though the stepper returns the @Step@ in the monad @m@.
--
-- The visited set is shared by the entire walk, so each 'TyCon' is unfolded
-- only once. With a separate set for each path, the walk takes exponential
-- time on mutually recursive types. Skipping a visited 'TyCon' does not miss
-- its type arguments, because 'signatureTyCons' has already collected them.
reachableFusibleTyCons :: UNIQ_FM -> Type -> [TyCon]
reachableFusibleTyCons anns ty = go (signatureTyCons ty) emptyUniqSet []

    where

    isFuse tc = isJust (lookupUFM anns (getName tc))

    go [] _ acc = acc
    go (tc : tcs) seen acc
        | tc `elementOfUniqSet` seen = go tcs seen acc
        | isFuse tc = go tcs (addOneToUniqSet seen tc) (tc : acc)
        | isAlgTyCon tc && not (isClassTyCon tc) =
            let fieldTys = concatMap dataConFieldTypes (tyConDataCons tc)
                more = concatMap (nonDetEltsUniqSet . tyConsOfType) fieldTys
            in go (more ++ tcs) (addOneToUniqSet seen tc) acc
        | otherwise = go tcs (addOneToUniqSet seen tc) acc

-- | The 'Fuse'-annotated 'TyCon's that a type signature /consumes/ (reachable
-- from an argument type) and /returns/ (reachable from the result type), as
-- @(consumed, returned)@.
--
-- Dictionary\/constraint types are not fusion values, so they are dropped on
-- both sides: this excludes dictionary bindings (whose result is a class
-- predicate, e.g. an instance dfun) and dictionary /arguments/ (e.g. a
-- @Functor (Stream m)@ dict) that would otherwise look fusible only because the
-- class's methods structurally mention a fusible type.
fusibleSigTyCons :: UNIQ_FM -> Type -> ([TyCon], [TyCon])
fusibleSigTyCons anns ty =
    let (argTys, resTy) = sigArgsRes ty
        consumed =
            DL.nub (concatMap (reachableFusibleTyCons anns)
                        (filter (not . isDictType) argTys))
        returned
            | isDictType resTy = []
            | otherwise = reachableFusibleTyCons anns resTy
    in (consumed, returned)

-- | Render what 'fusibleSigTyCons' found, e.g. @\"consumes fusible argument(s)
-- and returns a fusible result [Streamly.Data.Stream.Stream]\"@.
fusibleSigDesc :: ([TyCon], [TyCon]) -> String
fusibleSigDesc (consumed, returned) =
    let what =
            DL.intercalate " and "
                $ ["consumes fusible argument(s)" | not (null consumed)]
               ++ ["returns a fusible result" | not (null returned)]
        names = DL.nub (map qualifiedTyConName (consumed ++ returned))
    in what ++ " [" ++ DL.intercalate ", " names ++ "]"

-- | The annotations of a given type on all names, including the names defined
-- in the imported modules. 'getAnnotationsByStableName' returns only those of
-- the current module.
getNameAnnotations :: Data a => ModGuts -> CoreM (NameEnv [a])
getNameAnnotations guts = FMAP_SND getAnnotations deserializeWithData guts

-- | The file, line and column range of a name. The buffer offsets in a
-- 'SrcSpan' are ignored because GHC does not set them on all names, so two
-- 'SrcSpan's for the same source text may not be equal.
nameRealSrcSpan :: Name -> Maybe RealSrcSpan
nameRealSrcSpan name =
    case nameSrcSpan name of
#if MIN_VERSION_ghc(9,0,0)
        RealSrcSpan s _ -> Just s
#else
        RealSrcSpan s -> Just s
#endif
        _ -> Nothing

-- | Whether a top-level binder in the desugared Core is generated by GHC,
-- given the source spans of the instance dictionaries of the module. The
-- following binders are generated:
--
-- * A @$c@ instance method that the user has not written, i.e. a method of a
--   derived instance or a method filled in from the class default. GHC gives
--   it the span of the instance dictionary, whereas a method written by the
--   user has the span of its own binding.
--
-- * Any other binder with an internal name, e.g. the @$s@ binding of a
--   @SPECIALIZE@ pragma, or the @ds@ tuple of a pattern binding. The top-level
--   binders written by the user have external names even if they are not
--   exported.
--
-- All the code generated by a Template Haskell splice has the span of the
-- splice, therefore, the instance methods in it are considered generated.
isGeneratedBinder :: [Maybe RealSrcSpan] -> CoreBndr -> Bool
isGeneratedBinder dictSpans b
    | "$c" `DL.isPrefixOf` getOccString name =
        nameRealSrcSpan name `elem` dictSpans
    | otherwise = not (isExternalName name)

    where

    name = idName b

-- | The value arguments of the dictionary constructor in the definition of an
-- instance dictionary. These are the superclass dictionaries followed by the
-- methods. The dictionary of a class with a single method may be the method
-- itself.
dictFields :: CoreExpr -> [CoreExpr]
dictFields (Lam _ e) = dictFields e
dictFields (Let _ e) = dictFields e
dictFields (Cast e _) = dictFields e
dictFields (Tick _ e) = dictFields e
dictFields e =
    case collectArgs e of
        (Var con, args) | isJust (isDataConWorkId_maybe con) ->
            filter isValArg args
        _ -> [e]

-- | The binders of a top-level binding that are not recursive, i.e. their
-- definitions do not refer to themselves directly or via other binders.
--
-- A member of a 'Rec' group is not necessarily recursive. For example, if
-- @(\<*>) = apW@ in an 'Applicative' instance, and @apW@ uses the 'Monad'
-- instance of the same type, then @apW@ and the two instance dictionaries are
-- in one group because the dictionaries refer to @apW@. However, @apW@ is not
-- recursive if it uses only @>>=@ and @return@, and GHC can inline it.
--
-- Therefore, a reference to a dictionary is not followed to all the methods in
-- it, but only to the methods and superclasses that are selected in the same
-- definition. A dictionary that is passed to an overloaded function is not
-- followed.
nonRecursiveBinders :: CoreBind -> [CoreBndr]
nonRecursiveBinders (NonRec b _) = [b]
nonRecursiveBinders (Rec bs) = filter (not . isRecursive) (map fst bs)

    where

    group = mkVarEnv bs

    -- The fields of a dictionary in the group, if it is of the given class.
    fieldsOf cls d = do
        rhs <- lookupVarEnv group d
        dictCls <- tyConAppTyCon_maybe (snd (sigArgsRes (idType d)))
                        >>= tyConClass_maybe
        if dictCls == cls then Just (dictFields rhs) else Nothing

    -- Add the variables used in the selected dictionary fields. A field can
    -- be a superclass dictionary, so repeat until nothing is added.
    resolve occs =
        let vars = nonDetEltsUniqSet occs
            selected =
                [ exprVarOccs field
                | sel <- vars
                , Just cls <- [isClassOpId_maybe sel]
                , Just i <- [DL.elemIndex sel (classAllSelIds cls)]
                , Just fields <- map (fieldsOf cls) (filter isDFunId vars)
                , field <- take 1 (drop i fields)
                ]
            occs1 = unionManyUniqSets (occs : selected)
        in if sizeUniqSet occs1 == sizeUniqSet occs
           then occs
           else resolve occs1

    references =
        mapVarEnv
            (filter (\v -> v `elemVarEnv` group && not (isDFunId v))
                . nonDetEltsUniqSet . resolve . exprVarOccs)
            group

    isRecursive b = b `elemVarSet` reachable [b] emptyVarSet

    reachable [] seen = seen
    reachable (v : vs) seen =
        let refs = concat (lookupVarEnv references v)
            new = filter (not . (`elemVarSet` seen)) refs
        in reachable (new ++ vs) (extendVarSetList seen new)

-- | Early Core pass (prepended to the pipeline, so it runs before the
-- simplifier. At this point there is no worker\/wrapper split, there are no
-- floated @lvl@ bindings, and calls to imported functions are still there to
-- be seen): advise adding an @INLINE@\/@INLINABLE@ pragma to any binding whose
-- type signature consumes (has a fusible argument) or returns (has a fusible
-- result) a 'Fuse'-annotated type but that does not carry INLINE pragma. Such
-- a binding must be inlined at its call site for the fusible boundary to fuse.
-- Two kinds of binding are examined:
--
-- 1. This module's own top-level bindings -- the pragma can be added right
--    here.
--
-- 2. Imported ids referred to by this module's Core -- the pragma has to be
--    added at the definition site, in the defining module. An imported id is
--    additionally classified by whether it /can/ be inlined at all here: an id
--    marked @NOINLINE@ or @OPAQUE@, or one with no unfolding in its interface,
--    definitely will not fuse; otherwise GHC may or may not inline it at this
--    call site. The interface has no unfolding if the id is too big and lacks
--    a pragma. It also has no unfolding if the defining module is compiled
--    with @-O0@, in which case GHC omits the pragma from the interface too.
--
-- Decided purely from the signature -- we do not inspect the RHS -- since a
-- binding always has an (explicit or inferred) type. The note is printed
-- unconditionally (not gated on verbosity) and is a no-op when the module does
-- not reference a fusible type. Implicit ids (class-method selectors, data-con
-- workers\/wrappers, primops) and record selectors are skipped -- they are not
-- to be annotated by the user, and GHC inlines them anyway. This module's
-- recursive bindings (see 'nonRecursiveBinders') are skipped too, because
-- 'INLINE' cannot fire on a self-recursive function; an imported id is /not/
-- skipped for recursion, since a recursive definition can still be given an
-- @INLINE@ wrapper at its own site.
--
-- A recursive function without a type signature is not skipped. GHC desugars
-- it to a non-recursive binding with a local loop, so 'INLINE' works on it.
--
-- This module's bindings marked @NOINLINE@ or @OPAQUE@ are skipped as well,
-- because the pragma is a deliberate choice of the user. A phased pragma such
-- as @NOINLINE [1]@ is not skipped, because it only delays inlining and GHC
-- may still not inline the binding after that phase.
--
-- Bindings generated by GHC are skipped because the user cannot add a pragma
-- to them, see 'isGeneratedBinder'.
--
-- The 'ModifyFuse' annotation of a binding determines the fusible types for
-- the signature of that binding, and for the imported functions that it uses.
-- An imported function that is used in several bindings is reported if its
-- fusible types are fusible in at least one of them. An annotation on the
-- imported function itself, in its defining module, applies to all its uses.
adviseInlinePragmas :: ModGuts -> CoreM ModGuts
adviseInlinePragmas guts = do
    anns <- FMAP_SND getAnnotations deserializeWithData guts
    fuseChanges <- getFuseChanges guts
    when (anyUFM (any (== Fuse)) anns || not (Map.null fuseChanges)) $ do
        let restrict b = return (applyFuseChanges anns fuseChanges b)
            isRestricted (b, _) =
                Map.member (getOccString (getName b)) fuseChanges

        mapM_ (adviseBinder restrict)
            $ concatMap nonRecursiveBinders (mg_binds guts)

        -- Each scope is the set of variables used in some bindings, along with
        -- the 'Fuse' annotations in effect in those bindings. All bindings
        -- without a 'ModifyFuse' annotation are in one scope.
        let (restricted, plain) =
                DL.partition isRestricted
                    $ filter (not . isSpecialization . fst)
                    $ flattenBinds (mg_binds guts)
            plainOccs = unionManyUniqSets (map (exprVarOccs . snd) plain)
        restrictedScopes <-
            mapM (\(b, e) -> fmap (\a -> (a, exprVarOccs e)) (restrict b))
                restricted
        let scopes = (anns, plainOccs) : restrictedScopes
            annsAt v =
                foldr plusUFM emptyUFM
                    [a | (a, occs) <- scopes, v `elementOfUniqSet` occs]

        importedFuseChanges <- getNameAnnotations guts
        let restrictImported v = do
                changes <-
                    traverse resolveFuseChanges
                        (lookupUFM importedFuseChanges (idName v)
                            >>= listToMaybe)
                return $ modifyFuse (annsAt v) changes
        notes <-
            mapM (importedNote restrictImported)
                $ filter isAdvisableImport
                $ nonDetEltsUniqSet (unionManyUniqSets (map snd scopes))
        mapM_ putMsgS (DL.sort (catMaybes notes))
    return guts

    where

    -- The @$s@ binding of a SPECIALIZE pragma is a copy of the original
    -- binding, but it does not carry the annotations of the original.
    isSpecialization b = "$s" `DL.isPrefixOf` getOccString (getName b)

    dictSpans =
        map (nameRealSrcSpan . idName)
            $ filter isDFunId (bindersOfBinds (mg_binds guts))

    -- True for NOINLINE and OPAQUE, False for a phased NOINLINE.
    -- 'isNoInlinePragma' is False for OPAQUE and True for a phased NOINLINE.
    isNeverInlined = isNeverActive . idInlineActivation

    adviseBinder restrict b
        | isImplicitId b || isRecordSelector b = return ()
        | isAnyInlinePragma (idInlinePragma b) = return ()
        | isNeverInlined b = return ()
        | isGeneratedBinder dictSpans b = return ()
        | otherwise = do
            anns <- restrict b
            let found@(consumed, returned) = fusibleSigTyCons anns (idType b)
            when (not (null consumed) || not (null returned)) $
                putMsgS $ "fusion-plugin: " ++ binderDisplayName b
                    ++ ": note: " ++ fusibleSigDesc found
                    ++ " but has no INLINE/INLINABLE pragma -- add"
                    ++ " INLINE or INLINABLE so it can fuse."

    -- An id defined elsewhere. Local binders (lambda\/let bound) have internal
    -- names with no module, and this module's own top-level binders are
    -- covered by 'adviseBinder', so both are excluded here.
    isImported v =
        case nameModule_maybe (idName v) of
            Just m -> m /= mg_module guts
            Nothing -> False

    isAdvisableImport v =
        isId v
            && isImported v
            && not (isImplicitId v || isRecordSelector v)
            && not (isAnyInlinePragma (idInlinePragma v))

    importedNote restrictImported v = do
        anns <- restrictImported v
        let found@(consumed, returned) = fusibleSigTyCons anns (idType v)
            why
                -- The interface may have a phased NOINLINE for a
                -- function marked NOINLINE, so isNeverInlined alone is
                -- not enough.
                | isNoInlinePragma (idInlinePragma v)
                    || isNeverInlined v =
                    "but is marked NOINLINE or OPAQUE -- it cannot be"
                        ++ " inlined here, so this boundary will not fuse."
                | not (hasSomeUnfolding (idUnfolding v)) =
                    "but its interface has no INLINE/INLINABLE pragma and no"
                        ++ " unfolding -- it cannot be inlined here, so this"
                        ++ " boundary will not fuse. Add INLINE or INLINABLE"
                        ++ " at its definition. If it already has the pragma,"
                        ++ " compile its module with optimization (-O)."
                | otherwise =
                    "but has no INLINE/INLINABLE pragma -- GHC may not"
                        ++ " inline it here. Add INLINE or INLINABLE at its"
                        ++ " definition so it can fuse."
        return $
            if null consumed && null returned
            then Nothing
            else Just $ "fusion-plugin: " ++ qualifiedName (idName v)
                    ++ ": note: imported function " ++ fusibleSigDesc found
                    ++ " " ++ why

#endif
