{-# LANGUAGE CPP #-}
#if __GLASGOW_HASKELL__ < 900
{-# OPTIONS_GHC -Wno-incomplete-record-updates #-}
#endif

module Fusion.Plugin.Fuse
    ( fusionMarkInline
    , fusionSimplify
    )
where

#include "Fusion/Plugin/Common.h"

#if MIN_VERSION_ghc(8,6,0)
import Control.Monad (when)
import Data.Either (partitionEithers)
import Data.Maybe (isJust)
import Data.Generics.Schemes (everywhere)
import Data.Generics.Aliases (mkT)
import qualified Data.List as DL
import qualified Data.Map.Strict as Map

#if MIN_VERSION_ghc(9,6,0)
import GHC.Core.Lint.Interactive (interactiveInScope)
import GHC.Driver.Config.Core.Opt.Simplify (initSimplMode, initSimplifyOpts)
#endif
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

import Fusion.Plugin.Types

import Fusion.Plugin.Common
    ( ReportMode(..)
    , altsContainsAnn
    , binderDisplayName
    , dbgLevel
    , debug
    , dumpBindCore
    , dumpCore
    , getAnnotationsByStableName
    , getNonRecBinder
    , listPath
    , modulePackageName
    , qualifiedTyConName
    , resolveTHNames
    , showDetailsCaseMatch
    , showDetailsConstr
    , showInfo
    , showWithUnique
    )

#if MIN_VERSION_ghc(9,14,2)
#define IS_ACTIVE isActiveInPhase (Phase 0)
#elif MIN_VERSION_ghc(9,0,0)
#define IS_ACTIVE isActive (Phase 0)
#else
#define IS_ACTIVE isActiveIn 0
#endif

-- Keyed by 'OccName' string rather than by 'Name'/'Unique'. A top-level Id's
-- Unique -- and even its 'NameSort' -- is not guaranteed to survive the
-- Core-to-core passes while OccName stays the same.
#define FUSE_CHANGES_FM Map.Map String FuseChanges

#if MIN_VERSION_ghc(8,6,0)


-------------------------------------------------------------------------------
-- Set always INLINE on a binder
-------------------------------------------------------------------------------

unfoldCompulsory :: Arity -> Unfolding -> Unfolding
unfoldCompulsory arity cuf@CoreUnfolding{} =
    cuf
        { uf_src=
#if MIN_VERSION_ghc(9,6,0)
            StableSystemSrc
#else
            InlineStable
#endif
        , uf_guidance = UnfWhen arity True True
        }
unfoldCompulsory _ x = x -- NoUnfolding

-- Sets the inline pragma on a bndr, and forgets the unfolding.
setAlwaysInlineOnBndr :: DynFlags -> CoreBndr -> CoreBndr
setAlwaysInlineOnBndr dflags n =
    let info =
            case zapUsageInfo $ idInfo n of
                Just i -> i
                Nothing ->
                    error "The impossible happened!! Or GHC changed their api."
        unf = unfoldingInfo info
        info' =
            setUnfoldingInfo
                (setInlinePragInfo info alwaysInlinePragma)
                (unfoldCompulsory (arityInfo info) unf)
     in debug 1
            ("Forcing inline on: " ++ showWithUnique dflags n)
            (lazySetIdInfo n info')

--TODO: Replace self-recursive definitions with a loop breaker.
-- | Set inline on specific binders inside a given bind.
setInlineOnBndrs :: DynFlags -> [CoreBndr] -> CoreBind -> CoreBind
setInlineOnBndrs dflags bndrs = everywhere $ mkT go
  where
    go :: CoreBind -> CoreBind
    go (NonRec b expr) | any (b ==) bndrs =
        NonRec (setAlwaysInlineOnBndr dflags b) expr
    go x = x


hasInlineBinder :: CoreBndr -> Bool
hasInlineBinder bndr =
    let inl = inlinePragInfo $ idInfo bndr
    in isInlinePragma inl && IS_ACTIVE (inlinePragmaActivation inl)

hasNoInlineBinder :: CoreBndr -> Bool
#if MIN_VERSION_ghc(9,4,0)
hasNoInlineBinder bndr = isNoInlinePragma (inlinePragInfo (idInfo bndr))
#else
hasNoInlineBinder bndr =
    case inlinePragmaSpec (inlinePragInfo (idInfo bndr)) of
        NoInline -> True
        _ -> False
#endif

data InlineNeed a
    = InlineNeeded a
      -- ^ Matches a fusible type and the binder carries no active inline
      -- pragma of its own yet -- force it inline.
    | InlineBlockedByNoInline TyCon
      -- ^ Matches the given fusible type, but the binder carries an
      -- explicit user @NOINLINE@ pragma, which the plugin must never
      -- override. Reported once per binder (not once per matching site) by
      -- the caller -- see 'transformBind'.
    | InlineNotNeeded
      -- ^ Either no fusible match, or the binder is already marked inline.

-------------------------------------------------------------------------------
-- Inspect case alternatives for interesting constructor matches
-------------------------------------------------------------------------------


needInlineCaseAlt
    :: DynFlags
    -> [CoreBind]
    -> UNIQ_FM
    -> [Alt CoreBndr]
    -> InlineNeed (Alt CoreBndr)
needInlineCaseAlt dflags parents anns bndr =
    let mesg = "Binder: " ++ listPath dflags parents
        parentBndr = getNonRecBinder (head parents)
        matched = altsContainsAnn id dflags (isJust . lookupUFM anns) bndr
    in if hasNoInlineBinder parentBndr
       then case matched of
                Just (ALT_CONSTR(DataAlt dcon,_,_)) ->
                    InlineBlockedByNoInline (dataConTyCon dcon)
                _ -> InlineNotNeeded
       else if not (hasInlineBinder parentBndr)
       then debug 2 (mesg ++ " not inlined") $
                case matched of
                    Just alt -> InlineNeeded alt
                    Nothing -> InlineNotNeeded
       else debug 2 (mesg ++ " already inlined") InlineNotNeeded

-------------------------------------------------------------------------------
-- Determine if a let binder contains a case match on an annotated type
-------------------------------------------------------------------------------

-- XXX Can check the call site and return only those that would enable
-- case-of-known constructor to kick in. Or is that not relevant?

-- | Discover binders that start with a pattern match on constructors that are
-- annotated with Fuse. For example, for the following code:
--
-- @
-- joinrec { $w$g0 x y z = case y of predicateAlt -> ... } -> returns [$w$go]
-- join { $j1_sGH1 x y z = case y of predicateAlt -> ... } -> returns [$j1_sGH1]
-- @
--
-- It will return @$w$go@ and @$j1_sGH1@ if they are matching on fusible
-- constructors.
--
-- Returns all the binds in the hierarchy from the parent to the bind
-- containing the case alternative. Along with the binders it also returns the
-- case alternative scrutinizing the annotated type for better errors with
-- context.
-- 'Left' entries are binders whose case-alt matched a fusible type but were
-- blocked from being forced inline by a user @NOINLINE@ pragma (see
-- 'InlineNeed'); 'Right' entries are the actual pattern-match hits to force
-- inline. The caller ('transformBind') is responsible for deduplicating the
-- 'Left' paths by binder before warning, since the same @NOINLINE@'d binder
-- can contain more than one matching case.
--
-- NOTE [Force-inlining vs inspection divergences]
--
-- This traversal (and 'constructingBinders' below) drives /force-inlining/:
-- it finds local binders to mark INLINE so that fusion fires. The inspection
-- traversal 'containsAnns' (in Fusion.Plugin.Inspect) walks the same Core to
-- /report/ residual matches and constructions. The two deliberately differ;
-- every difference below is a place where force-inlining skips (or narrows)
-- something that inspection checks.
--
--  1. Case scrutinee. We never descend into a case scrutinee (the '_' in the
--     'Case' patterns below), only into its alternatives. Force-inlining acts
--     only on matches reachable on entry to a local binder, and in any case
--     cannot force-inline something defined in another module. Inspection DOES
--     descend into the scrutinee: a match buried there -- e.g. the stream
--     stepper lambda passed to an un-inlined imported combinator like
--     'foldBreak', which ends up in the scrutinee of the outer
--     result-unpacking @case (# _, _ #)@ -- is still reported so the user can
--     add an INLINE pragma in that other module.
--
--  2. Entry position only. We record a case-alt match only in "entry"
--     position -- the 'True' flag argument to 'go' -- i.e. when the binder's
--     body begins (modulo lambdas) with the case. Descending through
--     App/Let/Cast or into a nested case resets the flag to 'False'.
--     Inspection has no such flag; it reports matches anywhere in the binder.
--
--  3. Default-only / literal cases. 'needInlineCaseAlt' -> 'altsContainsAnn'
--     recognizes an interesting type only through a matched data constructor,
--     so a default-only case such as @case s of _ -> ...@ (e.g. @s :: SPEC@)
--     is never a force-inline target. Inspection falls back to the case
--     binder's type (its 'scrutHit') and reports these too.
letBndrsThatAreCases
    :: DynFlags
    -> UNIQ_FM
    -> CoreBind
    -> [Either ([CoreBind], TyCon) ([CoreBind], Alt CoreBndr)]
letBndrsThatAreCases dflags anns bind = goLet [] bind
  where
    -- The first argument is current binder and its parent chain. We add a new
    -- element to this path when we enter a let statement.
    --
    -- When second argument is "False" it means we do not examine the case
    -- alternatives for annotated constructors when we encounter a case
    -- statement. We pass the second arg as "True" in recursive calls to "go"
    -- after we encounter a let binder. We reset it to "False" when we do not
    -- want to consider inlining the current binder.
    --
    go :: [CoreBind] -> Bool -> CoreExpr
       -> [Either ([CoreBind], TyCon) ([CoreBind], Alt CoreBndr)]

    -- Match and record the case alternative if it contains a constructor
    -- annotated with "Fuse" and traverse the Alt expressions to discover more
    -- let bindings. The scrutinee ('_') is intentionally not traversed --
    -- inspection does traverse it; see NOTE [Force-inlining vs inspection
    -- divergences] item 1.
    go parents True (Case _ _ _ alts) =
        let result = alts >>= (\(ALT_CONSTR(_,_,expr1)) -> go parents False expr1)
        in case needInlineCaseAlt dflags parents anns alts of
            InlineNeeded x -> Right (parents, x) : result
            InlineBlockedByNoInline tycon -> Left (parents, tycon) : result
            InlineNotNeeded -> result

    -- Only traverse the Alt expressions of the case to discover new let
    -- bindings. Do not match for annotated constructors in the Alts.
    go parents False (Case _ _ _ alts) =
        alts >>= (\(ALT_CONSTR(_,_,expr1)) -> go parents False expr1)

    -- Enter a new let binding inside the current expression and traverse the
    -- let expression as well.
    go parents _ (Let bndr expr1) =    goLet parents bndr
    -- If the binding starts with a "let" expression we ignore the case matches
    -- in its expression. Can inlining such lets be useful in some cases?
                                    ++ go parents False expr1

    -- Traverse these to discover new let bindings. We ignore any case matches
    -- directly in the application expr. There should not be any harm in
    -- chasing expr1 with True here?
    go parents _ (App expr1 expr2) =    go parents False expr1
                                     ++ go parents False expr2
    go parents x (Lam _ expr1) = go parents x expr1
    go parents _ (Cast expr1 _) = go parents False expr1

    -- There are no let bindings in these.
    go _ _ (Var _) = []
    go _ _ (Lit _) = []
    go _ _ (Tick _ _) = []
    go _ _ (Type _) = []
    go _ _ (Coercion _) = []

    goLet :: [CoreBind] -> CoreBind
          -> [Either ([CoreBind], TyCon) ([CoreBind], Alt CoreBndr)]
    -- Here we pass the second argument to "go" as "True" i.e. we are now
    -- looking to match the case alternatives for annotated constructors.
    goLet parents bndr@(NonRec _ expr1) = go (bndr : parents) True expr1
    goLet parents (Rec bs) =
        bs >>= (\(b, expr1) -> goLet parents $ NonRec b expr1)

needInlineTyCon :: CoreBind -> UNIQ_FM -> TyCon -> InlineNeed ()
needInlineTyCon parent anns tycon =
    let parentBndr = getNonRecBinder parent
    in case lookupUFM anns (getName tycon) of
        Just _ | hasNoInlineBinder parentBndr -> InlineBlockedByNoInline tycon
        Just _ | not (hasInlineBinder parentBndr) -> InlineNeeded ()
        _ -> InlineNotNeeded

-- | Discover binders that either construct a fusible type or hold a reference
-- to a fusible-typed value (a consumer, e.g. a join point) -- both are force-
-- inline targets so that case-of-case can eliminate the value. See item 5 of
-- the NOTE below for why references are included.
--
-- See 'letBndrsThatAreCases' for the meaning of the 'Either' result: 'Left'
-- is a binder blocked from force-inlining by a user @NOINLINE@ pragma,
-- 'Right' is an actual hit to force inline.
--
-- This is the construction-side counterpart of 'containsAnns' in
-- Fusion.Plugin.Inspect, but it is NOT equivalent to it. Beyond the shared
-- scrutinee skip (item 1 of NOTE [Force-inlining vs inspection divergences]),
-- the construction detection itself differs:
--
--  4. Applied constructors. The App-spine data-constructor check below is
--     commented out (force-inlining an applied constructor such as @Yield x y@
--     can bloat code without a proven benefit), so here only bare 'Var' nodes
--     are considered. Inspection's 'dataConHit' DOES fire on the head of an
--     App spine, so it reports applied constructors.
--
--  5. Bare 'Var' predicate. We deliberately treat a 'Var' as a fusion trigger
--     whenever its type is headed by a fusible 'TyCon' ('tyConAppTyConPicky_maybe'
--     on its 'varType'), which fires not only for a nullary constructor but also
--     for an ordinary reference to a value of that type. This is intentional and
--     load-bearing: force-inlining must reach binders that merely /consume/ a
--     fusible constructor -- e.g. a join point holding such a value -- because
--     inlining the consumer is what lets case-of-case eliminate it. This was
--     added in commit c9871cb ("Inline joins that consume fusible constructors")
--     for the WordCount example from the streamly-examples repository; the
--     committed Core that motivates it is in @design/join-constr-app.hs@ (see
--     @design/README.md@ item 1), where the join point @$j_sm2u@ must be
--     inlined so case-of-case can eliminate @SeqParseL@/@SeqParseR@. Do NOT
--     tighten this to actual constructors.
--     Inspection instead restricts its 'dataConHit' to real data-constructor
--     'Id's ('isDataConId_maybe'): its job is to report /allocations/, and a
--     plain reference allocates nothing (a bare 'Var' at a boxed type points at
--     a box built elsewhere) -- reporting it was a false positive, fixed in
--     commit 3ed86ee ("Fix a false positive allocation reporting"). So the two
--     sides diverge on purpose, for opposite and individually-correct reasons.
constructingBinders
    :: UNIQ_FM -> CoreBind -> [Either ([CoreBind], TyCon) ([CoreBind], Id)]
constructingBinders anns bind = goLet [] bind
  where
    -- The first argument is current binder and its parent chain. We add a new
    -- element to this path when we enter a let statement.
    --
    go :: [CoreBind] -> CoreExpr
       -> [Either ([CoreBind], TyCon) ([CoreBind], Id)]

    -- Enter a new let binding inside the current expression and traverse the
    -- let expression as well.
    go parents (Let bndr expr1) = goLet parents bndr ++ go parents expr1

    -- Traverse the alternatives to discover new let bindings. The scrutinee
    -- ('_') is intentionally not traversed -- inspection does traverse it; see
    -- NOTE [Force-inlining vs inspection divergences] item 1.
    go parents (Case _ _ _ alts) =
        alts >>= (\(ALT_CONSTR(_,_,expr1)) -> go parents expr1)
    -- If the head of the application spine is a data constructor, record a hit
    -- for its type -- this recognizes a constructor applied to its fields
    -- (e.g. `Yield x y`), which checking a bare 'Var' node's own type cannot:
    -- the unapplied constructor 'Id' has a function type, not the constructed
    -- type, so the 'Var' check misses applied constructors. (The 'Var' check
    -- still fires for nullary constructors and, by design, for any reference to
    -- a fusible-typed value -- see item 5 above.)
    --
    -- XXX Inlining these cases can bloat the code, need to prove the benefit
    -- before enabling this. While disabled, applied constructors are not
    -- force-inline targets, whereas inspection reports them; see NOTE
    -- [Force-inlining vs inspection divergences] item 4.
    {-
    go parents e@(App _ _) =
        let (fun, args) = collectArgs e
            needInline = needInlineTyCon (head parents) anns
            hit = case fun of
                Var i
                    | Just dcon <- isDataConId_maybe i ->
                        case needInline (dataConTyCon dcon) of
                            InlineNeeded () -> [Right (parents, i)]
                            InlineBlockedByNoInline tycon ->
                                [Left (parents, tycon)]
                            InlineNotNeeded -> []
                _ -> []
        in hit ++ go parents fun ++ concatMap (go parents) args
    -}
    go parents (App expr1 expr2) = go parents expr1 ++ go parents expr2
    go parents (Lam _ expr1) = go parents expr1
    go parents (Cast expr1 _) = go parents expr1

    -- Fire when the Var's type is headed by a fusible constructor -- covering
    -- both nullary constructors and (deliberately) references to fusible-typed
    -- values, so consumers get inlined too. Broader than inspection on purpose;
    -- see NOTE [Force-inlining vs inspection divergences] item 5.
    go parents (Var i) =
        let needInline = needInlineTyCon (head parents) anns
        in case tyConAppTyConPicky_maybe (varType i) of
            Just tycon ->
                case needInline tycon of
                    InlineNeeded () -> [Right (parents, i)]
                    InlineBlockedByNoInline tc -> [Left (parents, tc)]
                    InlineNotNeeded -> []
            Nothing -> []

    go _ (Lit _) = []
    go _ (Tick _ _) = []
    go _ (Type _) = []
    go _ (Coercion _) = []

    goLet :: [CoreBind] -> CoreBind
          -> [Either ([CoreBind], TyCon) ([CoreBind], Id)]
    goLet parents bndr@(NonRec _ expr1) = go (bndr : parents) expr1
    goLet parents (Rec bs) =
        bs >>= (\(b, expr1) -> goLet parents $ NonRec b expr1)

-- | The 'ModifyFuse' annotation of a binding, with the names resolved.
data FuseChanges
    = AddTypes [Name]
    | IgnoreTypes [Name]
    | OnlyTypes [Name]

-- | Read the 'ModifyFuse' annotations of the module and resolve their names.
-- Throw an exception if an annotation, or a name in it, has no effect.
getFuseChanges :: ModGuts -> CoreM (FUSE_CHANGES_FM)
getFuseChanges guts =
    getAnnotationsByStableName "ModifyFuse" deserializeWithData guts
        >>= Map.traverseWithKey resolve

    where

    resolve bndr ann =
        case ann of
            AddFuse ns -> AddTypes <$> checked bndr "AddFuse" True ns
            IgnoreFuse ns -> IgnoreTypes <$> checked bndr "IgnoreFuse" True ns
            FuseOnly ns -> OnlyTypes <$> checked bndr "FuseOnly" False ns

    checked bndr annName nonEmpty names = do
        check bndr (not (nonEmpty && null names)) $
            "has an " ++ annName ++ " annotation without any types"
        let duplicates = DL.nub (names DL.\\ DL.nub names)
        check bndr (null duplicates) $
            "lists " ++ showNames duplicates ++ " more than once in its "
                ++ annName ++ " annotation"
        resolveTHNames names

    check bndr ok problem =
        if ok
        then return ()
        else
            liftIO $ throwGhcExceptionIO $ ProgramError $
                "fusion-plugin: the binding '" ++ bndr ++ "' " ++ problem
                    ++ "."

    showNames = DL.intercalate ", " . map show

-- | Apply the 'ModifyFuse' annotation of the given top level binder, if it has
-- one, to the module-wide 'Fuse' annotation map. The result is used only
-- while inlining inside this binding.
applyFuseChanges :: UNIQ_FM -> FUSE_CHANGES_FM -> CoreBndr -> UNIQ_FM
applyFuseChanges anns changes b =
    case Map.lookup (getOccString (getName b)) changes of
        Nothing -> anns
        Just (AddTypes ns) -> plusUFM anns (fuseMap ns)
        Just (IgnoreTypes ns) -> delListFromUFM anns ns
        Just (OnlyTypes ns) -> fuseMap ns

    where

    fuseMap ns = listToUFM (map (\n -> (n, [Fuse])) ns)

markInline :: Int -> ReportMode -> Bool -> ModGuts -> CoreM ModGuts
markInline pass reportMode transform guts = do
    putMsgS $ "fusion-plugin: Checking bindings to inline..."
    dflags <- getDynFlags
    anns <- FMAP_SND getAnnotations deserializeWithData guts
    fuseChanges <- getFuseChanges guts
    let pkgName = modulePackageName (mg_module guts)
        modName = moduleNameString (moduleName (mg_module guts))
        modBinds = flattenBinds (mg_binds guts)
    if anyUFM (any (== Fuse)) anns
        || any addsTypes (Map.elems fuseChanges)
    then do
        r <- bindsOnlyPass
                (mapM
                    (transformBind
                        dflags anns fuseChanges
                        pkgName modName modBinds))
                guts
        if dbgLevel > 0
        then dumpCore True 0 (text ("Fusion-plugin-" ++ show pass)) r
        else return r
    else return guts

    where

    addsTypes (AddTypes ns) = not (null ns)
    addsTypes (IgnoreTypes _) = False
    addsTypes (OnlyTypes ns) = not (null ns)

    -- transformBind :: DynFlags -> UniqFM Unique [Fuse] -> CoreBind -> CoreM CoreBind
    transformBind
            dflags anns0 fuseChanges
            pkgName modName modBinds bind@(NonRec b _) = do
        let anns = applyFuseChanges anns0 fuseChanges b
        let (blockedPat, patternMatches) =
                partitionEithers (letBndrsThatAreCases dflags anns bind)
        let uniqPat = DL.nub (map (getNonRecBinder. head . fst) patternMatches)

        let (blockedConstr, constrs) = partitionEithers (constructingBinders anns bind)
        let uniqConstr = DL.nub (map (getNonRecBinder. head . fst) constrs)

        -- Warn at most once per binder (regardless of how many separate
        -- sites inside it triggered the check) that a NOINLINE pragma is
        -- blocking a fusible match/construction from being force-inlined,
        -- naming every distinct fusible type found, and dump its Core (and
        -- the closure it reaches) so the blocked fusion can be diagnosed
        -- without a separate 'DumpCore' annotation.
        --
        -- A NOINLINE'd binder is never touched by 'setInlineOnBndrs', so the
        -- same block is reported identically on every one of the 3
        -- 'fusionMarkInline' passes 'install' runs per compile; restrict to
        -- pass 1 so it is reported (and the core dumped) only once per
        -- compile rather than 3 times.
        let blocked = blockedPat ++ blockedConstr
            blockedBinders = DL.nub $ map (getNonRecBinder . head . fst) blocked
        when (pass == 1) $ mapM_
            (\bb -> do
                let tycons = DL.nub
                        [ qualifiedTyConName tc
                        | (ps, tc) <- blocked, getNonRecBinder (head ps) == bb ]
                putMsgS $ "fusion-plugin: " ++ binderDisplayName bb
                        ++ ": NOINLINE pragma blocks fusion ("
                        ++ DL.intercalate ", " tycons ++ ")"
                dumpBindCore dflags pkgName modName modBinds bb)
            blockedBinders

        -- TBD: For ReportWarn level prepare a single consolidated list of
        -- paths with one entry for each binder and giving one example of what
        -- it scrutinizes and/or constructs, for example:
        --
        -- \$sconcat_s8wu/step5_s8M4: Scrutinizes ConcatOuter, Constructs Yield
        --
        case reportMode of
            ReportSilent -> return ()
            ReportWarn -> do
                let allBinds = map fst patternMatches ++ map fst constrs
                when (not $ null allBinds) $ do
                    putMsgS "INLINE required on:"
                    putMsgS $ DL.unlines $ DL.nub $ map (listPath dflags) allBinds
            _ -> do
                showInfo b dflags reportMode "SCRUTINIZE"
                    uniqPat patternMatches showDetailsCaseMatch
                showInfo b dflags reportMode "CONSTRUCT"
                    uniqConstr constrs showDetailsConstr

        let bind' = do
                let allBinders = uniqPat ++ uniqConstr
                if transform && (not $ null allBinders)
                then setInlineOnBndrs dflags allBinders bind
                else bind
        return bind'

    transformBind
            dflags anns fuseChanges
            pkgName modName modBinds (Rec bs) = do
        fmap Rec (mapM transformAsNonRec bs)

        where

        transformAsNonRec (b, expr) = do
            r <- transformBind
                    dflags anns fuseChanges
                    pkgName modName modBinds (NonRec b expr)
            case r of
                NonRec b1 expr1 -> return (b1, expr1)
                _ -> error "Bug: expecting NonRec binder"

-- | Core pass to mark functions scrutinizing constructors marked with Fuse
fusionMarkInline :: Int -> ReportMode -> Bool -> CoreToDo
fusionMarkInline pass opt transform =
    CoreDoPluginPass "Mark for inlining" (markInline pass opt transform)

-------------------------------------------------------------------------------
-- Simplification pass after marking inline
-------------------------------------------------------------------------------

#if MIN_VERSION_ghc(9,6,0)
fusionSimplify :: RuleBase -> HscEnv -> DynFlags -> CoreToDo
fusionSimplify hpt_rules hsc_env dflags =
    let mode = initSimplMode dflags InitialPhase "Fusion Plugin Inlining"
        extra_vars = interactiveInScope (hsc_IC hsc_env)
     in CoreDoSimplify
            (initSimplifyOpts
                dflags extra_vars (maxSimplIterations dflags) mode hpt_rules)
#else
fusionSimplify :: HscEnv -> DynFlags -> CoreToDo
fusionSimplify _hsc_env dflags =
    let mode =
            SimplMode
            { sm_phase = InitialPhase
            , sm_names = ["Fusion Plugin Inlining"]
            , sm_dflags = dflags
            , sm_rules = gopt Opt_EnableRewriteRules dflags
            , sm_eta_expand = gopt Opt_DoLambdaEtaExpansion dflags
            , sm_inline = True
            , sm_case_case = True
#if MIN_VERSION_ghc(9,2,0)
            , sm_uf_opts = unfoldingOpts dflags
            , sm_pre_inline = gopt Opt_SimplPreInlining dflags
            , sm_logger = hsc_logger _hsc_env
#endif
#if MIN_VERSION_ghc(9,2,2)
            , sm_cast_swizzle = True
#endif
#if MIN_VERSION_ghc(9,5,0)
            , sm_float_enable = floatEnable dflags
#endif
            }
    in CoreDoSimplify
#if MIN_VERSION_ghc(9,5,0)
        (CoreDoSimplifyOpts (maxSimplIterations dflags) mode)
#else
        (maxSimplIterations dflags) mode
#endif
#endif

#endif
