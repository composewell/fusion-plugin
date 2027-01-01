# fusion-plugin

[![Hackage](https://img.shields.io/hackage/v/fusion-plugin.svg?style=flat)](https://hackage.haskell.org/package/fusion-plugin)
![](https://github.com/composewell/fusion-plugin/workflows/Haskell%20CI/badge.svg)


## Motivation

The goal of stream fusion is to eliminate constructors of
internal state used in a stream. For example, in case of
[streamly](https://github.com/composewell/streamly) streams, the
constructors of `Step` type, `Yield`, `Skip` and `Stop` would get
eliminated by fusion.  Similarly, constructors of any other intermediate
state types get eliminated when stream fusion works correctly. See the papers
in the reference section for more details on stream fusion.

Stream fusion depends on the GHC case-of-case transformations
eliminating intermediate constructors.  Case-of-case transformation in
turn depends on inlining. During core-to-core transformations GHC may
create several internal bindings (e.g. join points) which may not get
inlined because their size is too big. Even though we know that after
fusion the resulting code would be smaller and more efficient. The
programmer cannot force inlining of these bindings as there is no way
for the programmer to address these bindings at the source level because
they are internal, generated during core-to-core transformations. As a result
stream fusion fails unpredictably depending on whether GHC was able to inline
the internal bindings or not.

[See GHC ticket #17075](https://gitlab.haskell.org/ghc/ghc/issues/17075) for
more details.

## Solution

This plugin provides the programmer with a way to annotate certain
types using a `Fuse` pragma from the
[fusion-plugin-types](https://hackage.haskell.org/package/fusion-plugin-types)
package. The programmer would annotate the types that are to be
eliminated by fusion. During the simplifier phase the plugin goes
through the relevant bindings and if one of these types are found
inside a binding then that binding is marked to be inlined
irrespective of the size.

This plugin was primarily motivated by
[streamly](https://github.com/composewell/streamly) but it can be used in
general.

## Using the plugin

There are two different stages where the plugin functionality is used, (1) when
writing code for fusion we annotate data types or bindings using annotations
imported from the `fusion-plugin-types` packages, (2) when compiling the code
we use the `fusion-plugin` package as a compiler plugin to make those
annotations work towards fusing the code better.

## Annotations to Enable Fusion

See the `fusion-plugin-types` package for detailed reference on available
annotations.

### Enabling Fusion of a Data Type

Library authors annotate the data types used in the intermediate states of
stream pipelines using the `Fuse` annotation. All the functions where these
data types appear are liable to be force inlined by the plugin to make the
types fuse.

### Changing Fusion within a Function

`Fuse` marks a type as fusible everywhere it is used. Sometimes a type should
drive fusion only inside one particular function, or a type that is annotated
with `Fuse` must not force inlining inside one particular function. For that,
annotate the *binding* (not the type) with a `ModifyFuse` annotation from
`Fusion.Plugin.Types`. It applies only while inlining inside that binding, and
it has three alternatives:

* `AddFuse [''T]`: `T` behaves as if it were annotated with `Fuse`.
* `IgnoreFuse [''T]`: `T` behaves as if it were not annotated with `Fuse`.
* `FuseOnly [''T]`: `T` is the only type that drives fusion. `FuseOnly []`
  disables the forced inlining altogether.

```haskell
{-# LANGUAGE TemplateHaskellQuotes #-}

import Fusion.Plugin.Types (ModifyFuse(..))

{-# ANN function1 (AddFuse [''Local]) #-}
{-# ANN function2 (IgnoreFuse [''Step]) #-}
{-# ANN function3 (FuseOnly [''Local]) #-}
{-# ANN function4 (FuseOnly []) #-}
```

`AddFuse` and `IgnoreFuse` start from the `Fuse` types of the module, like a
`Forbid...` list of the inspection annotations. However, `FuseOnly` starts
from no types, like a `Permit...` list. A binding can have only one
`ModifyFuse` annotation. A type listed more than once, or an empty `AddFuse`
or `IgnoreFuse` list, is a compile error.

Type references are TH `Name`s (`''Step`), so a typo or a stale reference to a
renamed type is a compile error rather than a silently-ignored annotation.
Using `''Foo` requires `{-# LANGUAGE TemplateHaskellQuotes #-}` (or the heavier
`TemplateHaskell`) in the annotated module.

## Annotations to Verify Fusion

### Inspecting Boxed Types within a Function

To verify elimination of certain types within a function annotate
the function with `InspectConstructions` (types constructed/allocated)
and/or `InspectPatternMatches` (types scrutinized in a `case`). If
a violation is found the plugin will complain providing details of the
violation. When the `werror` plugin option is used it will fail the
compilation on violation.

A binding with any inspection annotation is checked for three kinds of
occurrences: the pattern matches, the constructions and the type class
dictionaries (see below). A kind without an annotation on the binding has
an empty `Permit...` list, so that all of its occurrences are reported. To
check a binding that does not permit anything, annotate it with
`CheckFusion`:
```haskell
{-# ANN function CheckFusion #-}
```
To leave a kind unchecked, give it an empty `Forbid...` list, for example
`ForbidTypeClasses []`. Most examples below use the construction variant;
each has an analogous `...PatternMatches` counterpart.

```haskell
{-# LANGUAGE TemplateHaskellQuotes #-}

import Fusion.Plugin.Types
    (CheckFusion(..), InspectConstructions(..), InspectPatternMatches(..))
```

The whole system reduces to six simple rules:

* A binding with any inspection annotation is checked for all three kinds,
  and a kind without an annotation has an empty `Permit...` list.
* A type explicitly listed in a `Forbid...` annotation is **always reported**
  (forbidden), except at the calls that a `PermitCalls` annotation permits.
* A type explicitly listed in a `Permit...` annotation is **always allowed**
  (permitted), never reported.
* The `inspect-fused` plugin option **adds all `Fuse` annotated types to the
  forbidden set**.
* By default unboxed types are implicitly in the permitted list. The
  `inspect-unboxed` plugin option means **unboxed types are no longer
  implicitly permitted**.
* A `Permit...` annotation **does not report the occurrences that cost
  nothing at run time**, except the occurrences of `Fuse` annotated types.
  See below.

### Forbidding Only Selected Types

Disallow only the specified types and allow the rest, irrespective of the
`Fuse` annotation. A `Forbid...` list applies to one kind, and the other
kinds of the binding are still checked with empty `Permit...` lists. To
forbid only some types in all kinds, give each kind a `Forbid...` list:
```haskell
{-# ANN function (ForbidConstructions [''Step]) #-}
{-# ANN function (ForbidPatternMatches [''Step]) #-}
{-# ANN function (ForbidTypeClasses []) #-}
function2 :: ...
```

Additionally pass the `inspect-fused` plugin option to forbid all `Fuse`
annotated types too, using them as a baseline; the types named in the
annotation are then forbidden on top of them. With this option
`ForbidConstructions []` forbids exactly the `Fuse` annotated types.
```
ghc-options: -fplugin-opt=Fusion.Plugin:inspect-fused
```

Report the listed types only where they are constructed, and nothing else:
```haskell
{-# ANN function (ForbidConstructions [''Step]) #-}
{-# ANN function (ForbidPatternMatches []) #-}
{-# ANN function (ForbidTypeClasses []) #-}
```

### Permitting Only Selected Types

Allow only the specified types and disallow all others. A kind without
an annotation is checked in the same way with an empty list.
```haskell
{-# ANN function (PermitConstructions [''Int, ''IO]) #-}
{-# ANN function (PermitPatternMatches [''Int, ''IO]) #-}
function3 :: ...
```

To report every type that is constructed or pattern matched within a
function, and every type class:
```haskell
{-# ANN function CheckFusion #-}
function4 :: ...
```

Report every constructed type except the listed ones:
```haskell
{-# ANN function (PermitConstructions [''Int, ''IO]) #-}
```

Report every pattern-matched type except the listed ones:
```haskell
{-# ANN function (PermitPatternMatches [''Int, ''IO]) #-}
```

If any of the types in the permitted list is not actually found in the
binding, a warning is emitted so that stale entries can be removed from
the list.

### Permitting the Call Boundaries of a Function

A call to a function that is not inlined boxes its arguments, and the
caller matches on its boxed result. These types remain even when
everything else fuses. To allow them, list the function, a value name with
a single quote, in a `PermitCalls` annotation:
```haskell
{-# ANN function (PermitConstructions [''FlattenState]) #-}
{-# ANN function (PermitCalls ['hGetBuf]) #-}
```

A function in the list allows the constructions passed to the function,
directly or as fields of a constructor, and the matches on its result,
including the fields of the result. The annotation applies to the pattern
matches and the constructions, whatever lists the binding has, but not to
the type class dictionaries passed to the function. The body of a listed
function of the current module is not inspected as a part of the binding,
because the function is not inlined. A worker or a specialization of the
function, such as `$whGetBuf`, counts as the function. GHC defines many IO
functions as a cast of a generated function, for example `hGetBufSome` as a
cast of `hGetBufSome1`, and the callers call the generated function. Naming
`'hGetBufSome` also allows the calls to `hGetBufSome1`, and the report
shows the generated name. In the same way, a function of another module
whose definition only calls another function and returns its result stands
for that function too. For example, `hPutBuf` is a cast of `hPutBuf1`,
which only calls `hPutBuf2`, so naming `'hPutBuf` also allows the calls to
`hPutBuf2`. The other code of the binding is inspected as before. So
`''FlattenState` is a type that does not fuse, and `'hGetBuf` is a call
that is not inlined.

A `Fuse` annotated type at a permitted call is still reported, because a
match on the `Step` that a step function returns is the usual way that
fusion fails. Also, the caller determines the types at the calls to a
polymorphic function such as `lazy`. If fusion fails before such a call, a
`Step` can be passed to it, and an entry that was added for another type
would hide this. To allow a `Fuse` type, list it in a `Permit...` list.

The report lists the occurrences at the calls to each function that
`PermitCalls` can name separately, so that you can see which call causes
them:
```
fusion-plugin: f: found forbidden constructions [M.T]; at the calls to N.g: [GHC.Types.Int]
```
If there is no occurrence at a call to a permitted function, in pattern
matches or in constructions, the function is reported as a redundant entry.
With a `Forbid...` list, only the occurrences of its types count.

### Names and Annotations that are Errors

A name that the inspection would never match is a compile error, because
otherwise a list would not forbid or permit what it appears to. The
following names are errors:

* a data constructor, such as `'I#`, in any list. List the type, such as
  `''Int`, instead;
* a function in a `Forbid...` or `Permit...` list. List it in a
  `PermitCalls` annotation instead;
* a data constructor or a type in a `PermitCalls` annotation;
* a type synonym or a type family, such as `''String`. The report names
  the type that it stands for, for example a `case` on a `String` value is
  reported as a match on `[]`. List that type, such as `''[]`;
* a newtype in a `...Constructions` list, because constructing a newtype
  is a cast in Core. A `...PatternMatches` list can name a newtype such as
  `''IO`, because a `case` that only evaluates an IO action matches it;
* an unboxed type, such as `''Int#`, without the `inspect-unboxed` option
  (see below);
* a type that is not a class in a type class list.

A data family, on the other hand, matches the constructors of all of its
instances.

An inspection annotation on the module or on a type is also an error,
because the plugin inspects only top-level bindings. So is a `PermitCalls`
annotation without any function.

### Including Unboxed Types in the Inspection

By default unboxed types (e.g. `Int#`, unboxed tuples and sums) are
implicitly considered in the `Permit...` list.

When `inspect-unboxed` plugin option is used, unboxed types are no longer
implicitly permitted, you will have to mention them explicitly in the permitted
list to allow them, forbidden list is not affected by this option.

```
ghc-options: -fplugin-opt=Fusion.Plugin:inspect-unboxed
```

### Occurrences that Cost Nothing at Run Time

A `Permit...` annotation does not report the following occurrences, so they
need no entries in the permitted list:

* Everything in cold code. Cold code runs at most once before the
  computation ends, for example a call to `error` or `throwIO`, together
  with the call stack and the message that it builds. However, a throw
  inside a lambda, inside an argument of a call, or inside a let binding
  that is not a join point is not cold, because a `catch` may return from
  it. The plugin cannot see whether the function that receives such code
  catches the exception. However, an action passed to a join point that
  only calls it, such as the loop of a fold over a handle, is part of the
  binding, so its throw is cold. A loop without an exit is not cold either.
* A construction of a constructor without fields, such as `True`, `()` or
  `Nothing`. It does not allocate. A pattern match on such a type is still
  reported.
* A construction in a static closure. This is a top-level binding whose
  right-hand side is a constructor applied to variables, literals or other
  such applications, such as `lvl = Right ()`, which GHC floats out of a
  function. GHC allocates it once for the program, so a reference to it
  does not allocate. A top-level thunk is not a static closure, so its
  constructions are still reported.

  As a side effect, a call stack is not reported even on a hot path,
  because GHC builds its `SrcLoc` and `CallStack` values as static
  closures. However, the cost of a call stack is the call of a
  `HasCallStack` function that is not inlined, and it is still visible.
  `PermitTypeClasses` reports the `IP` class, and with GHC 9.14 the
  construction of the `IP` dictionary at the call is also reported.
* `UnsafeEquality`, which `unsafeCoerce` matches on. GHC removes these
  matches when it generates code.

A `Fuse` annotated type is reported even in these cases, and a
`Forbid...` annotation reports its types everywhere.

Because of these rules, an entry can be redundant although its type occurs
in the Core. With `verbose=2` and above, the plugin says why each redundant
entry is redundant. Either the type does not occur in the Core, or it occurs
only where the plugin does not report it. These are the occurrences that cost
nothing at run time, and the matches on the arguments and the constructions
of the result of the binding itself, which are reported only with
`inspect-boundaries`. In the second case, the plugin lists these occurrences
with the reason that each is not reported:
```
fusion-plugin: f: GHC.Internal.Maybe.Maybe occurs only where it is not reported:
    nullary construction: lvl_s3gX: Nothing :: GHC.Internal.Maybe.Maybe
    in cold code: $wlvl_s3iC: Just :: GHC.Internal.Maybe.Maybe
    at the boundary of the binding: $wf_s3lj: Just :: GHC.Internal.Maybe.Maybe
```
For a redundant type class, the plugin says whether it occurs in cold code.

### Finding the code that needs an entry

With `verbose=2` and above, the plugin also lists the occurrences that each
entry of a Permit list permits. For an entry of `PermitCalls`, these are
the occurrences at the calls to the function:
```
fusion-plugin: f: the PermitConstructions entry GHC.Internal.Maybe.Maybe permits:
    $wf_s3df: Just :: GHC.Internal.Maybe.Maybe
```
The path of binder names shows where the occurrence is in the Core of the
binding. However, it does not show which inlined function produced the
occurrence. To see
that, compile the module with `-g1`, and also the libraries whose code is
inlined into it, for example with `ghc-options: -g1` for these packages in
`cabal.project`. GHC then keeps source notes in the Core, also in the code
that it inlines from another module, and the plugin prints their spans after
each occurrence, innermost first:
```
    $wf_s3df: Just :: GHC.Internal.Maybe.Maybe at src/Lib.hs:11:1-30, src/F.hs:14:1-24
```
For a type class, the plugin prints the spans of the places where its
dictionary occurs. The source notes need GHC 9.10 or later.

GHC moves and merges the source notes, so the innermost span is not always
the code that produced the occurrence, and a span can cover a whole
definition.
Use `-g1` only to find the code. The annotations follow the Core of the
build without it.

### Inspecting type class dictionaries

To check the presence or absence of type classes in the Core of a binding,
annotate it with `InspectTypeClasses`. A binding with another inspection
annotation is checked with an empty `PermitTypeClasses` list. A type class
appears in Core as a dictionary argument; a class that survives to Core
usually means a dictionary that failed to specialize away.

```haskell
{-# LANGUAGE TemplateHaskellQuotes #-}

import Fusion.Plugin.Types (InspectTypeClasses(..))
```

'Num' should not appear in the core.
```haskell
{-# ANN function1 (ForbidTypeClasses [''Num]) #-}
function1 :: ...
```

'Ord' and 'Eq' can appear but no other type class can be present.
```haskell
{-# ANN function2 (PermitTypeClasses [''Ord, ''Eq]) #-}
function2 :: ...
```
If any of the permitted type classes is not actually found in the binding, a
warning is emitted so that stale entries can be removed from the list. With
`PermitTypeClasses`, the classes in cold code are not reported, see
[Occurrences that Cost Nothing at Run
Time](#occurrences-that-cost-nothing-at-run-time).

### Inspecting Core Size of a Function

Sometimes the Core blows up due to aggressive inlining and SpecConstr
optimizations. To guard against or detect such issues we can use the
`MaxCoreSize` as a core size ratchet for a function.

```haskell
import Fusion.Plugin.Types (MaxCoreSize(..))

{-# ANN function (MaxCoreSize 1000) #-}
function :: ...
```

This prints a line such as:
```
fusion-plugin: function: core size (1361 terms) exceeds the specified size (1000 terms).
```

### Generating Core of a Function

Use `DumpCore` annotation to write the final simplified core of a function to a
file in the compiler's dump directory (as set by `-dumpdir`), or under
`fusion-plugin-output/<package-name>` when no dump directory is set:
```haskell
{-# ANN function DumpCore #-}
function :: ...
```

To understand how the core of a function evolves through the optimizer, use the
`DumpCorePasses` annotation. It is the per-binding counterpart of the
`dump-core` option (see [Examining Optimization Passes](#examining-optimization-passes)).
Instead of dumping the whole module after each pass it dumps only the annotated
binding, writing one file per pass named
`<module>.<binding>.<NN-pass>.dump-simpl`:
```haskell
{-# ANN function DumpCorePasses #-}
function :: ...
```

## Compiling Code with the Plugin

To make the fusion annotations do the actual work you need to compile
your code with the fusion-plugin added to GHC during compilation. To do
that add this package to the `build-depends` in the cabal file of the
package to be compiled and use the following ghc options:
`ghc-options: -O2 -fplugin=Fusion.Plugin`

## What the Plugin Reports

The plugin prints these messages. Only the first two can fail the build:

* A violation of an inspection annotation, see [Annotations to Verify
  Fusion](#annotations-to-verify-fusion). The build fails only with the
  `werror` option, after all the violations of the module are reported.
* An inspection annotation on a binding that is not in the final Core, for
  example because GHC inlined it everywhere. This always fails the build. A
  `NOINLINE` pragma keeps the binding.
* A redundant entry of a `Permit...` list. This does not fail the build,
  even with `werror`.
* A note that a binding whose constructions are checked uses a variable
  of a `Fuse` type. The binding does not construct the value, so
  this is not a violation.
* A `NOINLINE` pragma that prevents the plugin from inlining a binding that
  constructs or matches a `Fuse` type. The plugin also dumps the Core of the
  binding.
* A note that a top-level binding of the module, or an imported function that
  it uses, consumes or returns a `Fuse` type but has no `INLINE` or
  `INLINABLE` pragma. A type that contains a `Fuse` type is also reported.
  Recursive bindings and bindings marked `NOINLINE` or `OPAQUE` are not
  reported, but imported functions are reported in both cases. For an
  imported function, the note says whether GHC can still inline it. A
  `ModifyFuse` annotation changes the types that are reported for the
  binding. The notes are not printed with the `ignore-fuse` option.
* With `verbose=1`, the bindings that still construct or match a `Fuse` type.
  The matches on the arguments of a function and the constructions of its
  result are listed only with the `inspect-boundaries` option.

## Plugin options

### Finding fusion violations

`-fplugin-opt=Fusion.Plugin:verbose=1`: report unfused functions. Verbosity
levels `2`, `3`, `4` can be used for more verbose output.

`-fplugin-opt=Fusion.Plugin:werror`: treat annotation-check violations as
errors instead of warnings. This option is useful in CI builds to fail on
violation.

### Detecting code bloat

To record the core size of every binding that carries a violation-causing
annotation (`InspectPatternMatches`, `InspectConstructions`, `InspectTypeClasses`
or `MaxCoreSize`) to a file, pass the `dump-core-sizes` option:
```
ghc-options: -fplugin-opt=Fusion.Plugin:dump-core-sizes
```
Each module then writes a `<module-name>.core-sizes.csv` file in the
compiler's dump directory (as set by `-dumpdir`), or in
`fusion-plugin-output/<package-name>` when no dump directory is set. The file
starts with a `name,core-size` header row followed by one row per annotated
binding.

This option is useful to collect the core sizes before and after a change and
automatically report the changes in a CI.

By default the CSV is truncated on each compilation. Pass `csv-append` to keep
the existing file and append each run's header and rows instead, accumulating
successive builds in one file:
```
ghc-options: -fplugin-opt=Fusion.Plugin:dump-core-sizes -fplugin-opt=Fusion.Plugin:csv-append
```

### Examining Optimization Passes

Note: dump-core does not work for GHC-9.0.x.

`-fplugin-opt=Fusion.Plugin:dump-core`: dump core after each
core-to-core transformation. Output from each transformation is printed
in a different file. This is useful to examine where an optimization failed or
occurred.

The files are written under the compiler's dump directory
as set by `-dumpdir`, or `fusion-plugin-output/<package-name>`
otherwise.  Each pass adds a `<NN-pass-name>.dump-simpl` suffix, e.g.
`Stream.Type.Basic.07-After-simplifier.dump-simpl`.

### Examining Before and After Core

`dump-core-if-annotated` option dumps the core of every binding
that carries a violation-causing annotation (`InspectPatternMatches`,
`InspectConstructions`, `InspectTypeClasses` or `MaxCoreSize`), without adding a
`DumpCore` annotation to each one:
```
ghc-options: -fplugin-opt=Fusion.Plugin:dump-core-if-annotated
```

Use `dump-core-if-violated` to dump the core of those annotated
bindings for which a check actually reported a violation:
```
ghc-options: -fplugin-opt=Fusion.Plugin:dump-core-if-violated
```

This option is useful to examine the core to find the reported
violations. `dump-core-if-annotated` can be used in a baseline CI build
to dump cores of all annotated bindings, and the `dump-core-if-violated`
can be used to dump cores of violations in a changed build which can be
diffed against the baseline cores.

## See also

If you are a library author looking to annotate the types, you need to
use the
[fusion-plugin-types](https://hackage.haskell.org/package/fusion-plugin-types)
package.

## Contributing

All contributions are welcome!  The code is available under Apache-2.0
license [on github](https://github.com/composewell/fusion-plugin).  In
case you have any questions or suggestions please contact [the
maintainers](mailto:streamly@composewell.com).

We would be happy to see this work getting integrated with GHC as a fix for
[GHC ticket #17075](https://gitlab.haskell.org/ghc/ghc/issues/17075), any help
with that would be appreciated.

## References

* [Stream Fusion: Practical shortcut fusion for coinductive sequence types](https://ora.ox.ac.uk/objects/uuid:b4971f57-2b94-4fdf-a5c0-98d6935a44da)
* [Stream Fusion From Lists to Streams to Nothing at All](https://www.researchgate.net/publication/221241130_Stream_Fusion_From_Lists_to_Streams_to_Nothing_at_All)
