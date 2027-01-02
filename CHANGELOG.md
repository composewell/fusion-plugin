## Unreleased

* Add the `ModifyFuse` annotation to change the fusible types within a
  specific binding: add types to the `Fuse` types of the module (`AddFuse`),
  remove types from them (`IgnoreFuse`), or list all the fusible types
  (`FuseOnly`).
* Add the following type inspection annotations:
  * `InspectPatternMatches`: Forbid or permit pattern-matching (scrutinizing)
    of given types within a binding.
  * `InspectAllocations`: Forbid or permit allocation (construction) of given
    types within a binding.
  * `InspectTypeClasses`: Forbid or permit existence of given type
    classe dictionaries within a binding.
  * `PermitCalls`: permit the pattern matches and the constructions at the
    calls to functions that are not inlined.
  * `CheckFusion`: check a binding without permitting anything.

  A binding with any of these annotations is checked for the pattern
  matches, the constructions and the type classes. A kind without an
  annotation reports all its occurrences.
* Add the following core inspection annotations:
  * `MaxCoreSize`: report the size of the optimized Core of a binding.
  * `DumpCore`: write the core of a specific binding to a file.
  * `DumpCorePasses`: write the core of a specific binding to a file
    after every Core-to-core pass (the per-binding counterpart of the
    `dump-core` CLI option).
* Added the following CLI options:
  * `dump-core-sizes`: the core size of every binding carrying a
    violation-causing annotation (`InspectPatternMatches`,
    `InspectAllocations`, `InspectTypeClasses` or `MaxCoreSize`) is appended to
    a file.
  * `dump-core-if-annotated`: write the final core of every
    binding carrying a violation-causing annotation (`InspectPatternMatches`,
    `InspectAllocations`, `InspectTypeClasses` or `MaxCoreSize`),
  * `dump-core-if-violated`: if a violation occurs write the core of the
    binding to a file.
  * `csv-append`: append to the `core-sizes.csv` files (a header row plus
    the run's rows) instead of truncating them on each compilation.
  * `ignore-fuse`: ignore the `Fuse` and `ModifyFuse` annotations, so that
    the plugin does not force inlining, but still reports the violations.

Bug fixes:
* Fix the `dump-core` CLI option which stopped working on GHC-9.6 and
  above due to upstream API changes (`PrintUnqualified` renamed to
  `NamePprCtx`, `mkPrintUnqualified` renamed to `mkNamePprCtx`).

Behavior changes:
* The `dump-core` CLI option now names its output files by module name
  (`<dump-dir>/<module-name>.<NN-pass>.dump-simpl`).

## 0.2.8

* Support ghc-9.14, adapt to HPT rule creation API change
* ghc-9.10 and ghc-9.12 were supported via hackage revisions

## 0.2.7

* Support ghc-9.6 and ghc-9.8

## 0.2.6

* Force inline on joins that consume fusible constructors

## 0.2.5

* Support ghc-9.4.2

## 0.2.4

* Suport ghc-9.2.2
* `dump-core` CLI flag support for ghc-9.2.x

## 0.2.3

* Enhancement: Support ghc-9.0.1
* Note: `dump-core` command line flag does not work for ghc-9.0.1

## 0.2.2

### Enhancements

- Plugin now forces inline on binders that return a type annotated with Fuse.
- `Fusion.Plugin` now accepts new command line arguments to control the
  verbosity of the plugin's reporting phase. Refer to `README.md` for usage.

## 0.2.1

### Enhancements

- `Fusion.Plugin` now accepts a command line argument `dump-core` to
  dump the core from each core-to-core pass in a separate file.

## 0.2.0

### Breaking Change
- Fusion.Plugin.Types is no longer exported from this package. If you
  want to annotate the types in your library, use the package
  fusion-plugin-types.

## 0.1.1

### Bug Fixes

- Now compiles successfully on old GHC versions till 7.10.3.

## 0.1.0

* Initial release
