This directory contains examples of some optimization cases that the plugin
tries to handle:

1) In join-constr-app.hs $j_sm2u must be inlined to eliminate SeqParseL and
   SeqParseR by case-of-case transformation.

2) In late-join-point.hs, the join points that hold the code of the consumer
   loop must be inlined before SpecConstr to eliminate GroupingInitWith. The
   `fuse-late` option does this, see below.

## Join points created after the plugin runs

In late-join-point.hs, the step function of `groupsWhile` has a local loop
`go` that folds the elements of a group. It returns
`Yield r (GroupingInitWith s x)` at the end of the group, where `x` is the
first element of the next group.

The plugin runs after simplifier phase 0. At that point `go` is an ordinary
recursive function. A later simplifier run turns `go` into a recursive join
point, and the exits of `go` become these join points (simplified):

```haskell
join { $j eta step =
         case step of { Yield r s -> jump consumer ... s eta; ... } }
join { exit eta acc x x1 =
         jump $j eta (Yield acc (GroupingInitWith (EnumToYield (I# x1)) x)) }
```

SpecConstr sees the constructor `GroupingInitWith` only in a jump to `$j`,
not in a jump to the consumer loop. So it does not specialize the consumer
loop for that constructor, and the state is allocated for each group.

A pass of the plugin just before SpecConstr eliminates this allocation, but
only if it does all of the following:

* It supplies the unfolding of the join points. GHC does not give an
  unfolding to a join point that is called from inside a recursive join
  point, see the note "Do not inline exit join points" in
  `GHC.Core.Opt.Exitify`. Without an unfolding, the `INLINE` pragma that the
  plugin sets has no effect. A version of the pass without this step did not
  change the allocation.
* It also inlines the join points that apply a constructor of a `Fuse` type,
  `exit` in this example. `exit` takes the element `x` as an argument, so
  SpecConstr does not see that `x` is a boxed `Int`, and the box is
  allocated for each group. A version of the pass that inlined only `$j`
  reduced the allocation from 56 MB to 16 MB.
* It marks only join points. A version without this restriction also inlined
  a top-level function with a `NOINLINE` pragma.

The following table shows the results of late-join-point.hs with GHC 9.10.3.
The allocation is for 1M groups of one element, and the time is for 50M
groups.

| | Allocation | Time |
|---|---|---|
| without `fuse-late` | 56 MB | 0.22 s |
| with `fuse-late` | 0.06 MB | 0.04 s |

The same pass after SpecConstr, instead of before it, does not help. It
increased the allocation of this example to about three times.

The pass does not help when `go` does not become a join point. GHC cannot
make `go` a join point if a `case` takes its result apart in several places.
This happens in the `wordsBy` function of streamly, whose equation first
takes one element from the input stream and then calls `go`. If the equation
only calls `go`, as the `GroupingDoWith` equation of `groupsWhile` does,
`go` becomes a join point and the pass eliminates the allocation.

The option was tested with this example, with copies of `wordsBy` and
`splitSepBySeq_` from streamly, and with folds over nested streams. It did
not change the Core of the folds over nested streams. It was not tested with
the complete streamly library and its benchmarks.
