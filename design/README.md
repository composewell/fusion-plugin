This directory contains examples of some optimization cases that the plugin
tries to handle:

1) In join-constr-app.hs $j_sm2u must be inlined to eliminate SeqParseL and
   SeqParseR by case-of-case transformation.

The drainN-example.hs shows a case where force INLINE has no use but it
can bloat the code. In this case the Fold/Scanl Step constructors and
Tuple'Fused constructor are eliminated by SpecConstr, but we have no way
to know that is the case and we should not force inline this.
