# Two indel histories on a quartet

The synthetic tips A and C carry ACGCGT. B and D carry ACGT. In `long.fa`, both
ancestors carry four residues and A and C each acquire a two-residue insertion.
In `short.fa`, both ancestors carry six residues and B and D each lose two residues
at different positions. The repeated CG permits both histories. The example isolates
a change in homology seen in the Mx analysis using a six-base DNA sequence.

From this directory on the experimental-A5-progressive branch, start in the insertion history
and run with A5-pair-and-merge disabled or enabled on every eligible visit:

```sh
bali-phy -s 22081 --set A5_pair_and_merge_fraction=0 run quartet.hs long.fa off.fastas 2000
bali-phy -s 22085 --set A5_pair_and_merge_fraction=1 run quartet.hs long.fa on.fastas 2000
```

At zero, the central-edge visit uses the usual star or branch update. At one, it attempts
the A5-pair-and-merge move on every central-edge visit. Both schedules follow that choice with an A5
redraw, including when the A5-pair-and-merge proposal is rejected.

Use `short.fa` to start from the deletion history. The model fixes all five branch
lengths at 0.08, uses JC69, and fixes the RS07 rate at 0.04, mean indel length at two,
and invariant fraction at zero. Each output includes the initial alignment and one
alignment per iteration. To count passages between the two specified histories,
compare their five branch alignments and count each arrival from the opposite history,
allowing intervening visits to other alignments.
