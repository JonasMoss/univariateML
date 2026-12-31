# Mixed FKML estimator laws

[Issue #114](https://github.com/JonasMoss/univariateML/issues/114) · [Atlas](../atlas.html) · [Theorems by fit](../README.md#lean-coverage-of-estimator-limits) · [Derivations](../asymptotics.md)

**All 15 pointwise global MLE laws** hold in either orientation when
$-1\le r<1/2<t<1$. Held coordinates are fixed at truth. The proofs cover
any measurable sequence of almost surely eventual global maximizers. A numerical fit still needs its own certificate.

## Where to start

[FKMLPivotLimit](../../../lean/Asymptotics/Families/FKMLPivotLimit.lean)
finishes the two pairs with the fast shape and either location or scale.
The endpoint moves at rate $n^{-t}$. Freeing either nuisance parameter
lets the shape move at rate $n^{-1/2}$ while preserving the endpoint to
first order. The limiting Poisson root and Gaussian are independent.

Follow `pivot_limit` back through the reference fit, the summed bound
and the global comparison. `exists_pivot_limit` gives a measurable,
strongly consistent selection. `pivot_joint_limit` adds the nuisance
coordinate. The flag `k` selects location when false and scale when true.

## Four triples and the full fit

[FKMLMultiReport](../../../lean/Asymptotics/Families/FKMLMultiReport.lean)
uses one theorem for both orientations and the five choices of
`MultiMask`. The [vector comparison](next-comparison.md) projects the
central Gaussian score onto the cone of admissible directions. The
slow shape constraint remains active at $r=-1$ when that shape is free.

| Theorem | Result |
|---|---|
| `mixed_global_limit` | Joint fractional endpoint and central limit |
| `exists_mixed_global_limit` | Strongly consistent measurable maximizer from sample size three with the joint law |
| `mixed_physical_limit` | Endpoint and all four physical coefficient errors on the same probability space |

## Reproduce the checks

Use the [Lean setup guide](../../../lean/README.md) first. From the
repository root, pass any Lake options after the script arguments.

```sh
bash dev/research/fkml/mixed/audit.sh
bash dev/research/fkml/mixed/audit.sh --all-fkml
python3 dev/research/fkml/atlas_check.py
node dev/research/fkml/mixed/check-comparison.js
```

The first two commands build the mixed or all FKML imports and
audit the same 141 declarations. The last two give numerical checks of
the atlas spreads and endpoint chart. They require Python 3.10+, mpmath
and Node.
