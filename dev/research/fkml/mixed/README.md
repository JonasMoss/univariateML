# Mixed FKML handoff

[Issue #114](https://github.com/JonasMoss/univariateML/issues/114) · [Atlas](../atlas.html) · [Theorems by fit](../README.md#lean-coverage-of-estimator-limits) · [Derivations](../asymptotics.md)

**10 of 15 pointwise global MLE laws** hold in either orientation when
$-1\le r<1/2<t<1$. These are all four one-parameter fits and all six
pairs, with the other coordinates held at truth. The local optimization
results cover all 15. A numerical fit still needs its own certificate.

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

## What remains under #114

The four triples and full fit still need unconditional global proofs.
The [proposed comparison](next-comparison.md) uses one endpoint and a
vector of central coordinates. Prove the uniform tail bound, integrate
the central Hessian, then check support and compare the global fit with
the projected trial. Keep the slow constraint when $r=-1$ and $r$ is free.

## Reproduce the checks

Use the [Lean setup guide](../../../lean/README.md) first. From the
repository root, pass any Lake options after the script arguments.

```sh
bash dev/research/fkml/mixed/audit.sh
bash dev/research/fkml/mixed/audit.sh --all-fkml
python3 dev/research/fkml/atlas_check.py
node dev/research/fkml/mixed/check-comparison.js
```

The first two commands build 134 mixed or 332 total FKML imports and
audit the same 137 declarations. The last two give numerical checks of
the atlas spreads and proposed chart. They require Python 3.10+, mpmath
and Node.
