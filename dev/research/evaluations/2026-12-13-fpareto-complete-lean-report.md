# Feller–Pareto existence with a held threshold in Lean

2026-12-13 · [Written argument](2026-12-13-fpareto-stationary-ends-math-report.md)
· [Chart and counting lemmas](2026-12-13-fpareto-charts-lean-report.md)
· [Reproduction instructions](../../lean/Vendor/stirling/README.md#reproduce-in-the-cloud)

## Result

[The final theorem](../../lean/Vendor/stirling/FellerParetoComplete.lean)
is `UnivariateML.FellerParetoComponents.finite_component_criterion`.
It takes a nonempty sample $x$ with all $x_i$ strictly above the held
threshold $\mu$. The other four parameters are free.

- A constant sample has unbounded likelihood.
- On a nonconstant sample the stationary set has finitely many connected
  components. Mean log likelihood is constant on each.
- A finite maximum exists if and only if a component height equals or
  exceeds the greatest joint escaping height. The comparison subtracts the
  mean log excess from the face height in log-excess coordinates.

The theorem applies to real data, including repeated observations, singular
stationary points and exact ties. It uses neither Schanuel's conjecture nor
an o-minimality hypothesis. It gives no algorithm for isolating components
or deciding exact height comparisons. Pointwise uniqueness remains open.

## Why one real slice suffices

[Complexification](../../lean/UnivariateML/Generic/ComplexifyPair.lean)
expands each degree-$k$ multilinear coefficient in the two coordinate
directions. The norm grows by at most $2^k$, preserving a positive radius.
This lets the [singular charts](../../lean/UnivariateML/Family/FellerParetoChartGerm.lean)
use the uniform digamma estimates with $r=1$ on either shape edge and
$r=2$ at zero power.

For a nonflat expansion, the earlier counting theorem gives a fixed
number of distinct complex roots in a disc for sufficiently small
positive real values of the first coordinate. Around each root on a
fixed slice, choose a smaller disc disjoint from the others.
[Root persistence](../../lean/UnivariateML/Generic/RootPersistence.lean)
keeps the total multiplicity in each small disc positive nearby. Equal
distinct counts force exactly one distinct root per small disc. Its
position is the first contour moment divided by the zeroth. For a real
root, conjugation fixes the unique root in the symmetric disc.
[Reflection and restriction](../../lean/UnivariateML/Generic/RealSections.lean)
therefore give a continuous local real section through every real zero.

The [projection argument](../../lean/UnivariateML/Generic/PlanarCover.lean)
now applies. Each section contains a connected arc through its base
point, so every component projects onto an open subset of the interval.
The zero set is relatively closed in the interval times the closed
transverse ball, since the boundary is root-free. Components are
relatively closed there too. Compactness of the closed ball makes the
projection relatively closed in the interval. Each component therefore
meets any one fixed slice. The slice is finite, which proves finiteness
without ordering roots or continuing labels globally. In the flat case
the whole small half-box is connected.

The [interior cover](../../lean/UnivariateML/Generic/InteriorCover.lean)
adjoins the center slice to two such half-box covers. At the center an
analytic function of one variable vanishes locally or has an isolated
zero. The [edge covers](../../lean/UnivariateML/Family/FellerParetoChartCover.lean)
use the appropriate half-box for each singular chart. The
[family theorem](../../lean/UnivariateML/Family/FellerParetoFinite.lean)
lifts the covers and applies compactness, the upper power bound and the
previous zero-power exclusions.

## Verification and scope

The focused build on Lean and Mathlib 4.36.0 passed for the following targets.

```sh
LEAN_NUM_THREADS=1 nice -n 10 taskset -c 0-3 python3 dev/tools/cloud-lean-check.py \
  UnivariateML.Generic.PlanarCover \
  UnivariateML.Generic.ComplexifyPair \
  UnivariateML.Generic.RootPersistence \
  UnivariateML.Family.FellerParetoChartGerm \
  UnivariateML.Generic.InteriorCover \
  UnivariateML.Family.FellerParetoChartCover \
  UnivariateML.Generic.RealSections \
  UnivariateML.Family.FellerParetoFinite \
  UnivariateML.Family.FellerParetoComponents \
  UnivariateML.Family.FellerParetoChartLift
```

The main library takes the even-order Stirling bound and digamma holomorphy
as inputs. The isolated `UnivariateML.Generic.DigammaSector` build proves
both. The combined check compiles `FellerParetoComplete` with those proofs,
replays that module with `leanchecker`, and prints the type of the criterion.
All 12 audited declarations use only `propext`, `Classical.choice` and
`Quot.sound`. The standalone check preserves the pinned vendored sources.

The [base atlas](../existence-atlas/overview.md) passed regeneration and
`python3 dev/tools/existence_atlas.py --check`. All 523 criterion rows
have direction `iff` and status `lean`. This count is specific to base
existence criteria. The check used focused builds and the existing atlas
evidence for the other regimes. It did not rebuild the entire library
or change any numerical fitter.
