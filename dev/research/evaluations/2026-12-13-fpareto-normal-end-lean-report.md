# Held-threshold Feller–Pareto in Lean

2026-12-13 · Follow-up to the [stationary component argument](2026-12-13-fpareto-stationary-ends-math-report.md).

The [next pass](2026-12-13-fpareto-power-sector-lean-report.md) proves
the upper power bound and completes the isolated scalar Stirling backport
that was still under investigation here.

## Zero power

For observations strictly above the threshold, write $y_i=\log(x_i-\mu)$,
$Y_i=y_i-Ey$, $V=EY^2$, $M_j=EY^j$. Map each physical stationary point to
its power $a$ and lower shape fraction $m=p/(p+q)$.
[The closure theorem](../../lean/UnivariateML/Family/FellerParetoNormal.lean)
proves that if $(0,u)$ belongs to the closure of this image, then
$M_3=0$, $M_4=3V^2$ and $u=1/2$. No rate of approach or lower bound on
either shape fraction is assumed. A stationary point itself implies $V>0$.

Thus the closed rectangle in the component argument has no zero-power
cover obligation unless both moments match. In that case a single point
remains. The theorem `finite_of_reduced_cover` makes this reduction explicit.
It still needs a global upper bound for $a$ and finite local covers at
positive powers and at the exceptional point when applicable.

- [Scores](../../lean/UnivariateML/Family/FellerParetoScores.lean) proves
  both directions of the physical stationary equations, the reduced shape
  equations given the mean and power scores, coordinate injectivity and the
  entropy identity. For a positive upper bound $D$ on log-excess span,
  every stationary point has
  $a\ge\min\{1/(100D), |M_3|/(69D^4)\}$.
- [Remainders](../../lean/UnivariateML/Family/FellerParetoExpansion.lean)
  proves $|\log z-\psi(z)-1/(2z)-1/(12z^2)|\le 1/(120z^4)$ for $z>0$.
  The proof uses the real digamma recurrence and monotonicity. The log and
  digamma errors still vanish after division by $a^4 b^2$ for
  $b=1-m$ or $-m$, with the absolute weight in the digamma argument.
- [Moment cancellation](../../lean/UnivariateML/Family/FellerParetoMoments.lean)
  works with normalized residuals. The closure theorem supplies their
  limits from the scores, including the second-order correction to the
  centered logistic variable. Moment matching is only necessary.

## Root counts

[ContourRootCount](../../lean/UnivariateML/Generic/ContourRootCount.lean)
uses TauCeti's argument principle and the existing Hankel determinants.
For a holomorphic family without boundary zeros it proves local stability
of the total count, eventual stability of the distinct count along the
positive ray at a regular origin, and an analytic formula whenever a disc
contains one distinct root, even with multiplicity. If regularity holds only
at small positive parameters, total multiplicity still stabilizes. For the distinct count at a singular end,
the determinant expansions through that multiplicity remain hypotheses.
All these counts concern complex roots in an open disc. Real graph selection
and lifting to the physical stationary set remain to be proved.

## Dependencies and checks

The [vendored list](../../lean/Vendor/README.md) adds 32 unchanged TauCeti
files at the existing Lean 4.36 pin. A separate scratch test of
[the sector bounds](https://github.com/TauCetiProject/TauCeti/blob/97b56f484416b81c654b2d5de71e45d4369fedc7/TauCeti/Analysis/SpecialFunctions/Gamma/Stirling/Sector.lean)
from Lean 4.37.0-rc1 encountered missing names in
`Analysis/Complex/Sector/Bounds.lean` on Mathlib 4.36. In isolation this
file checks after replacing `arg_ofReal_mul hρ_pos _` by
`arg_real_mul _ hρ_pos` and rewriting `arg_div_ofReal w hz0` via
`div_eq_mul_inv, ← ofReal_inv, arg_mul_real (inv_pos.mpr hz0) w`.
The separate `NumberTheory/Bernoulli/Values.lean` test also lacked
`bernoulli_four` and `bernoulli_six`. In isolation both missing equalities
$B_4=-1/30$ and $B_6=1/42$ check with `by decide +kernel` on 4.36.
The first pass stopped before verifying the full Stirling import. No files from this newer
version were added. A sector estimate to all orders is still required
for the determinant argument. The fourth-order real estimate above
suffices for the moment calculation.

The focused check below passed on Lean 4.36.0. A separate driver imported
all five modules together. The axiom checks for the physical score and
residual equivalences, the moment and closure theorems, the reduced cover
and the contour count reported only `propext`, `Classical.choice` and
`Quot.sound`. The full project root was not rebuilt.

```sh
LEAN_NUM_THREADS=1 nice -n 10 taskset -c 0-3 python3 dev/tools/cloud-lean-check.py \
  UnivariateML.Generic.ContourRootCount \
  UnivariateML.Family.FellerParetoScores \
  UnivariateML.Family.FellerParetoExpansion \
  UnivariateML.Family.FellerParetoMoments \
  UnivariateML.Family.FellerParetoNormal
```
