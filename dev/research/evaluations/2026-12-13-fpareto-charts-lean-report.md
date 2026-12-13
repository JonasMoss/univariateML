# Feller–Pareto stationary charts and complex root counts in Lean

2026-12-13 · [Component argument](2026-12-13-fpareto-stationary-ends-math-report.md)
· [Power bound and real slice](2026-12-13-fpareto-power-sector-lean-report.md)

## Reduction to a planar zero set

For a nonconstant sample strictly above the held threshold, let $y$ be the
log excesses and $m=p/(p+q)$. In the [centering chart](../../lean/UnivariateML/Family/FellerParetoChart.lean)
write $w_i=h\exp(a(y_i-Ey))$ and $T_i=(w_i-1)/(1+m(w_i-1))$.
The equation $ET=0$ has a unique positive root $h$ for $0\le m\le1$.
Requiring all denominators to stay positive gives a uniqueness domain
large enough for the analytic implicit function at either endpoint.

The [lift](../../lean/UnivariateML/Family/FellerParetoChartLift.lean)
recovers the log scale, $p$ and $q$ analytically on the open strip.
With $g=a E[T(y-Ey)]$, the two shapes are $1/((1-m)g)$ and $1/(mg)$.
The scalar $F$ is the sum of the squares of the two remaining residuals.
`stationaryHomeomorph` identifies the physical stationary set with the
planar zeros, including multiple roots. The proof of `finite_of_zeros`
combines the lift, the upper power bound and the zero-power exclusions.
Its local cover assumption concerns only

- interior zeros of $F$,
- positive powers at $m=0$ and $m=1$,
- $(0,1/2)$ when the third central moment vanishes and the fourth is
  three times the squared variance.

The [normal chart](../../lean/UnivariateML/Family/FellerParetoChartNormal.lean)
uses an exponential divided difference to prove $T=aX$ and $g=a^2G$.
The extension satisfies $X_i(0,m)=y_i-Ey$ and $G(0,m)=\mathrm{Var}(y)>0$.
This gives the positive leading factor for the quadratic substitutions.

## Stable distinct complex root count

[Sector germs](../../lean/UnivariateML/Generic/DigammaSubstitutionSector.lean)
use $0<|x|<\epsilon$, $|\arg x|<a\pi/2$ and a transverse disc about $c$.
Here $a$ denotes the angle parameter. The coefficients are holomorphic in
the disc, with remainder bounded uniformly by $C A^k(k!)^{1/r}|x|^k$.
[Substitution](../../lean/UnivariateML/Generic/DigammaSubstitution.lean)
proves this for $U(x^r W(x,y))$, where $U(s)=\log(1/s)-\psi(1/s)$,
$r\in\{1,2\}$, $0<ar<2$ and $W$ is holomorphic with $W(0,c)>0$.
The main library takes the even-order estimate and slit-plane holomorphy
as explicit inputs. The [isolated build](../../lean/Vendor/stirling/README.md)
proves both and supplies `DigammaSector.germ`.

[Products](../../lean/UnivariateML/Generic/SectorSeries.lean) and
[reciprocals](../../lean/UnivariateML/Generic/SectorInverse.lean) preserve
the estimates, with a uniform lower bound on the denominator.
[Contour moments](../../lean/UnivariateML/Generic/SectorContour.lean)
use Cauchy's derivative bound on smaller discs and integration of the
uniform error. A nonvanishing leading coefficient on the circle gives
one smaller sector for all the moment estimates. The Hankel determinants
then satisfy the scalar expansion hypothesis of the earlier counting
theorem.

[The dichotomy](../../lean/UnivariateML/Generic/SectorLeading.lean)
requires $a\le2$ and $ar>1$. If all coefficients vanish, the same
half-plane chart works for every transverse point, giving vanishing on
a disc for all sufficiently small positive real $x$. Otherwise divide
out initial zero coefficients. For every sufficiently small radius,
the boundary is eventually free of roots and the number of distinct
complex roots inside is eventually constant as $x\downarrow0$. The
interval may depend on the radius. No simplicity hypothesis is needed.

## Remaining obligations at this stage

The [subsequent proof](2026-12-13-fpareto-complete-lean-report.md)
discharges the following obligations.

The chart results are real analytic. Construct holomorphic extensions
agreeing on the real slice and apply the germ operations to the actual
residuals. Positive-power fraction edges require $r=1$, and the
central zero-power point requires $r=2$. The ordinary interior case
also needs the slice through the chart center.

Pass from stable complex counts and conjugation symmetry to local real
covers. The component theorem only needs finitely many preconnected
pieces. In particular, continuity of the ordered real roots suffices.

## Checks

The focused build passed with the pinned Lean and Mathlib 4.36.0.

```sh
LEAN_NUM_THREADS=1 nice -n 10 taskset -c 0-3 python3 dev/tools/cloud-lean-check.py \
  UnivariateML.Generic.FlatExpansion \
  UnivariateML.Generic.SectorSeries \
  UnivariateML.Generic.SectorInverse \
  UnivariateML.Generic.DigammaSubstitution \
  UnivariateML.Generic.DigammaSubstitutionSector \
  UnivariateML.Generic.SectorContour \
  UnivariateML.Generic.SectorLeading \
  UnivariateML.Family.FellerParetoChart \
  UnivariateML.Family.FellerParetoChartLift \
  UnivariateML.Family.FellerParetoChartNormal \
  UnivariateML.Family.FellerParetoSector
```

The isolated target `UnivariateML.Generic.DigammaSector` passed. The
68 generated Lean files including the audit driver matched the build
sources byte for byte. A combined import check loaded this module,
`SectorLeading`, `FellerParetoChartLift` and `FellerParetoChartNormal`.
The 23 audited declarations used only `propext`, `Classical.choice` and
`Quot.sound`. The focused build replayed line-length warnings from
existing dependencies. The full project root was outside this check.
The atlas passed `python3 dev/tools/existence_atlas.py --check`.
