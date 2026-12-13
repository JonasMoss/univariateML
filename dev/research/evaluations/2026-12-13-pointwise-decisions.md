# Isolating the candidates and deciding which wins

2026-12-13 · Application of [#64](https://github.com/JonasMoss/univariateML/issues/64),
[#68](https://github.com/JonasMoss/univariateML/issues/68),
[#69](https://github.com/JonasMoss/univariateML/issues/69) and
[#73](https://github.com/JonasMoss/univariateML/issues/73) · Written analysis

**Result.** On the inputs below one can isolate every interior candidate
by scalar monotonicity and exact algebraic computations with certified
approximations to logarithms. This part is unconditional. Real Schanuel
then guarantees that refinement of competing height intervals terminates.
The construction gives the winning branch and arbitrarily tight coefficient
enclosures when a finite winner exists. It needs no general decision
procedure for the real exponential field.

| Problem | Inputs and holds | Outcome |
|---|---|---|
| [Lomax and five transfers](2026-12-13-lomax-transfers.md) | Positive algebraic transformed data, with the holds in that table | Attainment versus escape is decidable unconditionally. An attained winner is unique under real Schanuel. |
| [GPD](2026-12-13-gpd-uniqueness.md) | Threshold held, strictly positive excesses with algebraic normalized values, shape at least $-1$ | Always attains. Real Schanuel gives a unique winner, possibly the uniform or exponential. |
| [Folded normal and shifted Gompertz](2026-12-13-interior-comparisons.md) | Nonconstant nonnegative rational data, both coefficients free | Always attain. Real Schanuel gives a unique winner, possibly the fitted face. |

Take exact algebraic numbers to be specified by integer polynomials and
rational isolators. Scale transformations back to physical units require
the input scale as a computable real. One can use an exact common scale
times rational data for the last row. The more general algebraic-data
uniqueness proof for that row does not supply this scalar algorithm.

## The scalar step

Let $R$ be a real analytic semialgebraic function over the real algebraic
numbers on an open subinterval of $(0,\infty)$ with algebraic or infinite
endpoints. We are given its graph effectively. Consider
$$
 f(y)=\log y-R(y).
$$
Separate $y=1$ first. There equality is an algebraic test. At any other
positive algebraic argument in the domain equality is impossible by
Hermite–Lindemann, since an algebraic value of the logarithm would be
a nonzero algebraic number with algebraic exponential.

The derivative $1/y-R'(y)$ has an effective semialgebraic graph, by the
first-order definition of derivative and real closed field elimination.
It has only finitely many zeros. Otherwise the zero set would contain
an interval, on which $R(y)=\log y+c$. At two distinct algebraic points
in that interval the difference of the values would be a nonzero algebraic
logarithm of an algebraic ratio. Isolate these derivative zeros exactly.
This leaves strictly monotone intervals and possible cuts at one.
In particular all roots away from one are simple.

The endpoint signs are decidable as well.

- At a finite positive endpoint the one-sided limit of $R$ is algebraic
  or infinite and is determined by real closed field elimination. For a
  finite limit compare it with the endpoint logarithm as above. A zero
  limit of $f$ contributes no interior root on a strictly monotone interval.
- At zero or infinity a bounded $R$ leaves the logarithm dominant.
  If $R$ is unbounded it dominates the logarithm. Indeed a semialgebraic
  function tending to infinity in magnitude has at least positive power
  growth there, using $1/y$ at zero. This follows from one-variable
  Puiseux expansion, or by the polynomial growth bound on its eventual
  semialgebraic inverse. Its eventual sign is decidable by elimination.

On each interval with opposite signs find rational interior witnesses of
both signs by enumeration, and bisect. Certified logarithm intervals
eventually decide every required strict test. Values at one are handled
separately. This yields disjoint isolators, without an a priori bound on
the required precision.

## Applying the construction

**Lomax and GPD.** Use the product $P$ and rational function $B$ of the
[GPD proof](2026-12-13-gpd-uniqueness.md#stationarity-and-arithmetic).
On the positive branch for Lomax and on the whole normalized GPD chart
for GPD, put $y=P(b)$ and $R(y)=nB(P^{-1}(y))$. The inverse is analytic
and semialgebraic by positivity of $P'$. The nonzero score roots correspond
exactly to $f(y)=0$ away from one. For GPD these automatically satisfy
$A=B>-1$. The root of the transformed equation at one is automatic.
For GPD include the optimized exponential separately, for Lomax include
it as the excluded limit. GPD also has the attained uniform candidate.

For Lomax the log profile has the exponential limit at zero and tends
to minus infinity at infinity. Every stationary height differs from the
exponential height [unconditionally](2026-11-25-ties-math-report.md#unconditional-exclusion-of-a-finite-lomaxexponential-tie).
Thus checking whether any of the finitely many stationary points beats
that limit decides attainment even without comparing stationary points
against each other. This carries to all six transformed rows.

**Folded normal and shifted Gompertz.** Use $y=t\in(0,1)$ and $R=1/G$
from the [interior comparisons](2026-12-13-interior-comparisons.md#a-common-coordinate).
Restrict to $G<0$, and in shifted Gompertz also require $E>0$. These are
effective semialgebraic conditions on this rational grid. The unique
shape root is specified by the rational equation and positivity of all
denominators. Decompose into open intervals. Substitution into the two
scores shows that each isolated root reconstructs a stationary point, and
every positive interior stationary point occurs. Include the unique
optimized face in each family.

**Comparison.** The reconstructed parameter values and heights are
computable to arbitrary precision. For the shifted Gompertz shape one can
also bracket the strictly decreasing shape score with strict signs.
Refine all height intervals until one lower bound exceeds every competing
upper bound. The finite lists have distinct heights under real Schanuel
by the linked proofs. For [double Pareto with one algebraic rate held](2026-12-13-dblpareto-transcendence.md)
the same last step works immediately on the distinct observed knots,
including the one-sided face, with no root isolation.

## Implication for the pending near-tie decision

The [five cases proposed in TASK-331](2026-11-25-ties-math-report.md#what-this-changes-for-the-fitter)
remain appropriate. The [November 25 decision](../../roadmap/decisions.md#2026-11-25)
already separates a certified estimate from proof of its cardinality.
The distinction matters even on a mask with a uniqueness theorem. When two
distant root boxes survive, knowing only that exactly one wins does not
say which coefficients are accurate.

A useful acceptance test would replay the [adjacent binary64 crossings](2026-11-25-ties-math-report.md#L110)
at both generous and exhausted precision budgets. Require correct branch
selection whenever certified, preserve diagnostics on unresolved overlap,
and test a structural tie separately. Neither a small gap nor the inability
to separate two intervals proves equality. No theorem here supplies a
uniform separation margin or a work budget for a floating-point implementation.
This is a recommendation. It leaves the library policy and fitters unchanged.
