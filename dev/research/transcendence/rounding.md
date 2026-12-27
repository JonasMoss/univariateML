# Exact rounding midpoints

[Issue 92](https://github.com/JonasMoss/univariateML/issues/92) ·
[Evidence inventory](README.md) ·
[Verifier contract](../../validation/rounding/README.md)

These are written arguments for the free coefficients of each listed
model, with finite binary inputs treated as exact rationals. Each nearest-even
midpoint is rational. An equality between a fitted coefficient and a midpoint
is different from a tie between likelihood heights at two maximizers.
No new comparison in the [likelihood tie audit](https://github.com/JonasMoss/univariateML/issues/76)
follows from these results. No numerical margin follows either.

| Model and domain | Coordinate | Decision | Evidence |
|---|---|---|---|
| Logistic, nonconstant rational data | scale | Transcendental | [Elimination](../evaluations/2026-12-21-rounding-survey.md#logistic-has-a-decidable-symmetry-exception) |
| Same | location | Rational iff reflection symmetric | Same argument and exact check below |
| Gumbel, nonconstant rational data | scale and location | Both irrational | [Exponential independence](../evaluations/2026-12-21-weibull-rounding/README.md#can-an-exact-rounding-tie-prevent-termination) |
| Weibull, nonconstant positive algebraic data | shape | Irrational | [Baker argument](../evaluations/2026-12-21-weibull-rounding/README.md#can-an-exact-rounding-tie-prevent-termination) |
| Same | scale | Transcendental under real Schanuel (SC). So no midpoint occurs. A proof without SC remains open here. | [Rank argument](../evaluations/2026-12-21-weibull-rounding/README.md#can-an-exact-rounding-tie-prevent-termination) |
| Negative binomial, counts with positive mean and variance (divisor n) above mean | size and probability | Both transcendental | [Size equation](../evaluations/2026-12-21-rounding-survey.md#midpoint-tests-for-elementary-transcendental-fits) |
| Held-shape GB2, F-Pareto, Burr, inverse Burr, Pareto IV and log-logistic, positive nonconstant algebraic excesses and positive algebraic shapes | Power | Irrational | [Baker argument](asymmetric-rounding.md#the-scores) |
| Same | Scale | Algebraic iff shapes agree and sorted opposite products are constant, under SC. Sufficiency is unconditional. | [Rank argument](asymmetric-rounding.md) and [Lean equivalence under SC](../../lean/UnivariateML/Family/AsymmetricCounts.lean) |

## Lomax with one coefficient held

For positive binary64 data and held shape, an exact midpoint for the
optimal rate forces its odd factor to divide the sample size. Indeed,
at a cut with odd factor $D$, each summand of
$(1+\kappa)\sum_i \lambda x_i/(1+\lambda x_i)=n$ has numerator divisible
by $D$ and denominator coprime to $D$. This unconditionally excludes
cuts above normal words for $n\le 2^{53}$.
[Lean proves both statements](../../lean/UnivariateML/Family/LomaxMidpoint.lean).
The [zero tie](../../validation/rounding/native/lomax64.md) shows why the
subnormal qualification matters.

With rate held, the shape is $n/\log\prod_i(1+\lambda x_i)$.
The product is rational and greater than one. Hermite–Lindemann makes
the logarithm transcendental, hence the shape is transcendental too.
This last argument is written evidence.

## Pareto II with fixed threshold

With fixed scale, the same logarithm argument applies to the rational
factors $1+(x_i-m)/s$ when all observations are at least $m$ and some
exceed it. This unconditionally excludes a midpoint for the fitted shape.

With fixed shape, even a single observation can give a normal scale tie.
The score equation gives $s=k(x-m)$. Set $k=x=1$. Thresholds
$-2^{-53}$ and $-3\cdot 2^{-53}$ put the exact scale halfway between
adjacent binary64 words. Nearest-even chooses $1$ in the first example
and $1+2^{-51}$ in the second. Rounding the excess first would erase
the evidence of equality. The [conditional checker](../../lean/UnivariateML/Family/ParetoIICheck.lean)
compares exact rational signs at both cuts. The [replay](../../validation/rounding/native/pareto264.md)
includes both examples. The transcendence argument above is written evidence.

## Checks on the arguments

**Logistic.** The grid elimination fixes the hypothesized algebraic scale
on the right of the second equation. Temporarily free the positive variables
z and v. The first equation has one positive v at each z greater than one,
since it strictly decreases from n to −n. The implicit derivative exists
since all weights are positive. The weighted variance in the second equation
is strictly positive even with ties provided at least two levels occur.
Thus there is at most one pair. The fitted pair supplies existence.
Definability of that singleton over real algebraic numbers forces algebraic
coordinates by quantifier elimination. No exponential equation is used in
that elimination. The contradiction comes afterward.

For rational location, use a new grid based on differences from the center.
The smallest unbalanced distance contributes the first nonconstant term at
infinity. Smaller distances cancel in opposite pairs, and larger distances
cannot contribute at that power. Terms from observations at the center are
zero. Hence reflection is necessary. Sufficiency follows from reflection
invariance and uniqueness. In particular exact zero is decided by symmetry
about zero, including the sign convention of the verifier.

The [implementation](../../validation/rounding/verifier.py) sorts the
observations and tests every reflected pair against the same **exact**
sum of extremes. A constant or invalid sample is rejected. An asymmetric
sample returns no center and still needs a numerical solve. The
[tests](../../validation/rounding/test_symmetry.py) include both parities
of an adjacent pair, zero, a subnormal perturbation, repeated observations
and a pair whose floating-point sum would overflow.

**Gumbel.** The scale proof actually excludes positive algebraic scale on
algebraic data. At the minimum transformed level the coefficient in the
linear combination is strictly positive, so grouping repeats cannot make
all coefficients vanish. For a rational proposed location on rational data,
the grid polynomial has a nonzero nonconstant term. The fitted exponential
on that grid would be algebraic. The scale equation then expresses scale as
a difference of algebraic weighted and ordinary means, a contradiction.

**Weibull.** At rational shape the normalized weights are algebraic, so
the weighted log difference cannot equal the nonzero rational reciprocal
shape by Baker's linear forms theorem. This does not make the weights at
the actual optimum algebraic. The separate scale argument uses SC twice,
for algebraic independence of the basis logs and the lower bound from the
combined rank. The upper bounds in the linked argument are transcendence
degrees over the rationals. If the basis has size one the required intersection
already implies rational shape. For larger bases the coprime linear form
argument bounds the intersection by one dimension. SC remains explicit.
Neither a successful interval test nor the Lean shape enclosure requires it.

**Negative binomial.** The log term is positive at any positive finite size
because the mean is positive. Exponentiating a hypothetical nonzero algebraic
log contradicts Hermite–Lindemann. A fitted algebraic probability in (0,1)
would give algebraic size by the inverse map. All-zero data have a maximizing
set and equidispersed positive data escape to Poisson. Neither is a midpoint
problem for an interior singleton.

## Eventual decisions and finite budgets

Assume a bracket with a unique zero of a continuous strictly monotone score,
and convergent outward enclosures at exact interior probes. Try the two
trisection points at the same increasing precision. At least one score is
nonzero. Use the first decisive sign and retain at most two thirds of the
old width. Thus even an exact internal zero cannot stall this procedure.
This argument needs a domain-safe initial bracket and distinct exact probes,
which fixed-precision bisection can lose.

With convergent output enclosures and a target strictly inside a rounding
cell, refinement eventually decides the cell. Exact midpoint or zero cases
may need a separate identity test. The argument gives no finite work cap.
The finite-budget Weibull oracle can report exhaustion on an undecided
internal sign. It does not implement the two-probe termination construction.
