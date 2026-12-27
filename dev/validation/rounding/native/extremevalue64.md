# Extreme-value fits with moving support

[Issue #90](https://github.com/JonasMoss/univariateML/issues/90) ·
[Header](extremevalue64.hpp) · [Controls](check_extremevalue64.py)

This C++17 research pilot has two generalized Pareto (GPD) and four
generalized extreme value (GEV) configurations. Two GEV calls are
restricted to the reverse exponential and one to two distinct sample
values. The likelihood uses the exact real support at binary64 inputs.
The returned free coordinates follow location, scale, shape order.
`Certified` gives nearest-even words. Check `in_domain` separately for
positive scale and positive likelihood on the sample after rounding.
[Lean replay](../../../lean/UnivariateML/Family/ExtremeValueCheck.lean)
covers finite outputs with shape held at −1 and the all-free GEV two-level case.
[GPDCheck](../../../lean/UnivariateML/Family/GPDCheck.lean) extends
both GPD configurations to arbitrary held shapes.

## GPD scale and joint threshold–scale

Hold the shape $k$. At a held threshold $m$, let $d_i=x_i-m\ge0$,
$D=\max d_i$ and $z$ count zeros. For $D=0$ scale collapse gives
unbounded likelihood. For $D>0$ and $k<-1$ the upper endpoint can
approach the maximum with diverging density. At $k=-1$ the unique
optimal scale is $D$.

For $k>-1$ the derivative with respect to log scale is

$$
-n+(1+k)\sum_i\frac{d_i}{s+kd_i}.
$$

It strictly decreases to $-n$. Its left limit is positive infinity
for $k\le0$, or $(n-z)/k-z$ for $k>0$. A negative limit gives unbounded
likelihood and zero gives an unattained finite supremum by the
[GPD collapse expansion](../../../../univariateML-cpp/include/cppunivariate/distributions/gpd/README.md#details).
Otherwise there is a unique root. At a rounding cut below or on an open
support boundary the root is strictly larger. All other comparisons
are exact rational sums.

For $k>-1$ increasing a free threshold up to the sample minimum improves
every density factor and preserves feasibility. At $k=-1$ the shortest
covering interval is unique for nonconstant data. Hence both cases
reduce to the fixed-threshold fit at the minimum. For $k<-1$ it already
suffices to fix the minimum to prove divergence.

## GEV location

Hold scale $s>0$ and shape $k>-1$. For $k\ne0$ write
$t_i=1+k(x_i-m)/s$, $w_i=1/t_i$, $y_i=t_i^{-1/k}$ on the open support.
The location score times $s$ and its derivative times $s$ are

$$
S=\sum_i w_i(1+k-y_i),\qquad
s S'=(1+k)\sum_i w_i^2(k-y_i).
$$

For negative shape $S$ decreases strictly. For positive shape,
at any zero the $w$-weighted mean of $y$ equals $1+k$.
Weighting by $w^2$ can only increase that mean since $y=w^{1/k}$
is increasing in $w$. Thus every zero has strictly negative slope.
The score is positive near the left end and negative near the right
end of the feasible location interval, giving exactly one global
maximum. At zero shape use the strictly decreasing Gumbel score
$\sum_i(1-\exp((m-x_i)/s))$. Below shape $-1$ the likelihood diverges
as the endpoint approaches the sample maximum.

Support tests use exact rationals. FLINT Arb encloses the interior
score at dyadic midpoints using log1p and expm1. For reciprocal integer
shapes with $|1/k|\le8$ an ambiguous comparison can also be made
exactly with rational powers. Unresolved signs after 9216 bits defer.
The GPD and GEV score searches admit up to 128 observations. Their
signed word search handles signed zero, parity and overflow.

## Reverse exponential and two distinct observations

At $k=-1$, write $M=\max x$. The constraint is $m+s\ge M$ and the
mean log likelihood is $-\log s-1+(\bar x-m)/s$. At fixed scale
take $m=M-s$. At fixed location take $s=\max(M-m,m-\bar x)$.
Freeing both gives $m=\bar x$ and $s=M-\bar x$. A zero optimal scale
means unbounded likelihood. All coordinates use exact rational targets.

With **all three parameters free** and shape in $[-1,1]$, two distinct
values with minimum frequency at most half have this same unique fit
at $k=-1$ by the [GEV two-point theorem](../../../../univariateML-cpp/include/cppunivariate/distributions/gev/README.md#details).
A strict majority at the minimum gives collapse at shape one.
Other samples with more than two distinct values defer.

## Lean replay for GPD at arbitrary held shapes

For $k>-1$, `Accept.correct` checks the attainment criterion and proves
the unique real optimum lies in the submitted signed binary64 cells.
The driver converts the original sample and held inputs to exact rationals.
Lean checks the supplied threshold against every observation. A free
threshold must also occur in the sample and round to the submitted word.
The scale check uses the two exact score signs, allowing equality at a
midpoint only when the submitted word owns it. No approximate root is needed.

`Unbounded.correct` proves that every finite bound can be exceeded at
the specified threshold, which also suffices when the threshold is free.
`Critical.correct` proves a finite least upper bound and strict inequality
for every feasible fit. For example, with data $(0,0,1)$ and threshold
zero or free, the shape immediately below $1/2$ has a unique fit,
$1/2$ gives an unattained supremum, and the next shape above gives
unbounded likelihood. All three cases are replayed for both holds.

The checks exclude invalid requests, overflow and resource deferrals.
The driver checks the support flag separately.

## Lean replay at shape −1

The driver passes exact rational data and held values, a proposed sample
maximum and the returned binary64 words. Lean checks the maximum and
proves the unique global fit with each free coefficient in its signed
nearest-even cell. For uniform GPD, maximizing the likelihood amounts
to choosing the smallest positive width covering the data. A free
threshold must equal the minimum, including when an observation has
zero excess. The native pilot converts an exact zero minimum to +0.

For GEV with location held, let $d=m-\bar x$ and $s=\max(M-m,d)>0$.
Every feasible scale $t$ satisfies $(s-d)(t-s)\ge0$. This and
$\log(s/t)<s/t-1$ give a strict likelihood comparison for every
$t\ne s$, including when the maximum occurs at the support boundary.

## Lean replay across GEV shapes

`TwoLevel.correct` checks that both levels occur and no other value occurs.
It checks the minimum count and all three nearest-even words. The
[weighted pair proof](../../../research/gev-two-level.md) excludes every
competing shape in $[-1,1]$ including the Gumbel limit. `Majority.correct`
checks unboundedness at shape one for a strict majority at the minimum,
including constant samples and samples with more than two distinct values.

The proofs assume exact input conversion. Rounded support flags, invalid
inputs, overflows, deferrals and other GEV non-fit statuses remain external.

## Reproduction

With Boost, FLINT 3 (tested with 3.1.3), GMP and mpmath installed and Lean configured as in the
[audit instructions](../README.md), run
from this directory

```sh
g++ -std=c++17 -Wall -Wextra -O2 -fno-fast-math -ffp-contract=off \
  check_extremevalue64.cpp -lflint -lgmp -o /tmp/ext
python3 check_extremevalue64.py /tmp/ext --lean
python3 check_extremevalue64.py /tmp/ext --lean --campaign
```

Optimized and UBSan builds matched 110 fixed and 288 seeded requests.
The campaign had 282 unique fits, five unbounded and one unattained.
The controls check both rounding cuts by rational arithmetic or
320-bit numerical differentiation of log likelihoods. They also check
support separately and include half-subnormal, overflow and collapse cases.
Lean accepted 78 fixed and 243 seeded outcomes and rejected 156 and 478
mutations respectively. GPD accounts for 120 finite fits, 20 unbounded
likelihoods and five unattained suprema. The all-free GEV cases add 57 finite fits and
four majority collapses. Tests include sign changes at zero and ties
between adjacent normal words of both parities.
