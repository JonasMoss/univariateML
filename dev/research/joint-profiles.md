# Joint Gompertz and generalized Weibull profiles

These are derivations for the [binary64 pilot](../validation/rounding/README.md).
The two coefficients in each fit are evaluated over the same certified
root bracket. Substituting a rounded estimate into the second formula
could change its last bit.

## Gompertz

For nonnegative data, write M = max x, y = x/M, m = mean y and z = bM.
Constant samples have unbounded likelihood. For all zeros increase a,
and for a positive constant take b to infinity along the profiled rate.
For nonconstant data let

$$
H(z)=\sum_i\int_0^{y_i}e^{zu}\,du,\qquad
a(z)=\frac{n}{M H(z)}.
$$

Maximizing over a leaves the profile per observation mz − log H(z)
up to constants. Its derivative is m minus the mean of u under the
exponential tilt of the sum of interval measures. Its second derivative
is minus a strictly positive variance. The tilted mean tends to 1,
strictly above m. Thus there is a unique interior maximum precisely if
the initial score numerator is positive. Its sign is the sign of

$$
2(\sum x_i)^2-n\sum x_i^2.
$$

Otherwise the supremum lies at the excluded exponential face, with
b tending to zero and a tending to the reciprocal sample mean.
The [family dossier](../../univariateML-cpp/include/cppunivariate/distributions/gompertz/README.md)
also describes this criterion. The pilot evaluates it with exact rationals.

For z below one, evaluate mH − H′ starting with its exact value at zero.
The remaining integrals of exp(tu) − 1 and u(exp(tu) − 1) from zero to
one, with t = zy, equal t ₁F₁(1;3;t)/2 and t ₂F₂(1,3;2,4;t)/3 by termwise
integration. For larger z multiply the numerator by z² exp(−z) to obtain

$$
\sum_i [(1+z(m-y_i))e^{z(y_i-1)}-(1+zm)e^{-z}].
$$

Since a decreases, its range follows from the bracket endpoints.
For z above 4096 + bit_length(n), a ≤ nz/(M expm1(z)) < 2⁻¹⁰⁷⁶
using M ≥ 2⁻¹⁰⁷⁴, exp(z) > 2^(4z/3) and z < 2^(z/3).
This avoids materializing extremely small rates.

## Transformed gamma with shape1 held

Let k = shape1 > 0, p = shape2 > 0, c = scale > 0.
Use s = 1 for trgamma and s = −1 for invtrgamma. On positive data set
v = s log x, A = max v and W = max v − min v. For fixed p the unique
scale satisfies exp(sp log c) = mean(exp(pv))/k. The profile per
observation up to constants is

$$
\log p + k[p\bar v-\log\operatorname{mean}(e^{pv})].
$$

Its curvature is −1/p² minus k times the tilted variance of v.
For constant samples the profile grows without bound. Otherwise its
derivative runs from positive infinity to k(mean v − A) < 0.
This proves a unique global maximum including for k below one.

Normalize d = (A − v)/W and z = pW. With weights w = exp(−zd), the
sign of the derivative is the sign of

$$
\sum_i w_i-kz\sum_i(\bar d-d_i)(w_i-1).
$$

Use expm1 for the increments. Recover p = z/W and compare the scale
with positive cuts in log space using
log c − sA = sW(log mean w − log k)/z. At k = 1 the two models
reduce to Weibull and inverse Weibull.

## Reproduction and scope

From [the rounding directory](../validation/rounding/) run
`python3 check_joint_profiles.py` with python-flint 0.9.0 and mpmath.

```python
from transformed import verify
verify([0., 1., 2.], "gompertz")
verify([1., 2., 4.], "trgamma", held={"shape1": .75})
verify([1., 2., 4.], "invtrgamma", held={"shape1": .75})
```

The [implementation](../validation/rounding/joint_profiles.py) checks
opposite signs at powers of two between 2^−8192 and 2^8192, then bisects.
If a midpoint sign is unresolved, two interior probes can still shrink
the bracket. Failure to isolate a rounding cell within budget can return
`inconclusive`. A positive coefficient may round to zero, which sets
`candidate_in_domain` to false.

The [check](../validation/rounding/check_joint_profiles.py) compares 48
ordinary fits against 240-bit calculations using the original coordinates,
rejects 192 adjacent incorrect proposals and replays
[16 records](../validation/rounding/joint_profiles.jsonl). For h = 2⁻¹⁰⁷⁴,
(0,1) gives the exponential face and (h,1) gives a unique interior fit
rounding to (a,b) = (2,12h). The tests include both directions of the
Weibull reduction. This is Python/Arb evidence for the research verifier.
The package fitter and Lean proofs are unchanged.

## Kumaraswamy

The [Lean proof](../lean/UnivariateML/Family/Kumaraswamy.lean) establishes
strict profile concavity, a unique joint fit on every nonconstant sample
in (0,1), and an unbounded likelihood on constant samples. The rounding
experiment uses those results with the [profile in the dossier](../../univariateML-cpp/include/cppunivariate/distributions/kumar/README.md#scalar-certificate-and-uniqueness-proof-2026-11-05).

Write $t_i=-\log x_i$, $m=\min t_i$, $G(a)=-\sum\log(1-x_i^a)$.
The second shape $b=n/G(a)$ increases with $a$. For almost constant
samples, $G$ can be extremely small. Factor out the largest power by
setting $z=am$, $d_i=\log(\max(x)/x_i)/m$, $u_i=z(1+d_i)$,
$q_i=\exp(-u_i)$ and $w_i=\exp(-zd_i)$. The two scaled sums are

$$
S=e^zG=\sum_i w_i\frac{-\log(1-q_i)}{q_i},\qquad
D=-e^zaG'=\sum_i\frac{w_i u_i}{1-q_i}.
$$

Evaluate the fraction in S using log1p or expm1. For very large $u_i$
bound it between 1 and $1/(1-q_i)$ by integrating $1/(1-t)$ from 0
to $q_i$. Bracket the zero of the profile score multiplied by $a$,

$$
n-\sum_i u_i+(n/S-e^{-z})D.
$$

Only its sign is needed. Strict concavity applies to the unscaled profile
as a function of $a$. Divide the bracket by $m$ to enclose $a$ and use
$\log b=z+\log(n/S)$ at its endpoints to compare $b$ to rounding cuts.

Run [check_kumar.py](../validation/rounding/check_kumar.py) from the
rounding directory. It checks 32 ordinary fits and six edge cases against
a 240-bit calculation in the original coordinates, excludes 140 incorrect
neighbours and replays [11 records](../validation/rounding/kumar.jsonl).
The following adjacent binary64 observations straddle overflow.

```python
import math
from transformed import verify

x = float.fromhex("0x1.feccfad838426p-2")
verify([x, .5], "kumar")                          # certified
verify([math.nextafter(x, 1.), .5], "kumar")      # b out of range
```

Both real maximizers exist and are unique. In the first sample the rounded
second shape has bits `7fefffffffff95f1`. In the second it exceeds the
round-to-nearest overflow threshold. The interval calculations are part of
the Python pilot and have no Lean verification of their own.
