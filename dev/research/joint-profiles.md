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

### Joint Gompertz replay without Arb

The [research checker](../validation/rounding/gompertz_witness.py) accepts
binary64 input words, a classification and, for a singleton, two dyadics
bracketing $b$, a working precision and claims for both coefficients.
The caller supplies the sample independently. The checker recomputes the
dispersion comparison exactly, including equality. The underlying
classification is [j5_joint_classification](../lean/UnivariateML/Family/J5Gompertz.lean).
The numerical replay is Python, outside the Lean kernel. Only the bracket
search uses the Arb pilot.

At either endpoint let $E=e^{-bM}$, $E_i=e^{-b(M-x_i)}$ and
$D=\sum_i E_i-nE$. The checker requires a positive lower bound on $D$.
It evaluates the scaled score above, reversing interval endpoints for
negative multipliers, and encloses $a=nbE/D$. A strictly positive score
at the left and a strictly negative score at the right bracket the
unique stationary point. The lower bound on $a$ comes from the right
endpoint and the upper bound from the left. Each entire coefficient
interval must fit in the claimed nearest-even cell or lie above the
overflow cut (including equality). A positive coefficient rounding to
zero still belongs to an interior solution in real arithmetic.

For $e^{-t}$ on the grid $2^{-p}$, $t\ge p$ gives the enclosure
$[0,2^{-p}]$. Otherwise halve $t$ until it lies in $[0,1/2]$. Compute
the alternating Taylor sum with outward integer division at each
term recurrence. Term magnitudes decrease, so once a term's upper
bound is one grid unit, the omitted tail costs at most one unit on
the side of the next term. Intersect with $[0,1]$ and square outwards
once per halving. No evaluation of a positive exponential is needed.

Near the face the scaled score is $z^2 e^{-z}(mH-H')$, and a relative
bracket around a small simple root can lose three powers of $z$. Search
therefore budgets roughly three extra bits per negative binary exponent
of $z$. For large $z$ it reserves 2200 extra bits to resolve tiny rates.
These are search heuristics. An unresolved sign or cell cannot certify
a fit, and exhausted search returns `None`.

Run from `dev/validation/rounding` with Python 3.10 or later.

```sh
python -S check_gompertz_witness.py
python check_gompertz_witness.py --produce  # also needs python-flint 0.9.0
```

The first command checks 16 [frozen records](../validation/rounding/gompertz_witness.jsonl)
and rejects altered claims, including a bracket in the correct rounding
cell that misses the root. The cases include one-ulp perturbations on
both sides of the exact face at $(0,1,1,4)$ and the full binary64
exponent span. The second also generates fresh witnesses for these and
16 seeded samples and compares with the Arb pilot.

### Standalone U1 Gompertz replay

The [C++ producer](../validation/rounding/certificates/gompertz.hpp)
uses the exact dispersion comparison, then bisects in $t=bM$ with
$M=\max x_i$. It encodes a narrow dyadic bracket for $b$ using a
108-bit mantissa. The proposal can defer, for example if the normalized
root is below $2^{-44}$, the bracket straddles a rounding cut or an
output overflows.

[GompertzScaledCheck](../lean/UnivariateML/Family/GompertzScaledCheck.lean)
uses the same scaled identity as the Python pilot. For each $e^{-v}$,
it starts with a 56-term Taylor enclosure at $-\min(v,2048)/4096$,
then squares 12 times, rounding outwards on a $2^{-2560}$ grid.
For $v>2048$ the lower bound becomes zero. This preserves a rigorous
upper bound even when the hazard rounds to zero. Both output words
require successful Lean replay. The checker separately certifies
negative data, constant samples and an unattained exponential limit.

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
round-to-nearest overflow threshold. The [Lean overflow replay](#lean-overflow-replay) checks both outcomes
independently using rational witnesses.

### Lean replay for both shapes and each hold

[The checker](../lean/UnivariateML/Family/KumaraswamyCheck.lean) starts
from binary64 input words. It checks support, distinctness for the joint
fit, and the proposed log enclosures for the decoded observations.
At each positive rational probe $a$, set $z_i=\log x_i$,
$q_i=\exp(a z_i)$ and $y_i=\log(1-q_i)$. Scaled Taylor bounds check
the power enclosures. To validate a box $[l_i,h_i]$ for $y_i$, check
that the upper bound on $\exp(l_i)$ is below the lower bound on
$1-q_i$, and conversely for $h_i$, allowing equality. This checks the
whole input interval at each step. The sums give

$$
G=-\sum_i y_i,\qquad G'=\sum_i z_i q_i/(1-q_i),\qquad
S(a,b)=n/a+\sum_i z_i-(b-1)G'.
$$

| Free shapes | Lean result in `Kumaraswamy.Check` | Acceptance argument |
| --- | --- | --- |
| Both | `certified` | Bracket the root of $S(a,n/G(a))$ by strict signs. The first bracket must fit one rounding cell. Since $n/G$ increases, its two outer endpoint bounds must fit the second cell. |
| Only b | `held_a_certified` | Match the probe to the exact held word. Enclose $n/G(a)$ directly. |
| Only a | `held_b_certified` | Use the exact held word in $S(a,b)$ and bracket its root by strict signs. |

Each theorem derives unique global optimality on the positive parameter
domain and nearest-even rounding of every free coordinate. The held
checks allow constant samples. The theorem hypotheses contain no
transcendence or midpoint-exclusion assumption. Acceptance is sufficient.
Failure can reflect an inadequate witness or an unsupported argument.
These checks use the original unscaled sums. The tail checker below
handles the extreme cases from the [native pilot](../validation/rounding/native/kumar64.md).

**Rounding the first shape too early changes the answer.** For observations
$(3/8,5/8)$ the accepted joint words are `40122425656608cc` and
`402cf8e43a98bced`. Holding the first shape at exactly that rounded word
gives second shape `402cf8e43a98bcee`. The two adjacent second words
each fail the other check.

[Replay](../validation/rounding/replay_kumar.py) uses the existing Arb
verifier for proposed words and brackets, then mpmath at 200 bits for
untrusted witness boxes. Lean checks the boxes with reduction factor 5
and 34 Taylor terms. The fixed test margins are chosen for these samples.
Four joint and ten held checks pass. All 36 adjacent free-word changes
and six corruptions of inputs, probes or the held word fail. To reproduce
in the [cloud Lean setup](../lean/README.md) with the
[Python dependencies](../validation/rounding/README.md), run from the root.

```sh
cd dev/lean
export LEAN_NUM_THREADS=1
lake --packages=/workspace/lean-cloud/packages.json build UnivariateML.Family.KumaraswamyCheck
lake --packages=/workspace/lean-cloud/packages.json env python3 ../validation/rounding/replay_kumar.py
```

Pass `--emit` to inspect the generated Lean checks without running them.

### Lean overflow replay

[The tail checker](../lean/UnivariateML/Family/KumaraswamyOverflow.lean)
proves that the unique real maximum exists even when no finite binary64
word rounds its second coordinate. It compares against the exact last
midpoint, $2^{1024}-2^{970}$. The [binary64 lemma](../lean/UnivariateML/Generic/Binary64Search.lean)
also rules out a finite result at equality, since the virtual successor
is even. The Kumaraswamy overflow checks require strict excess.

At a positive rational probe $a$, check $q_i=x_i^a$ by enclosing

$$
2^{1024}q_i=\exp(a\log x_i+1024\log 2).
$$

Near overflow the shifted exponent can be small even if the original
power is subnormal. When the shifted upper endpoint is nonpositive,
the checker can also use $0\le q_i\le 2^{-1024}$. For any verified
power interval with upper endpoint below one, Lean uses

$$
q_i\le-\log(1-q_i)\le q_i/(1-q_i).
$$

These inequalities follow from $\log t\le t-1$ at $1-q_i$ and its
reciprocal. They avoid approximating a logarithm by subtracting two
nearly equal values. The checker transports the bounds through the same
score and conditional optimum as the ordinary replay.

* For joint overflow, a strictly positive score puts the maximizing
  first shape above the probe. Monotonicity of $n/G(a)$ makes its lower
  bound at the probe a lower bound at the maximum.
* With a held first shape, a probe at or below the exact held value
  suffices. No score evaluation is required for this test.
* For two finite words, require opposite strict score signs and check
  both rounding cells using the whole bracket.

[Replay](../validation/rounding/replay_kumar_overflow.py) reads the
[native fixtures](../validation/rounding/native/kumar64.jsonl). Away
from the transition it chooses a probe with the largest log power near
$-711$. Near the transition it uses an untrusted Arb bracket. Lean checks
the supplied rational boxes against the original binary64 observations.

All 27 joint and four held-first-shape overflow checks passed. Lean
certified both words for nine nearby finite pairs, including the pair
with second word `7fefffffffff95f1`. It rejected all 58 negative checks
covering altered words, corrupted powers, false overflow claims and
incorrect holds. These results apply to accepted certificates. They
do not establish termination for arbitrary samples or verify the native
search code.

From the repository root in the same environment as the finite replay, run

```sh
cd dev/lean
export LEAN_NUM_THREADS=1
lake --packages=/workspace/lean-cloud/packages.json build UnivariateML.Family.KumaraswamyOverflow
lake --packages=/workspace/lean-cloud/packages.json env python3 ../validation/rounding/replay_kumar_overflow.py
```
