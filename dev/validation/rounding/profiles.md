# A residual certificate for Weibull, Gumbel and fixed-threshold Fréchet

[Issue 94](https://github.com/JonasMoss/univariateML/issues/94) ·
[Implementation](profiles.py) · [Checks and timing](check_profiles.py) ·
[Binary64 contract](README.md) · [Original interval oracle](../../research/evaluations/2026-12-21-weibull-rounding/README.md)

Use the research verifier with the original binary64 sample. It can check
an external candidate or generate a pair. The threshold is held throughout
the Fréchet fit. Nothing in this certificate justifies optimizing it.

```python
from profiles import verify

fit = verify([1., 2., 3.], "weibull")
check = verify([1., 2., 3.], "gumbel", candidate=(1.6, 0.7))
shifted = verify([1., 2.], "frechet", mu=-2.**60)
```

Records store original words, held mask, precision schedule, coefficient
enclosures and candidate bits. Check the statistical outcome first. For a
singleton check the joint decision and the rounded domain flag before use.
The reference and this verifier share the global likelihood argument in
the original note. Their numerical enclosures use different algorithms.

## Normalization

Let D be the maximum unnormalized distance in the table, d the distances
divided by D, and s the reciprocal of the original note's t. All valid
nonconstant samples have D positive and d between zero and one.

| Family | Distance at x | Public coefficients at the root |
|---|---|---|
| Gumbel | $x-\min x$ | $\min x-DL,\ Ds$ |
| Weibull | $\log(\max x/x)$ | $1/(Ds),\ (\max x)\exp(DL)$ |
| Fréchet, fixed μ | $\log((x-\mu)/(\min x-\mu))$ | $1/(Ds),\ (\min x-\mu)\exp(-DL)$ |
| Inverse Weibull | Fréchet with μ zero | Same shape and scale |

Use log1p of a nonnegative difference divided by the smaller argument.
In particular, the Fréchet numerator inside log1p is $x-\min x$.
For observations 1 and 2 with μ equal to −2⁶⁰, separately rounded excesses
are identical. The original difference still gives a nonzero width.

## One evaluation of the weighted moments

Use weights proportional to $\exp(-d_i/s)$, with weighted mean E, variance
V and third central moment T of d. Define

$$
F(s)=s-\bar d+E,\qquad L(s)=s\log(\operatorname{mean}\exp(-d_i/s)).
$$

The unique positive root r of F corresponds to the global joint maximum.
Differentiating the weights gives $E'=V/s^2$ and $V'=T/s^2$. Thus

$$
F'=1+V/s^2,\quad F''=T/s^4-2V/s^3,\quad
L'=L/s+E/s,\quad L''=V/s^3.
$$

A safeguarded binary64 Newton iteration only chooses a positive probe s.
Its numerical errors never enter the proof. Evaluate F, F′, L and L′ at
the probe in Arb, reusing total weight and the first two weighted moments.
Take an upper bound R on $|F(s)|$. Since $F'\ge1$, $|r-s|\le R$.
Require $a=s-R>0$. Throughout that interval $|T|\le V\le1/4$ by the unit
range and the variance bound. Taylor's theorem with $B=R^2/(8a^3)$ gives

$$
\left|(r-s)+F(s)/F'(s)\right|\le B(2+1/a),
\qquad
|L(r)-L(s)-L'(s)(r-s)|\le B.
$$

[profiles.py](profiles.py) adds the first symmetric error ball to the Newton
step, then uses this entire displacement enclosure in the second expression.
All transforms, sums, derivatives, error radii and reconstruction steps
use Arb including the original threshold subtraction. This trusts Arb's
outward bounds, exact binary64 conversion and CPython rational rounding.
The #93 Lean result covers the first residual bound. The Taylor bounds,
transform and bit decisions here have written or tested evidence only.

A wide ball or failed positivity check triggers a fresh evaluation at a
new probe or higher precision. The default budget is five probes per
precision from 96 to 3072 bits by doubling. Each new probe needs its own
certificate. Exhaustion is inconclusive. The public enclosures are tested
against exact dyadic cuts, with overflow distinguished from an excluded
finite proposal. An output that rounds to zero may violate the model domain.

## Reproduction and observations

From this directory with python-flint 0.9.0 and mpmath 1.3.0 installed, run

```sh
python3 check_profiles.py
nice -n 10 python3 check_profiles.py --bench
```

The seeded run matched all 188 bisection pairs, including bit signs, and
excluded 752 adjacent incorrect candidates. It checked a permutation of
each sample. The separate 320-bit joint score refinement agreed on 184
pairs. It uses the candidate as a seed and skips four pairs with subnormal
coordinates. This is numerical evidence. Of the 188 fits, 187 used a
single weighted-moment verification pass, excluding proposal and input
transformation work. A Gumbel sample with location near zero escalated
to 192 bits. [Replay records](profiles.jsonl) include that input, its
deliberate 64-bit exhaustion, an excluded proposal, the collapsed-excess
example and two Fréchet overflows. No disagreements remained.

Median elapsed milliseconds for five runs on one seeded sample per size,
CPython 3.12.14, Intel Xeon Platinum 8573C. Each entry includes proposal
and verification for the new method. The baseline is the Python interval
bisection oracle, **not** the package C++ fitter. These measurements are
sensitive to shared CPU load. Production comparisons belong to #97.

| Family | n | Bisection ms | Residual ms | Speedup |
|---|---:|---:|---:|---:|
| Weibull | 10 | 1.800 | 0.192 | 9.4× |
| Gumbel | 10 | 1.968 | 0.148 | 13.3× |
| Fréchet | 10 | 1.700 | 0.136 | 12.5× |
| Weibull | 1,000 | 73.93 | 3.66 | 20.2× |
| Gumbel | 1,000 | 140.36 | 6.79 | 20.7× |
| Fréchet | 1,000 | 138.45 | 7.63 | 18.1× |
| Weibull | 10,000 | 1470.85 | 62.75 | 23.4× |
| Gumbel | 10,000 | 1351.84 | 38.53 | 35.1× |
| Fréchet | 10,000 | 1238.95 | 56.86 | 21.8× |

## Lean Weibull replay

[Weibull.Check.check_correct](../../lean/UnivariateML/Family/WeibullCheck.lean)
takes an accepted Boolean check on original binary64 words to the
nearest-even shape and scale words of the same unique global maximum.
It checks finite, strictly positive and nonconstant data. A failed check
is inconclusive. The witness generator and native fitter can be wrong
without invalidating the implication.

For each proposed log interval, bound the exponential of each endpoint
and compare to the original rational input. The [rational kernel](../../lean/UnivariateML/Generic/RationalExp.lean)
uses a Taylor sum with a proved remainder after division by a positive
integer. It raises the resulting bounds back to that integer power.
For each positive shape probe $k$, repeat this procedure on
$k\log x_i$ to bound $w_i=x_i^k$. The sign test encloses

$$
\sum_i w_i(1/k + \overline{\log x} - \log x_i).
$$

This is the score times a positive weight sum. Check a nonnegative
lower bound at $a$ and a nonpositive upper bound at $b$, both inside
the candidate shape cell. By [power mean monotonicity](../../lean/UnivariateML/Family/WeibullRounding.lean),
the fitted scale lies between the two conditional scales. With positive
scale cell cuts $L,U$, it suffices to prove

$$
nL^a < \sum_i x_i^a, \qquad \sum_i x_i^b < nU^b.
$$

These strict comparisons avoid any claim about scale midpoint exclusion.
The checker can defer at ties, zero lower cuts, overflow or insufficient
precision. It does not prove the native implementation or a uniform
termination bound.

After the [Lean build](README.md), from the repository root with Boost
headers available, run the following. Set `BOOST_INCLUDE` to the directory
containing `boost/` if needed.

```sh
sh dev/validation/rounding/native/build.sh /tmp/profile64
export LEAN_NUM_THREADS=1
export LEAN_PATH="$(cd dev/lean && lake --packages=/workspace/lean-cloud/packages.json env printenv LEAN_PATH)"
python3 dev/validation/rounding/check_weibull.py /tmp/profile64
```

The [driver](check_weibull.py) uses Decimal bisection on $(0,32)$ to
propose two probes and rational boxes on a grid of $10^{-26}$. Lean
checks them with reduction factor 6 and 34 Taylor terms. All four
C++ pairs passed, including repeated observations and values below one.
All 28 negative checks failed acceptance as expected. Each sample tests
the four single-coordinate neighbors, corrupted logs, swapped probes and
corrupted weights. These executable checks are separate from the theorem audit.
