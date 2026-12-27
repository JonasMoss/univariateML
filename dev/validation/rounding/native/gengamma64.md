# Prentice generalized gamma at fixed shape

[Issue #90](https://github.com/JonasMoss/univariateML/issues/90) ·
[Header](gengamma64.hpp) · [Family dossier](../../../../univariateML-cpp/include/cppunivariate/distributions/gengamma/README.md#details)

`gengamma::fit(xs, shape, mu, sigma)` holds a finite binary64 shape
$Q$ and optionally a finite location or a positive finite scale.
The nonempty sample consists of positive finite binary64 observations.
Only free coordinates are returned. The pilot relies on the mathematical
argument below and FLINT Arb enclosures. Selected results have independent Lean checks.

## A single scale bracket

Put $y_i=\log x_i$, $s=\sigma$, $t=Q/s$ and $z_i=t(y_i-\mu)$.
At $Q=0$ the lognormal solution uses the log mean for free location
and the root mean square residual for free scale. For $Q\ne0$ the mean
log likelihood up to constants is

$$
-\log s+\frac{1}{nQ^2}\sum_i(z_i-\exp z_i).
$$

At fixed $s$ this is strictly concave in location. Its unique maximizer
is $m(t)=K(t)/t$ where $K(t)=\log(n^{-1}\sum_i\exp(t y_i))$.
At held location the scale derivative multiplied by $nsQ^2$ is
$\sum_i z_i(\exp z_i-1)-nQ^2$. Each nonzero residual contributes a
strictly decreasing term as scale increases, from infinity to zero.
With every residual zero the likelihood is unbounded at zero scale.
For binary64 inputs this equality requires $\mu=0$ and all $x_i=1$
by the transcendence of the exponential of a nonzero algebraic number.

For joint fitting, constant observations allow scale collapse. Otherwise
substituting $m(t)$ gives the profile derivative times $sQ^2$ as

$$
t(K'(t)-\bar y)-Q^2.
$$

Here $K'$ is the exponentially weighted mean and $K''$ its strictly
positive weighted variance. Since $K'(0)=\bar y$, the first term
increases strictly from zero to infinity as $t$ moves out along either
ray. The limiting weighted mean is the corresponding sample extreme.
Thus the score changes from positive to negative exactly once with
increasing scale. Convexity of $K$ with $K(0)=0$ also makes $m(t)$
increasing in $t$. Evaluating it at the two scale bounds encloses the
location at the **real** optimal scale, independently of scale rounding.

## Numerical evidence

The search first verifies opposite score signs at $2^{-1200}$ and
$2^{2200}$, bisects exponents and then scales. The weighted sums center
at the extreme favored by the tilt. Subtracting one from every weight
in the centered numerator preserves the exact sum because the residuals
from the mean sum to zero. At held location $z_i>1500$ suffices to
declare the score positive since that term exceeds $128 Q^2$ even at
maximum finite shape. Samples over 128 may defer. The precision ladder
ends at 4608 bits with at most that many scale bisections per attempt.
Missing brackets and ambiguous comparisons or rounding cells defer.
A positive scale rounding to zero has `in_domain=false`, as for
$1,1+2^{-52}$ at maximum finite positive $Q$ with both coordinates free.

From this directory with FLINT 3, GMP and Python mpmath installed, run

```sh
g++ -std=c++17 -O2 -Wall -Wextra -fno-fast-math -ffp-contract=off \
  check_gengamma64.cpp -lflint -lgmp -o /tmp/gg90
python3 check_gengamma64.py /tmp/gg90
python3 check_gengamma64.py /tmp/gg90 --campaign
```

The [controls](check_gengamma64.py) use high-precision evaluation of the
original scale score with conditional location substituted and independent
log-scale bisection. Optimized and UBSan builds matched 82 fixed requests
(51 certified, 21 invalid, seven unbounded, two deferred and one overflow)
and all 150 seeded fits certified. The mpmath checks are numerical
regressions, separate from the enclosure argument.


## Lean replay

With [Lean](../README.md) and python-flint available, run

```sh
g++ -std=c++17 -O2 -Wall -Wextra -fno-fast-math -ffp-contract=off check_power_cut.cpp -lflint -lgmp -o /tmp/power90
python3 check_gengamma64.py /tmp/gg90 --lean /tmp/power90
python3 check_gengamma64.py /tmp/gg90 --lean /tmp/power90 --campaign
```

At zero shape the [lognormal adapter](gengamma_zero.py) uses the existing
word checker in the same coordinates. At nonzero shape and held scale
the [location adapter](power_cut.py) checks powers and exponentials for
both signs of shape and location. It also checks zero exactly for all-one
data or an arithmetic mean of one when shape equals scale.

The [profile adapter](gengamma_profile.py) checks the scale score at
both cuts for held location. For joint fits it proposes a tighter
scale bracket with 40 bisections, then encloses the location over that
entire bracket. Lean verifies both signs against exact rational inputs.
It also checks scale collapse for constant joint samples and all-one
samples at held location zero. See the [profile proof](../../../research/arb-exponential-replay.md#prentice-scale-and-joint-certificates).

Lean accepted 200 requests (30 lognormal, 52 strict location brackets,
five exact zeros, 56 held-location and 57 joint checks) and rejected
341 mutations. All 150 seeded requests passed. Strict signs can miss
ties. For nonzero shape the scale and joint driver tests finite estimates
at $2^{-20}\le |Q|\le32$ and handles collapse separately. The smallest
subnormal and largest finite shapes in the fixed controls remain outside
the scale and joint numerical replay. The driver skips nonzero location proposals for
$|Q/s|<2^{-60}$ or $|(Q/s)\log x_i|>1000$ for any observation.
Conversion to rationals and C++ execution are external. See the
[proof notes](../../../research/arb-exponential-replay.md#signed-location-cuts).
