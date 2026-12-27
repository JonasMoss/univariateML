# Normal inverse Gaussian shape and tilt

[Issue #90](https://github.com/JonasMoss/univariateML/issues/90) ·
[Header](nig64.hpp) · [Uniqueness by hold](../../../research/evaluations/2026-11-30-nig-uniq-report.md#hold-masks)

Hold scale $\delta>0$ and location $\mu$. The three calls free shape
$\alpha$, tilt $\beta$ or both, with $\alpha>|\beta|$. These are the
three general uniqueness cases in the linked report. This research
pilot uses FLINT Arb with no numerical Lean replay.

## Profile and comparisons

Put $y_i=x_i-\mu$, $q_i=\sqrt{\delta^2+y_i^2}$, $Y=\sum y_i$,
$D=n\delta$ and $R=\sqrt{D^2+Y^2}$. At fixed shape the tilt-dependent
log likelihood is $\beta Y+D\sqrt{\alpha^2-\beta^2}$. It is strictly
concave with maximizer $\alpha Y/R$ and optimal value $\alpha R$.
The tilt search resolves the sign from $Y$ and compares magnitudes
by squaring. On the binary64 grid the sum needs at most 2163 bits
with a 64-bit sample count. Its square and the sum of two squares
fit in 4608 bits. The adaptive cut comparisons include exact equality.

Write $P(a)=\sum q_i K_0(aq_i)/K_1(aq_i)$. Using
$(zK_1(z))'=-zK_0(z)$, the shape scores with tilt held and profiled are

$$
Da/\sqrt{a^2-\beta^2}-P(a),\qquad R-P(a).
$$

The integral for $K_1(z)/K_0(z)$ is the mean of $\cosh t$ under
weights $\exp(-z\cosh t)$ on the positive half-line. Its derivative
is minus a strictly positive variance. Hence $P$ increases strictly
from zero to $\sum q_i$ by the small and large argument Bessel limits.
Both scores therefore decrease strictly and start positive. For held
tilt the limiting score is negative unless every residual vanishes.
For profiled tilt strict convexity of the radial norm as a function
of residual gives $\sum q_i>R$ unless the data are constant. In the
exceptional cases the linear terms cancel and the log likelihood grows
as $(n/2)\log a+O(1)$ by the large argument expansion.

The [word search](arbsearch64.hpp) compares the shape directly at
binary64 midpoints using exponentially scaled Bessel functions. For
the joint tilt, transform its cut $t$ to $a=tR/Y$ and reverse the
comparison for negative $Y$. Zero total gives zero tilt. This avoids
using an already rounded shape. Independent nearest-even rounding can
give $|\beta|=\alpha$ at the returned words, flagged by
`in_domain=false`. The shape and joint calls defer beyond 64 data.
Unresolved signs after 4608 bits defer.

## Reproduction

From this directory with FLINT 3, GMP and mpmath installed

```sh
g++ -std=c++17 -O2 -Wall -Wextra -fno-fast-math -ffp-contract=off \
  check_nigslash64.cpp -lflint -lgmp -o /tmp/nigslash
python3 check_nigslash64.py /tmp/nigslash
python3 check_nigslash64.py /tmp/nigslash --campaign
```

The [joint driver](check_nigslash64.py) covers 88 fixed requests across
NIG and slash. NIG contributes 46 fixed and 60 seeded requests. The
controls use fractions for tilt and the alternative Bessel derivative
$K_1'=-(K_0+K_2)/2$ at 224 bits. Optimized and UBSan builds matched
the fixed checks and certified every seeded fit.
