# Standardized skew Student at fixed degrees of freedom and skew

[Issue #90](https://github.com/JonasMoss/univariateML/issues/90) ·
[Header](sstd64.hpp) · [Dossier](../../../../univariateML-cpp/include/cppunivariate/distributions/sstd/README.md#held-shape-scalar-certificates)

A separate [Lean check](skew_gamma.md) verifies rounding of the standardized half-Student moment.

The pilot estimates public mean $M$, standard deviation $S$ or both,
holding $\nu>2$ and $\xi>0$. All three configurations have restrictions.
The dossier gives counterexamples to unrestricted conditional uniqueness.
The arguments below and FLINT Arb enclosures supply the checks. There is
no numerical Lean replay for the fitted coefficients.

Write $h=m_u$ and $d=s_u$ for the standardized core mean and SD in
the dossier. At $z=(x-M)d/S+h$ let $c=\sqrt{\nu-2}\,\xi^{\operatorname{sign}(z)}$
on each open side and use either width at zero. Up to constants,

$$
\ell=-n\log S-\frac{\nu+1}{2}\sum\log(1+z^2/c^2).
$$

Each log kernel has continuous derivative $-(\nu+1)z/(c^2+z^2)$
and is strictly concave between the negative left width and positive
right width. This interval contains zero even though the second
derivative there can jump.

## Scalar checks

At held SD every stationary mean lies between $\min x+Sh/d$ and
$\max x+Sh/d$ by the score signs. Require the range times $d/S$ to
be smaller than both widths, giving strict concavity across this
whole interval. For equal counts of two levels at unit skew, the
product of the two quadratic denominators is a quadratic in the
squared distance from their midpoint. Its minimum occurs at squared
distance $\max(0,((\max x-\min x)/2)^2-S^2(\nu-2))$. Return both
rounded means when positive, including $\pm\sqrt3$ for $(-2,2)$ at
$S=1$, $\nu=3$.

At held mean let $k$ count matches. The likelihood as $S$ vanishes
is asymptotic to a positive constant times $S^{(\nu+1)(n-k)-n}$.
A negative exponent gives divergence. At unit skew the scaled SD score

$$
(\nu+1)\sum z(z-h)/(c^2+z^2)-n
$$

decreases strictly for any nonzero residual, so equality in the
collapse test gives an unattained supremum. Other equality cases defer.

With positive collapse exponent a maximum exists since both scale tails
lose. For nonunit skew put $D=|h|/c(h)$ and require
$n(2/(\nu+1)+D)<1$. Each summand is at least
$z^2/(c^2+z^2)-D/2$ because only an offset of matching sign reduces
the term. Any $|z|\ge c$ therefore makes the score strictly positive.
All stationary points lie in the common strict concavity interval in
inverse SD, hence only one exists.

## Joint check

Set $R=\max x-\min x$. Constant samples give unbounded likelihood.
Otherwise require the smaller extreme multiplicity $k$ to satisfy
$(\nu+1)k\ge 2n$. As $S$ vanishes, at least one extreme level has
distance at least $R/2$ from the kernel mode. Its factors bound the
likelihood by $O(S^{(\nu+1)k-n})$, uniformly in location. Large SD
and unbounded location at bounded positive SD also lose.

Write $y=(x-\min x)/R$, $z=u+b y$, $b=Rd/S$. At a stationary point
the mode lies strictly between the extremes. Taking the derivative
along simultaneous dilation of $(u,b)$ gives

$$
(\nu+1)\sum z^2/(c^2+z^2)=n.
$$

If any residual reaches its width the corresponding extreme contributes
at least $k/2$ to the sum, with strictly positive contribution from the
opposite extreme. This contradicts the equation. Hence all stationary
points lie in one convex region of strict concavity from the kernels
and $n\log b$. This proves uniqueness. A [Krawczyk inclusion](arb64.hpp)
certifies the root. The image uses
$M=\min x+(h-u)R/b$ and $S=dR/b$ before rounding. Boxes crossing
a kernel join use the hull of both one-sided curvatures, which bounds
the gradient differences by integration along segments.

## Validation

Scalar comparisons use exact dyadic cuts with nearest-even ties.
Ambiguous comparisons, failed inclusion and unsupported samples defer.
The limits are 128 observations, 4608 bits and 100 joint steps per
precision. Rounded zero SD gives `in_domain=false`.

From this directory with FLINT 3, GMP and mpmath available, run

```sh
g++ -std=c++17 -O2 -Wall -Wextra -fno-fast-math -ffp-contract=off \
  check_sstd64.cpp -lflint -lgmp -o /tmp/sstd90
python3 check_sstd64.py /tmp/sstd90
python3 check_sstd64.py /tmp/sstd90 --campaign
```

Optimized and UBSan builds matched 43 fixed cases (ten unique, one tied,
22 invalid, seven deferred, two unbounded and one unattained) and all
144 seeded fits certified. The [controls](check_sstd64.py) differentiate
the public log likelihood at 384 bits and check scalar cuts or refine
joint estimates in rescaled coordinates.
