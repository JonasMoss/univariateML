# Fixed kernels, quantile limits and elementary count laws

[Law inventory](README.md) · [Convergence rules](topology.md) ·
[Single-coordinate GEV and GPD fits](extra-extremes.md)

These are the remaining 32 base families. Include every ordinary member
on the specified slice. In the rules below **an operation on a coefficient
requires it to be free**, unless it is already held at exactly the stated
finite value. In particular a limit at zero from positive scales, or a
divergence of a shape, is impossible with that coordinate fixed. A free
finite location in a limiting law can be chosen arbitrarily unless a
relation is specified. Take subsequences in the extended parameters.
The conclusions are about probability laws on the original line, with
zero and other finite endpoints included.

## Fixed kernels and transformations

For $X=m+sZ$, $s>0$, fixed nonconstant $Z$, the only additional laws
are point masses at the limiting location when $s\to0$. This follows
by [affine convergence of types](topology.md#two-elementary-rules-for-reading-the-classifications).
Thus holding positive scale precludes collapse.

| Families | Location | Multiplier |
|---|---|---|
| cauchy, logis | location | scale |
| norm | mean | sd |
| laplace, gumbel, hcauchy, hnorm, slash | mu | sigma |
| exp | 0 | reciprocal rate |
| invexp | 0 | scale |
| rayleigh | 0 | sigma |
| unif | min | max minus min |

For uniform either endpoint may move to the other. All held endpoints
must equal the collapse point. Each listed collapse is attained in the
limit by shrinking the multiplier to zero.

For **lnorm, llogis, weibull, invweibull** use $X=\exp(m+sZ)$.
The first uses meanlog, sdlog and standard normal $Z$. The others
use log scale, reciprocal shape and respectively a standard logistic,
the log of a unit exponential and its negative. Each $Z$ has unbounded
support in both directions. For finite limiting $s$, finite $m$ gives
the ordinary law or $\delta_{\exp m}$ at $s=0$, while $m\to-\infty$
gives $\delta_0$. For $s\to\infty$ a tight subsequence must have
$m/s\to-\infty$, else a fixed upper quantile escapes. Thus only
$\delta_0$ is added in this case. In total zero requires free location
on the log scale and positive atoms require free multiplier on that
scale. These are all attained by the finite-$s$ paths just given.

For **logitnorm**, $X=\operatorname{logit}^{-1}(\mu+\sigma Z)$ with
$Z$ standard normal. At bounded scale the same finite-parameter
and interior point rules apply. Diverging location gives the endpoint
zero or one. At $\sigma\to\infty$ take $\mu/\sigma\to c$ extended.
The limiting law is Bernoulli with upper mass $\Phi(c)$ by the common
normal coupling. A held location gives just the fair pair in this
case. Free location and scale allow every pair, including the atoms.
The nontrivial pairs are missing in the density-based pointwise map.
They are singular to every fitted law, even the sequences realizing
them weakly.

## Power laws on the log axis

Use independent exponential variables of mean one below.

* **pareto** has $\log X=\log b+E/a$. **power** has
  $\log X=\log\alpha-E/\beta$. A diverging rate collapses at the
  limiting positive endpoint. With endpoint free, shrinking it to
  zero gives $\delta_0$. With endpoint held, zero is also available
  for power by taking $\beta\to0$, but unavailable for Pareto.
  Indeed if the log multiplier diverges, divide by it and extract
  the normalized location. A positive part in the limit violates
  tightness, and in every other tight case $X\to0$ in probability
  by continuity of the exponential variable. Finite log multipliers
  have the classification above.
* **dblpareto** has $\log X=\log b+E_R/r-E_L/l$ with rates
  $r=\text{right_rate}$ and $l=\text{left_rate}$. To see this,
  integrate the product of the two exponential densities over their
  common positive component. Normalize by the larger of the two
  reciprocal rates. The normalized noise always has a subsequential
  continuous nonconstant limit, possibly one-sided. Hence a diverging
  multiplier can only add $\delta_0$ by the same argument. With held
  $b$ this requires $l\to0$ along a subsequence and is realized with
  $r$ fixed. Free $b$ always permits zero. A positive atom requires
  both rates diverging and is then at the limiting $b$. For bounded
  reciprocal rates the only new nonconstant laws are Pareto ($l\to
  \infty$, $r$ finite positive) and power ($r\to\infty$, $l$ finite
  positive), with the surviving rate and kink respecting holds.

**Additional global decisions.** The last two faces also occur with
the kink held, absent from the corresponding pointwise rows. At Pareto
truth, almost surely every log observation lies above the held log kink.
Relative to the sharp density with the same right rate the likelihood
ratio is exactly $(l/(l+r))^n<1$. Thus the closed global maximum always
selects the Pareto face. If $r$ is free it is the reciprocal of the mean
log excess, with centered root-$n$ Gaussian error of variance $r_0^2$
by the CLT. Otherwise it is fixed. Reflection proves the power case.
There is no ordinary finite maximum at either face.

## Exponential excess and inverse excess

For **pareto2** write $X=\mu+b(\exp(E/k)-1)$ in threshold, scale
and shape order. For **lomax** take $\mu=0$, $b=1/\lambda$ and
$k=\kappa$. For **invpareto** use $X=b/(\exp(E/k)-1)$ with $b$
the reported scale. These representations follow by inverting the CDF.

* At finite positive limiting $k$ use the fixed limiting kernel.
  The only collapse is at $\mu$ (zero for the inverse) by $b\to0$.
* At $k\to\infty$, $k(\exp(E/k)-1)\to E$ almost surely.
  Use the affine rule with multiplier $b/k$ for the direct excess,
  or $bk$ for its inverse. A finite positive limit gives the shifted
  exponential or inverse exponential exactly when both $b,k$ are free.
  A vanishing multiplier collapses at the threshold or at zero.
* At $k\to0$, ratios of the larger to the smaller of any two
  distinct fixed positive excess quantiles tend to infinity, also
  after inversion with order reversed. Tightness bounds the difference
  of the two quantiles even for varying $\mu$. Hence the smaller
  excess quantile tends to zero. This applies to every interior
  quantile and forces collapse, with $\mu$ converging to its location.
  With $b$ held this is impossible in the direct model, automatic
  in the inverse. With free $b$ one can already collapse at fixed shape.

Thus in every model a point at the allowed location is possible if and
only if at least one of scale and shape is free. In the all-free
Pareto II fit a shifted exponential truth was missing as a face.
Its unrestricted likelihood is unbounded. For each fixed sample bring
$\mu$ to its minimum from below with gap $b\downarrow0$ and take
$k=1/|\log b|$. A minimum contributes order $k/b$ and each other
observation order $k$, proving the claim.

## Extreme-value coordinates

For **gev** and **gpd** take respectively $Z$ standard Gumbel and unit
exponential. The quantile representation is
$$
 X=\mu+\sigma\,\{\exp(\xi Z)-1\}/\xi ,
$$
using $Z$ at zero shape. For all finite shape limits the kernel converges
by continuity and is nonconstant, so only collapse at $\mu$ with free
scale is new. The fitted free ranges are $[-1,1]$ and $[-1,\infty)$
respectively. For the unbounded upper shape limit, any three ordered
fixed quantiles of $Z$ give a ratio of first to second adjacent spacings
tending to zero. Tightness forces the smaller spacing to vanish, hence
only point limits. For GEV this argument holds also in the mathematical
extension to either infinite shape (reverse spacings for negative shape).
At a fixed positive $Z$ the distance from $\mu$ is at most a vanishing
multiple of the distance to a larger quantile as $\xi\to+\infty$.
For GEV with $\xi\to-\infty$ use a negative $Z$ and a smaller quantile.
So the location must converge to the point and fixed scale is impossible
in these cases. A held finite shape beyond the free range uses the same
fixed-kernel rule. For GPD an unrestricted negative infinity extension
would flatten all positive $Z$ toward $\mu+\sigma/|\xi|$, but is
excluded by the fitted bound.

For **frechet**, $X=\mu+\sigma\exp(Z/\lambda)$ with $Z$ Gumbel.
At finite positive limiting shape the affine rule applies, and
$\lambda\downarrow0$ gives just the large-positive-shape spacing
argument above, possible in the fitted problem only with threshold
held. At $\lambda\to\infty$ use
$$
 X=(\mu+\sigma)+(\sigma/\lambda)
       \{\lambda(\exp(Z/\lambda)-1)\}.
$$
The braces converge to $Z$. Hence a nonconstant Gumbel requires all
three coefficients free, and every Gumbel is realized by fixing the
new location and multiplier. To list all atoms take the union of
the following rules.

* Free scale allows the limiting $\mu$ by shrinking scale at fixed shape.
* Free $\lambda$ allows the limiting $\mu+\sigma$ for any finite
  $\mu\in\mathbb R$, $\sigma>0$ respecting the holds. Take $\lambda\to\infty$. With both free, possible
  cancellation to any finite location adds nothing to this list.

In particular with only threshold free no point is possible. The
[fitted shape bounds](../asymptotics-coverage/gev.md),
[Fréchet transfer](../asymptotics-coverage/frechet.md) and
[lower-end jump proof](../asymptotics-coverage/jump.md) refine the
corresponding broad pointwise rows.

## Triangular endpoints

For **triang** standardize to $[0,1]$, with relative mode
$t=(c-a)/(b-a)\in[0,1]$. At every limiting $t$ the standardized
laws converge by bounded density convergence including the two
one-sided triangles. Hence $a$ and $b-a$ stay bounded under tightness.
Only atoms can be new, at a common limit of all three coordinates.
They are possible exactly when all held coefficients agree there
(vacuous with no holds). Approach with shrinking widths and admissible
mode. At positive width the support and maximum identify the three
parameters.

The inventory's two mode faces should also be read when **the mode
is held**. At true $c=a$ all observations almost surely exceed $c$.
With $c$ fixed, for each $b$ the only dependence of likelihood on a
free $a\le c$ is through $(b-a)^{-n}$. Thus $\hat a=c$ exactly.
With $a=c$ held or so fitted, the remaining model is a scaled
Beta$(1,2)$ on $[c,b]$. For fitted $b$,
$\sqrt{n\log n}(\hat b-b_0)/(b_0-c)$ tends to standard normal by
the [one-edge theorem](../asymptotics-coverage/beta.md#one-theorem-for-24-rows).
Omit fixed coordinates. Reflect for $c=b$. This includes holds forcing
one endpoint to equal the mode.

## Five remaining count laws

* **pois** and **skellam** are closed with their nonnegative rates.
  The modulus of the characteristic function is $\exp[-T(1-\cos t)]$
  for the single rate or the sum of the two rates. Diverging $T$
  precludes a continuous limiting characteristic function at zero.
  At bounded rates the mean and variance identify the coordinates.
  At two zero Skellam rates the sample is all zero and the unique
  maximizing law is the zero atom. If just one rate is held at zero,
  the other is fitted by the ordinary Poisson sample mean after
  reflection if needed, with root-$n$ variance equal to that rate
  at positive truth.
* **lgser**, **zeta**, **yulesimon** add only $\delta_1$ as
  $\theta\to0$, $s\to\infty$, $\rho\to\infty$ respectively, by their
  mass at one. At the opposite ends $\theta\to1$, $s\to1$ from above,
  $\rho\to0$ each fixed mass tends to zero by the normalizers or the
  beta integral at fixed count. No probability remains at those ends.

All finite kernels here are identifiable on their indicated supports.
For the shape families use the tail exponent, the finite endpoints or
the quantile representation. In particular the second derivative divided
by the first in the extreme-value quantile coordinate is $\xi$. For the
double Pareto use the two slopes on the log axis. For the three
positive-count series the first adjacent ratio is strictly monotone
in the parameter.
