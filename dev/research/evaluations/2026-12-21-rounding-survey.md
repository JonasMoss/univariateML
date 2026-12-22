# Which MLEs could we round correctly?

Inventory of the 88 base families at ea2a97166. Use the **all-free** row
in the [existence atlas](../existence-atlas/atlas.csv) and its stated
fitting domain. The atlas includes 87 fitting rows and one density-only
row (pgw). Each ID below occurs once in the inventory. The groups are
research judgments about a route to verification. The atlas supplies
the existence and multiplicity evidence, not a rounding guarantee.
Consult the [family dossiers](../../../univariateML-cpp/include/cppunivariate/distributions/)
for the parameterizations. No truncation or zero modifiers are counted.

Take finite binary data as exact rationals, with exact integer counts.
The target is nearest-even rounding of each public free coefficient.
Preserve integer parameters exactly. First classify attainment and return
the maximizing set when it is not a singleton. Round isolated solutions
separately and describe continua by their defining data. A rounded value
can be outside the parameter domain. Report that separately. Log likelihood
and downstream distribution functions are separate rounding problems.

## Inventory

| IDs | Count | Verification route and main obstacle |
|---|---:|---|
| exp geom hnorm invexp invgauss norm pois rayleigh dunif unif | 10 | Exact rational sums, extrema and square roots. Compare squares against dyadic midpoints for square roots. Reciprocal sums can have enormous denominators. |
| laplace dlaplace | 2 | Median interval or integer medians, common scale from absolute deviations. Return the set even when a conventional center is easy to round. |
| cauchy hcauchy yulesimon pig | 4 | Algebraic score equations. Use fast sign or root tests first. Preserve the Cauchy arc and PIG zero-data exception. |
| triang snorm | 2 | Algebraic profile comparisons, including tied winners. Standardized skew-normal output needs an extra conversion involving π. |
| pareto power lgser nbinom gompertz gumbel logis | 7 | Logarithms or exponentials, with arguments below for deciding exact midpoint ties. Need rigorous elementary function bounds. |
| weibull invweibull llogis kumar lnorm logitnorm | 6 | Direct interval routes. Some coordinates have harder midpoint questions. A transform must retain the input uncertainty all the way to public output. |
| gamma invgamma lgamma naka beta | 5 | Reuse Gamma or Beta score geometry. Include reciprocal, log or square transforms in the enclosure. Digamma errors and nearly constant samples are critical. |
| dnorm dgamma dweibull cmp zeta | 5 | Unique in the identifiable attained regime. Need rigorous interval probabilities, special functions or tails. The first three require integer range at least two. CMP has a zero-data exception. |
| binom hyper nhyper | 3 | Exact rational comparisons and finite reductions, including any winning rays. Potentially enormous integer searches. |
| bbinom cmb | 2 | Separate fixed-size certification from unknown-size comparisons. The fitted NB comparison for beta-binomial and cross-size comparisons for capped CMB need special care. |
| dblpareto lomax invpareto paralogis invparalogis ht pgw | 7 | Structured candidate enumeration or ordered profile analysis. Need global height and face comparisons. PGW is atlas-only for fitting. |
| foldnorm sgomp skellam | 3 | Attainment on nonconstant valid data, even on constants for Skellam. General unconditional pointwise uniqueness is a separate issue. |
| betapr burr invburr expweibull frechet gb2 gengamma gev trgamma invtrgamma | 10 | Profile against other branches and limit laws. Use fitted restrictions where applicable. Almost-everywhere uniqueness cannot decide a given binary sample. |
| bhatt bnbinom emg ged huber lst nig sged slash sn sstd st std tlambda | 14 | Global comparisons, collapse or boundary analysis. A local score certificate alone is insufficient. |
| fatigue fpareto genbeta gpd nsbeta pareto2 pareto3 pareto4 | 8 | Atlas records no attained all-free maximum on the unrestricted domain. Return the failure classification. Held parameters can change the answer entirely. |

The first seven rows (36 families) are the shortlist for reusable numerical
methods. The first five (25) also have routes to exact decisions in
principle, including set-valued answers. Three further integer searches
have exact routes. None of these counts measures implementation readiness
or establishes impossibility for the remaining rows.

## Exact decisions hidden inside complicated models

* **Cauchy.** With every multiplicity below half, the joint maximum is
  unique. For observations at two equally frequent levels it is the
  upper semicircle on their diameter, excluding its endpoints. Otherwise
  there is no finite fit. The ordinary likelihood with the common power
  of π removed is rational in location and positive scale. Clearing
  positive denominators gives a real closed field decision for the global
  maximum and either side of every dyadic cut. This also works for a
  multimodal location fit with scale held. A practical solver should try
  interval certification before real algebraic elimination.
* **Poisson–inverse Gaussian.** For positive mean the sample mean is the
  fitted mean. Compare exact variance (divisor n) with mean. Strict
  overdispersion gives a finite fit, otherwise the Poisson supremum.
  In the [shape profile](../../../univariateML-cpp/include/cppunivariate/distributions/pig/README.md#shape-profile-certificate)
  the half-integer Bessel functions reduce to finite polynomials. The
  log mass is linear plus logs of positive rational functions of w, so
  its derivative is rational. A rational shape midpoint maps to a
  quadratic algebraic w. Strict concavity makes **one exact sign** enough
  to decide the cut, even for equality. Large counts can make this costly.
* **Yule–Simon.** The log-shape score is
  $n-\sum_i\sum_{j=1}^{x_i}\rho/(\rho+j)$. Strict decrease and rational
  arithmetic decide every midpoint when some count exceeds one.
* **Triangular and Fernández–Steel skew-normal.** Triangular likelihood
  is piecewise rational. For snorm the profiled criterion is
  $(A^{1/3}+B^{1/3})^3$ for the two sums of squared deviations. The
  [dossier](../../../univariateML-cpp/include/cppunivariate/distributions/snorm/README.md)
  reduces stationary modes to degree at most seven per gap. Compare
  algebraic values including endpoints, rejecting extraneous roots.
  Side scales are algebraic. Mean and variance then involve algebraic
  expressions in $1/\sqrt{\pi}$. Test identities symbolically, using
  transcendence of π, and refine intervals for all remaining signs.
* **Integer searches.** At fixed binomial size, profiled probability is
  rational. Hypergeometric and negative hypergeometric probabilities
  are rational too. The hard input is the atlas reduction that covers
  the unbounded integer domain. Never infer exhaustion from a search cap.

## Midpoint tests for elementary transcendental fits

These are written arguments for nondegenerate interior fits. They need
independent review. They give no uniform precision bound.

**Negative binomial.** At positive mean $m$ the finite joint fit exists
exactly under strict overdispersion. For size $r$ the score equation is

$$
\frac1n\sum_i\sum_{j=0}^{x_i-1}\frac1{r+j}=\log(1+m/r).
$$

An algebraic positive r would make the left algebraic and the right
transcendental by Hermite–Lindemann. The fitted probability $r/(r+m)$
is therefore transcendental too. Both cuts reduce to size comparisons.
The atlas uniqueness proof supplies the sign orientation. For log-series
the analogous equation is $-\log(1-p)=p/[m(1-p)]$. Pareto and power
shapes are reciprocals of means of logs of rational ratios, hence
transcendental by taking the product. Endpoints are observed values.

**Gompertz.** Check nonconstancy and $\overline{x^2}<2\bar x^2$ exactly.
Let $E(b)=\operatorname{mean}\exp(bx_i)$. Then
$a=b/(E-1)$ and $E'=(1/b+\bar x)(E-1)$. Algebraic positive b is impossible
by Lindemann–Weierstrass, grouping equal exponents (the constant term
is nonzero). For rational data choose $h>0$ rational with all $x_i/h$
integers. If a were algebraic then
$E'-\bar x(E-1)=1/a$ would be a nonconstant polynomial equation in
$z=\exp(bh)$ with algebraic coefficients. The largest level has nonzero
coefficient. Thus z and then $b=a(E-1)$ would be algebraic, impossible.
Both public coefficients avoid all dyadic ties.

**Gumbel.** See the [profile and midpoint argument](2026-12-21-weibull-rounding/README.md).
The same note covers Weibull and inverse Weibull. Shape ties there are
excluded unconditionally. The argument for scale uses real Schanuel.

### Logistic has a decidable symmetry exception

Let $s>0$ be the scale, $m$ the location, $c=1/s$ and
$T_i=\tanh(c(x_i-m)/2)$. The score equations are

$$
\sum_i T_i=0,\qquad \sum_i x_i T_i=n s.
$$

For nonconstant rational data take rational $h>0$ with $x_i=h j_i$,
$j_i$ integers. Put $z=\exp(hc)$ and $v=\exp(cm)$, so
$T_i=(z^{j_i}-v)/(z^{j_i}+v)$. For every $z>1$ there is exactly one
positive v solving the first equation by strict monotonicity. Along
this curve $\sum x_i T_i$ strictly increases with c. Indeed with
$w_i=(1-T_i^2)/2$ the derivative is
$\sum w_i(x_i-\bar x_w)^2>0$, by differentiating the first equation
to eliminate the derivative of $\log v$.

If the fitted s were algebraic, these two rational equations with
$z>1,v>0$ would therefore define a singleton over the real algebraic
numbers. By real closed field elimination its coordinates are algebraic.
But $z=\exp(h/s)$ is transcendental. Thus **scale is transcendental**.

If the fitted m is rational, instead take h so $(x_i-m)/h$ are integers.
The first score is now a rational function of z alone. Unless it is
identically zero, z is algebraic and the second score makes s algebraic,
a contradiction. Identity holds exactly for reflection symmetry about m.
To see necessity, group opposite distances. For the smallest unbalanced
positive integer distance j, the coefficient of $z^{-j}$ at infinity
is minus twice its signed count imbalance. This cannot vanish. Conversely
symmetry forces m by uniqueness. Check the candidate center from the
extremes and compare reflected multiplicities using exact arithmetic.
This handles an adjacent-float pair and also exact zero, where interval
refinement alone can leave an ambiguous signed zero.

For **log-logistic**, rational positive shape would give algebraic
$x_i^{\text{shape}}$ and hence algebraic v by the location equation
on log data. The second score would express a nonzero rational as a
linear form in logs of algebraic numbers with algebraic coefficients,
contrary to Baker's theorem. Scale is a separate question. Multiplicative
symmetry (paired products constant) gives the geometric center exactly.
The rational-grid proof for logistic does not carry over to arbitrary logs.
The [held-shape argument](../transcendence/asymmetric-rounding.md)
establishes necessity under real Schanuel.

## Other useful verifier designs

* [Kumaraswamy](../../../univariateML-cpp/include/cppunivariate/distributions/kumar/README.md)
  has a strictly concave scalar profile and increasing reconstruction
  $b(a)=n/\sum_i[-\log(1-x_i^a)]$. One bracket encloses both shapes.
  Near an endpoint use stable log and exponential differences.
* For lognormal and logit-normal the location is the log of a rational
  product divided by n. Test equality to zero exactly. Standard deviation
  involves a quadratic form in logs. Closed form alone gives no general
  exact tie test for it.
* Discretized Weibull has a strictly concave joint fit after transformation.
  Discretized normal and gamma need enclosures of bin probabilities and
  derivatives. The gamma dossier gives uniqueness via stationary-point
  curvature. Strict concavity of every discretized likelihood is unnecessary.
* For CMP and zeta use certified tail bounds for the score and derivatives.
  For a global search, retain all unresolved candidate boxes and upper
  bounds for exits. A certified local maximum plus a strict global gap
  suffices on a particular sample, even in a family admitting ties.
  [Exact comparisons](../transcendence/README.md) and
  [ordered Pareto profiles](2026-12-16-pareto-peaks.md) describe why
  general termination can be much harder.

## What holding one coefficient buys

These are selected atlas masks, outside the counts above.

| Family and hold | Opportunity |
|---|---|
| bbinom, known size at least two | With an interior count and strict overdispersion relative to binomial, the unique stationary pair is algebraic. Integer rising factorials turn the likelihood into a rational function. |
| fatigue, fixed mu | Unique on nonconstant strictly positive excesses. Profiling the shape leaves an algebraic score. |
| frechet, fixed mu | Inverse Weibull on positive excesses. Subtract the threshold in enclosing arithmetic. |
| pareto3, fixed min | Log-logistic on positive excesses with the appropriate public parameter conversion. |
| betapr, fixed scale | Beta on the transformed ratios. Both base shapes free. |
| burr and invburr, fixed shape1 | Unique on nonconstant positive samples. Recheck reconstruction in the public parameterization. |
| std, fixed nu above two | With largest atom count k, unique precisely for $k<\nu(n-k)$. Fixed rational df also permits algebraic likelihood comparisons after clearing powers. |
| lst, fixed df at least one | Same strict atom test gives uniqueness. At df one include the balanced Cauchy arc. Below one the atlas has a reflected two-winner example. |
| gengamma, fixed Q | Unique on nonconstant positive data. Handle the lognormal seam separately. |
| trgamma, fixed shape1 or shape2 | Either single shape hold gives uniqueness on nonconstant positive samples. |

A good first comparison would use Yule–Simon as an exact scalar control,
PIG for an algebraic fallback, logistic for the symmetry-aware two-dimensional
case, Kumaraswamy for monotone reconstruction and triangular for multiple
winners. Measure rejection of incorrect adjacent floats, unresolved rates,
fallback precision and runtime separately. None of these tests substitutes
for a bound on the arithmetic used by the verifier.
