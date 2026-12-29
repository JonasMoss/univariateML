# Variance-gamma location, from a pole to a regular score

[Finite-sample correction #153](https://github.com/JonasMoss/univariateML/issues/153)
· [Coverage #151](https://github.com/JonasMoss/univariateML/issues/151)
· [Original family note](2026-12-28-vg.md)
· [Dossier](../../../univariateML-cpp/include/cppunivariate/distributions/vg/README.md)

Use the public variance-gamma law on the real line. Write $p=\lambda$,
$r=\alpha-\beta$, $s=\alpha+\beta$, $y=x-\mu$. The [mixture proof](2026-12-28-vg.md)
gives $X=\mu+G_r-G_s$ for independent gamma variables of shape $p$
and rates $r,s>0$. Holding $\alpha$ fixes their **sum**, and holding
$\beta$ fixes their **difference**. All results concern exact real
arithmetic unless identified as software checks.

## A second unbounded likelihood

For $p\le1/2$ the [integral at the center](2026-12-28-vg.md#the-spike)
diverges. With both location and index free, moving $p$ down to $1/2$
at an observation already makes the likelihood unbounded, under any
holds on the rates. Fixing $1/2<p<1$ gives a finite density at every
point of every ordinary member. A different divergence remains.

**If both rate coordinates are free and the location can be placed at
either sample extreme, every fixed index below one gives unbounded
likelihood.** This includes a held location equal to an extreme.
For $1/2<p<1$ put $\mu=\min_i x_i$, fix $r>0$ and let $s\to\infty$.
At the center,
$$
f(0)=\frac{(rs)^p\Gamma(2p-1)}{\Gamma(p)^2(r+s)^{2p-1}}
\sim\frac{r^p\Gamma(2p-1)}{\Gamma(p)^2}s^{1-p}.
$$
For $y>0$ the density is $E[g_r(y+G_s)]$, where $g_r$ is the gamma
density of rate $r$. It tends to $g_r(y)>0$ by bounded continuity on
$[y,\infty)$. With $m$ hits the joint likelihood therefore grows like
a positive constant times $s^{m(1-p)}$. Reflection handles the maximum.
At one the factor stays finite. The [one-sided exponential comparison](2026-12-28-vg.md#conditional-curvature)
is a different decision. If a held location has observations on both
sides, this particular path loses exponentially on the wrong side.

## Finite cusp fits

Assume $1/2<p<1$ and free location. Keep at least one of $\alpha,\beta$
fixed. The [strict log convexity argument](2026-12-28-vg.md#conditional-curvature)
restricts location to distinct data values, including for joint fitting.
Indeed the log density decreases strictly away from its center on both
sides. Between observations the log likelihood is strictly convex.

For any candidate location the remaining optimization is as follows.

* At fixed $\alpha$, free $\beta$ has the unique tilt root in the
  original note. With both held there is just a likelihood evaluation.
* At fixed $\beta$, free $\alpha$ has a unique solution on nonconstant
  data. Write $\nu=p-1/2$ and $g(z)=C_p z^\nu K_\nu(z)$, the symmetric
  standardized density at distance $z$, extended continuously at zero.
  In $t=\log\alpha$ a contribution is
  $$
  t+p\log(1-\beta^2 e^{-2t})+\beta y+\log g(e^t|y|).
  $$
  For positive distance the last term is strictly concave. Indeed
  $K_\nu(e^v)$ is half the integral over the real line of
  $\exp(\nu u-(e^{v+u}+e^{v-u})/2)$. The integrand is jointly
  log concave, so its integral is log concave by Prékopa's theorem.
  The resulting analytic function of $v$ after taking logs cannot be
  affine on any interval by the exponential tail. Its second derivative
  is in fact negative. For $z>0$ put $q=-\partial_v\log g(e^v)$,
  $z=e^v$. The Bessel equation gives
  $\partial_v q=q^2+2\nu q-z^2$. Concavity gives $\partial_v q\ge0$.
  At any zero its derivative would be $-2z^2<0$, impossible.
  At zero distance the term is constant. The other nonlinear term is
  concave. The objective tends to minus infinity at both ends of
  $\alpha>|\beta|$, using the exponential tail at any nonzero residual.
  This also shows that constants give unboundedness at their common
  location if $\alpha$ is free, since then every residual can vanish.

Thus a nonconstant sample attains. Constants with $\alpha$ held also
attain uniquely at their common value (and zero tilt if free).
Every other maximizing set consists exactly of the highest scoring
knots with their corresponding nuisance values. The criterion requires
exact score comparisons. A completed numerical search does not by
itself certify those comparisons.

### Ties at two levels

With equal counts at two values $l<h$, reflection leaves the radial
part unchanged. A held positive tilt selects $l$ and a negative one
selects $h$, even if $\alpha$ is profiled. A held zero tilt gives both
knots. If tilt is free and $\alpha$ held, the optima have opposite
tilts and tie. The set consists of **two points**. The open interval
between them loses strictly. At $p=1$ the corresponding symmetric
Laplace fit instead includes the whole median interval.

For unequal counts and zero tilt, the more frequent value wins
pointwise in $\alpha$ since the radial density decreases. If tilt is
free at fixed $\alpha$, compare the same tilt after reflecting its
sign so the nonzero residuals point the same way. The same strict
dominance applies. For held nonzero tilt there can be competition
between frequency and direction.

### Almost-everywhere uniqueness

Work on an ordered stratum of distinct levels with fixed positive
multiplicities. Each optimized knot height is analytic in the levels.
The zero residual at that knot is constant, the other residuals keep
their signs, and the two possible nuisance roots have nonzero score
derivative. With three or more levels, choose any two candidates. At
least one has an adjacent level different from the other candidate.
Move that adjacent level up to the chosen candidate without crossing
another level. A positive distance to the other candidate remains.
The chosen height has a nonzero leading change proportional to
$-|h|^{2p-1}$ where $h$ is the closing gap. This follows from the
central Bessel expansion below. Profiling leaves the leading coefficient
unchanged since the limiting optimum is interior with negative curvature
and the expansion and its first nuisance derivative are locally uniform.
The other height changes by $O(|h|)$. Thus equality cannot be an analytic
identity.

With two unequal counts and both rate coordinates held the fractional
power likewise dominates the linear tilt difference for small gaps.
For free $\alpha$ and held nonzero $\beta$, rescale the gap to one.
This replaces the tilt by the gap times $\beta$, which tends to zero,
and the common Jacobian cancels. At zero tilt the more frequent value
wins strictly with finite optimal $\alpha$ at each knot. Continuity of
the optima excludes an identity here too. All remaining two-level
cases were decided above. Hence apart from the specified two-level
ties, the union of the zero sets has Lebesgue measure zero on the
stratum. This is a statement about real samples, with no claim that
floating-point equality detects exact ties.
