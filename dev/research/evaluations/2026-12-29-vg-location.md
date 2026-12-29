# Variance-gamma location, from a pole to a regular score

The [uniqueness follow-up](2026-12-29-vg-uniqueness.md) adds generic
results for held location, the smooth cases and the Laplace member.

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

The [fixed-index criterion](#fixed-index-closure-and-attainment)
and [free-index extension](#allowing-the-index-to-vary) cover all
hold patterns. The [local experiments](#likelihood-experiments)
describe the laws even when likelihood is unbounded. The
[estimator results](#which-estimates-have-these-rates) specify when
a global maximum can use that local information. A
[confidence interval rate](#what-the-location-scale-permits) still
holds at known index even when the likelihood diverges.

For **free location** the decisions on nonconstant samples reduce to
the following. Rates here mean the two coefficients $\alpha,\beta$.
The scales describe exact MLEs at finite interior truths.

| Index in the fit | Other holds | Finite-sample decision | Location error scale |
|---|---|---|---|
| Free or held at most $1/2$ | Any | Unbounded at an observation | No MLE |
| $1/2<p<1$ | Neither rate held | Unbounded at an extreme | No MLE |
| $1/2<p<3/4$ | Either or both rates held | Compare knots | $n^{-1/(4p-1)}$ |
| $p=3/4$ | Either or both rates held | Compare knots | $(n\log n)^{-1/2}$ |
| $3/4<p<1$ | Either or both rates held | Compare knots | $n^{-1/2}$ |
| $p\ge1$ | Either or both rates held | Attains | $n^{-1/2}$ |
| $p\ge1$ | Neither rate held | Compare one-sided limits | $n^{-1/2}$ |

At a constant sample with free location, freeing $\alpha$ permits
concentration. With $\alpha$ held, the first row still applies and
all remaining held indices give attainment.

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
between them loses strictly. At $p=1$ the symmetric
Laplace fit with tilt held at zero includes the whole median interval.

For the balanced comparison with $\alpha$ free, put
$z=\alpha(h-l)$, $k=|\beta|(h-l)$. The shared log-scale score per
observation is
$$
1+\frac{2p k^2}{z^2-k^2}-\frac12 q(z),\qquad
q(z)=zK_{\nu-1}(z)/K_\nu(z).
$$
Differentiating the positive-side gamma convolution at unit rates
gives $q(z)=z+(1-p)E[z/(z+V)]$ where $V$ has density proportional
to $e^{-2v}v^{p-1}(z+v)^{p-1}$ on the positive half-line.
Thus $z<q(z)<z+1-p$. The decreasing score has a unique zero between
$\max(k,1+p)$ and $2+2k$, using the right limit at $k$.
The implementation bisects this bracket and evaluates $q$ by the
posterior inverse moment of the gamma mixing variable at unit
coefficient and zero tilt. The [check script](2026-12-29-vg-location.py)
also computes the roots directly from Bessel functions at 40 digits.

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

## Fixed-index closure and attainment

The observation space is $\mathbb R$ with Lebesgue densities. Fix any
$p>0$. The finite laws are identifiable by the moment generating function
domain $(-s,r)$ and the mean. In any weakly converging sequence the two
rates stay bounded away from zero. Otherwise the characteristic function
modulus
$$
(1+t^2/r^2)^{-p/2}(1+t^2/s^2)^{-p/2}
$$
would converge along a subsequence to zero at every nonzero $t$.
The centered differences are then tight, so the locations are bounded.
Take subsequences in the extended rates. Sending one rate to infinity
gives a translated or reflected gamma, sending both gives an atom.
These exhaust the weak limits. The gamma laws require both coefficients
free, while atoms require just free $\alpha$ with $\beta$ allowed to
stay fixed. In either case keep a held location. All such limits are
attainable by these paths. Gamma convergence here holds in $L^1$ of
densities by continuity of translations and convolution with an
approximate identity. Atoms are at Hellinger distance one from every
density. Multiple diverging sequences can label the same atom.

For **both rates free** the following completes the comparison at
fixed $p$. Exclude the spike and concentration cases above, including
an all-zero residual vector with free $\alpha$. Write $P,N$ for the
average positive and negative parts of the residuals.

* If $p<1$ and the location is held strictly outside the data range,
  the best one-sided gamma is a finite, unattained supremum. Indeed
  $g_r(y+v)<g_r(y)$ for $y,v>0$, and the optimal rate for positive
  residuals is $p/P$. Reflect for negative residuals. A held location
  strictly inside the range gives attainment, except for singular
  hits. For a nonzero residual of either sign bound the density by
  $g_r(y)$ or $g_s(-y)$. A finite central hit costs at most polynomial
  growth in the rates by the center formula. Thus a diverging rate
  loses exponentially on its side, and a rate approaching zero with
  both bounded loses on a nonzero residual. The remaining level sets
  are compact.
* For $p\ge1$ set $m=\min(r,s)$. For a constant $A_p$,
  $$
  f(y)\le A_p m \exp[-(r y_+ + s y_-)/2].
  $$
  For positive $y$ use both the bound $g_r(y+v)\le A_p r e^{-ry/2}$
  and $\sup g_s\,\Pr(G_r\ge y)\le A_p s e^{-ry/2}$, and reflect.
  When the minimum average absolute residual over allowed locations
  is positive, a competitive sequence therefore keeps $m$ bounded
  above and away from zero and location bounded. Only one rate can
  escape. If $s\to\infty$, the limiting likelihood is at most the
  product of the positive-side gamma densities at the limiting
  residuals, extended by zero on the negative half-line and using
  the right limit at zero. This follows from the gamma expectation
  at positive residuals, the bound on the wrong side, and continuity
  of the zero-extended gamma for $p>1$ at zero. For $p=1$ the exact
  prefactor $rs/(r+s)$ gives the upper bound even as location moves
  through a hit. Each bound is sharp by keeping location fixed.
  Reflect for the other side.

Consequently in the last case take the better of the two one-sided
suprema, zero if both products vanish. At each compatible location
the gamma rate profiles as above. For $p>1$ a hit gives product
zero. The original problem attains **if and only if** a finite
candidate equals or exceeds this benchmark. A tie with a limiting
value counts as attainment. The compactness argument proves
sufficiency if any value strictly beats the benchmark. At $p=1$
the [Laplace formulas](2026-12-28-vg.md#conditional-curvature)
reduce the comparison to knots for free location.

In particular at $p=1$ a held location with just one of $P,N$
positive gives a finite unattained exponential limit, including
contact with an extreme. For free location and nonconstant data,
profiling both rates gives the per-observation supremum
$-1-2\log(\sqrt P+\sqrt N)$. If a sample extreme is a median then
it minimizes $P+N$. Every interior location has
$(\sqrt P+\sqrt N)^2>P+N$, so only one-sided limits can win.
Both directions win precisely for equally frequent two-level data
in this endpoint-median case.

With **at least one coefficient held** and $p>1/2$, no single-rate
escape is possible. The same bound proves attainment for $p\ge1$
with nonconstant data or a held location off a constant. If all
observations coincide and $\alpha$ is held, the bound still prevents
$m\downarrow0$ and location escape. For $p>1$ and fixed rates the
location optimum is unique by log concavity of the gamma convolution.
There is no log-affine interval since the density is analytic on
each half-line and has a nonconstant power prefactor in each tail.

With **held location** and a single free rate coefficient, the
tilt root or the strict concavity in $\log\alpha$ above applies at
every $p>0$ with finite likelihood. The integral proof applies to
all real $\nu$. For $p\le1/2$ there must be no hits. At
$\alpha\downarrow0$ with $\beta=0$ the nonzero-residual densities
then vanish as $O(\alpha^{2p})$ below one half and
$O(\alpha\log(1/\alpha))$ at equality. For nonzero fixed tilt
the normalization vanishes as $\alpha\downarrow|\beta|$.
Thus these optima are unique whenever finite, excluding concentration
on all-zero residuals. The finite comparisons here are mathematical
criteria. The numerical search does not implement every comparison.

## Distances between nearby laws

Use [squared Hellinger distance](../geometry/guide.md#distance-conventions)
$H^2=1-\int\sqrt{fg}$. Write $\eta$ for the **free** subset of
$(\alpha,\beta)$. Unless stated otherwise $p$ is fixed on both sides
and locations differ by $h$. Uniformity in rates is on compact subsets
of $\alpha>|\beta|$. Put $\nu=p-1/2$ and
$$
 C=\frac{2(rs/2)^p}{\Gamma(p)\sqrt{2\pi}\alpha^\nu},\qquad
 f(y)=C e^{\beta y}|y|^\nu K_\nu(\alpha|y|).
$$
For $0<p<1$, $\nu\ne0$, the two Bessel series give
$$
 f(y)=e^{\beta y}\{A[1+O(y^2)]+B|y|^{2\nu}[1+O(y^2)]\},
 \quad A=C2^{\nu-1}\Gamma(\nu)\alpha^{-\nu},\quad
 B=C2^{-1-\nu}\Gamma(-\nu)\alpha^\nu.
$$
Here and below expansions can be differentiated on each open side,
including with respect to rates, by the convergent power series.
At $p=1/2$ use $C\log(1/|y|)+c+O(|y|\log(1/|y|))$ for a constant
$c$. For $1/2<p<1$ write $f_0=A$, $D=-B>0$ and $d=2p-1$.
Define
$$
 J_a=\int_{\mathbb R} (|u-1|^a-|u|^a)^2\,du,
 \quad -1/2<a<1/2,\quad a\ne0 .
$$

For pure translations the equivalents as $h\to0$ are

| Index | $H^2$ | Location scale $a_n$ |
|---|---|---|
| $0<p<1/2$ | $B J_\nu \lvert h\rvert^{2p}/2$ | $n^{-1/(2p)}$ |
| $p=1/2$ | $C\pi^2\lvert h\rvert/(8\log(1/\lvert h\rvert))$ | $(\log n)/n$ |
| $1/2<p<3/4$ | $D^2 J_d\lvert h\rvert^{2d+1}/(8f_0)$ | $n^{-1/(4p-1)}$ |
| $p=3/4$ | $D^2 h^2\log(1/\lvert h\rvert)/(16 f_0)$ | $(n\log n)^{-1/2}$ |
| $p>3/4$ | $I_{\mu\mu}h^2/8$ | $n^{-1/2}$ |

Here $I$ is per-observation Fisher information. The product affinity
is $(1-H^2)^n$. These scales concern distinguishability even where
the unrestricted likelihood diverges.

**Proof.** In the first and third rows substitute $y=|h|u$ in
half the squared norm of the root difference. On bounded intervals
the scaled differences converge in $L^2$ by the expansions, with
integrable squared singularities in the first row. Outside $M|h|$
but near zero, the square root derivative is bounded by a constant
times $|y|^{a-1}$ with $a=\nu$ or $d$. This leaves relative error
$O(M^{2a-1})$ in the integral. Away from zero the contribution is
$O(h^2)$ by the exponential tails. For numerical evaluation,
$$
 J_a=\frac{4\Gamma(1+a)^2\sin^2(\pi a/2)}
 {\Gamma(2+2a)\cos(\pi a)} .
$$
Indeed the Fourier transform of the difference away from frequency
zero is $(e^{-i\xi}-1)(-2\Gamma(1+a)\sin(\pi a/2))|\xi|^{-1-a}$,
by damping the two powers exponentially and passing to the limit
as distributions. Both sides are square integrable, leaving no term
supported at zero. Apply Plancherel and
$\int_0^\infty(1-\cos x)x^{-1-b}dx=\pi/[2\Gamma(1+b)\sin(\pi b/2)]$
for $0<b<2$ (insert the gamma integral for $x^{-1-b}$).

At one half let $L=\log(1/|h|)$. Multiply the rescaled root difference
by $\sqrt L$. Rationalizing gives the limit
$\sqrt C\log(|u|/|u-1|)/2$ for positive shifts. On any fixed bounded
interval the density is bounded below by a multiple of $L$ for
both arguments, and a constant times one plus the two absolute logs
dominates the scaled difference. The integral of the squared log
ratio on the line is $\pi^2$, also obtained by taking $J_a/a^2$
at zero by dominated convergence. The derivative bound
$O(1/(|y|\sqrt{\log(1/|y|)}))$ leaves relative error $O(1/M)$
out to $\sqrt{|h|}$ and $o(1)$ beyond.

At three quarters the leading square root derivative is
$-D\,\mathrm{sign}(y)|y|^{-1/2}/(4\sqrt{f_0})$. Squaring and
integrating from $2|h|$ to a fixed small radius on each side gives
the logarithm. Replacing the difference by $h$ times the derivative
costs $O(h^2)$ in the integrated square by the second derivative
bound $O(|y|^{-3/2})$. The inner interval also contributes $O(h^2)$.
Above three quarters the square root has an $L^2$ weak derivative.
For $p\ge1$ the central density is positive and the one-sided first
derivatives are bounded, including at the Laplace kink. Translation
continuity of the derivative in $L^2$ proves the last row.

### Two moving transitions

Keep the index common to the two laws at each $n$. Allow the base
rates to converge to any interior pair. Put
$b(v)=(1-e^{-v})/v$ with $b(0)=1$. Use $h=a_n t$ with the scale
from the **transition row** of the table.

* At one half suppose $d_n=2p_n-1$ satisfies $d_n\log n\to v$
  finite. Then
  $$
  8nH^2\longrightarrow C\pi^2\frac{e^{-2v}}{b(v)}|t|.
  $$
  Indeed $A_n=C_n/d_n+O(1)$ and $B_n=-C_n/d_n+O(1)$.
  The combination at $y=a_n u$ divided by $\log n$ tends to
  $C b(v)$ off zero. The difference across a shift tends to
  $C e^{-v}\log(|u|/|u-t|)$ with the corresponding orientation.
  At $d_n=0$ use the logarithmic expansion directly. Uniformity even
  for arbitrarily small $d_n$ follows by pairing the two analytic
  series in $y^2$. Their constant terms are one and their coefficients
  agree at $d_n=0$, so the remainder after the two leading terms
  inside the tilt is
  $O(y^2(1+|\log |y||)(1+|y|^{d_n}))$.
  On bounded $u$ intervals each density is at least a constant times
  $\log n$ for large $n$. Use the monotone radial part at the outer
  radius for this bound. The differences are dominated by a constant
  times the sum at $w=u,u-t$ of
  $(1+|w|^{-1/4})(1+|\log |w||)$ by the mean value theorem in
  the power. This has integrable square on bounded intervals.
  For $M a_n<|y|<\sqrt{a_n}$ the derivative argument at one half
  applies uniformly since $|y|^{d_n}$ stays bounded there.
  Beyond that radius a bound $O(1/|y|)$ near zero suffices.
* At three quarters suppose $(d_n-1/2)\log n\to v$ finite.
  Then
  $$
  8nH^2\longrightarrow \frac{D^2}{4 f_0} b(v)t^2 .
  $$
  For fixed nonzero $t$, the leading term is obtained by integrating
  the squared derivative as before. In particular
  $$
  n a_n^2\int_{a_n}^{\epsilon} y^{2d_n-2}\,dy
  \longrightarrow b(v)/2.
  $$
  Changing the lower cutoff by a constant factor costs $o(1)$.
  The central region contributes $O(n a_n^{1+2d_n})=o(1)$.
  On the outer region the second derivative is $O(|y|^{d_n-2})$
  and lower-order terms in the first derivative have integrable
  cross products with the leading term uniformly near $3/4$.

All constants on the right are evaluated at the limiting truth.
These windows allow drift in either direction. They do not describe
all sequences outside bounded logarithmic windows.

### Moving pairs and nuisance freedom

At fixed index the rate scores have bounded central behavior and
grow at most linearly in the tails by the Bessel expansions. This
also holds uniformly in the windows above. For example the derivative
in $\log\alpha$ of the symmetric radial log factor is
$-zK_{\nu-1}(z)/K_\nu(z)$, bounded for bounded $z$ and nearby
orders by the paired expansions (or the Bessel recurrence).
The square roots are continuously differentiable in quadratic mean
in these coordinates by domination. A common envelope for their
squared derivatives near a pole is a constant times
$1+|y|^{2p_*-1}$ for $0<p_*<\min(p,1/2)$ locally. At infinity use
a polynomial times an exponential. The rate information $J$ has
full rank since changing $r$ changes the positive log tail slope
and changing $s$ changes the negative one. In the regular location
case the additional score is bounded in the tails with nonzero
limits, so the joint $I$ has full rank too.

For $p\le3/4$ the normalized root translation differences converge
weakly to zero in $L^2$. Away from every fixed neighborhood of the
center the norm is $O(|h|)$, negligible compared with the full norm.
Use absolute continuity of the integral for the test function inside
the neighborhood. The argument works along either moving transition
as well, since the derivative norm diverges in the limit and difference
quotients converge on every fixed annulus. Thus the rate tangent and
the translation difference are asymptotically orthogonal, including
when the rate derivative is translated by $h$.

Take two labels $(t,z),(t',z')$ denoting changes $(a_n t,z/\sqrt n)$
in location and rates. For $p\le3/4$ and both windows,
$$
 8n H^2\longrightarrow \kappa|t-t'|^{2q}+(z-z')^\top J(z-z'),
$$
where $q=p,1/2,d+1/2,1$ respectively in the first four rows,
and $\kappa$ is eight times the limiting $nH^2$ for unit shift,
including the window corrections. For $p>3/4$ fixed, use instead the
full $I$ quadratic form in label differences. This follows by splitting
the root difference into translation and rate changes. In particular
optimizing locally over nuisance changes leaves the irregular constant
intact. In the regular case it replaces $I_{\mu\mu}$ by the Schur
complement of $J$.

The limits hold also for converging bounded labels. For separations
shrinking to zero this follows from the same integral bounds. In the
half-index window, for $0<w<1$ replace $a_n$ by $a_n w$. The density
lower bound up to $\sqrt{a_n}$ is unchanged and the numerator
difference bound costs at most $O(w^{-1/4})$ after rescaling, giving
$8nH^2=O(w^{1/2})$ for location. At three quarters the corresponding
bound follows from the integral below in the localization argument.
This gives uniform convergence on compact label boxes. In particular
a fixed nondegenerate box in the **limiting** metric has covering and
packing numbers of order $\epsilon^{-\dim\eta-1/q}$ at resolution
$\epsilon$, by rectangular grids, with $q=1$ in the regular case.

## Likelihood experiments

Under the base truth consider the iid log likelihood ratios on any
finite set of these labels. In the regular case they converge jointly
to the Gaussian shift with information $I$. From one half through
three quarters, including the two moving windows, the joint limit is
$$
 \sqrt{\kappa}\,W_q(t)-\tfrac12\kappa |t|^{2q}
 + z^\top Z-\tfrac12 z^\top Jz ,
 \qquad Z\sim N(0,J).
$$
Here $W_q$ is independent two-sided fractional Brownian motion with
stationary increments, $W_q(0)=0$, increment variance $|t-t'|^{2q}$.
Use $W_1(t)=tN$ with $N$ standard normal. In the half-index window
the limiting observation is Gaussian even coming from the pole side.

To see this put $\Delta=\sqrt{f_{\rm alt}/f_{\rm base}}-1$ per
observation. Quadratic-mean differentiability gives the square-root
Lindeberg condition for rate changes and for regular shifts. For
fixed $1/2<p\le3/4$ and the three-quarter window the location
log ratio is uniformly small by the central power and bounded tail
derivative. At one half and in its window, first restrict scaled
observations to a bounded interval avoiding small neighborhoods
of zero and all translated poles. There the ratio converges uniformly
to one. The omitted contribution to $nE\Delta^2$ is arbitrarily small
by the integrable bounds above. Rate changes can be taken first,
using the same location proof at the changed rates. This proves the
joint Lindeberg condition by splitting the root differences (on
bounded observation sets rate density ratios tend uniformly to one,
and translation costs in the tails vanish at these scales).
Now $E\Delta=-E\Delta^2/2$ and
$$
 \log L_n=2\sum_i\Delta_i-\sum_i\Delta_i^2+o_P(1).
$$
The array central limit theorem and polarization of the pairwise
distances give the stated drift and covariance. At fixed $p>3/4$
apply the same argument directly with the joint derivative.

Below one half at **fixed** $p$, the location observation is instead a
Poisson process on the real line with intensity $B|u-t|^{2p-1}\,du$,
independent of the same rate shift. Indeed the expected counting
density in $u=(X-\mu)/a_n$ tends in $L^1$ on every bounded interval
to this intensity by the pole expansion. On $[-M,M]$ the count is
binomial with probability of order $1/n$, and conditional points have
the normalized density. This proves the Poisson approximation there
in total variation. Outside the interval one can replace the shifted
conditional density by the unshifted one at the same rates at squared
Hellinger cost for the whole sample $O(M^{2p-2})+o(1)$, by the first
row's tail bound. The renormalization alone costs $O(1/n)$ for fixed
$M$. Conditional on a bounded count the remaining rate experiment
has the usual Gaussian limit independently of the points, since
truncation removes probability $O(1/n)$ with bounded rate scores.
The limiting Poisson tails have the same vanishing squared-root
integral bound. Let $M$ increase. This gives joint likelihood-ratio
convergence on finite sets, allowing the infinite total intensity on
the line. No location MLE is inferred from these experiments at a
singular index.

## Which estimates have these rates?

Take iid observations at compatible finite interior truths. The
following claims concern **all exact global maximizers** under the
holds, assigning arbitrary values on failures whose probability
vanishes. Fix $p$ in the optimization.

* With held location, the free rate coordinates have the usual
  joint root-$n$ normal law with covariance $J^{-1}$ for all $p>0$.
* With free location, there is no finite MLE at $p\le1/2$, or
  anywhere below one with both rate coordinates free. Allowing the
  index to vary freely also destroys the MLE with free location,
  regardless of the true index.
* In every remaining free-location case the MLE exists with
  probability tending to one. For $p>3/4$, scale all free errors by
  $\sqrt n$. The joint limit is $N(0,I^{-1})$. For $1/2<p\le3/4$,
  divide the location error by $a_n$ and multiply rate errors by
  $\sqrt n$. The joint limit is
  $$
  \left(\mathop{\rm argmax}_{t\in\mathbb R}
    \{\sqrt{\kappa}\,W_q(t)-\kappa |t|^{2q}/2\},\ J^{-1}Z\right).
  $$
  This includes triangular truths in the three-quarter window with
  the index held at $p_n$ and convergent interior rates. The first
  coordinate there is $N(0,1/\kappa)$, independent of the second.
  Delete the second coordinate if no rates are free.

In particular the estimator law **does not** follow from a finite
local Fisher matrix alone. At $p=0.9$ both rate coefficients free
and a free location give a regular local experiment and an unbounded
global likelihood on every sample.

### Global localization

First restrict to a fixed compact neighborhood in parameter space
with probability approaching one. For $p\ge1$ the bound with
$m=\min(r,s)$ above applies. The empirical minimum average absolute
residual is bounded away from zero with high probability by two
separated sets of positive probability. Thus $m$ stays in a compact
positive interval and the empirical first moment bound keeps location
bounded at competitive values. A fixed positive fraction of the sample
lies beyond each end of this compact interval by at least one. This
bounds the larger rate too, since the true average log likelihood is
bounded below with high probability.

For $1/2<p<1$ with one coefficient held, use the uniform bound
$$
 f(y)\le A_p \alpha (1-\beta^2/\alpha^2)^p
             \exp[-(\alpha-|\beta|)|y|].
$$
It follows from the bounded standardized center and the negative
tail power. This controls $\alpha\to\infty$ when tilt is held, as
well as the lower boundary, the tilt endpoints when $\alpha$ is
held and then both location tails. The constants are uniform on a
compact subinterval of $(1/2,1)$. For **held** location and $p<1$
one can instead use the two bounds by gamma densities for all nonzero
residuals. Both signs have positive limiting frequencies and positive
limiting averages of absolute residuals on their side. The empirical
average of $|\log|Y||$ stays bounded in probability. This excludes
all rate escapes even for $p\le1/2$, where an exact hit has probability
zero.

On these compacts continuity and an integrable log envelope give
a uniform law of large numbers. For free location use $C'(1+|X|)$
in centered coordinates. For held location add $C'|\log|Y||$.
For the three-quarter window use a common envelope with uniformly
bounded second moment, a finite parameter net and uniform continuity
on bounded observation sets, truncating tails first. The population
criterion separates the truth by identifiability and the strict KL
inequality, also along the triangular sequence by convergence to
the limiting criterion. This proves attainment with high probability
and consistency. With held location the rate log likelihood has
continuous derivatives through order two with integrable envelopes
locally by the same series and tails. Taylor expansion of its score
now gives the rate-only assertion.

### Localization at the statistical scale

Here are details for free location, including the random choice among
knots. Work sufficiently near the true parameters and take $u>0$
small. For fixed $p$ take
$$
 R(u)=
 \begin{cases}
 u^{d+1/2} & 1/2<p<3/4,\\
 u\sqrt{\log(e/u)} & p=3/4,\\
 u & p>3/4 .
 \end{cases}
$$
In the three-quarter window use instead
$$
 R_n(u)=u\sqrt{1+\int_u^1 y^{2d_n-2}\,dy}.
$$
Use $R_n=R$ elsewhere. The squared Hellinger distance to truth for
changes $(h,k)$ in location and rates is comparable above and below
to $R_n(|h|)^2+\|k\|^2$, defining $R_n(0)=0$. For the window the
upper bound follows by integrating the square of the derivative
outside $2|h|$ and using the central power inside. For the lower
bound on pure shifts use one side from $2|h|$ to a small fixed
radius where the derivative has constant sign and magnitude bounded
below by a multiple of $y^{d_n-1}$. This integral together with an
outer annulus controls $R_n^2$, since the omitted inner octave is
bounded by a constant times the next octave. Orthogonality or full
rank gives the joint lower bound as above.

For $a$ small, $\sqrt n R_n(a)\gtrsim 1$ and $0<v\le1$, consider
two parameters in the box $|h|\le a,\ \|k\|_\infty\le R_n(a)$ with
coordinate differences at most $av,R_n(a)v$ respectively. Their
single-observation log density difference $U$ satisfies
$$
 E_0 U^2\le C' R_n(a)^2 v^{2b},\qquad
 E_0 |U|^j\le C_j R_n(a)^2 v^{jb},\quad j\ge2,
$$
for some $0<b<\min(d,1)$ (take $b=1/4$ in the window).
Indeed a pure translation has supremum norm bounded by $C'(av)^b$
via the one-sided derivative bounds, and second moment bounded by
$C'R_n(av)^2$ by the same split as for the roots. On a compact
central interval the densities are bounded above and below. The
log derivative is bounded on the tails. We have
$R_n(av)\le C'v^bR_n(a)$ by the formulas, including in the window
by the change of variable $y=vw$ in the integral. A rate change is
bounded by $C'(1+|X|)R_n(a)v$ with all fixed moments available.

By Rosenthal's inequality the centered sum of the $U$ has $L^j$
norm bounded by $C_j\sqrt n R_n(a)v^b$. Chain dyadic grids on this
box. At depth $l$ there are at most $C'2^{l(1+\dim\eta)}$ neighbor
or parent edges of relative size $O(2^{-l})$. The $L^j$ norm of
their maximum is bounded by the individual bound times the number
to power $1/j$. Choose $j>(1+\dim\eta)/b$ and sum. Continuity of
the sample paths yields an expected centered supremum bounded by
$C'\sqrt n R_n(a)$ and tightness on rescaled local boxes by the
vanishing grid tails.

On the outer half of such a box, meaning outside the box at $a/2$,
the expected log likelihood ratio is at most $-c n R_n(a)^2$ by
$\mathrm{KL}\ge2H^2$ and comparability. Starting at $a_n$ and
doubling $a$ gives a summable probability bound
$C'/(\sqrt n R_n(a))$ by Markov's inequality. Indeed
$\sqrt n R_n(a_n)$ stays bounded above and below and the scaling
bound with $v$ gives geometric growth up to constants. Together with
consistency this localizes **every** maximizer in probability at the
claimed scales.

Finally on fixed rescaled boxes the expected log ratio per datum is
$-4H^2+o(1/n)$ uniformly. Expand the log in the root ratio, using
the uniformly small translation log difference and the rate bound
$O((1+|X|)/\sqrt n)$. The cubic remainder integrated on
$|X|\le n^{1/4}$ is $o(1)$ times the second moment, and exponential
tails make the rest negligible. Thus the finite-label limits upgrade
to convergence in continuous functions on compact boxes. Their
maximizer is almost surely unique. For fractional Brownian motion
the drift dominates on the tails by scaling on dyadic intervals
and the finite expected supremum on a compact interval. On $[-T,T]$
condition on the Gaussian residual after regressing on
$W_q(T)-W_q(-T)$. The regression coefficient is strictly increasing
in $t$, proportional to $(T+t)^{2q}-(T-t)^{2q}$. The supremum as
a function of the remaining normal variable is convex, hence
differentiable almost everywhere. Two distinct optimizers would
give different slopes there. Take integer $T$ and use the ordinary
strict quadratic for the Gaussian coordinates. Compact convergence
and localization now give the asserted argmax limits.

## What the location scale permits

Consider a **known fixed index** $p>0$ and a closed parameter box
inside the finite domain with a nondegenerate location interval.
Keep any rate holds. For each $0<\epsilon<1/2$ there are intervals
with coverage at least $1-\epsilon$ uniformly on this box for all
large enough $n$, and deterministic length at most $C_\epsilon a_n$.
No uniformly covering procedure can have length $o_P(a_n)$ at any
interior point of the box. These order bounds apply even in the
regimes without a finite MLE.

For the lower bound compare a fixed interior truth with a shift
$t a_n$ at the same rates. The total variation of the product laws
is bounded by $\sqrt{1-(1-H^2)^{2n}}$. Its limsup can be made less
than $1-2\epsilon$ by taking a small fixed $t>0$. Under the first
law both locations therefore lie in the interval with probability
bounded away from zero, forcing diameter at least $t a_n$.

For an upper bound, use a finite rectangular grid with mesh
$\delta a_n$ in location and $\delta/\sqrt n$ in the free rates,
including endpoints and using equally spaced subdivisions. Pick a
highest likelihood grid point with deterministic tie breaking. Every
truth has a nearest grid point whose product law is within total
variation $\epsilon/2$ for small fixed $\delta$ and all sufficiently
large $n$, by the uniform local distances. An observation coincides
with any of the finitely many grid poles with probability zero.

Under this nearest grid law the probability of another grid point
matching or beating its likelihood is at most $(1-H^2)^n$ by Markov's
inequality for the square root likelihood ratio. To sum these bounds,
measure separation in units $a_n$ and $1/\sqrt n$ by the maximum
coordinate difference in these units. In a shell of radii $j,j+1$
there are at most $C_\delta(j+1)^{1+\dim\eta}$ grid points. Within
a fixed small parameter neighborhood each has
$nH^2\ge c j^{2b}$ for $j\ge1$ and some $b>0$. Indeed the pure
location equivalents give this lower bound immediately for powers
and at one half. At three quarters use
$\log(e/a_n)/\log(e/(j a_n))\le 1+\log j$ for $j a_n<1$.
The joint lower bound follows by orthogonality or full rank.
Outside that neighborhood identifiability and compactness give
positive separation, against a polynomial total grid size. The
probability beyond a large fixed radius is thus at most $\epsilon/2$
for all sufficiently large $n$. Transfer to the original law by
total variation and enlarge the interval radius by one mesh to cover
the rounding error.

This construction establishes a rate. It gives neither a calibrated
finite-sample constant for use in software nor adaptation to unknown
index. The finite grid is a different estimator from a continuous
global fit.

## Allowing the index to vary

The global spike with free location leaves a separate question when
location is held. The following extends the written criteria to all
remaining holds. Use $m=E X$ and $V=\operatorname{Var}X$ in this
section. The gamma representation gives
$$
 m-\mu=p(1/r-1/s),\qquad V=p(1/r^2+1/s^2).
$$

### Additional limiting laws

For $p\to p_*\in(0,\infty)$ the fixed-index classification applies
unchanged by continuity of gamma densities in shape. If $p\to0$,
tightness forces $p\log(1+r^{-2})$ and $p\log(1+s^{-2})$ to tend
to zero. Otherwise the characteristic modulus stays below a fixed
constant less than one along a subsequence for **every** fixed nonzero
frequency, by the formula above. With these limits the centered
difference converges to zero since the characteristic function's
phase for it is bounded in magnitude by $\pi p$. This gives an atom
at the limiting location, available even with both rates held.

If $p\to\infty$, tightness requires bounded $V$ by the modulus again.
Indeed at least one factor is bounded above by
$(1+t^2 V/(2p))^{-p/2}$, which goes to zero for nonzero $t$ if
$V\to\infty$. Hence the means stay bounded too by Chebyshev's
inequality. Extract limiting $m,V$. For $V>0$ the limit is
$N(m,V)$, by the gamma central limit theorem for the two independent
components after subtracting their means. Densities converge uniformly
and in $L^1$. For variance bounded below by $c>0$ and $p\ge2$ the
Fourier bound above is dominated by $(1+t^2c/4)^{-1}$ by monotonicity
in $p$. Apply Fourier inversion and then Scheffé's lemma. At $V=0$
the limit is the atom at $m$.

Here are the exact restrictions at infinity.

* A held $\alpha$ precludes bounded variance.
* A held $\beta$ with free $\alpha$ forces $m-\mu\to\beta V$ for
  limiting variance $V$. Indeed the ratio of mean displacement to
  variance is $\beta(\alpha^2-\beta^2)/(\alpha^2+\beta^2)$ and both
  rates diverge. Realize any positive $V$ by taking
  $\alpha^2=2p/V+\beta^2$. For zero variance take $\alpha=p$.
* With both rate coefficients free and held location, any mean is
  possible. At positive $V$ use the preceding construction with
  $\beta=(m-\mu)/V$. At zero variance and a positive displacement
  $a$ take $r=p/a,s=p^2$, reflecting for negative displacements.
  Zero displacement follows by equal rates. Free location permits
  arbitrary means whenever the variance is available.

Thus a weak limit can retain an atom even with fixed tail coefficient
through the small-index path. Only the density limits are accessible
in Hellinger distance. Finite labels have no aliases even with free
index since the moment generating function domain fixes the two rates,
the variance then fixes the index and the mean fixes location.

### Attainment with held location and free index

A hit makes the likelihood unbounded, as does a constant sample with
both rates free by [concentration](2026-12-28-vg.md#the-spike).
Otherwise use the following list of possible competing values, taking
zero likelihood for unavailable cases.

1. With both rates free and all residuals strictly of one sign, fit
   an ordinary two-parameter gamma to the absolute residuals. The
   sample is nonconstant in this case. The gamma maximum exists
   uniquely by the usual shape equation (the difference of log shape
   and digamma decreases strictly from infinity to zero, and the log
   arithmetic to geometric mean ratio is positive).
2. With $\alpha$ free, take the best compatible normal. If both rates
   are free its parameters are the empirical mean and variance, with
   divisor $n$. If $\beta$ is held, its mean must be $\mu+\beta V$
   and $V$ solves $V+\beta^2 V^2=\overline{y^2}$ by direct maximization.

As before, attainment is equivalent to a finite candidate at least
matching the best competing value. In particular with $\alpha$ held
every sample avoiding the location attains. This is a comparison
criterion for exact likelihoods, without a global search guarantee.

**Exhaustion of the list.** Below index one the gamma bound on each
side gives, uniformly over rates at any nonzero residual,
$$
 f(y)\le \frac{p^p e^{-p}}{\Gamma(p)|y|}.
$$
Thus $p\downarrow0$ loses. For $p$ on a compact positive interval
below or up to one the same gamma bounds eliminate rates going to
zero or infinity on an observed side. If the other rate goes to
zero while the observed rate stays compact, its gamma variable goes
to infinity in probability, so the density vanishes by the bounded,
decaying gamma integrand at that residual. The other rate going to
infinity gives the one-sided limit. For bounded indices at least one
the exponential bound in the fixed-index proof is uniform and yields
the same alternatives, since the average absolute residual is positive.

For $p\to\infty$ use the uniform log-concave bound
$$
 f(x-\mu)\le C V^{-1/2}\exp(-c|x-m|/\sqrt V).
$$
To verify it, let $M$ be the height at a mode. On each side the
distance to height $M/e$ is at most $e/M$ by normalization. Concavity
of the log gives a tail bound $eM\exp(-M|x-\mathrm{mode}|/e)$ on
the entire line. It follows that the second moment around the mode
is $O(M^{-2})$, while Chebyshev's inequality gives
$M\gtrsim V^{-1/2}$. These imply the displayed bound with absolute
constants. On nonconstant samples this forces the variance into a
compact positive interval and the mean into a compact interval for
competitive likelihoods. On a constant sample off the held location
with $\beta$ held, $|m-\mu|\le|\beta| V$ likewise excludes vanishing
variance. If $\alpha$ is held the variance diverges and loses. Uniform
density convergence now gives exactly the normal comparison above.
All competing values arise by the paths just constructed.

### Interior laws with free index

For iid observations at any compatible finite truth with **location
held**, a global MLE exists with probability tending to one. Every choice
of exact global maximizer has a joint root-$n$ normal law for its
errors, with covariance equal to inverse information on the free
coordinates.

For consistency the argument for fixed index still excludes rate
escapes on compact index intervals. The small-index bound above
excludes that end by integrability of $|\log|Y||$. For large index
the log-concave bound localizes means and variances with high
probability as before, using separated sets of observations.
Along any escaping subsequence in this compact range extract limiting
mean and variance. The limiting normal average log likelihood bounds
the limsup of the empirical averages. Indeed truncate log densities
from below at $-K$ first. The truncated functions converge uniformly
by uniform density convergence, and the empirical measures converge
weakly almost surely. Then let $K$ increase. The normal population
criterion has a strict gap from the true one by KL separation on this
compact normal family. This argument works pathwise even for sequences
selected from the data. The compact uniform law and identifiability
therefore give consistency and attainment with probability tending to
one.

For the remaining smoothness details, off the center take $y>0$ by
reflection. Differentiate the integral in
[conditional curvature](2026-12-28-vg.md#conditional-curvature).
With its normalized weight on $v$, log density derivatives through
order two involve means and covariances of $v,\log v,\log(y+v)$,
plus smooth terms and the linear tail. On compact parameter sets
moments of these variables of any fixed order $j$ are bounded by
$C_j(1+|\log y|^j)$ for $y\le1$. On $v<y$ substitute $v=yu$,
using the integrable power at zero even with logarithms. On
$y\le v\le1$ the logs obey the bound directly, and beyond one use
exponential decay with a denominator bounded below by the integral
over $[1,2]$. For $y\ge1$ divide numerator and denominator by
$y^{p-1}$ to obtain the same moment bound. These envelopes give
the compact uniform laws and permit the score expansion. The score
for index has leading growth $\log |y|$ in either tail, distinct
from the two linear slopes and the bounded location score when
present. This gives full rank and proves the normal law.

These bounds also give continuous quadratic-mean derivatives for
index jointly with rates by integrability of every logarithmic
power against a slightly more singular local density bound. Thus
in the **local experiments** with free location one may also put
index among the root-$n$ nuisance coordinates in $z$, using their
joint information, even though the global spike persists. Split the
root difference into a translation at the base index and a nuisance
change at the shifted location. The translating derivative is
continuous in $L^2$. At a fixed pole the nuisance perturbation on a
bounded scaled interval changes its limiting counting density by
$o(1)$ in $L^1$ since $|\log a_n|/\sqrt n\to0$ and the powers have
a common integrable envelope. The discarded central score variance
is $O((1+\log^2 n)/n)$. In the Gaussian windows joint Lindeberg
follows by first excluding a fixed small central interval for the
nuisance difference using the same integrable envelopes, then using
ordinary bounded ratios on compact annuli. The location contribution
on the central interval already satisfies Lindeberg. This extension
concerns bounded local labels in a common experiment. It gives no
global estimator law when location and index are both free.

## Checks and scope

Run `python3 dev/research/evaluations/2026-12-29-vg-location.py`
with SciPy and mpmath.
The independent quadrature folds the symmetric $\alpha=1,\beta=0$
density at the midpoint of a shift and integrates squared root
differences using exponentially scaled Bessel functions. For shifts
$10^{-3},10^{-5},10^{-7}$ it gave the following ratios of $H^2$
to its leading term.

| Index | First | Second | Third |
|---|---:|---:|---:|
| 0.25 | 1.01438 | 1.00140 | 1.00014 |
| 0.5 | 0.89980 | 0.92646 | 0.94310 |
| 0.625 | 1.30044 | 1.08529 | 1.02520 |
| 0.75 | 1.56549 | 1.34184 | 1.24435 |
| 1 | 0.99967 | 1.00000 | 1.00000 |

At three quarters even the smallest shift has substantial relative
error. Differencing $H^2/h^2$ at the last two shifts gives 1.00063
times the predicted slope in $\log(1/h)$. On the gamma escape with
two hits at zero, $p=3/4$, $r=1$, and three positive residuals,
the likelihood divided by its equivalent goes from 0.95892 at
$s=100$ to 0.999996 at $s=10^6$.

For each moving window the script takes $p_n=p_*+v/(2\log n)$,
divides its squared distance at $a_n$ by the transition law's
squared distance at the same shift, then divides by the limiting
ratio. At $n=10^{11}$ the results for $v=-1,+1$ respectively are
0.862 and 1.184 near one half, 0.998 and 1.040 near three quarters.
These are deterministic one-observation integrals. Even large $n$
can leave a poor approximation near the pole.

These are numerical checks of the distance and escape formulas.
The estimator results are written arguments without Lean verification
or independent review. They do not transfer automatically to a
local optimization routine. Exceptional ties, truths on limiting
faces and adaptive confidence procedures lie outside these
claims under [#151](https://github.com/JonasMoss/univariateML/issues/151).
