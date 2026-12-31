# Estimating a pole and an oscillation without a global MLE

Written calculations for [#151](https://github.com/JonasMoss/univariateML/issues/151).
The [likelihood diagnoses](2026-12-29-teaching.md) stand. This note
asks what the observations still determine in the two models. Use
$H^2=1-\int\sqrt{fg}$ throughout. The procedures below are separate
research examples. No package fitter or confidence method is replaced.

## Signed squared normal

Write $X=\mu+\sigma Z|Z|$, $Z$ standard normal, $\sigma>0$. A free
location always gives an unbounded likelihood. The
[scale calculation](2026-12-29-geometry-checks.md#signed-squared-normal)
already gives the exact conditional chi-square pivot, the weak and
Hellinger closures and a location separation exponent. Here the
joint location and scale experiment also gives an attainable rate.

### Moving pairs and limiting experiment

Let $c=1/(2\sqrt{2\pi})$. At any base $(\mu,\sigma)$, even moving
with $n$, compare offsets $(u,v)$ representing
$(\mu+\sigma u/n^2,\sigma e^{v/\sqrt n})$. For bounded converging
offsets with limits $(u,v)$ and $(u',v')$,
$$
 nH^2\ \longrightarrow\
 \frac c2 |u-u'|^{1/2}
 \int_{\mathbb R}(|z-1|^{-1/4}-|z|^{-1/4})^2\,dz
 +\frac{(v-v')^2}{16}.
$$
In standardized units use $z=n^2(x-\mu)/\sigma$ in the location
difference of square roots. On bounded sets the rescaled powers
converge in $L^2$ by local integrability and translation continuity.
In the tails the derivative of the standardized square root is
bounded by $C|x|^{-5/4}$, yielding an integrable majorant after
squaring. This proves the first term. The rescaled location
differences have vanishing norm outside every fixed neighborhood
of the pole, hence pair to zero with the ordinary log scale
square-root derivative. That derivative is continuous in $L^2$
under translation and dilation, with squared norm $1/8$ since
the log scale score is $(|X-\mu|/\sigma-1)/2$. This proves the
joint formula. Locally $H$ is comparable to
$(|\Delta\mu|/\sigma)^{1/4}+|\Delta\log\sigma|$ by rescaling.
A small Hellinger ball of radius $r$ thus has packing of order
$(r/\epsilon)^5$ at separation $\epsilon<r$, by rectangular
volume bounds. Holding scale leaves exponent four, holding
location leaves exponent one.

For a finite list of such alternatives the experiment converges to
the product of

* a Poisson process on the line with intensity
  $c|z-u|^{-1/2}\,dz$,
* an independent normal shift with canonical statistic of law
  $N(v/2,1/2)$.

Indeed, in $|z|\le K$ the scaled density times $n$ tends in $L^1$
to the intensity, uniformly for bounded offsets. The counts converge
by the binomial formula and the conditional positions converge in
total variation. Outside the window omit the location change and
renormalize. Its effect on squared product Hellinger distance is
$O(K^{-3/2})$ uniformly in the limit, by integrating the squared
derivative bound above for $K>2\sup|u|+1$. Normalization cannot
increase the order, by the reverse triangle inequality in $L^2$.
Conditional on every bounded count, the remaining observations have
only a log scale shift. Removing a window of probability $O_K(1/n)$
changes the normalized score by $o_P(1)$ and preserves the information
limit by boundedness of the score there. This gives the Gaussian
experiment independently of the positions. Truncate the tight
counts and then let $K$ increase. The limiting Poisson tails admit
the same bound using their exponential affinity formula. For fixed
holds set the corresponding offset to zero.

### A shortest-interval estimator

Fix $k\ge3$, for example seven, and use $n\ge k$. Among intervals
containing $k$ observations choose the shortest. Let $M$ be its
midpoint and $S=n^{-1}\sum|X_i-M|$. Break equal lengths by the
leftmost interval. Both operations are translation and positive
scale equivariant. Sort once and inspect consecutive windows of $k$
observations.

In the standardized Poisson process at $u=0$ let $V_k$ be the midpoint
of its shortest interval containing $k$ points. Then
$$
 \left(n^2\frac{M-\mu}{\sigma},\sqrt n\log(S/\sigma)\right)
 \Rightarrow (V_k,G),\qquad G\sim N(0,2),
$$
with independence. This gives a joint estimator even when neither
coefficient is held. In particular learning the pole costs no
first-order scale precision.

Here are the tail details. In $z$ units with true center zero the
mean sample density is $c|z|^{-1/2}\exp[-|z|/(2n^2)]$, bounded by
the Poisson intensity. Fix a length $L$. A window of that length with
midpoint outside $[-K,K]$, $K>2L$, must have an extreme point beyond
$K/2$ in absolute value, with $k-1$ more points within $L$.
Integrating the factorial moment bound for such ordered tuples gives
probability at most
$$
 C_k L^{k-1}\int_{K/2}^\infty x^{-k/2}\,dx
$$
for $K>4L$, for both the sample and the limit. It tends to zero
exactly for the chosen $k>2$. Meanwhile a sufficiently large fixed
central window contains $k$ points with arbitrarily high probability
in the limit since its Poisson mean grows like $\sqrt L$.
Thus the shortest interval localizes and has a well-defined
unique limit almost surely: on bounded windows exact ties have
probability zero by absolute continuity. Apply the continuous mapping
theorem there and remove the truncation. The scale mean at the true
center is $\sigma\chi_n^2/n$, and the change in this mean from using
$M$ is at most $|M-\mu|$. The preceding window argument proves
asymptotic independence with the normalized scale score as well.
All these distributional statements are uniform in the base law
by exact equivariance.

### A simultaneous confidence region

For level $1-\alpha$ and $B$ iid calibration samples of size $n$
from the standard law, form the statistic
$$
 T=\max\left\{\frac{n^2|M-\mu|}{k^2 S},
                  \sqrt{n/2}\,|\log(S/\sigma)|\right\}
$$
using the known generating parameters in each replicate. Use the
$j$th order statistic $q$ of these $B$ values with
$j=\lceil(1-\alpha)(B+1)\rceil\le B$. On the actual data report
$$
 \left[M-\frac{q k^2 S}{n^2}, M+\frac{q k^2 S}{n^2}\right]\quad
 \times\quad S\,[e^{-q\sqrt{2/n}},e^{q\sqrt{2/n}}] .
$$
By equivariance the unobserved true statistic and the simulated
values are exchangeable, so coverage is at least $j/(B+1)$ for every
sample size $n\ge k$ and every $\mu,\sigma$. This probability
includes calibration randomness. Reusing one calibration does not
ensure conditional coverage at its realized quantile. The constant
$k^2$ is a weighting choice suggested by the squared inverse of the
central mass law. Any positive fixed weight gives the same guarantee.

For fixed $B$ the quantile is tight as $n$ grows by the estimator
limit. The box therefore has widths $O_P(\sigma/n^2)$ in location
and $O_P(1/\sqrt n)$ in log scale. Neither order can be uniformly
improved at confidence above one half. Choose two small fixed
offsets in one coordinate. Product total variation is bounded by
$\sqrt{1-(1-H^2)^{2n}}$, which can be made less than $1-2\alpha$.
Under the first law an honest set then contains both with probability
at least $1-2\alpha$ minus this bound. The same argument gives
estimation lower bounds by testing. If scale alone is held the
location projection of the same procedure works. With location held
the simpler chi-square interval suffices.

## Sine-modulated exponential

In $V=e^{-X}-1/2$ the density on $[-1/2,1/2]$ is
$g_t(v)=1+\sin(2\pi t v)$ for $t\ge0$. The
[finite-sample argument](2026-12-29-teaching.md#sine-modulated-exponential)
explains the binary64 fit. Under real sampling every nonzero rational
relation among the $V_i$ has probability zero by absolute continuity.
Taking a countable union and applying the same approximation argument
gives nonattainment almost surely for $n\ge2$. The likelihood supremum
on the transformed scale is $2^n$. Restricting the search to a bounded
frequency band would change this problem.

### Local inference even at moving frequencies

Uniformly over frequencies and admissible changes $\Delta\to0$,
$$
 H^2(P_t,P_{t+\Delta})\sim \pi^2\Delta^2/24 .
$$
Indeed write $\sqrt{g_t}=|a_t|$ with
$a_t=\sin(\pi t v)+\cos(\pi t v)$. Its first two derivatives before
the absolute value are bounded uniformly. Outside
$|a_t|\le C|\Delta|$ the first-order error is $O(\Delta^2)$, within
it the error is $O(|\Delta|)$. For small $\epsilon$ this exceptional
set at threshold $\epsilon$ has Lebesgue measure at most $C_1\epsilon$
uniformly. For $t<1/4$ it is empty, and otherwise at most $O(1+t)$
periods each cost $O(\epsilon/t)$. Hence the squared $L^2$ remainder
is $O(|\Delta|^3)$. The score $s_t=g'_t/g_t$ has information
$I=\pi^2/3$ by oddness of $v^2\sin(2\pi tv)$. Its squared tail
expectation above $M$ is $O(1/M)$ since $s_t^2 g_t$ is bounded
and a large score requires $|a_t|\le C_2/M$.

Thus for every moving $t_n$ the local log likelihood ratios at
admissible offsets $u/\sqrt n$ converge jointly on finite lists to
$u Z-u^2 I/2$ with $Z\sim N(0,I)$. For the triangular-array step,
the standardized score sum obeys Lindeberg by the tail bound.
The square-root relative increments differ from $u s_{t_n}/(2\sqrt n)$
by terms with sum of second moments $o(1)$. Their largest absolute
value vanishes in probability and the sum of their squares tends to
$u^2 I/4$. Normalization gives twice the mean increment equal to
minus its second moment. Expanding twice the log of one plus these
increments gives the result. If $\sqrt n\,t_n\to a<\infty$ keep
the local lower bound $-a$. A moving upper band similarly restricts
the offsets. This experiment is unchanged at frequencies tending to
infinity, despite their [weak limit](2026-12-29-geometry-checks.md#sine-modulated-exponential)
being the zero-frequency law.

Globally $H$ is comparable to $\min(1,|t-s|)$ with universal constants.
For the lower bound away from the diagonal use
$16H^2\ge\int(g_t-g_s)^2$. With
$S(x)=\sin(\pi x)/(\pi x)$ continued at zero, the integral is
$$
 1-\tfrac12 S(2s)-\tfrac12 S(2t)-S(t-s)+S(t+s).
$$
For both frequencies large the lower bound follows from
$\sup_{|x|\ge\epsilon}S(x)<1$. With only one large, the limiting
lower bound is at least one half. On compact sets use identifiability
by differentiation at $v=0$. This gives one-dimensional local
packing but infinitely many separated alternatives on the full ray.

### How far can frequency search grow?

There is a sharp first-order threshold, in natural logarithms,
$$
 \kappa=1-\log 2.
$$
For deterministic $T_n\ge1$ with $\limsup n^{-1}\log T_n<\kappa$,
uniform root-$n$ estimation on $[0,T_n]$ is possible. For
$\liminf n^{-1}\log T_n>\kappa$ even uniform consistency fails.
This leaves the critical window unspecified. It is a statistical
statement. A grid over an exponential range is computationally large.

For the negative result take integer frequencies $1$ through
$\lfloor T_n\rfloor$. The divergence of each from the uniform
zero-frequency law is exactly
$$
 \int_0^1(1+\sin(2\pi v))\log(1+\sin(2\pi v))\,dv=\kappa .
$$
For example differentiate the period mean of $(1+\sin)^p$,
$2^p\Gamma(p+1/2)/(\sqrt\pi\Gamma(p+1))$, at one.
For a uniform prior the mutual information of the sample with this
index is bounded by $n\kappa$ by comparing to the uniform product.
Fano's inequality gives classification error at least
$1-(n\kappa+\log 2)/\log\lfloor T_n\rfloor$. Uniform consistency
would classify by rounding.

For the positive result choose $\tau$ strictly between the limsup
and $\kappa$. On a grid of mesh at most $1/n$ with at most
$2+nT_n$ points, including both ends, keep the first $s$ with
$\sum\log g_s(V_i)>n\tau$. If there is none use zero. Two estimates
localize this pilot to within a fixed constant uniformly in the truth.

1. For $t$ above some fixed $L$ the expected log density under its own
   law is uniformly above $\tau$ by period averaging. Its second
   moment is bounded uniformly since $x\log^2 x$ is bounded on $[0,2]$.
   Apply Chebyshev under a nearest grid point's own law (enlarge $L$
   by one). The product total variation between that point and the
   actual truth is $O(n^{-1/2})$ by the distance bound, so some point
   passes with probability tending to one.
2. For $|s-t|>K$ the integral of $g_s g_t$ is
   $1+\{S(s-t)-S(s+t)\}/2\le1+1/(\pi K)$.
   Markov on the product likelihood under truth $t$ gives probability
   at most $\exp(n[\log(1+1/(\pi K))-\tau])$ that this $s$ passes.
   Choose $K>L$ large enough to overcome the grid size and sum over
   the grid. For smaller truths the fallback zero is also within $K$.

Refine within distance $2K$ of this pilot intersected with the band.
Minimize the quadratic contrast
$$
 Q_n(s)=\int g_s^2-2n^{-1}\sum_i g_s(V_i).
$$
Its expected excess is $\int(g_s-g_t)^2$. With probability tending
uniformly to one the search interval contains $t$ and lies within
$3K$ of it. On this latter deterministic interval the empirical
deviations of the contrast and its second derivative vanish uniformly
by bounded derivatives through order three, a fixed mesh for each
precision and Chebyshev at the mesh points. The separation bound gives
uniform consistency. At truth the expected curvature
$2\int (g'_t)^2$ is bounded below uniformly by continuity, strict
positivity and the positive limit at infinity. The derivative of the
contrast at truth is $O_P(n^{-1/2})$ uniformly by bounded variance.
Taylor comparison to the feasible true value gives a uniform
root-$n$ estimator $\tilde t$, also at the ends.

### Recovering the local information

A centered smooth approximation to the score suffices for efficiency.
Put $\epsilon=n^{-1/10}$ and
$$
 b_s(v)=\frac{g'_s(v)}{g_s(v)+\epsilon}
       -\int\frac{g'_s(w)g_s(w)}{g_s(w)+\epsilon}\,dw,\qquad
 \bar t=\tilde t+\frac{1}{n I}\sum b_{\tilde t}(V_i).
$$
The score approximation at the truth has vanishing mean-square
error uniformly by the squared score tail bound or by splitting at
$|a_t|=\epsilon^{1/4}$. Differentiating the centering identity gives
$E_t b'_t=-E_t b_t s_t\to-I$. The first two derivatives are
$O(\epsilon^{-2})$ and $O(\epsilon^{-3})$ uniformly. Hence the
empirical first derivative at truth differs from its mean by
$O_P(\epsilon^{-2}/\sqrt n)$, and the second-order Taylor term in
the scaled estimator is $O_P(\epsilon^{-3}/\sqrt n)=o_P(1)$.
This proves, without sample splitting,
$$
 \sqrt n(\bar t-t)=I^{-1}n^{-1/2}\sum s_t(V_i)+o_P(1)
$$
uniformly on the stated bands. Project to the band for estimation,
giving the corresponding projected Gaussian limit. Intersect the
ordinary two-sided normal interval about the **unprojected** value
with the band for asymptotically uniform coverage. Local testing
gives the matching root-$n$ lower bound. The calculations use exact
real observations and integrals.

### Why no finite upper bound can work on the full ray

Let a random confidence set have coverage at least $1-\alpha$ at
every frequency at a fixed $n$. At $t=0$ it must be unbounded above
with probability at least $1-\alpha$. Indeed mix $M$ distinct positive
integer frequencies above any fixed $A$. Orthogonality of their sine
functions gives squared likelihood-ratio distance (chi-square
divergence) from the zero-frequency product
$$
 \frac{(3/2)^n-1}{M}.
$$
Under the mixture a set reaching above $A$ has probability at least
$1-\alpha$. Send $M$ to infinity using the total variation bound,
then send $A$ to infinity by continuity from above. The same argument
works for randomized sets. In particular the efficient local
experiment alone cannot justify a bounded honest interval over all
frequencies.

## Reproduction and scope

Run `python3 -W error dev/research/evaluations/2026-12-29-singular-experiments.py`
with NumPy and SciPy. The [script](2026-12-29-singular-experiments.py)
includes the estimator, simultaneous region, band search and checks.

* For the signed square example, 32 independent calibrations of 199
  draws each with 128 new test samples per calibration gave joint
  coverage 0.9500, 0.9551 and 0.9426 at $n=64,256,1024$. Tests sharing
  a quantile are dependent. Median absolute location error multiplied
  by $n^2$ at the standard law was 28.65, 26.83 and 28.66. The rank
  argument gives the coverage guarantee, independently of simulation.
* For the sine example, quadrature across all troughs at frequencies
  $0,0.5,2.25,25$ gave $H^2/h^2$ between 0.4110 and 0.4113 at
  $h=10^{-4}$. The integrated integer divergence was 0.306852819.
  A small search exercise at $n=128$ uses $[0,8]$, a pilot threshold
  of 0.15 and radius four, then a numerical mesh and local refinement
  of the contrast. It checks moderate-frequency computations alone.
  The helper returns transformed-data estimates and leaves projection
  to the caller. The asymptotic threshold concerns an ideal search.

These checks use ordinary floating point. Rank calibration assumes
independent continuous draws, positive fitted scale and no numerical
loss of the short spacings. The sine illustration requires resolution
of the oscillations and does not use the library's large-argument
phase reduction. The exact transition at the critical band growth,
approximation error in very large searches and independent proof
review remain separate from these results for
[#151](https://github.com/JonasMoss/univariateML/issues/151).
