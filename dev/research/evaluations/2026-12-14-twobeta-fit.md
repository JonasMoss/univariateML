# One calibration across Gaussian and Poisson beta endpoints

Written proof, 14 December 2026 · [Metric](2026-12-14-twobeta-metric.md) ·
[Gaussian transitions](2026-12-14-twobeta-gaussian.md) ·
[Poisson and mixed experiments](2026-12-14-twobeta-poisson.md)

**Result.** Both endpoints and both shapes can be estimated jointly.
For any fixed compact set of true shape pairs strictly inside a fitting
box above one, an ideal parametric bootstrap gives asymptotically exact
joint coverage, uniformly in both shapes, location and scale. This
includes two fractional endpoints, two drifting critical endpoints, a
mixture, and regular endpoints. The method need never classify the
observed shapes as below, at or above two. The distribution of the
limiting error generally changes with the limiting shapes.

One statistic gives rectangles. The other uses a profile likelihood
ratio. For finite-sample protection of the endpoint pair see the
[shape grid construction](2026-12-14-twobeta-envelope.md). Simulating
at each candidate law also gives a finite-sample construction for
**all four** parameters.
These are mathematical procedures. Fitting restrictions, simulation
error and slow convergence all matter in applications.

## Fit and statement

Take iid data with $(X-\ell)/(r-\ell)\sim\mathrm{Beta}(p_1,p_2)$,
$\ell<r$, $w=r-\ell$. Fit both endpoints freely and both shapes on
a fixed box $[L,U]^2$, $1<L<2<U<\infty$. Use any measurable global
maximizer, denoted by hats. To preserve exact location and scale
equivariance choose it after reducing the data to unit sample range
and minimum zero, then transform back. Constant samples have probability
zero for $n\ge2$. The unrestricted likelihood permitting subunit
shapes is unbounded. This paper does not identify the constrained fit
with the [package result](../../../univariateML-cpp/include/cppunivariate/distributions/nsbeta/README.md).

Let $K$ be any compact subset of $(L,U)^2$. Use the same functions for
**every** pair $q$ of fitted shapes. With $k=3-j$ define
$$
 D_q=q_1+q_2-1,\qquad
 R_j(q)^2=nD_q q_k\int_{n^{-1/q_j}}^1 x^{q_j-3}\,dx .           \tag{1}
$$
Use the positive square root and the [continuous formula](2026-12-14-twobeta-gaussian.md#scores-and-normalization)
at and near two. Given a candidate $\theta=(\ell,r,p)$ form
$$
 V_n(\theta)=\left(
 R_1(\widehat p)\frac{\ell-\widehat\ell}{\widehat w},
 R_2(\widehat p)\frac{\widehat r-r}{\widehat w},
 \sqrt n(\widehat p_1-p_1),\sqrt n(\widehat p_2-p_2)
 \right),\qquad \widehat w=\widehat r-\widehat\ell .            \tag{2}
$$
Fix any nonempty subset $S$ of the four coordinates. Use one of

* $T_n=\max_{i\in S}|V_{n,i}|$, depending only on the specified coordinates.
* $T_n=2(\sup\ell_n-\sup_{\theta_S\ \mathrm{specified}}\ell_n)$,
  where $\ell_n$ here denotes total log likelihood and both optimizations
  use the same shape box. Set the statistic to infinity for an infeasible
  null.

To calibrate simulate iid samples of size $n$ from the **fitted law**,
refit each using the same box and compute its statistic with the
generating coordinates specified. By equivariance one may use endpoints
zero and one throughout simulation. Let $c_n$ be the conditional
$1-\gamma$ quantile, $0<\gamma<1$, using the left inverse of the CDF.
Retain candidate values with $T_n\le c_n$. For a rectangle intersect
with the admissible domain if desired.

**Theorem.** With $C_n$ the resulting set,
$$
 \sup_{\ell<r,\ p\in K}
 \big|P_{\ell,r,p}^n\{\theta_S\in C_n\}-(1-\gamma)\big|\to0.    \tag{3}
$$
The coordinate diameters are bounded in probability uniformly at
orders $w/R_j(p)$ for endpoints and $1/\sqrt n$ for shapes.
Use zero diameter for empty sets. The same coverage conclusion holds
using the $k$th smallest of $B$ independent resimulated statistics
at levels $1-\gamma=k/(B+1)$ for **fixed** $1\le k\le B$, including
the randomness of the resamples. One can instead let $B\to\infty$
with $k/(B+1)\to1-\gamma$.

## Why a single scale works

It suffices to analyze arbitrary sequences in $K$ with $p\to a$.
Reduce to true support $[0,1]$. Let $F$ consist of indices with
$a_j<2$ and $G$ of the others. The Gaussian rate is $R_j(p)$ for
$j\in G$. For $j\in F$,
$$
 R_j(p)/n^{1/p_j}\longrightarrow
 d_j=\sqrt{(a_1+a_2-1)a_{3-j}/(2-a_j)}>0 .                   \tag{4}
$$
This follows by integration. No convergence of $(p_j-a_j)\log n$
is needed. On the fitting box the gradient of $\log R_j(q)$ is
$O(1+\log n)$ uniformly. Indeed write the integral as
$(\log n)/q_j$ times $\int_0^1\exp(-(1-2/q_j)u\log n)\,du$
and differentiate its logarithm. Root-$n$ errors in either shape
therefore change each normalization by a factor tending to one.

These are also the inverse distance scales in the
[metric comparison](2026-12-14-twobeta-metric.md#coordinates-and-uniform-comparison).
For clarity let $s=n^{-1/p_j}$, $R=R_j(p)$, $A=Rs$ and
$J(t)=\int_t^1 x^{p_j-3}dx$. For $a_j<2$ use (4) in
$n\Psi_{p_j}(1/R)$ to get a finite positive limit. Otherwise
$A\to\infty$ by the [Gaussian block](2026-12-14-twobeta-gaussian.md#gaussian-block).
Then $nR^{-p_j}=A^{-p_j}\to0$ and
$$
 \frac{J(1/R)-J(s)}{J(s)}
 =\frac{D_p p_{3-j}}{A^2}\int_{1/A}^1 y^{p_j-3}dy=o(1),
$$
since eventually $p_j\ge3/2$. Hence $n\Psi_{p_j}(1/R)\asymp1$
uniformly by compact subsequences. The
[two-point lower bound](2026-12-14-twobeta-metric.md#matching-lower-bound)
applies on shape rectangles with room for the stated alternatives.
It gives matching orders for honest sets when $\gamma<1/2$, without
a claim of optimal constants.

## From likelihood fields to global fits

Use the [Gaussian block](2026-12-14-twobeta-gaussian.md#gaussian-block)
and, when $F$ is nonempty, the
[mixed field](2026-12-14-twobeta-poisson.md#likelihood-field).
The outward displacements in true width units are
$h_1=(\ell-\ell')/w$, $h_2=(r'-r)/w$. Scale them by $n^{1/p_j}$
for $j\in F$ and by $R_j(p)$ for $j\in G$, calling the resulting
coordinates $u_j$. Write $z=(u_G,\sqrt n(q-p))$ for the Gaussian
coordinates. Under truth the limiting log likelihood relative to truth is
$$
 \mathcal L(u_F,z)=\sum_{j\in F}F_j(u_j)
              +z^T\Delta-\tfrac12z^TIz,                       \tag{5}
$$
with independent Poisson fields $F_j$ and Gaussian score
$\Delta\sim N(0,I)$, where $I$ is the positive definite normalized
information in the Gaussian block. Infeasible values have log
likelihood $-\infty$. On compact sets the **exponential** of the
sample contrast converges in distribution in the uniform topology.
The Poisson terms have unique interior maximizers $Z_j$ and tend
to $-\infty$ at contact and at positive infinity, by their strictly
decreasing scores and the first point. Hence the limit has bounded
upper level sets and a unique maximum. The same statements hold on
any coordinate slice through truth.

Here is the transfer to global optimization, including when one of the
scales is Poisson. The [global comparison](2026-12-14-twobeta-gaussian.md#global-comparison)
puts all global winners in a common ball of strict concavity with high
probability. The same compactness and expected-density argument puts
**every** trial within fixed total loss $M$ of truth or better there,
since $M/n\to0$. For large fixed radius $J$ the limiting exponential
on the sphere of radius $J$ in local coordinates is strictly below
$e^{-M}$ everywhere with arbitrarily high probability by (5).
Compact convergence gives this lower probability bound asymptotically
by the open-set inequality. A feasible trial outside that sphere
with gain at least $-M$ would yield such a trial on the sphere by
concavity on its segment to truth. The entire segment lies in the
concavity ball on the preceding event. This proves tightness,
simultaneously for all coordinate restrictions at truth.

Apply compact argmax convergence and let $J$ grow, or couple the
fields on a compact exhaustion and pass to tight subsequences.
Every limiting choice dominates all rational local competitors on
its slice. Continuity of the exponential and uniqueness identify
the limit, jointly for all maxima and values. In particular the
unrestricted-in-the-box local errors converge to $(Z_F,I^{-1}\Delta)$.
Each physical endpoint is consistent in true width units and the
shape errors are root-$n$ tight. By (4) and the plug-in argument after
it, (2) has the same limiting coordinates with $Z_j$ multiplied by
$d_j$ for $j\in F$, ordered as in (2). Each marginal has a continuous
law, by [the score-root result](2026-12-14-twobeta-poisson.md#poisson-score-roots)
and Gaussian nonsingularity. Thus the rectangular statistic has
a continuous limiting CDF.

## Profile likelihood and calibration

For the profile test evaluated at truth, the coordinate restriction
sets the selected errors to zero. The preceding joint convergence gives
$$
 T_n\ \Rightarrow\ \chi^2_{s_G}+
                 2\sum_{j\in F:\ h_j\text{ tested}}F_j(Z_j),       \tag{6}
$$
where $s_G$ counts the tested Gaussian coordinates (including shapes).
The terms are independent and $\chi^2_0$ denotes zero. To see the
Gaussian part, whiten the positive definite quadratic in (5) and take
the squared projection orthogonal to the restriction. For a tested
fractional endpoint its restricted term is $F_j(0)=0$.

Each $F_j(Z_j)$ is atomless. Condition on every point of its Poisson
process except the first. Given the second point, the first has a
density below it by the ordered Poisson law. Moving it from $y$ to
$y'$ changes the criterion at a common feasible $u$ by
$$
 (a_j-1)\{\log(1+u/y')-\log(1+u/y)\}.
$$
This includes the change to the compensated score. If $y'>y$, the
positive branch strictly decreases at every positive trial and the
negative branch strictly increases at every feasible negative trial,
while negative feasibility expands. Thus on positions with positive
maximizing argument the optimal value strictly decreases (compare at
the later optimizer), and on positions with negative optimizing argument
it strictly increases (compare at the earlier optimizer). The zero
optimizer occurs with probability zero by the root law. For any fixed
positive value at most two first-point positions can give it. This
also proves continuity of the law of (6) when only Poisson terms occur.

For either statistic write $G_{n,p}$ for its sampling CDF at truth.
There is no dependence on the true endpoints by equivariance. Along
**every** deterministic sequence $p\to a$ in the interior of the
fitting box, we have shown $G_{n,p}\to G_a$ uniformly in the argument,
since the limiting CDF is continuous. In particular all approaches
to the same $a$ have the same limit. Along such a sequence of truths,
$\widehat p\to a$ in probability. Thus
$\|G_{n,\widehat p}-G_a\|_\infty\to0$ in probability, by passing to
almost surely convergent further subsequences and applying the
deterministic assertion pathwise. This step uses refitting, including
**recomputing** the rates (1) for each bootstrap fit.

Consequently the bootstrap CDF at the observed statistic converges in
distribution to uniform on $(0,1)$ by the probability integral transform.
The largest bootstrap atom vanishes in probability, so use of the left
quantile, including a possible tie, gives coverage tending to $1-\gamma$.
For example acceptance is certain when the bootstrap CDF at the
observation is below the level, and impossible when its left limit
there exceeds the level. The empirical CDF with a growing simulation
budget gives the same result by the conditional iid CDF bound.
For fixed $B$ the observation and the $B$ simulated statistics converge
jointly to iid variables of law $G_a$, by conditional independence and
the convergence of the conditional CDF at every argument. Their rank
is asymptotically uniform. These arguments give (3) by taking convergent
subsequences of arbitrary shape pairs in $K$.

All these cutoffs are uniformly tight by the same argument. This
proves the rectangular diameter bound using (2). In the profile case,
a retained restriction has a fit within $c_n/2$ total log units of
the full optimum, hence within that much of truth or better. The
tightness argument for every fixed loss $M$ after (5) therefore applies.
One may define each profile set by projection of the closed likelihood
upper level set. For nonconstant data at finite cutoffs this is compact
by the [confinement proof](2026-12-14-twobeta-gaussian.md#global-comparison).
Measurability follows by compact exhaustion and continuity of the
product density.

## A finite-sample alternative for the full parameter

For $S$ equal to all four coordinates, use the same rectangular statistic
but take the quantile at the **candidate** shape pair $p$ for each
candidate, in place of the estimate $\widehat p$. Intersect with the
declared truth domain. This is ordinary test inversion. It covers with
probability at least $1-\gamma$ at every $n\ge2$ for any true point in
the domain. At truth the CDF used for the test is the exact sampling
CDF. Conditional randomization on equality gives exact coverage if
desired. At level $k/(B+1)$ the same holds with a randomized rank among
$B$ simulations per tested candidate. These assertions only require
that observations and simulations use the same measurable rule, with
the same handling of failure. Equivariance permits simulation on unit
support. They require no fitting consistency.

For the diameter claim restrict candidate shapes to $K$. With the
mathematical fit, the ideal quantiles are bounded uniformly
over $p\in K$ for sufficiently large $n$ by compact subsequences.
They are measurable functions of $p$, for instance by integrating
indicators of the statistic at rational cutoffs against the beta
product density. Thus this full set lies inside a rectangle of the
rates already proved. Projections give conservative endpoint sets.
This diameter argument uses ideal quantiles. A fixed simulation budget
with independently randomized tests at many candidate points would
require separate control of the simultaneous errors.

The distinction matters. At a specified endpoint pair alone the
shape remains unknown. Simulating under an estimated shape in (3)
gives an asymptotic result. Exact finite-sample rank calibration at
a fully specified law does not imply exact marginal coverage for
an endpoint pair. The [metric construction](2026-12-14-twobeta-metric.md#honest-sets-over-all-locations-and-widths)
also covers subunit shapes, where the likelihood analysis above
does not apply.

## Numerical check of joint endpoint coverage

Run [the seeded experiment](2026-12-14-twobeta-check.py) from the
repository root with Python 3, NumPy and SciPy.

```sh
nice -n 10 python3 dev/research/evaluations/2026-12-14-twobeta-check.py
```

Estimate all four parameters with shape box $[1.1,6]^2$, and test the
true endpoints $(0,1)$ jointly. Within each cell use 128 independent
samples. Both statistics use the same data and the same 39 fitted-law
bootstrap samples per fit, with the 38th smallest cutoff for nominal
95% coverage. For the profile test reoptimize both shapes at the
specified endpoints. Here $c=1/\log n$. The last column counts
original samples where the full fit reached either shape bound.

| $n$ | True shapes | Rectangle hits | Profile hits | At bound |
|---:|---|---:|---:|---:|
| 256 | $(1.5,2+c)$ | 111 | 125 | 0 |
| 256 | $(2-c,2+2c)$ | 106 | 119 | 0 |
| 256 | $(1.4,1.6)$ | 108 | 119 | 6 |
| 256 | $(2.5,3)$ | 96 | 121 | 1 |
| 2048 | $(1.5,2+c)$ | 117 | 121 | 0 |
| 2048 | $(2-c,2+2c)$ | 111 | 116 | 0 |
| 2048 | $(1.4,1.6)$ | 116 | 122 | 0 |
| 2048 | $(2.5,3)$ | 121 | 121 | 0 |

The rectangle can under-cover substantially even with both shapes above
two. The profile test did at least as well on these eight panels. The
Monte Carlo standard error near 95% is about 1.9 percentage points per
cell. This small comparison cannot establish finite-sample validity
or a uniform ranking of the two statistics.

The full optimization uses log endpoint gaps in sample-range units,
starting the shapes at $(2,2)$. The artificial gap bounds were inactive.
The largest projected gradient residual for the mean objective was
below $7\cdot10^{-8}$ across primary and null fits including bootstrap
samples. A diagnostic second start at $(1.35,3.5)$ on each original
sample changed total log likelihood by less than $3.2\cdot10^{-12}$.
These checks cannot certify global maximization. The script uses a
research optimizer independent of the package fitter.
