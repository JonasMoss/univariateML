# Global fits with a held shape at a moving beta endpoint

Written proof for the [pointwise inventory](README.md). This covers
12 generalized beta and 13 nonstandard beta rows originally supported by local Lean evidence.
The final sections also treat unit and subunit cases and free-shape spikes.
The argument concerns the ideal likelihood, including regimes without
a numerical implementation. A held parameter always has its true value.

**Lean status.** All 24 one-edge rows with held moving-edge shape above
one now have formal global limits. The [nine endpoint-only rows](pointwise-tools.md#one-free-endpoint)
use a scalar comparison. The [15 joint rows](pointwise-tools.md#one-beta-endpoint-with-free-nuisance-parameters)
use a different proof from the compactification below. Five log density
values give parameter recovery, and log concavity gives a uniform empirical
comparison. Lean proves attainment and uniqueness with probability tending
to one, and consistency with total log likelihood loss tending to zero in
probability. The almost sure eventual assertion and the larger slack below
remain written. For [two free endpoints](pointwise-tools.md#regular-coordinate-fits)
Lean now proves global attainment and uniqueness with probability tending
to one and the joint Gaussian limit in physical coordinates when both
shapes exceed two. For [all other pairs of held shapes above one](two-endpoints.md#nonstandard-beta-with-two-free-endpoints),
Lean proves the same attainment and uniqueness statement and independent
limits at the two endpoint rates on standardized support. At [one or two unit contacts](two-endpoints.md#inclusive-beta-contacts)
with both shapes at least one, the inclusive maximizer exists and is
unique almost surely for each sample size of at least two. Its endpoint
limits are independent. For two superunit shapes the stronger almost
sure eventual assertion remains written.

## One theorem for 24 rows

Let $X=bV^{1/a}$ with $V\sim\mathrm{Beta}(p,q)$, $p,a,b>0$ and **held**
$q>1$. Fit $b$ and any subset of $(p,a)$ on their full positive domains.
For iid data at fixed finite positive parameters, almost surely for all
sufficiently large sample sizes the ordinary likelihood attains its maximum
at a unique finite point. Every competitor whose total log likelihood is
at least the true value minus $o(n)$ converges to truth. This is almost sure
for almost sure slack and in probability for stochastic slack. All the
limits below concern exact maximizers, defined arbitrarily on failure.

| Model | Free endpoint | Held shape $q$ | Other coordinates | Transform to $X$ |
|---|---|---|---|---|
| [Generalized beta](../../../univariateML-cpp/include/cppunivariate/distributions/genbeta/README.md) | $b=$ `scale` | `shape2` | $p=$ `shape1`, $a=$ `shape3`, either, both or neither free | Identity |
| [Nonstandard beta](../../../univariateML-cpp/include/cppunivariate/distributions/nsbeta/README.md) | Upper $U$ | `shape2` | $p=$ `shape1` held or free, $a=1$ | Observation minus held $L$ |
| Nonstandard beta | Lower $L$ | `shape1` | $p=$ `shape2` held or free, $a=1$ | Held $U$ minus observation |

In the last two rows $b=U-L$. The opposite shape $p$ may be **any**
positive number. In particular the opposite endpoint may have an infinite
density. A sample drawn from the true law avoids that held point almost
surely. Each of the eight fitting regimes has three edge cases.

Put $d=\log(b/b_0)$ and let $\eta$ comprise the free coordinates of
$(p,a)$. Write $I$ for the covariance of the one-observation score at
truth in the coordinates specified below. Use
$C=a_0^q/B(p_0,q)$, the leading density coefficient of
$Y=\log(b_0/X)$ at zero.

* For $q>2$, $\sqrt n(\hat d,\hat\eta-\eta_0)$ converges to
  $N(0,I^{-1})$ using the joint score.
* For $1<q\le2$, $\sqrt n(\hat\eta-\eta_0)$ converges to
  $N(0,I^{-1})$ using only the nuisance score, independently of the
  endpoint limit. Omit an empty block.
* At $q=2$, $\sqrt{n\log n}\,\hat d\Rightarrow N(0,2/C)$.
  At $1<q<2$, $n^{1/q}\hat d$ tends in distribution to the unique
  zero on $(-\min N,\infty)$ of
  $$
    T(z)=\int_0^\infty y^{-1}(N-\nu)(dy)
      +\int_0^\infty [(y+z)^{-1}-y^{-1}]N(dy),
    \qquad \nu(dy)=C y^{q-1}dy ,
  $$
  where $N$ is a Poisson point process of intensity $\nu$.
  Compensate at zero in $L^1$ and at infinity in mean square.

For the original endpoint error multiply the displacement limit by $b_0$
for an upper endpoint, by $-b_0$ for a lower one. These are joint
transformations, including any Gaussian cross covariances.

## A compact shape space and exclusion of escapes

Transform observations to $W=-\log X$, with location $s=-\log b$ and
rate $\lambda=pa$. The Jacobian is common across fits. The density is
$\lambda k_p(\lambda(W-s))$, with
$$
 k_p(v)=e^{-v}\frac{\Gamma(q+p)}{\Gamma(q)\Gamma(1+p)}
       (1-e^{-v/p})^{q-1},\qquad v>0 .
$$
Set it to zero below and at zero. On $p\in[0,\infty]$ the limiting
kernels are
$$
 k_0(v)=e^{-v}\mathbf1_{v\ge0},\qquad
 k_\infty(v)=e^{-v}v^{q-1}/\Gamma(q)\quad(v\ge0)
$$
and zero on the negative half-line. The full contact value of $k_0$
bounds every joint approach, since the gamma ratio including the factor
$1/\Gamma(q)$ tends to one and the power factor is at most one.
For $p\ge1$ that ratio is bounded by a constant times $p^{q-1}$ by
Stirling's formula, and $1-e^{-v/p}\le v/p$. For $p\le1$ use boundedness
of the ratio and the bound one on the power factor. Thus the kernel is
jointly upper semicontinuous, including at the two shape ends, and
$$
  k_p(v)\le A_q e^{-v/2},\qquad v\ge0.
$$
This single bound treats the coalescing scale and shape limits together.

For any fit with positive likelihood $s\le W_{(1)}$. The mean log
likelihood is at most
$$
  \log(A_q\lambda)-\tfrac12\lambda(\bar W-s).
$$
Almost surely $W_{(1)}\to s_0$ and $\bar W\to E W>s_0$, with finite
mean, while the true average log likelihood tends to a finite value
by the edge power and exponential tail. The displayed bound confines
every competitive fit to a common compact interval of rates away from
zero and infinity, then to a compact interval of locations. This works
also for any fixed nonconstant sample with a finite comparison value.

Take a convergent subsequence in these intervals times $[0,\infty]$.
The empirical law paired with the point mass at the trial parameter
converges weakly almost surely along this subsequence to the true law
paired with the limit. Apply upper semicontinuous Portmanteau to the
log density, bounded above here, allowing $-\infty$ by truncation from
below. The limiting expected log density must be at least the true one.
Relative entropy forces equality of laws. Support recovers $s$, and the
exponential tail slope recovers $\lambda$. The exponential kernel is
excluded by the vanishing density at zero, the gamma kernel by its
extra power at infinity. For finite $p$, the tail coefficient of $k_p$
after removing $e^{-v}$ is strictly increasing in $p$, since
$\psi(p+q)>\psi(p+1)$. Hence $p=p_0$ and $a=\lambda/p=a_0$.

This argument compares to truth on every slice, even if a limiting
competitor in the larger family would violate a hold. Outside any fixed
neighborhood of truth there is eventually a strictly positive gap per
observation, by the same subsequence argument. Inside a small closed box
of ordinary parameters the likelihood is continuous, including zero at
contact. It attains a positive maximum, necessarily interior to the box
and strictly clear of all observations, eventually almost surely.
Measurable selection is available by a countable compact exhaustion of
the ordinary slice, taking the first box attaining the supremum and a
measurable compact maximizer there. The stochastic-slack assertion follows
by extracting almost surely convergent subsequences of the normalized
slack.

## Why a local limit applies to every global fit

In $(d,\eta)$ the single-observation log likelihood on $W$ is
$$
 (q-1)\log t+H(t,\eta),\qquad t=Y+d>0,
 \qquad H=\log\frac{a}{B(p,q)}-pa t+
         (q-1)\log\frac{1-e^{-at}}{t}.
$$
On a fixed compact nuisance box inside the positive orthant, $H$ and
derivatives through order three are bounded by $K(1+t)$ down to zero.
This follows from the smooth positive extension of $(1-e^{-u})/u$
at zero and exponential decay of the derivatives of $\log(1-e^{-u})$
at infinity. The smooth part extends slightly through zero. Thus its
average Hessian obeys a uniform strong law there for small $|d|$.
The only singular Hessian entry is $-(q-1)/t^2$ in the $d$ direction.

All scores have mean zero, using the zero contact density for the
endpoint. For $q>2$ the expected Hessian is minus the score covariance
by differentiation or integration by parts, since the density derivative
also vanishes at contact. For the nuisance block alone this identity
holds for every $q>1$. These covariances are positive definite when
present. The endpoint score has an unmatched pole. In the full nuisance
chart $(\lambda,a)$ the scores modulo constants are $-Y$ and
$(q-1)Y/(e^{aY}-1)$, independent modulo constants. A restriction to
any free subset in the original coordinates preserves full rank.

Replace $1/t^2$ by $\min(M,1/t^2)$, extending the clipped function
continuously at zero. This gives an **upper** bound in matrix order on
the observed Hessian. At truth the resulting expectation is negative
definite for large fixed $M$. For $q>2$ use convergence to $-I$.
For $q\le2$ the endpoint diagonal tends to $-\infty$, the mixed block
stays bounded, and the nuisance block is negative definite if present.
Continuity and the uniform strong law now give strict concavity on
a sufficiently small fixed convex box intersected with $d>-Y_{(1)}$,
eventually almost surely. This proves uniqueness and makes every
stationary point there the same global estimator on that event.
In particular the [local fit theorems](../evaluations/2026-12-05-asymp-lroot-report.md)
can be used even when stated for a constructed local solution.

## Direct derivation of the joint laws

For $q>2$, $\sqrt nY_{(1)}\to\infty$ in probability. On bounded
root-$n$ windows the sample Hessian divided by $n$ converges uniformly
in probability to $-I$. For the singular part use $\max_i|d|/Y_i=o_p(1)$
and the law of large numbers for $1/Y^2$. The multivariate score CLT
gives the quadratic limit. With arbitrarily high probability a sufficiently
large fixed rescaled sphere has strictly lower likelihood than truth by
positive definiteness and score tightness. Its interior maximum therefore
solves the score equation and the preceding uniqueness argument applies.

For $1<q\le2$ use $r=n^{1/q}$ when $q<2$, $r=\sqrt{n\log n}$
when $q=2$. On $d=z/r$ with bounded feasible $z$, maximize over a
small fixed closed nuisance ball. The nuisance Hessian is uniformly
negative definite after division by $n$ on this ball and the nuisance
score at truth changes by $O_p(n/r)=o_p(\sqrt n)$, uniformly in $z$.
Thus the optimizer is interior with probability tending to one and,
writing $L$ for total log likelihood,
$$
 \sqrt n(\hat\eta(z)-\eta_0)
   =I^{-1}L_\eta(0,\eta_0)/\sqrt n+o_p(1)
$$
uniformly, by Taylor expansion. No lower bound on the clearance beyond
positivity is needed since the singular log term is independent of $\eta$.
By the same smooth derivative bounds the profiled derivative with
respect to $z$ is
$$
 \frac{q-1}{r}\sum_i(Y_i^{-1}-E Y^{-1})
 +(q-1)\sum_i\left[\frac{1}{rY_i+z}-\frac{1}{rY_i}\right]+o_p(1).
$$
Indeed the centered smooth score costs $O_p(\sqrt n/r)$ and its
change costs $O_p(n/r^2+\sqrt n/r)$.

Here the density of $Y$ is $C y^{q-1}(1+O(y))$ at zero with an
exponential tail. The [beta endpoint score calculation](../evaluations/2026-12-13-beta-edges.md)
therefore applies directly. In detail, for $q<2$ the points $rY_i$
converge by the rare-cell multinomial limit. Truncating the compensated
first sum below $\epsilon$ costs $O(\epsilon^{q-1})$ in mean absolute
value. The tail above $M$ costs $O(M^{q-2})$ in variance and the
increments there cost $O(M^{q-2})$ in expected supremum for bounded
$z$ and $M>2\sup|z|$. The low points omitted from the increment occur
with probability $O(\epsilon^q)$. Thus on compact intervals strictly
above the random first pole the derivative tends to $(q-1)T$, jointly
with that pole, by coupling truncated point lists and removing cutoffs.
The limit decreases strictly from positive infinity to negative infinity.
For the latter use divergence of $\sum_{y\in N,y>1}1/y$ by finite tail
variance of the compensated sum and divergence of its compensator.
The nuisance CLT is independent of the limiting point process. On any
bounded scaled window the probability is $O(1/n)$ and the nuisance
score is bounded near zero, so inserting its scaled characteristic
factor changes each rare-cell contribution by $o(1/n)$.

For $q=2$ put $Q=1/Y$. Then $P(Q>x)\sim C/(2x^2)$.
Truncation at $r$ changes the sample with probability $o(1)$ and
the normalized mean by $O(n/r^2)$. The second moment truncated at
$r$ is asymptotic to $C\log r$ and its portion above $\epsilon r$
is bounded for fixed $\epsilon>0$. Lindeberg gives a $N(0,C/2)$
first term jointly Gaussian with the nuisance score, independently
since the unscaled cross moment is finite and $\sqrt n/r\to0$.
The fourth truncated moment is $O(r^2)$, so $\sum Q_i^2/r^2\to_p C/2$.
Since $\max_i Q_i/r=o_p(1)$ the increment is $-z C/2+o_p(1)$
uniformly on compact sets. In either case bracket the simple limit
zero by opposite signs strictly inside the feasible interval, first
on bounded windows away from the pole and then exhausting the interval.
The interior profiled root is the unique global fit with probability
tending to one. This also proves the joint limits for every selection.

## Two free endpoints with both shapes held

The regular two-endpoint row has both shapes above two. The same global
argument by concavity below works for both shapes above one.
For $X=L+(U-L)V$ with $V\sim\mathrm{Beta}(p,q)$ put
$z_i=dX_i+e$, $d=1/(U-L)>0$, $e=-Ld$. The log likelihood up to a
constant is
$$
 n\log d+(p-1)\sum_i\log z_i+(q-1)\sum_i\log(1-z_i).
$$
It is strictly concave on the convex open set $0<z_i<1$, $d>0$.
For a nonconstant sample $d$ is bounded above by the reciprocal range
and $e$ is bounded. The objective tends to $-\infty$ on the boundary,
so the unique maximum exists already for $n\ge2$ almost surely.
For consistency, any competitive sequence has $d$ bounded away from
zero by $n\log d$, and eventually bounded above since the sample
range tends to the true width. Apply the upper semicontinuous empirical
argument above on that compact set. Support identifies both parameters.

For $p,q>2$ the ordinary joint root-$n$ Gaussian limit has covariance
the inverse score covariance in $(L,U)$. The root-$n$ ball argument
above applies to both poles, whose squares are integrable and whose
scores are independent modulo constants by their distinct poles.
For the other held-shape pairs above one use the joint
[beta endpoint laws](../evaluations/2026-12-13-beta-edges.md).
The concavity argument then identifies their local solution globally.

## Unit contact and aliases

For nonstandard beta with one endpoint free and all other parameters
held, [the Lean results](pointwise-tools.md#inclusive-contact) give the
unique inclusive fit almost surely for all positive sample sizes at
unit moving shape. They also show that the strict-support product
vanishes at the fit. With the opposite shape free, the
[full-sample proof](pointwise-tools.md#full-sample-at-contact) gives the
joint limit below for either endpoint. The inclusive fit is almost
surely unique simultaneously for every $n\ge 2$.

For the eight one-edge regimes in the table with $q=1$ **held**, use
the inclusive endpoint convention. On a strict support use the same
formulas for the supremum in the closure. For any fixed $\lambda=pa$
the density is $\lambda X^{\lambda-1}/b^\lambda$ up to $b$, so
$\hat b=X_{(n)}$ exactly. With either factor free and nonconstant data,
the full-sample maximum has
$$
 \hat\lambda=\frac{n}{\sum_i\log(X_{(n)}/X_i)}.
$$
If both factors vary every positive factorization is a maximizer.
If just one varies divide by the held factor, and if neither varies
keep $\lambda$ fixed. The [held-factor theorem](../../lean/Asymptotics/Families/GenBetaUnitFactor.lean)
uses this full-sample numerator for either choice of held factor.
The [product theorem](../../lean/Asymptotics/Families/GenBetaSingularRidge.lean)
includes the duplicate generalized beta
`shape2=1` row with only `shape2` held.

Indeed $Y_i=\log(b_0/X_i)$ are iid exponentials of rate $\lambda_0$.
The minimum and the unordered excesses over it, excluding the minimum,
are independent by memorylessness. The latter are $n-1$ exponentials
of the same rate. Thus $-n\hat d$ is exactly exponential of rate
$\lambda_0$, independently of $\hat\lambda$ if fitted, and
$\sqrt n(\hat\lambda-\lambda_0)\Rightarrow N(0,\lambda_0^2)$
by the CLT and delta method. The numerator in the display is $n$,
even though only $n-1$ terms contribute. A deleted conditional fit
using $n-1$ has the same limit but differs on finite samples.
Return to the endpoint scale by the signed width factor above.

When both nonstandard beta endpoints move with both shapes held,
first exclude any subunit shape as below. A unit shape forces exact
contact at its sample extreme by the width penalty in the
[beta log likelihood](../evaluations/2026-12-13-beta-edges.md).
With two units the unique fit is the sample range, and $n$ times the
two inward errors divided by true width tend jointly to independent
unit-rate exponentials, by the joint survival probability
$(1-(x+y)/n)^n$ at fixed $x,y\ge0$ for large $n$.

With one unit and opposite shape $k>1$, the inverse-affine objective
of the preceding section stays strictly concave on the feasible region
including the forced contact. The nonunit side supplies strict curvature
in the intercept. The same bounds ensure attainment and consistency.
The [joint beta theorem](../evaluations/2026-12-13-beta-edges.md#joint-limit-and-stationary-point-rule)
gives an inward unit-side error at rate $n$ in true width units with
exponential limit of rate $k$, independent of the opposite endpoint.
The opposite endpoint obeys the one-edge law above with $q=k,p=a=1$.
In particular the exact-contact choice does not introduce an additional
root-$n$ term.

## Unbounded likelihood

If a moving endpoint has its own shape free or held below one, the
global likelihood is unbounded almost surely at every sample size,
whatever the true value of a free shape. For generalized beta this
shape is $q$. For nonstandard beta it is the shape of the corresponding
side. Fix a subunit value on that side, keep the opposite endpoint
strictly beyond the sample and fix all other coordinates at admissible
values. Bring the chosen endpoint to its sample extreme from outside.
Its contact factor diverges as the clearance to the power shape minus
one, with a positive finite multiplier. Every other observation away
from contact has a finite positive limiting contribution. The held
opposite endpoint, if any, lies strictly beyond the sample almost
surely even for a subunit opposite shape. With both endpoints moving,
one such spike suffices.

This includes **both** all-free generalized beta entries for true
$q=1$ (`edge exponent =1` and `shape2=1`). Imposing the unit shape
during fitting changes the likelihood domain. The quotient law above,
a conditional fit deleting the extreme, and any nearby local branch
in an unrestricted fit describe separate questions. None overrides
the unbounded verdict.
