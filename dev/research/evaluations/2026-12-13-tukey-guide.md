# Tukey lambda at a glance

13 December 2026 · Pointwise limits for the exact global maximum of
the [fitted family](../../../univariateML-cpp/include/cppunivariate/distributions/tlambda/README.md).
All 30 rows in the [asymptotics map](../asymptotics-coverage/coverage.csv)
now have Lean evidence, covering 27 estimator laws and three incompatible cases. A separate shape-only
fit is supported by the code and covered below, outside the 30 rows.
The [16 December Lean results](../asymptotics-coverage/pointwise-tools.md#tukey-estimator-laws)
cover all compatible regular truths below one half. They give the joint
limit of the exact fit and likelihood gain, including selection when the
lower bound binds. Near fits have the same scaled estimator law. The
[two-endpoint Lean results](../asymptotics-coverage/two-endpoints.md)
include the joint critical fits, the fractional location law with
both scale and shape held, and the [joint fractional fits](../asymptotics-coverage/two-endpoints.md#fractional-tukey-global-laws)
with gain and both extremes. At the [uniform aliases](../asymptotics-coverage/two-endpoints.md#tukey-uniform-aliases)
Lean proves the [joint law](../asymptotics-coverage/two-endpoints.md#global-clearance-limit)
of both sample gaps, score, shape, gain, exact uniform selection,
endpoint displacements and clearances for every measurable rule that
maximizes globally with probability tending to one.

For iid observations the quantile is
$$
 \mu+\sigma\frac{u^\lambda-(1-u)^\lambda}{\lambda}
$$
with logistic continuation at zero. A free shape satisfies
$-1\le\lambda\le1$ when location is free, and $\lambda\le1$ when
location is held. A **held shape** may lie outside these bounds.
For $\lambda>0$ write $b=\sigma/\lambda$. The endpoints are
$\mu-b,\mu+b$. Estimating $b$ and estimating $\sigma$ can have
different rates even though they are exactly proportional at fixed
shape. Rates here multiply estimation errors.

![Six likelihood profiles using a common set of probability draws](2026-12-13-tukey-profiles.png)

The [plot script](2026-12-13-tukey-profiles.py) uses NumPy, SciPy
and Matplotlib. With $\sigma,\lambda$ known the feasible interval
is $[X_{(n)}-b,X_{(1)}+b]$. Its left end puts the upper support
boundary at the maximum. Its right end puts the lower boundary at
the minimum. The example uses a single set of 48 probability draws
and shows log likelihood, with the best value subtracted. At 2.5
the contact in this example need not occur for every finite sample.

## Choosing the limiting law

| True shape | Fitted coordinates | Pointwise result |
|---|---|---|
| Below $1/2$ | Any compatible subset | [Root-$n$ Gaussian](2026-12-13-tukey-regular.md), projected at the active lower shape bound |
| $1/2$ | Moving endpoints | [Gaussian with rate $\sqrt{n\log n}$](2026-12-13-tukey-joint.md), in units of true radius |
| $(1/2,1)$ | Moving endpoints | [Poisson score roots at rate $n^\lambda$](2026-12-13-tukey-joint.md) |
| Uniform | Free scale and shape | [Exactly uniform with limiting probability one half](2026-12-13-tukey-branch.md#uniform-truth-with-scale-and-shape-free), otherwise $1-\hat\lambda$ has order $n^{-1/2}$ |
| Uniform | Fixed shape or fixed scale | Shortest feasible interval or location plateau, as detailed below |
| Above one, excluding two | Held shape, free scale | [Extreme contact](2026-12-05-asymp-supp-report.md#tukey-lambda-shape-held-non-alias-bounded-jump-row-104) at rate $n$ |
| Above one, excluding two | Only location free | [Laplace limit](2026-12-13-tukey-contact.md) at rate $n/\sigma$ |
| Above one, excluding two | Shape free | Incompatible with the fitted shape range |

### Below one half

The [regular proof](2026-12-13-tukey-regular.md) includes heavy
tails without a finite mean or variance, the logistic case and
positive shapes with vanishing endpoint density. At $\lambda=-1$
the lower bound is active only if both location and shape are
estimated. Then the exact bound wins with limiting probability
one half, and the limit is the information projection of a
Gaussian. Holding location removes this lower bound.

### Critical and fractional shapes

For $1/2\le\lambda<1$ normalize by true radius and measure both
support displacements **outward**. Let $F_L,F_R$ denote the two
independent limit log likelihoods from the [joint theorem](2026-12-13-tukey-joint.md#limit-experiment-and-theorem).
At the critical value they are unit-information Gaussian quadratics.
Above it they are compensated Poisson sums with intensity
$\lambda^{-1} y^{1/\lambda-1}dy$. Each has a unique maximizer.
The following restriction table gives all seven nonempty fits.
Use the joint theorem, the [location proof](2026-12-13-tukey-fractional.md),
the [earlier held cases](2026-12-05-asymp-supp-report.md) and the
[shape-only corollary](2026-12-13-tukey-joint.md#additional-corollary-for-shape-only).

| Held | Limiting displacements $(z_L,z_R)$ | Shape effect |
|---|---|---|
| Nothing | Maximize separately | Independent root-$n$ shape |
| Location | Maximize on $(z,z)$ | Independent root-$n$ shape |
| Scale | Maximize separately | Shape fixed by radius |
| Shape | Maximize separately | No shape error |
| Location and scale | Maximize on $(z,z)$ | Shape fixed by radius |
| Location and shape | Maximize on $(z,z)$ | No shape error |
| Scale and shape | Maximize on $(-z,z)$ | No shape error |

Use the same rate on both endpoints. Then the scaled location
and radius errors divided by $b_0$ tend to $(z_R-z_L)/2$ and
$(z_R+z_L)/2$ respectively. With scale held, multiply the second
of these limits by $-\lambda_0$ to obtain the shape limit.
With both scale and shape free the root-$n$ shape and scale errors
are perfectly correlated to first order. The faster contrast is
$\hat\sigma/b_0-\hat\lambda$.

### Two uniform representations

At shape one the radius is $\sigma$, and at two it is $\sigma/2$.
Free shape always uses the representation at one. Take a uniform
truth of radius $b_0$. Independent mean-one exponentials $E_L,E_R$
give the limiting inward sample gaps after multiplication by
$n/(2b_0)$. This follows by raising the remaining interval mass
to the $n$th power.

* **Free scale, held uniform shape.** The shortest interval wins.
  It runs between the two extremes for free location, or has radius
  $\max_i|X_i-\mu_0|$ if location is held. Recover $\sigma$ by
  multiplying the radius by the held shape.
* **Free scale and shape.** Use the principal scale $b_0$ as centre
  for the scale error. The limiting support is the same to order
  $1/n$ as in the preceding case. Put $U_i=(X_i-\mu_0+b_0)/(2b_0)$.
  The sign of the sum of $1+\log(U_i(1-U_i))/2$ decides the branch
  with probability tending to one. A negative sign selects the
  exact uniform. A positive sign produces positive clearances
  of order $n^{-3/2}$ at the formerly binding extremes. With
  location held only the closer boundary binds. See the
  [joint law including the clearance constants](2026-12-13-tukey-branch.md#uniform-truth-with-scale-and-shape-free).
* **Held scale, free location.** At a held uniform shape every
  location in $[X_{(n)}-b_0,X_{(1)}+b_0]$ wins. If shape is free
  and the held scale is $b_0$, shape one wins exactly with this
  same interval. Every smaller fitted shape has density strictly
  below $1/(2b_0)$ everywhere. In both cases the interval centred
  at $\mu_0$ and multiplied by $n/(2b_0)$ tends to $[-E_R,E_L]$.
  A single location law requires a selection rule.
* **Only shape free.** With compatible principal scale, the peak
  bound again gives the exact answer one. See the [shape-only proof](2026-12-13-tukey-branch.md#additional-corollary-for-shape-only).

**Holding the original scale at shape two changes the experiment.**
If the generating scale is $\sigma_2$ and shape is estimated with
$\sigma=\sigma_2$ held, the truth has radius $\sigma_2/2$ but the
smallest fitted radius is $\sigma_2$. This is misspecification.
Shape one still wins by the peak bound. With location free the
maximizing interval is $[X_{(n)}-\sigma_2,X_{(1)}+\sigma_2]$
and converges to $[\mu_0-\sigma_2/2,\mu_0+\sigma_2/2]$. Its
endpoints have fluctuations $(-E_R,E_L)$ after centering at those
distinct limits and multiplying by $n/\sigma_2$. With location
held at truth it is feasible in every sample. The per-observation
log likelihood loss against the true uniform is exactly $\log 2$.
The contracting-interval result uses the converted scale.

### Nonuniform shapes above one

Only held shape applies. The sample has positive limiting density
$1/\sigma$ at either endpoint, so inward sample gaps multiplied by
$n/\sigma$ converge to independent mean-one exponentials. With
free scale use the shortest feasible interval, exactly for
$1<\lambda<2$ and with probability tending to one for $\lambda>2$
when location is free. With held centre use the maximum absolute
deviation for the radius. See the
[held-shape](2026-12-05-asymp-supp-report.md#tukey-lambda-shape-held-non-alias-bounded-jump-row-104)
and [held-centre](2026-12-05-asymp-supp-report.md#tukey-lambda-held-lambda-and-location)
results.

With only location free, one contact wins asymptotically by a fair
sign independent of both gaps. This gives the standard Laplace law
in $n/\sigma$ units. The [Lean proof](../asymptotics-coverage/two-endpoints.md#tukey-contact-competition)
uses reflection for $1<\lambda<2$, including the infinite-variance
score regime. The written law for the difference of the two contact log likelihoods
has three different normalizations, $n^{\lambda-1}$ below $3/2$,
$\sqrt{n/\log n}$ at $3/2$, and $\sqrt n$ above $3/2$. The
[contact proof](2026-12-13-tukey-contact.md) and
[earlier simulation](2026-12-13-boundary-checks.md#tukey-location)
explain why a score approximation can still be inaccurate near the transition.

## Numerical checks for the new joint results

Run `python3 dev/research/evaluations/2026-12-13-tukey-joint-check.py`
with NumPy and SciPy from the repository root. The [script](2026-12-13-tukey-joint-check.py)
uses 160 samples per row and seed 20261213. It evaluates prescribed
trials and scores. It does not solve the global optimization problem
or measure the fitter's output frequencies.

At uniform truth write $v=Z_n/I$ as in the uniform theorem.
For $v\ge .25$ evaluate $\lambda=1-v/\sqrt n$ and the predicted
clearance $v/(k_J n^{3/2})$ in units of the true halfwidth.
The bracket check requires all clearance scores positive at half
that gap and negative at twice the gap. Errors compare log gain
over the fitted uniform with $Z_n^2/(2I)$.

| Sample size | Trials with $v\ge .25$ | Brackets, free centre | Brackets, held centre | Median error, free | Median error, held |
|---:|---:|---:|---:|---:|---:|
| 1024 | 73 | 45 | 46 | .57608 | .28091 |
| 16384 | 83 | 82 | 80 | .17725 | .08185 |
| 65536 | 81 | 81 | 80 | .09783 | .04066 |

Even at 65536, of 84 positive-score trials only 65 free-centre and
76 held-centre probes improved on uniform, using a floor of .25
on $v$. A losing trial does not rule out another improving trial.

For shapes .5 and .75 the checks move both endpoints outward by
.5 in their scaled coordinates and move independent shape by .25
in root-$n$ units. The reference is the critical score at zero
minus the displacement, or the compensated Poisson score truncated
at process time 65536. The shape reference is the fixed-support
score sum divided by $\sqrt n$ minus .25 times its information.
Median absolute errors for the free left endpoint fell from .10941
to .08678 at .5 and from .25810 to .09722 at .75 as sample size
went from 1024 to 65536. The corresponding shape errors fell from
.85712 to .75225 and from .39949 to .18091. These illustrate slow
critical convergence. Changing the Poisson cutoff from 16384 to
65536 changed its left score by median .01825. The program also
checks analytic scores against finite differences. These diagnostics
leave floating-point and truncation error.
