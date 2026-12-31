# From local likelihoods to pointwise laws

[Pointwise inventory](README.md) · [Formalization plan](../../roadmap/2026-12-14-pointwise-lean.md) · [Lean routes](../../lean/Asymptotics/README.md)

**18 December 2026.** The [two-endpoint theorem](two-endpoints.md)
derives the joint law of a fit and its gain from finite-dimensional
likelihood laws on a random domain. The same note covers the new
Tukey and nonstandard beta score arguments.

**16 December 2026.** A limit for a local maximum describes a global fit
once they agree with probability tending to one. For changing feasible
sets, comparison of values can give the limit directly. In both routes
the event of selecting a face can require a separate proof. The closure
theorem below concerns the possible true laws, independently of how a
likelihood is optimized.

These results supply common arguments for steps 3–6. The
[endpoint-only applications](#one-free-endpoint), joint Pareto fits
with free [scale](#pareto-threshold-and-scale) or [upper shape](#pareto-threshold-and-upper-shape)
and [joint beta fits](#one-beta-endpoint-with-free-nuisance-parameters)
cover 48 transfers. The [nine regular coordinate fits](#regular-coordinate-fits)
complete the 57 remaining after the fatigue transfers.
The [six held Birnbaum–Saunders transfers](fatigue.md#lean-result-and-proof-route)
use the earlier selection and restriction results.

## Uniform separation for log-concave fits

[LogConcaveFit.uniform_gap](../../lean/Asymptotics/Families/LogConcaveSeparation.lean)
applies to iid observations on the line with a positive density $e^f$,
continuous log density $f$ and $E|f(Y)|<\infty$. Let $e^{g_p}$ be normalized
on the convex support $D_p$, with $g_p$ concave there. If no sequence of
these log densities converges pointwise to $f$ on the line, some fixed
$\eta>0$ satisfies, with probability tending to one,
$$
  n^{-1}\sum_i g_p(Y_i) < n^{-1}\sum_i f(Y_i)-\eta
$$
simultaneously for all trials containing every observation in their
support. The index set needs no topology or measurable structure.
An endpoint may itself be an observation.

Two separated sample windows [bound the peaks](../../lean/Asymptotics/Families/LogConcavePeak.lean)
of all competitive trials. For fixed $K>0$, the clipped function
$1_{D_p}(g_p+K)_+$ has bounded interval superlevel sets at every positive
level. The [empirical bound](../../lean/Asymptotics/Families/LogConcaveEmpirical.lean)
therefore uses just the Kolmogorov distance. A trial that misses $f$
by at least $\epsilon$ throughout an open interval, counting missing
support as a miss, pays a [fixed population penalty](../../lean/Asymptotics/Families/LogConcavePopulation.lean).
Indeed $e^t-1-t\ge (e^{t/2}-1)^2$ with $t=g_p-f$. Normalization
cancels the density ratio after integration. Clipping costs at most
$E(2-K-f(Y))_+$, which tends to zero.

If separation failed, a sequence of competitive trials would thus have
arbitrarily close witnesses in every interval. [Three nearby witnesses](../../lean/Asymptotics/Families/LogConcavePointwise.lean)
and concavity force pointwise convergence. The [GB2 application](../evaluations/2026-12-13-gb2-normal.md#global-estimator-law-in-lean)
turns this functional criterion into parameter confinement.

## 3. Negative curvature at a moving endpoint

Let $D(x)$ be the open set of feasible parameters for observation $x$,
$p$ the true parameter, and $H(x,q,v)$ the directional log Hessian.
[OneSidedCurvature](../../lean/Asymptotics/Edge/OneSidedCurvature.lean)
proves `uniform_negative_event`. Assume iid observations, a.s. feasibility
at truth, measurability in the observation, continuity in feasible $(q,v)$
near truth and a compact direction set. Suppose $H$ has one integrable
upper bound there. For every direction require
$$
 H(X,p,v)\in L^1 \ \Longrightarrow\ E H(X,p,v)<0.
$$
A nonintegrable direction has infinite negative part. There exist
**fixed** $r,c>0$ such that almost surely, eventually,
$$
 \sum_{i=1}^n H(X_i,q,v)\le -nc
$$
simultaneously for all directions in the set and all feasible $q$ in
the ball of radius $r$ about $p$. The proof floors the integrand,
takes measurable local suprema, covers the directions by finitely
many neighborhoods and applies the strong law.

For a positive distance $Y$ with $P(Y\le t)\sim c_0t^\alpha$, $c_0>0$
and $\alpha\le2$, the inverse-square moment diverges, including at
equality. Otherwise dominated convergence applied to
$t^{-2}1_{\{Y\le t\}}$ would force $P(Y\le t)/t^2\to0$.
Thus `negative_test_of_power_edge` reduces the mean test to directions
with endpoint component $u=0$ given a bound $B-C(u/Y)^2$, $B\in L^1$,
$C>0$.

[EndpointCurvature](../../lean/Asymptotics/Edge/EndpointCurvature.lean)
identifies the log criteria, differentiates along affine lines and proves
the following bounds on positive compact nuisance boxes, for direction
components bounded by one. Both nuisance components may vary.

| Family and distance $y$ | Uniform upper bound | Lean theorem |
|---|---|---|
| [Pareto](pareto.md), $y=x-\mu$, fixed $\gamma,p$ and $\gamma p>1$ | $C-(\gamma p-1)(u/y)^2/4$ | `pareto_upper` |
| [Beta](beta.md), $y=\log b-\log x$, fixed $q>1$ | $C+2y-(q-1)(u/y)^2/8$ | `beta_upper` |

Here $u$ varies the distance, so in the Pareto chart it is minus the
threshold direction. The beta likelihood includes a data-only term.

[CurvatureSelection](../../lean/Asymptotics/Edge/CurvatureSelection.lean)
uses the unit sphere, line derivatives and convex sample feasibility
to deduce strict concavity. Suppose a chosen feasible local maximum
and a feasible competitor scoring at least as well both lie in every
sufficiently small fixed neighborhood with probability tending to one.
Then `NegativeOn.selection` gives equality with probability tending to
one. `transfer` carries the law of any measurable sample-dependent
report, including mixed rates and exact decision indicators.

### Inclusive contact

At a unit edge the density has a finite positive limit from inside
the support. Assigning zero instead gives the same probability law at
every fixed parameter. When the threshold is fitted, this modification
makes the likelihood vanish at the sample minimum. The eight results
here use the inclusive convention.

**One free endpoint.** [ParetoClanContact](../../lean/Asymptotics/Families/ParetoClanContact.lean)
sets the contact value to the right limit $C$. It proves equality of
the sampling laws and strict optimality of the minimum on every
nonempty sample, even with ties. The inward error times $n$ tends to
an exponential of rate $C$. For Pareto IV this is $q/s$ and for
Pareto III it is $1/s$. [NSBetaContact](../../lean/Asymptotics/Families/NSBetaContact.lean)
uses the largest distance from the held endpoint. For the lower
endpoint the inward error is $X_{(1)}-L$, and for the upper endpoint
it is $U-X_{(n)}$. Multiply by $n/(U-L)$ to obtain the exponential
limit with rate equal to the opposite shape. These two fits are
unique almost surely at every positive sample size.

**Joint fitting.** Suppose the excess log likelihood $\ell(y,t)$
decreases strictly in $y\ge0$ for every nuisance value $t\in D$.
Write $m=\min_i x_i$. The [finite equivalence and selector](../../lean/Asymptotics/Threshold/Contact.lean)
give
$$
 (b,t)\text{ maximizes the joint likelihood}
 \iff b=m,\quad t\in\arg\max_{u\in D}\sum_{i=1}^n\ell(x_i-m,u).
$$
The sum retains the zero excess. For a continuous criterion on
$[0,\infty)\times D$ with a nonempty sigma-compact nuisance domain,
the selector chooses a maximum whenever one exists. For atomless iid
samples the minimum is unique almost surely. It therefore suffices
to prove existence and uniqueness for sufficiently large vectors
with one zero and all other coordinates positive.

[The transfer theorem](../../lean/Asymptotics/Threshold/ContactLimit.lean)
takes a joint limit for the sample minimum and any maximizing scalar
nuisance estimate. It supplies a measurable joint estimator, uniqueness
almost surely for all sufficiently large sample sizes and the same
limit for every measurable joint fit with vanishing failure probability.
The limit need not be a product law.

**Pareto application.** At $p=\gamma=1$ the
[physical law](../../lean/Asymptotics/Families/ParetoContactLaw.lean)
equals that of $\mu+s(e^Y-1)$ for $Y\sim\mathrm{Exp}(q)$.
[Deterministic nuisance fits](../../lean/Asymptotics/Threshold/ParetoContactFit.lean)
give unique scale maximization once $(n-1)q>1$ on samples with a unique
minimum. For the shape estimate two distinct observations suffice.
[The three joint results](../../lean/Asymptotics/Families/ParetoContactJoint.lean)
prove equivalence with the physical density product for all trials
and give the following independent limits for $n(\hat\mu-\mu)$ and
$\sqrt n(\hat t-t)$.

| Free nuisance $t$ | Exponential rate | Gaussian variance |
|---|---:|---:|
| Pareto III scale $s$ | $1/s$ | $3s^2$ |
| Pareto IV scale $s$ | $q/s$ | $s^2(q+2)/q$ |
| Pareto IV upper shape $q$ | $q/s$ | $q^2$ |

The 12 targets below include seven new modules. The transitive axiom
audit of all 58 theorem declarations in those modules found only
`propext`, `Classical.choice` and `Quot.sound`.

```sh
python3 dev/tools/cloud-lean-check.py \
  Asymptotics.Families.NSBetaContact Asymptotics.Families.ParetoClanContact \
  Asymptotics.Families.ParetoContactJoint Asymptotics.Families.ParetoContactLaw \
  Asymptotics.Threshold.Contact Asymptotics.Threshold.ContactLimit \
  Asymptotics.Threshold.ParetoContactFit Asymptotics.Threshold.JumpReduction \
  Asymptotics.Threshold.JumpJoint Asymptotics.Threshold.JumpScaleLimits \
  Asymptotics.Families.NSBetaEdge Asymptotics.Families.ParetoClanEdge
```

### Full sample at contact

These four pointwise laws use the inclusive density. Write $D$ for the
inward endpoint error and $t$ for the other free parameter. At each
fixed truth the limiting components are independent,
$$
 (nD,\sqrt n(\hat t-t))\Rightarrow
 \operatorname{Exp}(C)\otimes N(0,V).
$$
Here $C$ is the one-sided density at the moving endpoint, expressed as
an exponential rate. The results concern exact global fits.

**Nonstandard beta.** Hold one endpoint and set the shape at the
moving endpoint to one. For a moving lower endpoint take $d_i=U-X_i$
and $D=\hat L-L$. For a moving upper endpoint take $d_i=X_i-L$ and
$D=U-\hat U$. The [distance laws](../../lean/Asymptotics/Families/NSBetaFullLaw.lean)
are power laws of width $U-L$ and opposite shape $t$. With $M=\max_i d_i$,
the [physical fit](../../lean/Asymptotics/Families/NSBetaFullFit.lean)
has width $M$ and
$$
 \hat t=\frac{n}{\sum_i\log(M/d_i)},\qquad
 C=\frac{t}{U-L},\qquad V=t^2.
$$
The largest distance contributes zero to the denominator and one to the
numerator. The fit is unique almost surely for all $n\ge2$.

**Feller–Pareto.** Hold power $\gamma$ and lower shape $p$ with
$\gamma p=1$. Free the threshold and either upper shape $q$ or scale
$s$. Then $D=\hat\mu-\mu$, $C=\gamma/(s B(p,q))$ and $V=1/I_{tt}$
with the scalar nuisance information at the true threshold. The
[finite fit](../../lean/Asymptotics/Families/FellerContactFit.lean)
is unique at a single minimum for $n\ge2$ with free shape, and for
$(n-1)\gamma q>1$ with free scale. The [joint theorem](../../lean/Asymptotics/Families/FellerContactJoint.lean)
gives a measurable fit, almost sure uniqueness at each sufficiently
large sample size, and consistency and the joint limit for every
measurable pair maximizing with probability tending to one.

The [expansion](../../lean/Asymptotics/Families/FellerContactExpansion.lean)
restores exactly one zero excess. Its log likelihood difference tends
uniformly to zero on bounded root-$n$ trials by continuity. To locate
the global maximizer, [compare three values](../../lean/Asymptotics/Local/ScalarPeak.lean)
at the random quadratic peak and a fixed distance to either side.
The two outer values are smaller with high probability. Interval
superlevel sets then trap every maximizer between them. This uses
tightness only of the quadratic peak. The [joint score law](../../lean/Asymptotics/Families/FellerContactOracle.lean)
supplies that tightness and independence from the minimum in the limit.

The 17 targets below include 11 changed proof modules. A transitive
axiom audit of all 120 theorem declarations in those modules found
only `propext`, `Classical.choice` and `Quot.sound`.

```sh
python3 dev/tools/cloud-lean-check.py \
  Asymptotics.Families.FellerContactBasic Asymptotics.Families.FellerContactExpansion \
  Asymptotics.Families.FellerContactFit Asymptotics.Families.FellerContactJoint \
  Asymptotics.Families.FellerContactKernel Asymptotics.Families.FellerContactOracle \
  Asymptotics.Families.NSBetaFullFit Asymptotics.Families.NSBetaFullLaw \
  Asymptotics.Families.ParetoContactJoint Asymptotics.Local.ScalarPeak \
  Asymptotics.Threshold.Contact Asymptotics.Threshold.ContactLimit \
  Asymptotics.Threshold.ParetoPower Asymptotics.Threshold.JumpJoint \
  Asymptotics.Families.ParetoClanConditionalFit Asymptotics.Families.ParetoClanContact \
  Asymptotics.Families.NSBetaContact
```

### Unit negative shape

The question at $\xi=-1$ is whether the fitted endpoint equals the
sample maximum $M$. Its first-order law alone cannot tell us. Write
$\alpha=-1/\xi$, $a=\alpha\sigma$, $e=\mu+a$ and $D_i=e_0-X_i$.
See [the joint law](jump.md) for the fitted restrictions.

**Held GEV shape.** [GEVNegativeFit](../../lean/Asymptotics/Families/GEVNegativeFit.lean)
identifies maximization of the density product, including support
contact, with the finite-sample log-likelihood problem. This gives a
unique maximum on every nonconstant sample for $-1\le\xi<0$.
[GEVHeldAt](../../lean/Asymptotics/Families/GEVHeldAt.lean) gives a
measurable maximizing sequence from $n=2$. For $1<\alpha<2$ at any
true endpoint, the normalized endpoint error has the Poisson root
limit independently of the root-$n$ log-scale error, whose Gaussian
variance is $1/\alpha^2$. Translation to arbitrary true endpoints works
for both held location and held scale at fractional and critical
truths. [Fixed scale](#gev-with-scale-held) and [fixed location](#gev-with-location-held)
both supply the exact fits almost surely at each $n\ge2$.

At $\xi=-1$ the distances are exponential with mean $a_0=\sigma_0$.
[GEVUnitShape](../../lean/Asymptotics/Families/GEVUnitShape.lean) gives,
almost surely for every $n\ge2$,
$$
 (\hat\mu,\hat\sigma,\hat\xi)=(\bar X,M-\bar X,-1),\qquad \hat e=M.
$$
The joint limit of $n(e_0-\hat e)$ and $\sqrt n(\hat\sigma-\sigma_0)$
is the product of an exponential of mean $a_0$ and $N(0,a_0^2)$.
For fixed $\xi<-1$ the [likelihood is unbounded](../../lean/UnivariateML/Family/GEV.lean).

**Free shape.** [GPDUnitScore](../../lean/Asymptotics/Families/GPDUnitScore.lean)
and [GEVUnitScore](../../lean/Asymptotics/Families/GEVUnitScore.lean)
prove joint convergence of $n\min D_i$ and a Gaussian step without any
estimation hypotheses. The limits are independent. For GPD at unit width,
the step is $n^{-1/2}\sum_i(1+\log D_i)$. For GEV, the step is the
inverse-information transform of the normalized score for $(a,\alpha)$
at fixed endpoint. Its covariance is the inverse information matrix.
The efficient shape step $z$ will be a nonzero linear functional of
that vector, chosen according to the hold.

Set $t=\sqrt n(\hat\alpha-1)$ and $c=n^{3/2}(\hat e-M)/a_0$.
[UnitProfile](../../lean/Asymptotics/Endpoint/UnitProfile.lean) asks for
nonnegative $t,c$ and a gain $g\ge0$, naturally twice the profiled
log-likelihood gain over contact divided by efficient information.
For every $\delta>0$, require with probability tending to one
$$
 (z_+)^2\le g+\delta,\qquad
 g\le 2zt-t^2+\delta(t+t^2),\qquad
 t=c(d-tb),\quad |d-1|,|b|\le\delta .
$$
An optional regular coordinate $y$ must obey
$|y-(r+kt)|\le\delta(1+t)$. Use $y=r=k=0$ if absent. The upper
error vanishes at zero. This rules out even a tiny positive depth for
a negative score separated from zero. The lower trial rules out zero
depth for a positive score separated from zero.

[UnitSpacing](../../lean/Asymptotics/Endpoint/UnitSpacing.lean)
supplies two inputs for an atomless unit-exponent edge with a local
density. For GPD, `uniform_distance` identifies the reflected law
with Lebesgue measure on $(0,1]$ and `uniform_edge` verifies both
hypotheses. For GEV use `edgeLaw` and
[edgeDensity_one_le](../../lean/Asymptotics/Endpoint/GEVEdge.lean)
at $\alpha=1$. The fractional inverse moment of order $3/4$ gives
$\sum_i D_i^{-1}=o_P(n^{3/2})$. For $m=\min D_i$ and clearance $h>0$,
`log_trials` bounds
$$
 L(h)=n^{-1/2}\sum_i\log((D_i-m+h)/D_i)\le\varepsilon nh
$$
simultaneously for all $h>0$ with high probability. For each fixed
$C,\varepsilon>0$, the same event gives $L(\varepsilon/n)\ge-\varepsilon$
when $nm\le C$. Thus one can approach contact in value without
evaluating the singular log at zero. Separately, relative spacing
gives the inverse-sum bound after centering at the minimum and removing
the extreme, uniformly over nonnegative clearances. Consequently
`of_endpoint_score` derives the balance above from simultaneous contact
and unit shape or the full interior score equation
$$
 (\hat\alpha-1)\sum_i(D_i-m+h)^{-1}=(n/a_0)d.
$$

Given these comparisons and joint reference convergence to $(E,Z,R)$
with a nondegenerate centered Gaussian $Z$,
[UnitLimit](../../lean/Asymptotics/Endpoint/UnitLimit.lean) proves
$$
 (n m,t,y,c,\mathbf1_{c=0})
 \Rightarrow(E,Z_+,R+kZ_+,Z_+,\mathbf1_{Z\le0}).
$$
Both zero events have probability tending to $1/2$ and their symmetric
difference has vanishing probability. The theorem derives tightness
of the scaled depth from the gain bounds.

**Applications.** The [joint GPD proof](#joint-gpd-at-uniform-truth)
below discharges the hypotheses. Both [held GEV scale](#gev-with-scale-held)
and [held GEV location](#gev-with-location-held) satisfy the comparisons.
The [full GEV fit](#gev-with-all-coefficients-free) recovers the
regular distance-scale coordinate after the two comparisons.

At `45d550359` the 17 targets below included ten changed proof modules. A transitive
axiom audit of all 173 theorem declarations in those modules found
only `propext`, `Classical.choice` and `Quot.sound`.

```sh
python3 dev/tools/cloud-lean-check.py \
  Asymptotics.Endpoint.GEVEdge Asymptotics.Endpoint.GEVScore \
  Asymptotics.Endpoint.UnitLimit Asymptotics.Endpoint.UnitProfile \
  Asymptotics.Endpoint.UnitSpacing Asymptotics.Families.GEVHeldAt \
  Asymptotics.Families.GEVNegativeFit Asymptotics.Families.GEVUnitScore \
  Asymptotics.Families.GEVUnitShape Asymptotics.Families.GPDUnitScore \
  Asymptotics.Families.GEVFitAttainment Asymptotics.Families.GPDHeldNonnegativeJoint \
  Asymptotics.Threshold.JumpJoint Asymptotics.Local.OneBound \
  UnivariateML.Family.GEV Asymptotics.Endpoint.GPDJointLimit \
  Asymptotics.Edge.SupportSpacing
```

### GEV with scale held

At fixed $\sigma>0$ the global fit exists **for every finite sample**.
[GEVUnitFit](../../lean/Asymptotics/Families/GEVUnitFit.lean) compares
each factor outside a location interval with its value at one Gumbel
candidate. On the remaining compact rectangle the product is upper
semicontinuous, including contact. The measurable selector then gives
exact fits for every $n\ge2$. Thus the translated fractional and critical
laws in [GEVHeldAt](../../lean/Asymptotics/Families/GEVHeldAt.lean)
apply to actual selections. At $\xi=-1/2$ the endpoint and exponent
limits are independent Gaussians at rates $\sqrt{n\log n}$ and $\sqrt n$.

**At $\xi=-1$.** Consistency holds for any exact selection on a
restriction containing the truth. Suppose changing location alone is
allowed, as for the full and scale-held fits. Write $h=\hat e-M$,
$D_i=e_0-X_i$, $m=\min_i D_i$, and $\beta=-1/\hat\xi$.
[GEVUnitContact](../../lean/Asymptotics/Families/GEVUnitContact.lean)
gives the following alternatives whenever the winning product is
positive and the fitted shape is negative.

* $h=0$ and $\beta=1$.
* $h>0$, $\beta>1$ and
  $$
  (\beta-1)\sum_i(D_i-m+h)^{-1}
  =\frac n{\hat\sigma}\frac1n\sum_i
       \left(\frac{D_i-m+h}{\hat\sigma\beta}\right)^{\beta-1}.
  $$

[GEVUnitDrift](../../lean/Asymptotics/Families/GEVUnitDrift.lean)
controls the average on the right uniformly near the truth. A
fractional inverse moment bounds the fraction of observations close
to zero. Removing one extreme from the left-hand sum leaves a
remainder negligible on the $n^{3/2}$ scale.
[GEVUnitBalance](../../lean/Asymptotics/Families/GEVUnitBalance.lean)
therefore proves that the events $\hat e=M$ and $\hat\xi=-1$ agree
with probability tending to one. It also proves the balance above and
$$
 \frac{t}{1+t}-\frac{c}{1+c}\ \xrightarrow{P}\ 0
$$
without a preliminary tightness assumption. Agreement alone leaves the
common selection probability undetermined.

**Joint law with scale held.** At $\xi=-1$ let $a_0=\sigma_0$.
The tangent in $(a,\alpha)$ at fixed endpoint is $v=(a_0,1)$.
Write $J=v^\top I v$ for information $I$ in those coordinates.
[GEVUnitProjection](../../lean/Asymptotics/Families/GEVUnitProjection.lean)
proves that the restricted score step $z=v^\top S_n/J$ for normalized
score $S_n$ converges to $Z\sim N(0,1/J)$ independently of the
exponential gap limit $E$ of mean $a_0$. Put $T=\max(Z,0)$.

For **every measurable global selection** from $n=2$ at any true
endpoint $e_0$, [physical_limit](../../lean/Asymptotics/Families/GEVUnitReported.lean)
gives
$$
\left(n(e_0-M),\,n(e_0-\hat e),\,\sqrt n(\hat\mu-\mu_0),\,
 \sqrt n(\hat\xi+1),\,c,\,\mathbf 1_{\{c=0\}}\right)
\Rightarrow
\left(E,E,-a_0T,T,T,\mathbf 1_{\{Z\le 0\}}\right).
$$
Here $c=n^{3/2}(\hat e-M)/a_0$. The first two coordinates have
identical limits. The fifth resolves their finer difference.
[global_limit](../../lean/Asymptotics/Families/GEVUnitGlobal.lean)
also proves $P(\hat e=M)\to1/2$ and $P(\hat\xi=-1)\to1/2$.
Weak convergence of clearance alone would leave the atom at zero
undetermined.

**Why the comparisons work.** Along the held-scale path
$a=\alpha\sigma_0$, let $x=D_i/(a_0\alpha)$. At fixed endpoint
the negative second derivative in $\alpha$ is
$$
 \frac1\alpha+\frac1{\alpha^2}
  +x^\alpha\left((\log x-1)^2-\frac1\alpha\right).
$$
At truth this is the Gumbel source curvature along the tangent plus
$1-D_i/a_0$, whose expectation vanishes.
[GEVUnitCurvature](../../lean/Asymptotics/Families/GEVUnitCurvature.lean)
identifies its expectation with $J$ and bounds the absolute curvature
by $8+2(D_i/a_0)^4$ throughout $[1,2]$.
[GEVUnitSmooth](../../lean/Asymptotics/Families/GEVUnitSmooth.lean)
uses the strong law for random continuous functions. The resulting
quadratic error is at most $\varepsilon t^2$ on a sufficiently small
fixed neighborhood with high probability. This allows $t$ to be large.

[GEVUnitShift](../../lean/Asymptotics/Families/GEVUnitShift.lean)
expresses twice the log gain over contact as the fixed-endpoint gain
plus
$$
 2tL(h)-\frac{2n}{a_0}\{qh+(1-q)m\},
 \qquad L(h)=n^{-1/2}\sum_i\log\frac{D_i-m+h}{D_i}.
$$
The mean value theorem gives one intermediate drift $q$.
Uniformly near truth, $|q-1|\le\varepsilon$ and $q\le1+K(\beta-1)$
on the good event. The second inequality makes the upper error
vanish at zero depth. The fractional moment bound from
[GPDUnitGain](../../lean/Asymptotics/Families/GPDUnitGain.lean)
gives $L(h)\le\varepsilon\sqrt{nh}$ for small clearance, so the
negative term in $nh$ absorbs the mixed term up to a small multiple
of $t^2$. For a lower bound, use a feasible trial at depth $z_+$
and clearance $\varepsilon/n$, where the log increment is bounded
below by $-\varepsilon$ with high probability on bounded gap sets.
[GEVUnitGain](../../lean/Asymptotics/Families/GEVUnitGain.lean)
compares the global winner with contact and this trial. Thus for each
$\delta>0$, with probability tending to one,
$$
 U=2zt-t^2+\delta(t+t^2)\ge0,\qquad U+\delta\ge(z_+)^2 .
$$
Together with endpoint balance these are the hypotheses of the
[unit profile argument](#unit-negative-shape).

At `627baf6e9` the 18 targets below included seven changed proof modules. The transitive
audit of their 76 theorem declarations found only `propext`,
`Classical.choice` and `Quot.sound`.

```sh
python3 dev/tools/cloud-lean-check.py \
  Asymptotics.Families.GEVUnitCurvature Asymptotics.Families.GEVUnitGain \
  Asymptotics.Families.GEVUnitGlobal Asymptotics.Families.GEVUnitProjection \
  Asymptotics.Families.GEVUnitReported Asymptotics.Families.GEVUnitShift \
  Asymptotics.Families.GEVUnitSmooth Asymptotics.Families.GEVHeldAt \
  Asymptotics.Families.GEVHeldChord Asymptotics.Families.GEVUnitFit \
  Asymptotics.Families.GEVUnitContact Asymptotics.Families.GEVUnitDrift \
  Asymptotics.Families.GEVUnitBalance Asymptotics.Families.GEVUnitScore \
  Asymptotics.Endpoint.UnitSpacing Asymptotics.Endpoint.UnitLimit \
  Asymptotics.Families.GPDUnitGain Asymptotics.Local.MovingSupport
```

### GEV with location held

Fix $\mu=\mu_0$ and fit $\sigma>0$ and $-1\le\xi\le1$ by the global
density product, including closed contact at $-1$.
[GEVLocationFit](../../lean/Asymptotics/Families/GEVLocationFit.lean)
proves attainment whenever every observation differs from $\mu_0$.
At either scale extreme each density then tends uniformly to zero,
so a compact rectangle suffices. The exceptional samples have probability
zero. For any true endpoint $e_0$ and $\alpha_0=-1/\xi_0\ge1$,
the measurable selector gives exact fits almost surely at each $n\ge2$.
This supplies the existence hypothesis of the [fractional and critical
laws](../../lean/Asymptotics/Families/GEVHeldAt.lean).

**Joint law at $\xi_0=-1$.** Write $a_0=e_0-\mu_0=\sigma_0$,
$M=\max_i X_i$ and $c=n^{3/2}(\hat e-M)/a_0$.
The endpoint and exponent determine the scale by
$\sigma=(e-\mu_0)/\alpha$. At fixed endpoint the tangent in
$(a,\alpha)$ is therefore $v=(0,1)$. Let $J=v^\top I v$ for the
information at fixed endpoint. Take independent $E$ exponential of
mean $a_0$ and $Z\sim N(0,1/J)$, and put $T=\max(Z,0)$.

For **every measurable exact selection** from sample size two,
[physical_limit](../../lean/Asymptotics/Families/GEVLocationReported.lean) gives
$$
\left(n(e_0-M),\,n(e_0-\hat e),\,\sqrt n(\hat\sigma-\sigma_0),\,
 \sqrt n(\hat\xi+1),\,c,\,\mathbf 1_{\{c=0\}}\right)
\Rightarrow
\left(E,E,-a_0T,T,T,\mathbf 1_{\{Z\le 0\}}\right).
$$
[GEVLocationGlobal](../../lean/Asymptotics/Families/GEVLocationGlobal.lean)
proves that $P(\hat e=M)$ and $P(\hat\xi=-1)$ both tend to $1/2$,
and the probability that exactly one occurs tends to zero.
The endpoint uses the negative-shape chart, valid with probability
tending to one. Compared with [held scale](#gev-with-scale-held), the
same limiting formula now describes the free scale error in place of
the location error. The change of tangent changes $J$.

**Why moving scale matters.** Let $D_i=e_0-X_i$, $m=\min_i D_i$,
$u=e-e_0$, $h=m+u$, $b=-1/\xi$ and $x_i=(D_i+u)/(a_0+u)$.
Moving $e$ at fixed $b$ changes the denominator of $x_i$ too.
At positive clearance the [endpoint score equation](../../lean/Asymptotics/Families/GEVLocationContact.lean)
is
$$
 (b-1)\sum_i(D_i+u)^{-1}=\frac{n}{a_0}d_b(u),\qquad
 d_b(u)=\frac{a_0 b}{a_0+u}
 \left[1+\frac1n\sum_i x_i^{b-1}(1-x_i)\right].
$$
For $b\ge1$, the inequality $x^{b-1}(1-x)\le1-x$ on $x\ge0$
gives $d_b(u)\le b\,d_1(u)$ even at contact.
[GEVLocationDrift](../../lean/Asymptotics/Families/GEVLocationDrift.lean)
also controls $|d_b(u)-1|$ uniformly on small feasible neighborhoods
with high probability.

[GEVLocationShift](../../lean/Asymptotics/Families/GEVLocationShift.lean)
uses two mean value comparisons. For $h>0$, twice the gain over contact
equals the [fixed-endpoint gain](../../lean/Asymptotics/Families/GEVLocationSmooth.lean)
plus $2tL(h)-2n(qh+km)/a_0$, using the log shift above and
$t=\sqrt n(b-1)$. Here $q$ is an intermediate $d_b$ between contact
and the fit, and $k$ is an intermediate $d_1-d_b$ between contact
and truth. On the good event $1/2\le q\le2$ and
$-2(b-1)\le k\le\varepsilon$. The lower bound on $k$ makes the
upper error vanish at zero depth.
[GEVLocationGain](../../lean/Asymptotics/Families/GEVLocationGain.lean)
compares the winner with contact and the same positive-clearance trial
as for held scale. This supplies both comparisons and the score
alternative for the [unit profile argument](#unit-negative-shape).

At `f0063b3b4` the 24 targets below included 11 changed proof modules and the earlier
held-scale results. The transitive audit of all 180 theorem declarations
in the 11 modules found only `propext`, `Classical.choice` and `Quot.sound`.

```sh
python3 dev/tools/cloud-lean-check.py \
  Asymptotics.Families.GEVLocationContact Asymptotics.Families.GEVLocationDrift \
  Asymptotics.Families.GEVLocationFit Asymptotics.Families.GEVLocationGain \
  Asymptotics.Families.GEVLocationGlobal Asymptotics.Families.GEVLocationReported \
  Asymptotics.Families.GEVLocationShift Asymptotics.Families.GEVLocationSmooth \
  Asymptotics.Families.GEVUnitGain Asymptotics.Families.GEVUnitProjection \
  Asymptotics.Families.GEVUnitSmooth Asymptotics.Families.GEVUnitGlobal \
  Asymptotics.Families.GEVUnitReported Asymptotics.Families.GEVHeldAt \
  Asymptotics.Families.GEVHeldChord Asymptotics.Families.GEVUnitFit \
  Asymptotics.Families.GEVUnitContact Asymptotics.Families.GEVUnitDrift \
  Asymptotics.Families.GEVUnitBalance Asymptotics.Families.GEVUnitScore \
  Asymptotics.Endpoint.UnitSpacing Asymptotics.Endpoint.UnitLimit \
  Asymptotics.Families.GPDUnitGain Asymptotics.Local.MovingSupport
```

### GEV with all coefficients free

Let $\sigma>0$ and $-1\le\xi\le1$. Fit the global density product with
closed contact at $\xi=-1$. For negative true shape write
$\alpha_0=-1/\xi_0$, $a_0=\alpha_0\sigma_0$, $e_0=\mu_0+a_0$,
$D_i=e_0-X_i$ and $M=\max_i X_i$.

**Existence from sample size two.** For distinct observations $x,y$,
[GEVFullPair](../../lean/Asymptotics/Families/GEVFullPair.lean) gives
$$
 (x-y)^2 f_\theta(x)f_\theta(y)\le 4\exp(-2).
$$
The reverse-exponential fit at $\xi=-1$ with endpoint $\max(x,y)$
and scale $|x-y|/2$ attains equality. For $n>2$ distinct observations,
[GEVFullFit](../../lean/Asymptotics/Families/GEVFullFit.lean) bounds
one density by $2/\sigma$ and the others by sample-dependent multiples
of $\sigma$, choosing the closest observation to $\mu$ as the exception.
The product is $O(\sigma^{n-2})$ uniformly as scale decreases to zero.
This explains why the pair case needs a separate argument. Large scales
and remote locations can also be excluded. Upper semicontinuity on a
compact set gives attainment. Under any atomless IID law the sample is
distinct almost surely. The measurable rule therefore yields exact fits
at each $n\ge2$. This argument allows multiple maximizers.

Consequently the [fractional joint law](../../lean/Asymptotics/Endpoint/GEVGlobalLimit.lean)
for $-1<\xi_0<-1/2$ and the [critical joint law](../../lean/Asymptotics/Endpoint/GEVCriticalMixed.lean)
at $-1/2$ apply to actual measurable fits at arbitrary endpoints.
For held shape, [GEVHeldAt](../../lean/Asymptotics/Families/GEVHeldAt.lean)
also translates the critical endpoint and log distance-scale law.

**Joint law at $\xi_0=-1$.** Now $a_0=\sigma_0$. Take $E$ exponential
of mean $a_0$ and independently $(W_a,W_\alpha)\sim N(0,I^{-1})$,
where $I$ is the fixed-endpoint information for $(a,\alpha)$ at truth.
With $U=D/a_0$ under the true law, write
$$
 \gamma_*=\mathbb E[U\log U],\qquad
 T=\max(W_\alpha,0),\qquad
 Y=W_a+a_0\gamma_*(T-W_\alpha).
$$
The pair $(Y,T)$ is the projection of $(W_a,W_\alpha)$ onto
$\{t\ge0\}$ in the information metric. Indeed
[GEVFullInfo](../../lean/Asymptotics/Families/GEVFullInfo.lean)
proves $I_{aa}=1/a_0^2$ and $I_{a\alpha}=-\gamma_*/a_0$. The cross term
moves the distance-scale coordinate precisely when the constraint binds.

Write $c=n^{3/2}(\hat e-M)/a_0$. For every measurable exact global
selection from $n=2$, [physical_limit](../../lean/Asymptotics/Families/GEVFullReported.lean)
gives the following joint limit.
$$
\begin{aligned}
 &\big(n(e_0-M),\,n(e_0-\hat e),\,\sqrt n(\hat\mu-\mu_0),\,
    \sqrt n(\hat\sigma-\sigma_0),\,\sqrt n(\hat\xi+1),\,c,\,\mathbf1_{\{c=0\}}\big)\\
 &\qquad\Rightarrow
 \big(E,E,-Y,Y-a_0T,T,T,\mathbf1_{\{W_\alpha\le0\}}\big).
\end{aligned}
$$
The fitted endpoint is defined in the negative-shape chart, valid with
probability tending to one. [GEVFullLimit](../../lean/Asymptotics/Families/GEVFullLimit.lean)
proves $P(\hat e=M)\to1/2$, $P(\hat\xi=-1)\to1/2$ and vanishing
probability of disagreement. These are pointwise results.

**How profiling preserves the selection event.** At endpoint displacement
$u$ and fitted exponent $b$, set $P_b(u)=n^{-1}\sum_i((D_i+u)/a_0)^b$.
On feasible candidates with positive moment the [exact optimum](../../lean/Asymptotics/Families/GEVFullOpt.lean)
in distance scale is $a_0 P_b(u)^{1/b}$. Profiling adds
$n(P_b(u)-1-\log P_b(u))$ to the log likelihood evaluated at $a_0$.
At $u=0$ the [uniform moment expansion](../../lean/Asymptotics/Families/GEVFullMoment.lean)
controls the derivative in $b$ near one. The [profiled expansion](../../lean/Asymptotics/Families/GEVFullSmooth.lean)
compares the correction at $P_b(0)$ with its value at $P_1(0)$.
For $t=\sqrt n(b-1)$ the error is bounded by $\varepsilon(t+t^2)$ on
bounded score sets with high probability. It vanishes at zero depth.

The [endpoint identity](../../lean/Asymptotics/Families/GEVFullShift.lean)
and [drift bounds](../../lean/Asymptotics/Families/GEVFullDrift.lean)
give the same two comparisons with contact and a positive-clearance
trial as for the held fits. [GEVFullBounds](../../lean/Asymptotics/Families/GEVFullBounds.lean)
combines them with the endpoint score balance. The resulting bounds
control both $t$ and $c$, hence $n|u|$ on bounded reference sets.
[GEVFullProfile](../../lean/Asymptotics/Families/GEVFullProfile.lean)
then [recovers distance scale](../../lean/Asymptotics/Families/GEVFullRecover.lean)
from the empirical power mean. This gives the regular coordinate
required by the [unit profile argument](#unit-negative-shape).

The 28 targets below include the 16 new modules, the updated held
translation and the supporting endpoint laws. A transitive audit of
186 theorem declarations in the 17 changed modules found only
`propext`, `Classical.choice` and `Quot.sound`.

```sh
python3 dev/tools/cloud-lean-check.py \
  Asymptotics.Families.GEVFullBounds Asymptotics.Families.GEVFullClose \
  Asymptotics.Families.GEVFullDefs Asymptotics.Families.GEVFullDrift \
  Asymptotics.Families.GEVFullFit Asymptotics.Families.GEVFullGain \
  Asymptotics.Families.GEVFullInfo Asymptotics.Families.GEVFullLimit \
  Asymptotics.Families.GEVFullMoment Asymptotics.Families.GEVFullOpt \
  Asymptotics.Families.GEVFullPair Asymptotics.Families.GEVFullProfile \
  Asymptotics.Families.GEVFullRecover Asymptotics.Families.GEVFullReported \
  Asymptotics.Families.GEVFullShift Asymptotics.Families.GEVFullSmooth \
  Asymptotics.Families.GEVHeldAt Asymptotics.Endpoint.GEVGlobalLimit \
  Asymptotics.Endpoint.GEVReported Asymptotics.Endpoint.GEVCriticalMixed \
  Asymptotics.Families.GEVUnitReported Asymptotics.Families.GEVLocationReported \
  Asymptotics.Families.GEVUnitShape Asymptotics.Families.GEVUnitBalance \
  Asymptotics.Endpoint.UnitLimit Asymptotics.Families.GEVHeldShapeOracle \
  Asymptotics.Families.GEVHeldChordLAN Asymptotics.Families.GEVUnitScore
```

### Joint GPD at uniform truth

Fix the threshold, subtract it, and fit scale and shape over
$\sigma>0,\ \xi\ge-1$. At true scale $c>0$ and shape $-1$ the
excesses are uniform on $(0,c)$. Write $M$ for the largest excess and
$\hat e=-\hat\sigma/\hat\xi$ in the negative chart, which contains
the fit with probability tending to one. Let $E$ be standard exponential,
$Z$ independent standard normal and $T=\max(Z,0)$.

**Result.** For every measurable exact global selection,
[uniform_physical_joint](../../lean/Asymptotics/Families/GPDUnitLimit.lean)
gives
$$
\left(
 \frac{n(c-M)}c,\frac{n(c-\hat e)}c,
 \sqrt n\frac{\hat\sigma-c}c,\sqrt n(\hat\xi+1),
 \frac{n^{3/2}(\hat e-M)}c,\mathbf1_{\hat e=M}
\right)
\Rightarrow
 (E,E,-T,T,T,\mathbf1_{Z\le0}).
$$
Lean takes $Z$ to be the negative of the Gaussian log-distance score.
The theorem `uniform_joint_limit_scaled` gives the corresponding law for
$\sqrt n(\hat\alpha-1)$ with $\hat\alpha=-1/\hat\xi$. It also proves
that exact shape selection and exact contact each have probability
tending to $1/2$, with disagreement probability tending to zero.
The sample maximum accounts for the entire first-order endpoint error.
The next order distinguishes the two outcomes.

**Existence and consistency.** [GPDUnitSelection](../../lean/Asymptotics/Families/GPDUnitSelection.lean)
transfers [finite-sample attainment](../../lean/UnivariateML/Family/GPD.lean)
to the density product, including the inclusive uniform endpoint.
For positive excesses write $x=\exp u$ and evaluate the density at
one with scale $\sigma/x$, dividing by $x$. This gives joint upper
semicontinuity in the data and parameters from the fixed-observation
result. A measurable argmax exists almost surely for every $n\ge1$,
also for the fractional law at $-1<\xi<-1/2$.
[global_consistency_one_le](../../lean/Asymptotics/Endpoint/GPDJoint.lean)
extends compact containment and square-root likelihood separation to
the uniform boundary over the entire fitting domain.

**Verification of the shared comparison.** Normalize to $c=1$.
Put $D_i=1-X_i$, $m=\min D_i$, $h=\hat e-M$, $t=\sqrt n(\hat\alpha-1)$
and $z=(n+\sum_i\log D_i)/\sqrt n$. At each interior competitor
with clearance $h>0$ the normalized log shift from the previous section
satisfies
$$
 L(h)\le 2h^{1/4}\sqrt{nh}\,\frac1n\sum_i D_i^{-3/4}.
$$
The mean on the right is bounded in probability. Consistency gives
$h=o_P(1)$ at the winner, so for any fixed $\rho>0$ we get
$2tL(h)\le\rho^2t^2+nh$ with high probability. The cost of moving
the endpoint absorbs $nh$. The remaining error from using
$\log(1-m)$ is at most $4nmt/\sqrt n$. This preserves the factor
$t$ needed to prove exact selection.

[GPDUnitGain](../../lean/Asymptotics/Families/GPDUnitGain.lean)
also gives a lower trial with depth $z_+$ and clearance $\varepsilon/n$.
Its twice log-likelihood gain over contact is at least
$z_+^2-(2z_++8)\varepsilon$ on the log trial event.
[GPDUnitWinner](../../lean/Asymptotics/Families/GPDUnitWinner.lean)
uses exact optimality and the interior endpoint score with smooth drift
$\hat\alpha/\hat e$. [GPDUnitProfile](../../lean/Asymptotics/Families/GPDUnitProfile.lean)
verifies the inequalities on each fixed ball for $(nm,z)$, then uses
tightness of that pair to remove the ball. No root-$n$ bound for the
winning shape is assumed.

The 16 targets below include seven changed proof modules. A transitive
axiom audit of all 335 theorem declarations in those modules found
only `propext`, `Classical.choice` and `Quot.sound`.

```sh
python3 dev/tools/cloud-lean-check.py \
  Asymptotics.Endpoint.GPDJoint Asymptotics.Families.GPDUnitGain \
  Asymptotics.Families.GPDUnitLimit Asymptotics.Families.GPDUnitProfile \
  Asymptotics.Families.GPDUnitScore Asymptotics.Families.GPDUnitSelection \
  Asymptotics.Families.GPDUnitWinner Asymptotics.Endpoint.GPDJointLimit \
  Asymptotics.Endpoint.GPDCritical Asymptotics.Endpoint.UnitSpacing \
  Asymptotics.Endpoint.UnitLimit Asymptotics.Face.NBinomUnconditional \
  Asymptotics.Basic.ExtendedArgmax UnivariateML.Family.GPD \
  Asymptotics.Families.GPDFractionalFits Asymptotics.Families.GPDUniformFits
```

### GPD at and above the uniform boundary

The four rows with shape or scale held use two different experiments.
All statements are pointwise. If shape is free, the fitted branch is
$\xi\ge-1$. If held below $-1$, the log likelihood is unbounded by
[the fixed-threshold comparison](../../lean/UnivariateML/Family/GPD.lean)
or [the free-threshold comparison](../../lean/UnivariateML/Family/LocScaleGPD.lean).

**Fractional range.** For $-1<\xi<-1/2$ put $\alpha=-1/\xi$ and
$c=\alpha\sigma$. Subtract the true threshold. Every trial threshold
is now a displacement from that origin. The
[change of units](../../lean/Asymptotics/Families/GPDFractionalFits.lean)
divides the data and all length coordinates by $c$, including trial
thresholds. It preserves feasibility and comparisons on the entire
fitted domain. In physical units each product gains a factor $c^{-n}$
and each feasible log likelihood gains $-n\log c$.

Write $E$ for an exponential of rate $\alpha$ and $R$ for the independent
unit-width Poisson score root. Multiply threshold errors by $n$ and
other errors by $n^{1/\alpha}$. The reported scale is width divided
by $\alpha$ when shape is held.

| Free parameters | Limit of scaled errors | Exact global fit hypothesis |
|---|---|---|
| $\xi$ | $R/\alpha$ | Product maximum with probability tending to one |
| $\sigma$ | $cR/\alpha$ | Positive width maximum almost surely at each $n\ge1$ |
| $\mu,\xi$ | $(cE,R/\alpha)$ | Feasible log likelihood maximum almost surely at each $n\ge1$ |
| $\mu,\sigma$ | $(cE,cR/\alpha)$ | Threshold and width maximum with probability tending to one |

These laws apply to measurable estimates satisfying the indicated
hypotheses. The transfer does not construct a measurable selection.

**Uniform truth.** At $\xi=-1$ the [four exact fits](../../lean/Asymptotics/Families/GPDUniformFits.lean)
use the inclusive log likelihood. On a single event of probability one
they hold for every $n\ge2$. Let $l$ and $u$ be the sample minimum and
maximum. With $b=\mu+\sigma$, the pair $n(l-\mu,b-u)$ tends to
independent exponentials $(E_1,E_2)$ of mean $\sigma$. This time
multiply all length errors by $n$.

| Free parameters | Complete maximizing set | Limit |
|---|---|---|
| $\xi$ | $-1$ | Zero shape error |
| $\sigma$ | $u-\mu$ | $-E_2$ |
| $\mu,\xi$ | $[u-\sigma,l]\times\{-1\}$ | Interval endpoints $(-E_2,E_1)$ and zero shape error |
| $\mu,\sigma$ | $(l,u-l)$ | $(E_1,-E_1-E_2)$ |

The interval is reported through its two ordered endpoints. Picking
one threshold would require a selection rule. The case with just
$\mu$ held and both scale and shape free still needs the
[bound selection argument](jump.md).

The nine targets below include two new modules. The transitive axiom
audit of their 37 theorem declarations, including private lemmas, found
only `propext`, `Classical.choice` and `Quot.sound`.

```sh
python3 dev/tools/cloud-lean-check.py \
  Asymptotics.Families.GPDFractionalFits Asymptotics.Families.GPDUniformFits \
  Asymptotics.Families.GPDHeldScaleEdge Asymptotics.Families.GPDHeldScaleCenteredJoint \
  Asymptotics.Families.GPDHeldShapeJointSupport Asymptotics.Endpoint.GPDHeld \
  Asymptotics.Threshold.Uniform UnivariateML.Family.LocScaleGPD \
  UnivariateML.Family.GPD
```

### GPD curvature with the threshold held

Hold the threshold at zero, let the true endpoint be one and let $1<\alpha_0<2$, where $a=-\sigma/\xi$ and $\alpha=-1/\xi$. The negative log-likelihood Hessian in $(a,\alpha)$ has entries
$$
A=(\alpha-1)\sum_i(a-x_i)^{-2}-\frac{\alpha n}{a^2},\qquad
B=\frac na-\sum_i(a-x_i)^{-1},\qquad C=\frac n{\alpha^2}.
$$
For every $H,\eta>0$ there are fixed $\delta,\rho>0$ such that almost surely, eventually,
$$
A\ge Hn,\qquad B^2\le\eta nA
$$
simultaneously for $|a-1|\le\delta$, $|\alpha-\alpha_0|\le\rho$ and $a>\max_i x_i$. Taking $\eta$ small makes the Hessian positive definite, so the log likelihood is strictly concave on this convex feasible box and has at most one stationary point there. This is eventual and local: it does not show that every global maximizer lies in the box.

The band of distances $[\delta,2\delta)$ has probability $(2\delta)^{\alpha_0}-\delta^{\alpha_0}$, so its contribution to $n^{-1}\sum_i(a-x_i)^{-2}$ is of order $\delta^{\alpha_0-2}$, which is arbitrarily large. For the cross term, split at a distance $d$ and let $m$ count the near observations. Cauchy-Schwarz gives
$$
B^2\le4m\sum_i(a-x_i)^{-2}+(8+16/d^2)n^2.
$$
First choose $d$ to make $m/n$ small, then $\delta$ to make $A/n$ large. The Lean proof (`uniform_hessian_schur`, `uniform_hessian_positive`) was removed as unused in `ebc900809` and remains in its parent, in `dev/lean/Asymptotics/Endpoint/GPDJoint.lean`.

### One free endpoint

Six fitting regimes now have global Lean proofs at all three rates.
The free coordinate is the minimum of Feller–Pareto, Pareto III or
Pareto IV, the generalized beta scale, or either endpoint of nonstandard
beta. All other coordinates are held at their true values. Each theorem
applies at a fixed truth to an iid physical sample and a measurable
global fit, allowing failure with probability tending to zero.

| Edge exponent $\alpha$ | Rate | Limit for the reported coordinate |
|---|---|---|
| $\alpha>2$ | $\sqrt n$ | Gaussian with inverse information in the free coordinate |
| $\alpha=2$ | $\sqrt{n\log n}$ | Gaussian with variance determined by the edge coefficient |
| $1<\alpha<2$ | $(nc)^{1/\alpha}$ | Poisson score root with sign and scale determined by the coordinate |

For the last two rows put $Z_\alpha$ equal to the canonical Poisson
root for $\alpha<2$ and $Z_2\sim N(0,1/c)$. Here $c$ is the coefficient
in $P(D\le y)\sim c y^\alpha$ for the **distance used in the proof**.
The table gives the limit of the stated error times its rate.

| Fit and distance $D$ | $c$ | Error | Limit |
|---|---|---|---|
| [Pareto](pareto.md), $X-\mu$, $\alpha=\gamma p$ | $\gamma/(\alpha B(p,q)s^\alpha)$ | $\hat\mu-\mu$ | $-Z_\alpha$ |
| [Generalized beta](beta.md), $1-(X/b)^a$, $\alpha=q$ | $1/(q B(p,q))$ | $\hat b/b-1$ | $Z_q/a$ |
| Nonstandard beta with width $w=U-L$, distance to moving endpoint divided by $w$ | $1/(\alpha B(\alpha,\beta))$ with opposite shape $\beta$ | $\hat L-L$ or $\hat U-U$ | $-wZ_\alpha$ or $wZ_\alpha$ |

For generalized beta the [written calculation](beta.md#one-theorem-for-24-rows)
uses log distance. Since $1-e^{-ay}\sim ay$, its CDF coefficient is
$a^q$ times the one here. This accounts for the factor $1/a$.

**Pareto.** [Vanishing densities](../../lean/Asymptotics/Families/ParetoThresholdRule.lean)
give measurable finite-sample maximizers even on tied data. The
[exterior comparison](../../lean/Asymptotics/Families/ParetoThresholdExterior.lean)
uses one strong law at truth. A very low threshold sends every excess
into the right tail. A very high feasible threshold forces every
observation into the tail at truth. [Compact exclusion](../../lean/Asymptotics/Families/ParetoThresholdCompact.lean)
uses identification by the support edge and an integrable density
envelope. Together these give [global consistency](../../lean/Asymptotics/Families/ParetoThresholdGlobal.lean)
and localize all maximizers on a common event.

[Local curvature](../../lean/Asymptotics/Families/ParetoThresholdCurvature.lean)
uses the negative pole for $\alpha\le2$ and the negative information
identity for $\alpha>2$. Thus [`global_unique`](../../lean/Asymptotics/Families/ParetoThresholdUnique.lean)
proves uniqueness with probability tending to one. The written almost
sure eventual assertion is stronger. In the regular case
[`regular_near_limit`](../../lean/Asymptotics/Families/ParetoThresholdRegular.lean)
also permits total log likelihood loss $o_P(1)$. In the other two
cases [`physical_agreement`](../../lean/Asymptotics/Families/ParetoThresholdTransfer.lean)
identifies the physical estimate with the reflected local solution.
[`critical_limit` and `fractional_limit`](../../lean/Asymptotics/Families/ParetoThresholdLimits.lean)
instantiate the two sample laws.

**Beta.** [`ConcaveGlobal.global`](../../lean/Asymptotics/Edge/ConcaveGlobal.lean)
promotes an interior compact optimum to a global one under strict
concavity throughout the feasible region. The
[regular generalized beta theorem](../../lean/Asymptotics/Families/GenBetaEndpointGlobal.lean)
uses negative log scale. The [scale rule](../../lean/Asymptotics/Families/GenBetaEndpointEdgeGlobal.lean)
is a strict optimum for every nonempty positive sample when $q>1$.
Translation of the negative log data gives scale equivariance, so the
nonregular laws apply at any true scale. [Nonstandard beta](../../lean/Asymptotics/Families/NSBetaEndpointGlobal.lean)
uses the two orientations around the held endpoint. For the nonregular
laws a strict comparison of density products also excludes contacts.

### Pareto threshold and scale

Fit the physical threshold $\mu$ and scale $s>0$ jointly with all shapes
fixed in [Feller–Pareto, Pareto III or Pareto IV](pareto.md#scope-and-result).
Write $a=\gamma p$, $b=\gamma q$ and
$c=\gamma/(aB(p,q)s^a)$. These are pointwise laws at an iid truth.
For $a>1$ a [measurable rule](../../lean/Asymptotics/Families/ParetoScaleRule.lean)
can select a maximum whenever one exists, using only the data and held
shapes. [Global uniqueness](../../lean/Asymptotics/Families/ParetoScaleGlobal.lean)
includes attainment with probability tending to one. Arbitrary behavior
on exceptional samples of vanishing probability is allowed.

For $a>2$, the [regular theorem](../../lean/Asymptotics/Families/ParetoScaleGlobal.lean)
gives the joint $\sqrt n$ Gaussian limit with covariance equal to the
inverse of the full two-coordinate information block. A total log likelihood
loss $o_P(1)$ is allowed. The [chart restriction](../../lean/Asymptotics/Families/ParetoScaleRegular.lean)
works for other consistent near fits as well.

For $1<a\le2$, the [two mixed-rate theorems](../../lean/Asymptotics/Families/ParetoScaleLimits.lean)
give product laws for the global maximum. In both cases
$$
\sqrt n(\hat s-s)\Rightarrow N\left(0,\frac{(p+q+1)s^2}{\gamma^2pq}\right).
$$
This variable is independent in the limit of the normalized endpoint
error, which has the same law as when scale is known.

* At $a=2$, $\sqrt{n\log n}(\hat\mu-\mu)\Rightarrow N(0,1/c)$.
* At $1<a<2$, $(nc)^{1/a}(\hat\mu-\mu)\Rightarrow -Z_a$ for the
  [Poisson score root](pareto.md#scope-and-result). The sign reflects
  the outward displacement used by the local fit.

The [scale information calculation](../../lean/Asymptotics/Families/ParetoScaleInformation.lean)
uses a short identity. For one observation let $S$ and $H$ be the first
and second physical scale derivatives of log density. Then
$$
S^2-(p+q)H =
\frac{p+q+\gamma(q-p)}{s} S+\frac{\gamma^2pq}{s^2}.
$$
Taking expectations with $ES=0$ and $E S^2=-E H$ gives the stated
variance after inversion. The calculation uses the fixed-threshold
model even when threshold information is infinite.

**Why the global argument works.** With $d=x-u>0$ at trial threshold
$u$ and scale $v$, the [density bounds](../../lean/Asymptotics/Families/ParetoScaleBounds.lean)
give $f\le K\min(1/v,1/d,v^b/d^{b+1})$. The first two terms exclude
large scales and distant lower thresholds. By the [sample count lemma](../../lean/Asymptotics/Families/ParetoScaleFrequency.lean)
we can arrange that the minimum is at most $\mu+\delta$ and at most
a fraction $b/(2(b+1))$ of observations are below or at $\mu+2\delta$.
Every other observation has $d>\delta$ for every feasible threshold.
For $v\le1$ the mean log likelihood is then at most a constant plus
$(b/2)\log v$. This excludes scale collapse on the same event.
[Exterior comparison](../../lean/Asymptotics/Families/ParetoScaleExterior.lean)
and [compact identification](../../lean/Asymptotics/Families/ParetoJointCompact.lean)
therefore localize all maxima.

The [directional test](../../lean/Asymptotics/Families/ParetoScaleGlobal.lean)
uses the negative pole in directions moving the endpoint when $a\le2$.
For a pure scale direction the expected curvature is finite and negative.
For $a>2$ the [joint Hessian identity](../../lean/Asymptotics/Families/ParetoJointCurvature.lean)
covers every direction. Strict concavity on the feasible part of one
fixed neighborhood follows eventually almost surely. Global localization
in Lean holds with probability tending to one. Together they imply
[agreement](../../lean/Asymptotics/Families/ParetoJointCurvature.lean) with
the [local mixed-rate fit](../../lean/Asymptotics/Families/ParetoJointLocal.lean).

### Pareto threshold and upper shape

In Feller–Pareto and Pareto IV, fit $(\mu,q)$ with $s,\gamma,p$ held at
truth. Use the same $a=\gamma p$ and $c=\gamma/(aB(p,q)s^a)$ as above.
For $a>1$, the [global theorems](../../lean/Asymptotics/Families/ParetoShapeGlobal.lean)
give a measurable rule maximizing whenever a maximum exists and consistency
for a total likelihood loss of $o_P(1)$ on the log scale. The probability
that a [unique global maximum](../../lean/Asymptotics/Families/ParetoShapeGlobal.lean)
exists tends to one.

* For $a>2$ the joint root-$n$ limit has covariance equal to the inverse
  of the $(\mu,q)$ information block. The result includes near maximizers
  with the loss just described.
* For $1<a\le2$ the [global limits](../../lean/Asymptotics/Families/ParetoShapeLimits.lean)
  apply to exact maximizers. The threshold has the same normalized law as
  above, independent in the limit of
  $$
  \sqrt n(\hat q-q)\Rightarrow
    N\left(0,\frac{1}{\psi_1(q)-\psi_1(p+q)}\right),
  $$
  where $\psi_1$ is trigamma. At $p=1$ the recurrence gives variance $q^2$.
  Thus estimating the threshold costs no first-order information about
  upper shape in these two regimes.

**Why the fit stays bounded.** With high probability at least half
the sample lies a fixed positive distance above every feasible threshold.
For trial upper shape $r$, the [pointwise bounds](../../lean/Asymptotics/Families/ParetoShapeBounds.lean)
then give a uniform upper bound on the average log likelihood of the form
$$
C-\log B(p,r)-\varepsilon r,\qquad \varepsilon>0.
$$
The [normalizer bound](../../lean/Asymptotics/Families/ParetoShapeNormalizer.lean)
controls $-\log B(p,r)$ by a constant plus $\log r$ near zero or
$p\log r$ at infinity. Both ends are excluded. On the resulting compact
shape interval a second bound, $C'-\log(x-u)$ for trial threshold $u$,
excludes arbitrarily low thresholds.

**What both joint fits share.** [Identification](../../lean/Asymptotics/Families/ParetoJointCompact.lean)
works in the full five-coordinate family and gives compact exclusion for
continuous injective charts with an integrable envelope. The
[curvature theorem](../../lean/Asymptotics/Families/ParetoJointCurvature.lean)
turns a directional test into strict concavity. Combined with localization
of [all maximizers](../../lean/Asymptotics/Families/ParetoJointUnique.lean),
it gives global uniqueness with high probability. For one free nuisance
coordinate the [local theorem](../../lean/Asymptotics/Families/ParetoJointLocal.lean)
undoes the two normalizations. The [transfer](../../lean/Asymptotics/Families/ParetoJointTransfer.lean)
then reflects the outward displacement into the physical threshold error.
The [generic global theorems](../../lean/Asymptotics/Families/ParetoJointGlobal.lean)
take three family inputs (an exterior box, a compact envelope and negative
pure-nuisance curvature) and give attainment, consistency, uniqueness and
all three limit laws for either free coordinate.

### One beta endpoint with free nuisance parameters

Take $X=bV^{1/a}$ for $V\sim\mathrm{Beta}(p,q)$. Hold $q>1$ and fit
$b$ with either or both of $a,p$. At $a=1$ held, $X$ can be distance
from the fixed end of a nonstandard beta interval. Reflection exchanges
the roles of its two shapes. The [parameter table](beta.md#one-theorem-for-24-rows)
lists the holds. Lean uses negative log scale $t=-\log b$, then $(a,p,q)$.
The [physical likelihoods](../../lean/Asymptotics/Families/GenBetaJointPhysical.lean)
differ from their transformed versions by a common data term.

For $q>2$ the [generalized](../../lean/Asymptotics/Families/GenBetaJointRegularGlobal.lean)
and [nonstandard](../../lean/Asymptotics/Families/NSBetaJointRegular.lean)
theorems give a joint Gaussian law at rate $\sqrt n$ with inverse
information in reported coordinates. The [regular restriction](../../lean/Asymptotics/Families/GenBetaJointRegular.lean)
also handles total log likelihood losses $o_P(1)$ in the transformed chart.

For $1<q\le2$ use [physical_mixed or physical_ns_mixed](../../lean/Asymptotics/Families/GenBetaJointLimits.lean).
The two implications in `MixedLimits` give existence and a law for every
exact fit on events of probability tending to one. In `Reported`, the
root-$n$ nuisance block is Gaussian with the inverse fixed-endpoint
information, independent of the endpoint. For the physical endpoint
$U$, write $c=b$ at an upper endpoint and $c=-b$ at a lower endpoint.
In the normalization used by Lean,

* $q=2$ gives $\sqrt{n\log n}(\hat U-U)\Rightarrow(c/a)Z$ with
  $Z\sim N(0,2B(p,q))$.
* $1<q<2$ gives $(n/(qB(p,q)))^{1/q}(\hat U-U)\Rightarrow(c/a)Z_q$,
  where $Z_q$ is the Poisson score root for intensity $q y^{q-1}dy$.
  This scaling puts the power in the limit multiplier.

**How five values exclude escaping parameters.** In negative log
observations, let $u$ be a trial location and $g$ its log density.
For an interior point $x$ take $g_i=g(x+i)$, $i=0,\ldots,4$. Set
$$
D_i=\left[1-\exp\left(\frac{g_i+g_{i+2}-2g_{i+1}}{q-1}\right)\right]^{-1},
\qquad i=0,1,2.
$$
The [recovery theorem](../../lean/Asymptotics/Families/GenBetaJointIdentify.lean)
uses $s=e^a$ and $z=e^{a(x-u)}$. Second differences cancel the affine
part of $g$, giving
$$
\frac{D_0+D_2-2}{D_1}=s+s^{-1},\qquad
D_0\frac{(s-1)^2}{s}+2=zs+(zs)^{-1}.
$$
Both arguments exceed one. Inverting $v\mapsto v+1/v$ twice recovers
$a$ and $u$ continuously. A first difference then gives $p$.

If the affinity approached one outside a neighborhood of truth, the
square root likelihood ratios would converge to one in mean square.
A subsequence gives almost everywhere convergence. Positivity of the
true density lets us choose one $x$ for which all five log densities
converge. Recovery contradicts escape. This proves a [uniform affinity gap](../../lean/Asymptotics/Families/GenBetaJointAffinity.lean)
without truncating the parameter domain. The five values belong to the
candidate densities. The proof uses no assumptions about sample spacing.

**From affinity to the MLE.** [BetaEmpirical.excludes_event](../../lean/Asymptotics/Families/BetaEmpirical.lean)
compares log-concave densities on moving right half-lines under a nonatomic
sampling law that charges $(1,2)$ and $(4,5)$ and has an integrable reference
log density. Separated windows [bound the peak](../../lean/Asymptotics/Families/SupportLogConcavePeak.lean)
of any competitive density. Clipping log densities from below then leaves
bounded functions whose upper level sets are intervals. A uniform empirical
interval bound and the affinity gap control all strictly feasible trials.
[The beta kernel](../../lean/Asymptotics/Families/GenBetaJointKernel.lean)
satisfies these hypotheses, and the [extended criterion](../../lean/Asymptotics/Families/GenBetaJointBasic.lean)
handles infeasible trials.

[GenBetaJoint.exterior](../../lean/Asymptotics/Families/GenBetaJointGlobal.lean)
transfers the comparison to each continuous chart with a continuous left
inverse. It gives consistency and [attainment](../../lean/Asymptotics/Families/GenBetaJointSelection.lean)
with high probability. A measurable selection rule takes uncentered
negative log distances to the fixed endpoint. The [population signs](../../lean/Asymptotics/Families/GenBetaJointSign.lean)
and [local curvature](../../lean/Asymptotics/Families/GenBetaJointCurvature.lean)
yield [uniqueness](../../lean/Asymptotics/Families/GenBetaJointUnique.lean)
with probability tending to one on both charts. In the
[mixed-rate chart](../../lean/Asymptotics/Families/GenBetaJointMixed.lean),
[agreement](../../lean/Asymptotics/Families/GenBetaJointAgreement.lean)
with the [local optimizer](../../lean/Asymptotics/Families/GenBetaJointLocal.lean)
[transfers both laws](../../lean/Asymptotics/Families/GenBetaJointTransfer.lean)
to every global maximizing sequence.

**Remaining work.** One regular two-endpoint beta fit and eight
fixed-endpoint interiors remain in the local-to-global group.

**Plugging in the extreme.** At a jump endpoint the sample extreme has error of order $n^{-1}$, so replacing the endpoint in the nuisance score is negligible at root-$n$ scale when the score has an integrable Lipschitz envelope. This does not by itself transfer the nuisance estimator's expansion. An asymptotically linear expansion at the known endpoint describes one maximizer; a small perturbation of the criterion can move the global maximum to another branch or let it escape. The transfer also needs consistency of the perturbed maximizer with a uniform local expansion, or an explicit formula that is stable in the endpoint. See [JumpReduction](../../lean/Asymptotics/Threshold/JumpReduction.lean).

### Regular coordinate fits

The final nine transfers all give joint root-$n$ Gaussian limits, with
covariance equal to the inverse of the information in the free coordinates.
The key step is to keep track of **all competing fits**. Consistency of
one unrestricted estimator alone gives little control over maximizers
after coordinates are held fixed.

**A reusable sufficient condition.** [FiniteSlice.restrict_within](../../lean/Asymptotics/Confine/Slice.lean)
starts from a simultaneous positive gap in average log likelihood
outside a compact set in the regular region. The fitting domain can
contain singular competitors. On every fixed isometric slice through
truth, the compact preimage can be enlarged inside the regular region
to contain a neighborhood of truth. With probability tending to one a
global maximum exists. Any measurable fit losing $o_P(1)$ in **total**
log likelihood then satisfies the compact near-fit hypothesis.
If there is a gap outside every neighborhood, [local strict concavity](../../lean/Asymptotics/Local/StrictConcavity.lean)
and [its restriction](../../lean/Asymptotics/Held/StrictConcavity.lean)
give uniqueness with probability tending to one. All probabilities
here concern a fixed truth.

* **Five Feller–Pareto rows and two extra GB2 rows.** The full GB2
  confinement bound passes to every coordinate injection. The
  [physical limits](../../lean/Asymptotics/Families/GB2GlobalSlice.lean)
  and [uniqueness](../../lean/Asymptotics/Families/GB2GlobalSliceUnique.lean)
  cover every positive finite free block with minimum held. The
  [mask table](gb2.md#matching-the-inventory) gives the reporting order.
* **Three fixed-scale generalized beta rows.** For power $a$, lower
  shape $p$, upper shape $q$ and known scale $b$, use $W=\log(b/X)$.
  With $q\ne1$, the derivative of its log density at $w>0$ is
  $d(w)=-ap+(q-1)a/(e^{aw}-1)$. For $d_i=d(w+i)$ the
  [four-slope identity](../../lean/Asymptotics/Families/GenBetaFixedRecover.lean) is

  $$
  \frac{(d_0-d_2)(d_1-d_3)}{(d_0-d_1)(d_2-d_3)}
      = e^a+2+e^{-a}.
  $$

  The right side increases strictly for $a>0$. Two slopes then determine
  $q$ and $p$. When affinities tend to one, take a subsequence with
  almost everywhere density convergence. Secants bracket the slopes
  because each candidate derivative is monotone in one direction or
  the other. Hence [parameter recovery](../../lean/Asymptotics/Families/GenBetaFixedAffinity.lean)
  gives a gap outside every neighborhood. The [empirical comparison](../../lean/Asymptotics/Families/GenBetaFixedEmpirical.lean)
  uses log concavity above one. At or below one the density is decreasing,
  so normalization bounds it by $1/w$. The integrable log upper bound
  then suffices. Thus the [global fit](../../lean/Asymptotics/Families/GenBetaFixedGlobal.lean)
  allows trial shapes on either side and at one whenever the upper shape
  is free. At a true $q=1$ the slopes are constant and only $ap$ is
  identified in the full model. [Holding the lower shape](../../lean/Asymptotics/Families/GenBetaFixedHeld.lean)
  restores regularity and gives a separate confinement proof.
  [Uniqueness](../../lean/Asymptotics/Families/GenBetaFixedUnique.lean)
  holds with probability tending to one in both regular settings.
* **Two free beta endpoints.** For a nonempty sample and held shapes
  above one, [strict concavity in inverse affine coordinates](../../lean/Asymptotics/Families/NSBetaAffine.lean)
  makes an interior feasible local maximum the unique global maximum.
  For both shapes above two, [the physical theorem](../../lean/Asymptotics/Families/NSBetaBothPhysical.lean)
  gives attainment and uniqueness with probability tending to one and
  the joint limit of exact global fits in lower, upper order. The
  [finite-sample existence proof](beta.md) remains written.

## 4. Which fits land exactly on a smooth face?

[ExactSelection](../../lean/Asymptotics/Face/ExactSelection.lean)
uses a linear depth $B(x)\ge0$ and an inward direction $w$.
Suppose $s_n\Rightarrow S$ with $P(S=0)=0$. Under local half-space
feasibility at a full local maximum $x_n$, the expansion
$$
 D L_n(x_n)w=s_n-jB(x_n)+o_P(1),\qquad j>0,
$$
suffices for `full_bridge`. The derivative is nonpositive on the face
and zero in the interior. A wrong decision therefore requires a
remainder large relative to $|s_n|$. Alternatively `profile_bridge`
uses the derivative at a restricted optimum and concavity on a common
localized set containing both fits. Both yield
$$
 P\big(\{B(x_n)=0\}\mathbin{\triangle}\{s_n\le0\}\big)\to0.
$$
The face probability tends to $P(S\le0)$, equal to $1/2$ for a centered
nondegenerate Gaussian. A projected weak limit alone leaves this
probability undetermined.

The [transformed gamma](../law-closure/extra-gb2.md) and
[NIG at normal truth](../law-closure/extra-nig-normal.md) checks
verify the algebra for $z_R-z_U$ at fixed shape and $az_3+z_4$ at
fixed tilt given the derivative errors and optimality inequalities.
Each application still needs localization, a gradient expansion and
the score limit. The signed scale-held NIG coordinate falls outside
the one-sided argument.

### One active bound

[LocalLikelihood.global_bound_limit](../../lean/Asymptotics/Local/OneBound.lean)
starts with a convex fitting set that agrees near the fixed truth $t$ with
$\{u:v^\top(u-t)\ge0\}$, $v\ne0$. It requires a smooth ambient likelihood
with measurable data sections, the local Hessian envelope, centered score
with positive definite covariance $J$, mean Hessian $-J$, and a simultaneous
positive likelihood gap outside every fixed ball on the fitted set.
[Attainment](../../lean/Asymptotics/Local/BoundAttainment.lean) gives a
measurable sequence of global fits with vanishing failure probability,
uniqueness with probability tending to one and consistency for every such
sequence. Given consistency and exact maximization with high probability,
`bound_limit` needs only the local geometry and likelihood assumptions.

Write $x_n=\sqrt n(\hat t_n-t)$, $Z_n=J^{-1}\nabla L_n(t)/\sqrt n$
for the total log likelihood $L_n$, and $w=J^{-1}v$. Define
$$
 \Pi(b)=b+\frac{(-v^\top b)_+}{v^\top w}w.
$$
For $Z\sim N(0,J^{-1})$ the conclusion is
$$
 \left(x_n,\mathbf 1_{\{v^\top(\hat t_n-t)=0\}}\right)
 \Rightarrow
 \left(\Pi(Z),\mathbf 1_{\{v^\top Z\le0\}}\right).
$$
The correction can move all fitted coordinates, including nuisance
coordinates correlated with the constrained one.

The [gradient estimate](../../lean/Asymptotics/Local/BoundGradient.lean)
writes the normalized fitted score as $J(Z_n-x_n)+r_n$ with
$\|r_n\|\le\epsilon\|x_n\|$ with high probability for each $\epsilon>0$.
The [variational inequality](../../lean/Asymptotics/Local/BoundVariational.lean)
and [projection identity](../../lean/Asymptotics/Face/BoundGeometry.lean)
then give $x_n=\Pi(Z_n+J^{-1}r_n)$ exactly on that event.
[Lipschitz continuity](../../lean/Asymptotics/Face/BoundGeometry.lean)
lets us absorb the small multiple of $\|x_n\|$ into the left side,
giving tightness and $r_n=o_P(1)$. The decision can change only close
to a Gaussian tie. This yields the [selection probability](../../lean/Asymptotics/Face/Halfspace.lean)
$1/2$ in the limit (`ExactSelection.gaussian_probability`) and the
[joint law](../../lean/Asymptotics/Local/OneBound.lean).
The [skew Student application](gb2.md#a-single-active-bound-and-skew-student)
uses the free-coordinate information in both the covariance and projection.

The nine targets checked originally passed Lean. The transitive axiom check of 48
theorem declarations found only `propext`, `Classical.choice` and `Quot.sound`.
The former `BoundExpansion`, `BoundSign` and `BoundLaw` modules are now part
of `OneBound`.

```sh
python3 dev/tools/cloud-lean-check.py \
  Asymptotics.Face.BoundGeometry \
  Asymptotics.Local.BoundGradient Asymptotics.Local.BoundVariational \
  Asymptotics.Local.BoundAttainment Asymptotics.Local.OneBound \
  Asymptotics.Families.SkewStudentBound
```

### One bound with moving support

At fixed Fréchet truth $(\lambda,\mu,\sigma)$ with $\lambda\ge1$,
[clearance](../../lean/Asymptotics/Families/FrechetClearance.lean)
holds with probability tending to one. Each observation lies above
$\mu+\sigma(2\log(n+1))^{-1/\lambda}$ except with probability
$(n+1)^{-2}$ for $n\ge1$. The window $\rho_n=(n+1)^{-1/4}$ is small
compared with this clearance and large compared with $n^{-1/2}$.

The [window comparison](../../lean/Asymptotics/Families/FrechetBoundWindow.lean)
uses these two facts together. On a fixed ball the smooth upper log
likelihood $F$ is [strictly concave](../../lean/Asymptotics/Families/FrechetBoundConcavity.lean)
and dominates the extended log likelihood $L$ on permitted trials.
On the smaller ball $F=L$ exactly. The outer likelihood gap puts
every trial matching truth in the fixed ball.

[Face.majorant_bound](../../lean/Asymptotics/Face/BoundMajorant.lean)
compares the maximizers of $F$ on the fixed ball and its feasible part.
The [relative quadratic comparison](../../lean/Asymptotics/Face/BoundComparison.lean)
puts each within $\delta$ times the norm of its quadratic optimizer
on the root-$n$ scale. Both optimizers therefore fit inside the smaller
ball with high probability. The constrained one is the unique global
maximizer of $L$. The other one [decides exact contact](../../lean/Asymptotics/Face/BoundMajorant.lean)
by its sign. [Probability bounds](../../lean/Asymptotics/Face/BoundProbability.lean)
and [the joint limit theorem](../../lean/Asymptotics/Local/OneBound.lean)
complete the transfer. This argument never differentiates $L$ at an
infeasible observation.

[Isometric slices](../../lean/Asymptotics/Families/FrechetBoundLimit.lean)
pull the normal back to $A^\top e_\lambda$. If this vector is zero,
shape is fixed and the free coordinates have the ordinary Gaussian law.
Otherwise the joint law has a projected Gaussian and a selection
indicator. The [Fréchet coordinate statements](../../lean/Asymptotics/Families/FrechetBoundLaw.lean)
cover all free and scale held.

For positive GEV shape, the reporting map is
$(\mu+\sigma,\sigma/\lambda,1/\lambda)$ in the above Fréchet
coordinates. The existing convention evaluates the GEV log likelihood
on reflected observations. A held GEV location or scale gives an
affine plane in the Fréchet chart. At $\lambda=1$, the reported shape
derivative is $-d\lambda$, so exact lower-bound selection becomes
exact upper-bound selection. The [reporting theorem](../../lean/Asymptotics/Face/BoundReport.lean)
preserves the decision while mapping the displacement by the derivative.
The [GEV transfer](../../lean/Asymptotics/Families/GEVPositiveBound.lean)
and [coordinate laws](../../lean/Asymptotics/Families/GEVBoundLaw.lean)
retain the entire fitted shape interval $[-1,1]$ in the maximization.

[Measurable selection](../../lean/Asymptotics/Families/FrechetBoundSelection.lean)
uses a compact piece through the fixed truth. This proves existence
of measurable exact fitting sequences with vanishing failure probability.
The piece may depend on truth. These results are pointwise and supply
neither a numerical search routine nor uniform coverage near the bound.

The 25 Lean targets checked originally (`BoundContact` is now part of
`BoundMajorant`) included 18 changed modules and seven related
estimator results. The transitive axiom audit of 145 theorem declarations
in the changed modules found only `propext`, `Classical.choice` and `Quot.sound`.

```sh
python3 dev/tools/cloud-lean-check.py \
  Asymptotics.Face.BoundComparison \
  Asymptotics.Face.BoundMajorant Asymptotics.Face.BoundProbability \
  Asymptotics.Face.BoundReport Asymptotics.Families.FrechetBoundConcavity \
  Asymptotics.Families.FrechetBoundLaw Asymptotics.Families.FrechetBoundLimit \
  Asymptotics.Families.FrechetBoundSelection Asymptotics.Families.FrechetBoundWindow \
  Asymptotics.Families.FrechetMajorantExpansion Asymptotics.Families.FrechetMajorantVector \
  Asymptotics.Families.GEVBoundLaw Asymptotics.Families.GEVNegativeBoundSelection \
  Asymptotics.Families.GEVPositiveBound Asymptotics.Families.GEVPositiveUnique \
  Asymptotics.Families.GEVSeamBoundSelection Asymptotics.Local.OneBound \
  Asymptotics.Families.SkewStudentBound Asymptotics.Families.GEVPositiveNear \
  Asymptotics.Families.GEVPositiveHeld Asymptotics.Families.GEVNegativeLimit \
  Asymptotics.Families.GEVNegativeHeldReported Asymptotics.Families.GEVSeamReported \
  Asymptotics.Families.FrechetLimit
```

### Fixed positive shape

Fix $\lambda>0$ and fit the Fréchet threshold, optionally fitting
scale as well. At $\lambda=1$ there is no free shape direction to
project. Below one the global argument for the free-shape domain
no longer applies. The useful property here is that **any feasible
local maximum is strictly global**.

For a nonempty sample write $g_i=X_i-X_{(1)}$, $e=X_{(1)}-\mu>0$
and $S_a(e)=\sum_i(g_i+e)^{-a}$. In the
[scale-held fit](../../lean/Asymptotics/Families/FrechetFixedThreshold.lean)
the sign of the derivative in $e$ is the sign of
$$
  \lambda\sigma^\lambda S_{\lambda+1}/S_1-(\lambda+1).
$$
In the [joint fit](../../lean/Asymptotics/Families/FrechetFixedJoint.lean)
a local maximum forces $\sigma^\lambda=n/S_\lambda$. The profile
derivative has the sign of
$$
  n\lambda S_{\lambda+1}/(S_\lambda S_1)-(\lambda+1).
$$
The first ratio decreases strictly. The second decreases strictly
for a nonconstant sample. For a constant sample the second ratio
equals $1/n$, so the profile derivative cannot vanish. Thus a zero in either fit implies a strict global maximum.
[Changing coordinates](../../lean/Asymptotics/Families/FrechetFixedChart.lean)
includes all infeasible trials with log likelihood $-\infty$.

To produce that local maximum, use a [measurable selector](../../lean/Asymptotics/Local/WindowRule.lean)
for the smooth extension on a closed ball about truth. Its radius
eventually equals $r_n=(n+1)^{-1/4}$. The
[quadratic comparison](../../lean/Asymptotics/Families/FrechetFixedWindow.lean)
gives the inverse-information Gaussian law on this ball. Since
$\sqrt n r_n\to\infty$, tightness puts the selected point in the
open ball with probability tending to one. Meanwhile, by the
[exact Fréchet lower tail](../../lean/Asymptotics/Families/FrechetClearance.lean),
the probability that any excess falls below
$\sigma(2\log(n+1))^{-1/\lambda}$ is at most $n/(n+1)^2$.
This cutoff eventually exceeds $2r_n$, so the extended and original
criteria agree throughout the ball. The selected point is therefore
a feasible local maximum of the original likelihood on this event.

[The resulting theorem](../../lean/Asymptotics/Families/FrechetFixedLaw.lean)
gives measurable attainment and uniqueness with probability tending to
one. The witness can depend on the fixed truth. Every measurable
sequence maximizing the actual likelihood with vanishing failure
probability is consistent and has the Gaussian limit with covariance
equal to the inverse of the free information block. These are pointwise
claims. They give no uniform bound as $\lambda$ approaches zero.

At fixed $\xi=1/\lambda>0$, the map
$(\mu,\sigma)\mapsto(\mu+\sigma,\sigma/\lambda)$ is linear and
invertible. [The GEV transfer](../../lean/Asymptotics/Families/GEVFixedPositive.lean)
preserves the entire maximization problem, including support violations,
and reports the covariance in GEV coordinates. For GEV location $m$
and scale $s$, the sample law is expressed as a shifted inverse Weibull
with Fréchet parameters $(1/\xi,m-s/\xi,s/\xi)$.

The following 26 targets include 20 changed modules and six regression
checks. The transitive axiom check on 332 theorem declarations in
the changed modules found only `propext`, `Classical.choice` and `Quot.sound`.

```sh
python3 dev/tools/cloud-lean-check.py \
  Asymptotics.Families.FrechetBoundConcavity Asymptotics.Families.FrechetBoundWindow \
  Asymptotics.Families.FrechetClearance Asymptotics.Families.FrechetFixedChart \
  Asymptotics.Families.FrechetFixedJoint Asymptotics.Families.FrechetFixedLaw \
  Asymptotics.Families.FrechetFixedThreshold Asymptotics.Families.FrechetFixedWindow \
  Asymptotics.Families.FrechetGeometry Asymptotics.Families.FrechetInformationAlgebra \
  Asymptotics.Families.FrechetInformationIdentity Asymptotics.Families.FrechetMajorant \
  Asymptotics.Families.FrechetMajorantBounds Asymptotics.Families.FrechetMajorantComparison \
  Asymptotics.Families.FrechetMajorantExpansion Asymptotics.Families.FrechetMajorantHessian \
  Asymptotics.Families.FrechetMajorantMoments Asymptotics.Families.FrechetMajorantVector \
  Asymptotics.Families.GEVFixedPositive Asymptotics.Local.WindowRule \
  Asymptotics.Families.FrechetBoundLaw Asymptotics.Families.GEVBoundLaw \
  Asymptotics.Families.GEVPositiveUnique Asymptotics.Families.GEVPositiveHeld \
  Asymptotics.Families.GEVPositiveNear Asymptotics.Families.FrechetLimit
```

## 5. Changing feasible sets and ordered arrivals

[MovingArgmax](../../lean/Asymptotics/Basic/MovingArgmax.lean) allows
total optimization error tending to zero. For every level below the
limiting optimum, feasible trials must eventually beat that level.
Only convergent subsequences of the chosen fits require the upper
bound and limiting feasibility. With compact localization,
`tendsto_report` gives joint convergence of value and continuous
report whenever the report agrees across optimizing aliases.
Uniqueness gives the parameter itself. `inDistribution_of_subseq_couplings`
takes further almost surely convergent couplings as input.

For $x<e_n$ consider $x-c_n/(e_n-x)$ with $e_n\to b$ and
$c_n\to0$ through positive values. The exact fit is $e_n-\sqrt{c_n}$.
Even for near fits the pair of parameter and value tends to $(b,b)$.
For exact membership of a closed face, `eventually_face` separately
requires a comparison ruling out winning sequences collapsing onto
the face from outside.

[OrderedArrivals](../../lean/Asymptotics/Edge/OrderedArrivals.lean)
uses the vendored Rényi representation. Let $E_j$ be independent
exponentials of rate $r>0$ and $T_k=\sum_{j=0}^k E_j$. For each $n$
the scaled exponential order statistics have the joint law of
$$
 A_{nk}=\sum_{j=0}^k \frac{nE_j}{n-j},\qquad 0\le k<n.
$$
On this coupling $A_{nk}\to T_k$ for each fixed $k$ and $A_{nk}\ge T_k$.
The padded sequence converges in law in the product topology.
`scaled_limit` allows changing coordinates.

[ArrivalSums](../../lean/Asymptotics/Edge/ArrivalSums.lean)
proves `joint_sum_limit`. For measurable $g_n$ with
$g_n(t_n)\to g(t)$ whenever $t_n\to t>0$ and
$|g_n(t)|\le C/t^p$ for every $t>0$, $p>1$, the **full sum**
$\sum_{k<n}g_n(A_{nk})$ converges jointly with the ordered sequence
to $\sum_{k\ge0} g(T_k)$ and $(T_k)$. A strong law for truncated
waiting times gives eventual linear growth of $T_k$. This yields a
pathwise summable majorant even when the first term has infinite mean.

For the canonical power transform, `logRemainder_limit` treats
$$
 g(t)=\log(1+h/t^{1/\alpha})-h/t^{1/\alpha},
 \qquad h\ge0,\quad 0<\alpha<2.
$$
The absolute bound $h^2/t^{2/\alpha}$ works for each fixed outward
shift. Inward shifts, compensation of the linear term, uniformity
over shifts, physical quantile transforms and joint limits with
the bulk score require further proofs.

## 6. Weak limits of densities with finitely many monotonicity intervals

[MonotoneClosure](../../lean/Asymptotics/Geometry/MonotoneClosure.lean)
assumes weak convergence on the real line. Each density admits at most
$m$ cuts away from which it is monotone on each interval. Cut locations
and orientations may vary. `absolutelyContinuous_off_finite` confines
the singular part of any limit to at most $m$ points, so an atomless
limit is absolutely continuous. With a limiting density, `tendsto_L1`,
`tendsto_TV` and `tendsto_hellinger_sq` give convergence in $L^1$,
uniformly over measurable events, and in the integral of the squared
difference of square roots.

Extract convergent cuts on subsequences. Away from the limiting cuts,
adjacent interval averages trap the density at Lebesgue points.
Scheffé completes the $L^1$ argument. For a general weak limit, local
bounds away from the cuts and Portmanteau give absolute continuity
there. The [catalogue argument](../law-closure/topology.md) still
supplies family cut bounds and the separate lattice case. Accessibility
under a particular hold is a further question.

## Tukey lambda below one half

**16 December 2026.** Lean now covers [all six regular rows](qualifications.md#six-regular-tukey-laws)
on the fitted domain. The [estimator and gain laws](#tukey-estimator-laws)
apply through shape zero and at the active lower bound. The proof below
separates global comparison, support control, curvature and the final
decision at the fitted point. The [written proof](../evaluations/2026-12-13-tukey-regular.md)
gives additional almost sure attainment and distributional identifications.

| Scope | Checked conclusion |
|---|---|
| Every compatible truth $\lambda\le1$ | Measurable exact fits with failure probability tending to zero. Consistency of measurable global fits with $o_P(1)$ total log-likelihood loss and vanishing failure probability. |
| Every compatible truth $\lambda<1$ | Local quadratic lower bound on squared Hellinger distance. |
| Fixed $0\le\lambda<1$ | Probability of a unique global maximum tends to one, with either or both of location and scale free. |
| Every $\lambda<1/2$ | Positive definite Fisher information and joint Gaussian limit of the normalized score, including every coordinate restriction. All competitive fits lie in a [common smooth ball](#tukey-localization) with high probability. [Uniform curvature](#tukey-curvature) gives a unique global maximum with probability tending to one and a root-$n$ rate. |
| Every compatible $\lambda<1/2$, exact fits | Joint law of the fit and doubled likelihood gain. At the active lower shape bound the joint law also includes exact selection, with limiting probability one half. |
| Every compatible $\lambda<1/2$, near fits | The same Gaussian or projected estimator law for $o_P(1)$ total log loss. |
| Fixed $\lambda=0$ | Gaussian MLE limit for location, scale and their joint fit, with the corresponding logistic information. |
| $-1<\lambda<0$ | The earlier global near-MLE limits apply. The new score and information agree with the earlier ones. |

### Global comparison

[The trial domain](../../lean/Asymptotics/Families/TukeyWideWald.lean)
requires positive scale and shape at most one. The lower bound $-1$
applies precisely when both shape and location are free. If location
is held, the log residual controls escape to arbitrarily negative
shapes. A fixed shape already supplies its own lower bound.
On each remaining strip $[-A,1]$ with $A\ge1$, the common tail power
$1+1/A>1$ supplies both a location-scale escape test and an integrable
density envelope on compact parameter sets. Compact Hellinger separation
uses an enlarged interval for the uniform candidate, where continuity fails.
The strict affinity gap holds also for two distinct uniform intervals.
The envelope shrinks to the candidate interval, and identifiability
on the principal branch supplies the strict gap at the limit.

[LocalDensity](../../lean/Asymptotics/Confine/LocalDensity.lean) turns
separation outside every ball into attainment in probability on a locally
closed domain. The general theorem requires joint upper semicontinuity
of the total log likelihood on compact patches near truth. This includes
the jumps at the two closed uniform endpoints. See the [simultaneous
localization result](two-endpoints.md#global-localization-at-uniform-truth)
for both uniform representations. The general consistency lemma needs
only a comparison with truth up to
$o_P(n)$ total loss. [The Tukey corollaries](../../lean/Asymptotics/Families/TukeyWideGlobal.lean)
use the existing, stronger near-maximum convention. The construction
may use a neighborhood of truth. Separately, [the finite-sample rules](../../lean/Asymptotics/Families/TukeyWideRule.lean)
select an exact maximizer whenever one exists, using the data and fixed
fitting set. For fixed $0\le\lambda<1$, [strict concavity](../../lean/Asymptotics/Families/TukeyPositiveUnique.lean)
in $(1/\sigma,\mu/\sigma)$ gives uniqueness. Both hold constraints
are affine in these coordinates.

### Score and Hellinger geometry

For the physical quantile $T_p(u)$ and direction $v$, put
$$
 B_v(u)=\frac{\partial_v T_p(u)}{\partial_u T_p(u)},\qquad
 S_v(T_p(u))=-B_v'(u).
$$
[Integrating the quantile slope](../../lean/Asymptotics/Families/TukeySeamQuantile.lean)
gives shape derivatives through zero. The [inverse derivative calculation](../../lean/Asymptotics/Families/TukeySeamLikelihood.lean)
identifies $S_v$ with the observed log-density derivative.
The boundary values of $B_v$ vanish below shape one. If the score vanishes
almost surely, $B_v$ is constant and hence zero. The median and lower
quartile then [identify the direction](../../lean/Asymptotics/Families/TukeySeamRank.lean).
For $m=\min(u,1-u)$ the score is bounded by a constant times
$m^{-\max(\lambda,0)}(1+(|\log u|+|\log(1-u)|)^2)$.
Below one half this gives a centered, square-integrable score.
[ScoreCovariance](../../lean/Asymptotics/Basic/ScoreCovariance.lean)
assembles projected moments and rank into a positive definite covariance
and a score CLT. [The Tukey application](../../lean/Asymptotics/Families/TukeySeamInformation.lean)
also checks the principal information blocks for held coordinates.

A [general lower bound](../../lean/Asymptotics/Basic/QuadraticSeparation.lean)
needs even less. Suppose $F(x,q)$ has a pointwise derivative at $p$ almost
everywhere, each squared increment is integrable, and every nonzero
direction has nonzero derivative on a set of positive measure. In finite
dimension the integrated squared increment dominates $c\|q-p\|^2$ locally.
Otherwise normalized increments would tend to zero in measure along a
sequence. On a subsequence its directions converge to a unit vector,
forcing the derivative along that vector to vanish almost everywhere.

[Apply this](../../lean/Asymptotics/Families/TukeySeamSeparation.lean)
under the true law to $F(x,q)=\sqrt{f_q(x)/f_p(x)}$. The derivative is
half the score. The [support decomposition](../../lean/Asymptotics/Families/TukeyWideAffinity.lean)
adds back the candidate mass on the zero set of $f_p$, giving
$$
 \int (\sqrt{f_q}-\sqrt{f_p})^2\,dx \ge c_p\|q-p\|^2
$$
for nearby $q$ in the wide domain, at every fixed $p$ with $\lambda<1$.
This one-sided inequality needs no derivative envelope. It does not
establish a matching upper bound, DQM or uniformity over truths.

### Tukey localization

Fix a compatible truth $p=(\mu,\sigma,\lambda)$ with $\lambda<1/2$
and fix any choice of held coordinates. This includes zero, the fitting
bound $-1$ and shapes below $-1$ when allowed. Write $D$ for the feasible
slice and $L_n$ for the total log likelihood. For some fixed $K>0$, set
$r_n=K\sqrt{\log n/n}$. The [full and restricted theorems](../../lean/Asymptotics/Families/TukeyWindowFits.lean)
`Seam.full_window_fits` and `Seam.slice_window_fits` give all the
following conclusions together with probability tending to one.

1. A global maximizer exists. Every $q\in D$ satisfying
   $L_n(q)\ge L_n(p)-1$ lies strictly inside the ball of radius $r_n$
   about $p$. The tolerance is one unit for the entire sample.
2. Throughout the **closed ambient ball**, each observed density is
   positive and the log density is jointly analytic in the observation
   and parameter, even across a fitting constraint. If $X_i=T_p(u)$,
   then $X_i=T_q(v)$ with $|v-u|<\min(u,1-u)/2$. Thus the shorter tails
   at $p$ and $q$ agree within a factor of two. See
   [`SmoothWindow.tails` and `SmoothWindow.analytic`](../../lean/Asymptotics/Families/TukeySmoothWindow.lean).
3. At **every** global maximizer $q$ the score satisfies
   $\langle\sum_i S_q(X_i),z-q\rangle\le 0$ for every $z\in D$.
   By `SmoothWindow.slice_sign` the free scores vanish except possibly
   the shape score when both shape and location are free and the fitted
   shape is $-1$. There the shape score is nonpositive. These conditions
   are necessary. They do not identify a unique maximizer.

The [estimator versions](../../lean/Asymptotics/Families/TukeyLocalization.lean)
`full_near_window` and `slice_near_window` cover measurable fits with
$o_P(1)$ total likelihood loss on the log scale and vanishing failure
probability, in the reported coordinates. All these results are pointwise
in the truth.

**Why distant trials cannot win.** The local affinity bound
$\rho(p,q)\le 1-c\|q-p\|^2$ applies only in a fixed parameter
neighborhood. For example, on a circle parametrized by $[0,2\pi)$,
angles near $2\pi$ can give laws close to the law at zero.
[`AffinityWindow.promote`](../../lean/Asymptotics/Confine/AffinityWindow.lean)
uses a separate global likelihood gap outside the neighborhood. The
Tukey application obtains this from the global comparison above.

**How the neighborhood shrinks.** The Lean argument controls the
approximation on the observed sample. For $n\ge\max(1,2\sigma)$ and
an integer $k\ge 1+2(1-\lambda)$, the [sample density bound](../../lean/Asymptotics/Families/TukeySampleFloor.lean)
gives
$$
 P_p\{\min_{i\le n} f_p(X_i)<n^{-k}\}\le 2/n.
$$
This follows by excluding either tail of probability $n^{-2}$ for each
observation. A [uniform Lipschitz bound](../../lean/Asymptotics/Families/TukeyDensityLip.lean)
on the density follows by bounding density times score inside support
and using the last zero along a segment that crosses the support boundary.
The positive exponent $1-\lambda-\max(\lambda,0)$ absorbs the logarithms.

Cover the part of the neighborhood outside the shrinking ball by a
[polynomial net](../../lean/Asymptotics/Basic/PolynomialNet.lean) of mesh
$n^{-k-5}$ with centers in that same part. On the sample event each
square-root likelihood ratio changes by at most $n^{-2}$ for large $n$.
At each center the [likelihood test](../../lean/Asymptotics/Basic/AffinityTest.lean)
bounds the probability that the product of these ratios, each enlarged
by $n^{-2}$, reaches $e^{-1/2}$. Its expectation is at most
$(1-cr_n^2+n^{-2})^n$. Choosing $K$ large beats the polynomial number of
centers.

**Why the ball stays inside support.** The [support argument](../../lean/Asymptotics/Families/TukeySupportWindow.lean)
uses a different tail cutoff $m=\min(u,1-u)\ge n^{-a}$ with $a>1$
close to one. Choose $A>\max(0,-\lambda)$ and $B>\lambda$ with
$0<a(A+B)<1/2$. Allowing negative $B$ matters for heavy tails.
The displacement of the quantile at $u$ is at most a constant times
$r_n m^{-A}$, while moving from $u$ to $u\pm m/2$ at the trial
parameter covers at least a constant times $m^B$ on either side.
The ratio tends to zero uniformly over the retained ranks. The
probability of discarding any observation is at most $2n^{1-a}$.

### Tukey curvature

Fix $p$ with positive scale and shape below $1/2$. For any fixed $K>0$
let $r_n=K\sqrt{\log n/n}$. Write $S_q(x)$ for the ambient score vector
and $H_n(q)=n^{-1}\sum_i D_q S_q(X_i)$. The [uniform Hessian theorem](../../lean/Asymptotics/Families/TukeyUniformHessian.lean)
`Seam.uniform_hessian` gives, for every $\epsilon>0$,
$$
 P_p^*\big\{\exists q,\ \|q-p\|\le r_n,\quad
   \|H_n(q)+I(p)\|_{\rm op}\ge\epsilon\big\}\longrightarrow 0.
$$
The outer probability formulation avoids assuming measurability of an
uncountable supremum. The localization result supplies the interior
support needed for genuine derivatives throughout the ball. The center
is fixed, including when it lies on a fitting constraint.

**The information identity.** Let $v,w$ be two parameter directions,
$T=T_p$, $T'=\partial_u T$ and $T_v=\partial_v T$. With
$B_v=T_v/T'$ and $A_v=T_v'/T'$, put
$$
 R_{vw}= A_v B_w + A_w B_v - (T''/T') B_v B_w - T_{vw}/T'.
$$
Write $S_v(u)=\langle S_p(T_p(u)),v\rangle$ and
$H_{vw}(u)=\langle D_p S_p(x)[w],v\rangle$ evaluated at $x=T_p(u)$.
The parameter derivative here holds the observation fixed. The
[derivative calculation](../../lean/Asymptotics/Families/TukeyGradientHessian.lean)
and the [boundary identity](../../lean/Asymptotics/Families/TukeyBoundaryDeriv.lean)
give
$$
 R_{vw}'(u)=H_{vw}(u)+S_v(u)S_w(u).
$$
Thus it suffices to integrate a single derivative on $(0,1)$. With
$m=\min(u,1-u)$, choose $\max(\lambda,0)<b<1/2$ and write
$E=m^{-b}(1+(|\log u|+|\log(1-u)|)^2)$. The [local bounds](../../lean/Asymptotics/Families/TukeyCurvatureControl.lean)
give $|H_{vw}|\le C E^2$ and $|R_{vw}|\le C m E^2$ uniformly in nearby
parameters, each at its own quantile. The first bound is integrable.
The second tends to zero at both endpoints. In the coordinate basis
[integration](../../lean/Asymptotics/Families/TukeyHessianMean.lean)
therefore gives mean curvature $-I(p)$, including when support moves.

**The uniform empirical law.** The general [shrinking neighborhood law](../../lean/Asymptotics/Basic/ShrinkingLaw.lean)
requires an envelope at the sampled observations for each candidate
being compared. This allows the admissible comparisons to depend on the
sample. [Interior continuity](../../lean/Asymptotics/Basic/InteriorLaw.lean)
supplies a common modulus on any compact subinterval of $(0,1)$ and
integrability controls the discarded strips. For Tukey lambda the
[factor-two tail comparison](../../lean/Asymptotics/Families/TukeyTailTransfer.lean)
transfers the envelope to true ranks. The [entrywise law](../../lean/Asymptotics/Families/TukeyHessianEntry.lean)
then applies to the whole ball. A [finite-dimensional lemma](../../lean/Asymptotics/Basic/OperatorLaw.lean)
passes from the entries to operator norm.

**Uniqueness and rate.** Positive information and a [mean value bound](../../lean/Asymptotics/Local/ScoreMonotone.lean)
give some $c>0$ such that, with probability tending to one,
$$
 c\|q-z\|^2 \le
 \langle\bar S_n(z)-\bar S_n(q),q-z\rangle
$$
for every pair in the ball, where $\bar S_n$ is the average score.
If both points maximize on the convex slice, their variational
inequalities make the right side nonpositive. Hence they coincide.
Taking $q$ to be any maximizer and $z=p$ gives
$c\sqrt n\|q-p\|\le\|\sqrt n\bar S_n(p)\|$.
The right side is tight by the score CLT.

[`full_unique_rate` and `slice_unique_rate`](../../lean/Asymptotics/Families/TukeyUniqueRate.lean)
assert that the probability of failure of existence or uniqueness
tends to zero, and give a simultaneous root-$n$ bound on every exact
maximizer. They cover arbitrary coordinate restrictions, including the
shape-only fit, negative shapes below $-1$ where allowed, shape zero and
the active bound at $-1$. No choice among tied fits enters the proof.

### Tukey estimator laws

Fix a compatible truth $p=(\mu,\sigma,\lambda)$ below shape one half.
Let $t$ be its vector of free coordinates, $J$ the corresponding principal
information block and $Z_n$ the free score at truth divided by $\sqrt n$.
Write $B_n=J^{-1}Z_n$ and $B\sim N(0,J^{-1})$. On the unconstrained
branch set $T(b)=b$. When **both location and shape are free** and
$\lambda=-1$, let $v$ be the free shape coordinate vector and set
$$
 T(b)=b+\frac{\max(0,-v^T b)}{v^T J^{-1} v}\,J^{-1}v.
$$
This is the information-metric projection onto $v^T x\ge 0$. The correction
can move the other free coordinates. Holding location removes the bound,
so shape $-1$ then has the ordinary Gaussian law.

For an exact global fit $\hat t_n$, let $x_n=\sqrt n(\hat t_n-t)$ and
$G_n$ be the gain in total log likelihood over truth. The
[exact estimator theorem](../../lean/Asymptotics/Families/TukeyExactLimit.lean)
and [gain theorem](../../lean/Asymptotics/Families/TukeyGainLimit.lean) give
$$
 x_n=T(B_n)+o_P(1),\qquad 2G_n=x_n^T J x_n+o_P(1).
$$
In the interior the pair converges to $(B,B^T J B)$. At the active bound
the stronger joint conclusion is
$$
 (x_n,\mathbf 1_{\{\hat\lambda_n=-1\}},2G_n)
 \Rightarrow (T(B),\mathbf 1_{\{v^T B\le 0\}},T(B)^T J T(B)).
$$
`boundary_selection` separately gives $P(\hat\lambda_n=-1)\to 1/2$.
The maximizing sequence may fail with probability tending to zero.
[`slice_global`](../../lean/Asymptotics/Families/TukeyWideGlobal.lean)
supplies such a sequence. [`reported_gain_valid`](../../lean/Asymptotics/Families/TukeyGainLimit.lean)
identifies the measurable gain with a difference of finite extended
log likelihoods on an event of probability tending to one.

**The common argument.** The [score expansion](../../lean/Asymptotics/Families/TukeyFittedExpansion.lean)
bounds the error in the fitted normalized score $g_n$ relative to the
estimation error. For every $\epsilon>0$, with probability tending to one,
$$
 \|g_n-(Z_n-Jx_n)\|\le\epsilon\|x_n\|.
$$
The general score theorems ([interior](../../lean/Asymptotics/Local/ScoreLimit.lean),
[one bound](../../lean/Asymptotics/Local/OneBound.lean)) use this expansion at the fitted point. They require no fixed neighborhood
of common support. In the interior $g_n=0$ with high probability. At the
bound, [the score signs](../../lean/Asymptotics/Families/TukeyFittedSigns.lean)
give a variational inequality for every feasible halfspace direction.
[The perturbed projection](../../lean/Asymptotics/Local/OneBound.lean)
recovers the fit and the sign that decides contact. A Gaussian with
positive variance in the normal direction has no mass on the switching
plane. This step matters because convergence of the projected estimate
alone cannot establish the mass of the boundary atom.

In the variational inequality, testing $0$ and $2x_n$ gives
$g_n^T x_n=0$. Combining this with the [likelihood expansion](../../lean/Asymptotics/Families/TukeyFittedValue.lean)
and tightness proves the [quadratic gain formula](../../lean/Asymptotics/Local/ScoreGain.lean).
[Joint convergence](../../lean/Asymptotics/Local/GainLimit.lean) preserves
the dependence between the error, selection and gain.

**Near fits.** If $\tilde t_n$ is feasible and within $\delta_n\le 1$
of the maximum in total log likelihood, the [strong comparison](../../lean/Asymptotics/Families/TukeyStrongGap.lean)
gives $cn\|\tilde t_n-\hat t_n\|^2/2\le\delta_n$ on the strong window.
For $\delta_n=o_P(1)$ the [scaled difference](../../lean/Asymptotics/Families/TukeyNearComparison.lean)
vanishes in probability. [The near-fit laws](../../lean/Asymptotics/Families/TukeyNearLimit.lean)
therefore retain the estimator limit. An arbitrarily small inward displacement
can destroy exact contact. [Full-model corollaries](../../lean/Asymptotics/Families/TukeyFullLimit.lean)
are stated in the original three coordinates.

These results are pointwise. The stronger almost sure eventual existence
claim and identification of the quadratic forms with named chi-square
laws remain in the written proof.

### Tukey estimator build

The targeted build checked 23 modules. The transitive axiom audit of
80 theorem declarations in the first 19 modules, including private
helpers, found only `propext`, `Classical.choice` and `Quot.sound`.
The last four targets check the preceding Tukey results.

```sh
python3 dev/tools/cloud-lean-check.py \
  Asymptotics.Families.TukeyExactLimit \
  Asymptotics.Families.TukeyFittedExpansion \
  Asymptotics.Families.TukeyFittedSigns \
  Asymptotics.Families.TukeyFittedValue \
  Asymptotics.Families.TukeyFullLimit \
  Asymptotics.Families.TukeyGainExpansion \
  Asymptotics.Families.TukeyGainLimit \
  Asymptotics.Families.TukeyGainMeasurable \
  Asymptotics.Families.TukeyNearComparison \
  Asymptotics.Families.TukeyNearLimit \
  Asymptotics.Families.TukeyScoreExpansion \
  Asymptotics.Families.TukeySliceExpansion \
  Asymptotics.Families.TukeySliceMaximizer \
  Asymptotics.Families.TukeySliceSigns \
  Asymptotics.Families.TukeyStrongGap \
  Asymptotics.Families.TukeyValueExpansion \
  Asymptotics.Local.GainLimit \
  Asymptotics.Local.ScoreGain \
  Asymptotics.Local.ScoreLimit \
  Asymptotics.Families.TukeyUniqueRate \
  Asymptotics.Families.TukeyWideGlobal \
  Asymptotics.Families.TukeyUniformHessian \
  Asymptotics.Families.TukeySeamLogistic
```

### Tukey curvature build

The targeted build checked 30 modules. The transitive axiom audit of
158 theorem declarations in the first 26 modules, including private
helpers, found only `propext`, `Classical.choice` and `Quot.sound`.
The last four targets check earlier localization, separation and limit
results. This was a targeted build of the listed modules and dependencies.

```sh
python3 dev/tools/cloud-lean-check.py \
  Asymptotics.Basic.InteriorLaw \
  Asymptotics.Basic.OperatorLaw \
  Asymptotics.Basic.ShrinkingLaw \
  Asymptotics.Families.TukeyBoundaryDeriv \
  Asymptotics.Families.TukeyCurvature \
  Asymptotics.Families.TukeyCurvatureAlgebra \
  Asymptotics.Families.TukeyCurvatureContinuous \
  Asymptotics.Families.TukeyCurvatureControl \
  Asymptotics.Families.TukeyCurvatureDeriv \
  Asymptotics.Families.TukeyCurvatureEnvelope \
  Asymptotics.Families.TukeyCurvatureIntegral \
  Asymptotics.Families.TukeyFluxBounds \
  Asymptotics.Families.TukeyGradientHessian \
  Asymptotics.Families.TukeyHessianEntry \
  Asymptotics.Families.TukeyHessianIdentity \
  Asymptotics.Families.TukeyHessianMean \
  Asymptotics.Families.TukeyRatioBounds \
  Asymptotics.Families.TukeySeamBounds \
  Asymptotics.Families.TukeySlopeBounds \
  Asymptotics.Families.TukeyStrongFits \
  Asymptotics.Families.TukeyStrongWindow \
  Asymptotics.Families.TukeyTailTransfer \
  Asymptotics.Families.TukeyUniformHessian \
  Asymptotics.Families.TukeyUniqueRate \
  Asymptotics.Families.TukeyWindowRate \
  Asymptotics.Local.ScoreMonotone \
  Asymptotics.Families.TukeyWindowFits \
  Asymptotics.Families.TukeySeamSeparation \
  Asymptotics.Families.TukeyLambdaHeld \
  Asymptotics.Families.TukeySeamLogistic
```

### Tukey localization build

The targeted build checked 22 modules. The transitive axiom audit of
90 theorem declarations in the first 18 modules, including private
helpers, found only `propext`, `Classical.choice` and `Quot.sound`.
The last four targets check earlier results used alongside this proof.

```sh
python3 dev/tools/cloud-lean-check.py \
  Asymptotics.Basic.AffinityTest \
  Asymptotics.Basic.LogWindow \
  Asymptotics.Basic.LogWindowPower \
  Asymptotics.Basic.PolynomialNet \
  Asymptotics.Confine.AffinityWindow \
  Asymptotics.Families.TukeyDensityBound \
  Asymptotics.Families.TukeyDensityLip \
  Asymptotics.Families.TukeyLocalization \
  Asymptotics.Families.TukeyQuantileGap \
  Asymptotics.Families.TukeyQuantileShift \
  Asymptotics.Families.TukeyRankFloor \
  Asymptotics.Families.TukeySampleFloor \
  Asymptotics.Families.TukeyScoreCondition \
  Asymptotics.Families.TukeySeamBounds \
  Asymptotics.Families.TukeySmoothWindow \
  Asymptotics.Families.TukeySupportWindow \
  Asymptotics.Families.TukeyTrialConvex \
  Asymptotics.Families.TukeyWindowFits \
  Asymptotics.Families.TukeySeamInformation \
  Asymptotics.Families.TukeySeamSeparation \
  Asymptotics.Families.TukeyWideGlobal \
  Asymptotics.Families.TukeySeamLogistic
```

### Tukey build

The earlier targeted build checked the following 30 modules. The transitive
axiom audit of all 343 theorem declarations in the first 26 modules,
including private helpers, found only `propext`, `Classical.choice` and
`Quot.sound`. The last four targets check existing consumers and
related cases. The entire library was outside this build.

```sh
python3 dev/tools/cloud-lean-check.py \
  Asymptotics.Basic.QuadraticSeparation \
  Asymptotics.Basic.ScoreCovariance \
  Asymptotics.Confine.LocalDensity \
  Asymptotics.Families.TukeyBoundedCap \
  Asymptotics.Families.TukeyLambdaHeldMuConfine \
  Asymptotics.Families.TukeyPositiveConcave \
  Asymptotics.Families.TukeyPositiveUnique \
  Asymptotics.Families.TukeySeamBounds \
  Asymptotics.Families.TukeySeamEnvelope \
  Asymptotics.Families.TukeySeamFlux \
  Asymptotics.Families.TukeySeamInformation \
  Asymptotics.Families.TukeySeamLikelihood \
  Asymptotics.Families.TukeySeamLogistic \
  Asymptotics.Families.TukeySeamMoments \
  Asymptotics.Families.TukeySeamQuantile \
  Asymptotics.Families.TukeySeamRank \
  Asymptotics.Families.TukeySeamScore \
  Asymptotics.Families.TukeySeamSeparation \
  Asymptotics.Families.TukeyWideAffinity \
  Asymptotics.Families.TukeyWideAttain \
  Asymptotics.Families.TukeyWideGlobal \
  Asymptotics.Families.TukeyWideLaw \
  Asymptotics.Families.TukeyWideMoments \
  Asymptotics.Families.TukeyWideRadial \
  Asymptotics.Families.TukeyWideRule \
  Asymptotics.Families.TukeyWideWald \
  Asymptotics.Families.TukeyLambdaHeldMu \
  Asymptotics.Families.TukeyCriticalPair \
  Asymptotics.Families.TukeyFractionalRadiusTransfer \
  Asymptotics.Families.TukeySubuniformEdge
```

## Reproduce the Lean build

From the repository root in the configured cloud environment, run

```sh
python3 dev/tools/cloud-lean-check.py \
  Asymptotics.Edge.OneSidedCurvature Asymptotics.Edge.CurvatureSelection \
  Asymptotics.Edge.EndpointCurvature Asymptotics.Face.ExactSelection \
  Asymptotics.Basic.MovingArgmax Asymptotics.Edge.OrderedArrivals \
  Asymptotics.Edge.ArrivalSums Asymptotics.Geometry.MonotoneClosure
```

The endpoint applications were checked together with the following targets.
The transitive axiom audit covered all 144 theorem declarations in these
13 modules, including private helpers. Only `propext`, `Classical.choice`
and `Quot.sound` occurred. The full library was outside the build.

```sh
python3 dev/tools/cloud-lean-check.py \
  Asymptotics.Edge.ConcaveGlobal Asymptotics.Families.GenBetaEndpointGlobal \
  Asymptotics.Families.GenBetaEndpointEdgeGlobal Asymptotics.Families.NSBetaEndpointGlobal \
  Asymptotics.Families.ParetoThresholdCompact Asymptotics.Families.ParetoThresholdExterior \
  Asymptotics.Families.ParetoThresholdRule Asymptotics.Families.ParetoThresholdCurvature \
  Asymptotics.Families.ParetoThresholdGlobal Asymptotics.Families.ParetoThresholdRegular \
  Asymptotics.Families.ParetoThresholdTransfer Asymptotics.Families.ParetoThresholdUnique \
  Asymptotics.Families.ParetoThresholdLimits
python3 dev/research/asymptotics-coverage/global_map.py --check
```

The joint Pareto build checked 31 targets and their dependencies before
the scale and shape stacks were merged into the generic
[global theorems](../../lean/Asymptotics/Families/ParetoJointGlobal.lean).
The transitive axiom audit covered 219 theorems, including private helpers,
and found only `propext`, `Classical.choice` and `Quot.sound`. The merged
modules below have not yet been rebuilt.

```sh
python3 dev/tools/cloud-lean-check.py \
  Asymptotics.Families.ParetoJointCompact Asymptotics.Families.ParetoJointCurvature \
  Asymptotics.Families.ParetoJointGlobal Asymptotics.Families.ParetoJointLocal \
  Asymptotics.Families.ParetoJointTransfer Asymptotics.Families.ParetoJointUnique \
  Asymptotics.Families.ParetoShapeBounds Asymptotics.Families.ParetoShapeGlobal \
  Asymptotics.Families.ParetoShapeLimits Asymptotics.Families.ParetoShapeNormalizer \
  Asymptotics.Families.ParetoScaleBounds Asymptotics.Families.ParetoScaleExterior \
  Asymptotics.Families.ParetoScaleFrequency Asymptotics.Families.ParetoScaleGlobal \
  Asymptotics.Families.ParetoScaleInformation Asymptotics.Families.ParetoScaleLimits \
  Asymptotics.Families.ParetoScaleRegular Asymptotics.Families.ParetoScaleRule
python3 dev/research/asymptotics-coverage/global_map.py --check
```

The joint beta build checked these 20 targets and their dependencies.
The transitive axiom audit covered 225 theorems, including private helpers,
and found only `propext`, `Classical.choice` and `Quot.sound`.

```sh
python3 dev/tools/cloud-lean-check.py \
  Asymptotics.Families.SupportLogConcavePeak Asymptotics.Families.BetaEmpirical \
  Asymptotics.Families.GenBetaJointAffinity Asymptotics.Families.GenBetaJointAgreement \
  Asymptotics.Families.GenBetaJointBasic Asymptotics.Families.GenBetaJointCurvature \
  Asymptotics.Families.GenBetaJointGlobal Asymptotics.Families.GenBetaJointIdentify \
  Asymptotics.Families.GenBetaJointKernel Asymptotics.Families.GenBetaJointLimits \
  Asymptotics.Families.GenBetaJointLocal Asymptotics.Families.GenBetaJointMixed \
  Asymptotics.Families.GenBetaJointPhysical Asymptotics.Families.GenBetaJointRegular \
  Asymptotics.Families.GenBetaJointRegularGlobal Asymptotics.Families.GenBetaJointSelection \
  Asymptotics.Families.GenBetaJointSign Asymptotics.Families.GenBetaJointTransfer \
  Asymptotics.Families.GenBetaJointUnique Asymptotics.Families.NSBetaJointRegular
python3 dev/research/asymptotics-coverage/global_map.py --check
```

The regular coordinate build checked 22 changed modules plus three
regression targets. The audit of all 214 theorem declarations in the
changed modules, including private helpers, found only `propext`,
`Classical.choice` and `Quot.sound`.

```sh
python3 dev/tools/cloud-lean-check.py \
  Asymptotics.Confine.Slice Asymptotics.Edge.ConcaveGlobal \
  Asymptotics.Families.BetaEmpirical Asymptotics.Families.GB2GlobalSlice \
  Asymptotics.Families.GB2GlobalSlicePhysical Asymptotics.Families.GB2GlobalSliceUnique \
  Asymptotics.Families.GenBetaConditionalHeldLower Asymptotics.Families.GenBetaFixedAffinity \
  Asymptotics.Families.GenBetaFixedEmpirical Asymptotics.Families.GenBetaFixedEmpiricalBound \
  Asymptotics.Families.GenBetaFixedGlobal Asymptotics.Families.GenBetaFixedHeld \
  Asymptotics.Families.GenBetaFixedPhysical Asymptotics.Families.GenBetaFixedRecover \
  Asymptotics.Families.GenBetaFixedSlope Asymptotics.Families.GenBetaFixedUnique \
  Asymptotics.Families.NSBetaAffine Asymptotics.Families.NSBetaAffineBasic \
  Asymptotics.Families.NSBetaBothGlobal Asymptotics.Families.NSBetaBothPhysical \
  Asymptotics.Held.StrictConcavity Asymptotics.Local.StrictConcavity \
  Asymptotics.Families.GenBetaJointLimits Asymptotics.Families.GenBetaSuperunitConfine \
  Asymptotics.Families.GenBetaEndpointGlobal
python3 dev/research/asymptotics-coverage/global_map.py --check
```
