# Two moving endpoints and a regular score

18 December 2026 · [Inventory](README.md) · [Written laws](written.md) · [Tukey coordinates](../evaluations/2026-12-13-tukey-joint.md)

**For a concave likelihood with an interior limit optimum, finite lists of
likelihood ratios suffice.** The feasible set may be random. A second
route uses score comparisons, which are especially convenient when
location moves the two endpoints in opposite directions.

## From trial values to the global fit

Let $t$ range over a finite-dimensional local chart. It may impose the
holds already, and the coordinates may use different rates. Write $D_n$
for the region of comparison and $f_n$ for the sample log likelihood
relative to truth. Set $Y_n(t)=\exp f_n(t)$ on $D_n$ and zero elsewhere.
Use $S,F,Y$ for the analogous limit objects.

[RandomDomain.law](../../lean/Asymptotics/Convex/RandomDomain.lean)
has three substantive hypotheses, together with the indicated
measurability of the random vectors.

1. With probability tending to one, $f_n$ is concave on the convex set
   $D_n$ and the chosen fit $a_n$ belongs to and maximizes on $D_n$.
   A global maximizer and consistency into a fixed neighborhood of
   concavity suffice after rescaling that neighborhood.
2. Every finite vector of trial ratios $Y_n(t_i)$ converges jointly to
   its counterpart $Y(t_i)$.
3. Almost surely $S$ is open, $F$ is continuous there and has a unique
   maximizer $b$ in $S$.

Then
$$
 (a_n,f_n(a_n))\ \Rightarrow\ (b,F(b)).
$$

The proof chooses countably many small simplices and interior probes
independently of the limit path. On an interior compact set, concavity
controls the value from below by the vertices. Reflecting each trial
about an interior probe gives the upper bound. This also proves eventual
feasibility on that compact set along the converging test sequences.
A small sphere around $b$ has a strict gap. A maximizer outside it would
force a point on the sphere to beat or tie the center by concavity.
Thus tightness at the claimed rate follows inside the proof. The
[finite-test transfer](../../lean/Asymptotics/Basic/FiniteTests.lean)
uses closed sets of finite prefixes to pass to laws. It permits different
choices among tied sample maxima.

## How to supply the finite lists

For outward endpoint shifts $z_L,z_R$ and a regular shape coordinate
$u$, the intended limit on its positive domain is
$$
 F_L(z_L)+F_R(z_R)+uW-Ju^2/2.
$$
The endpoints may be free or constrained. A missing regular term is zero.

* [TwoEndpoint.law](../../lean/Asymptotics/Edge/TwoEndpoint.lean)
  uses joint weak convergence of input statistics and continuous factors
  at fixed trials. The sample ratio may differ from their product by
  $o_P(1)$ at each trial. The helper `ratio_error` turns a small log
  error into this condition, allowing both ratios to vanish together.
* [TwoEndpoint.law_of_rows](../../lean/Asymptotics/Edge/TwoEndpointRows.lean)
  starts with **three marginal** weak limits of sums computed on the same
  iid observations. For each finite list one supplies its representation
  and identifies the limit under the product of the marginal laws. The
  [independence theorem](../../lean/Asymptotics/Edge/Joint.lean) requires
  each pair of scalar projections $A_n,B_n$ of single-observation
  summands to satisfy
  $$n(E|A_n B_n|+E|A_n|E|B_n|)\to0.$$
  The summands can take values in separable Banach spaces.
  For a representation clipped near contact, `limit_of_truncated_rows`
  supplies hypothesis 2 above if the original and clipped finite vectors
  differ with arbitrarily small probability in both sample and limit.
* [Limit peaks](../../lean/Asymptotics/Edge/TwoEndpointLimits.lean)
  verify hypothesis 3 for fractional endpoints, with possibly different
  exponents. [PoissonPair](../../lean/Asymptotics/Edge/PoissonContrast.lean)
  gives a measurable, atomless maximizing displacement on $(ct,t)$ for
  $c\ne0$ under independent Poisson laws. For quadratic edges the
  displacement is $(cG_L+G_R)/(c^2 I_L+I_R)$. An additional regular
  coordinate maximizes at $W/J$ when $J>0$.

## What is proved for actual fits

**Tukey location, fixed scale and shape.** Work on the true support
$(0,2)$. The [finite-sample rule](../../lean/Asymptotics/Families/TukeyLocationAttainment.lean)
is measurable and gives a unique global maximizer on every nonempty
in-support sample for $0<\lambda<1$. When $1/2<\lambda<1$ the
[location theorem](../../lean/Asymptotics/Families/TukeyFractionalLocationLimit.lean)
gives the limit of $n^\lambda$ times the translation error. It maximizes
$F_L(-t)+F_R(t)$ for independent compensated Poisson likelihoods with
exponent $1/\lambda$. This uses [joint score tests](../../lean/Asymptotics/Edge/FractionalPair.lean),
[comparison at rational levels](../../lean/Asymptotics/Edge/PoissonContrastCrossing.lean)
and [cancellation of the centered physical score remainders](../../lean/Asymptotics/Families/TukeyFractionalLocationError.lean).
The [written extension](../evaluations/2026-12-13-tukey-fractional.md)
includes joint extreme gaps, gain, curvature and moment convergence.

**Critical Tukey, shape fixed at one half.** The
[critical expansion](../../lean/Asymptotics/Edge/CriticalExpansion.lean)
controls the log-distance terms uniformly on bounded windows. For the
[actual Tukey likelihood](../../lean/Asymptotics/Families/TukeyCriticalExpansion.lean),
the pair of outward endpoint errors multiplied by $\sqrt{n\log n}$
and twice the log gain converge jointly to $(Z,Z_L^2+Z_R^2)$ with
independent standard normal components. This uses the existing fit
linearization. The joint score CLT includes shape at fixed endpoints.

## Nonstandard beta with two free endpoints

**One product theorem.** For iid Beta$(a,b)$ data on $(0,1)$, hold
$a,b>1$ fixed and fit both endpoints. If $\min(a,b)\le 2$, then
[NSBetaPair.global](../../lean/Asymptotics/Families/NSBetaPairLaw.lean)
gives measurable strict global attainment with probability tending to
one. For every such maximizing sequence the errors
$(-R_n\hat L,S_n(\hat U-1))$ converge jointly to independent limits.
For each endpoint take $k$ to be its shape and $j$ the opposite shape.
Use the corresponding rate below for $R_n$ on the left and $S_n$ on the right.

| Shape | Rate | Marginal law |
|---|---|---|
| $1<k<2$ | $(n/(k B(k,j)))^{1/k}$ | Poisson score root of exponent $k$ |
| $k=2$ | $\sqrt{n\log n}$ | Centered Gaussian with variance $2 B(k,j)$ |
| $k>2$ | $\sqrt n$ | Centered Gaussian with variance $(k-2)/(j(k+j-1))$ |

The condition on the minimum matters. The interaction has order
$n/(R_n S_n)$ on bounded windows. With two regular edges this ratio is
one, and the [joint information matrix](../../lean/Asymptotics/Families/NSBetaBothPhysical.lean)
determines the Gaussian law.

**Both shapes held in $(1,2)$.** With true support
$(0,1)$, let $a,b$ be the two shapes. The rates for outward errors are
$(n/(a B(a,b)))^{1/a}$ and $(n/(b B(a,b)))^{1/b}$.
The [joint one-sided fits](../../lean/Asymptotics/Families/NSBetaJointFractionalLaw.lean)
converge to independent Poisson roots. A [local comparison](../../lean/Asymptotics/Edge/PairScore.lean)
and [global likelihood comparison](../../lean/Asymptotics/Families/NSBetaPairFractional.lean)
transfer this result to the [simultaneous global MLE](../../lean/Asymptotics/Families/NSBetaPairFractionalLaw.lean).
A measurable choice attains the strict global maximum with probability
tending to one.

**One or both shapes equal two.** Keep both shapes in $(1,2]$.
At each critical endpoint the rate is $\sqrt{n\log n}$ and the limit
is centered Gaussian with variance $2B(a,b)$. At a fractional endpoint
the rate and Poisson root law above still apply. The two limits are
independent, including when their types differ. For Beta$(2,2)$
both variances are $1/3$.

Two distinct arguments explain the independence and the global claim.

* [Localization](../../lean/Asymptotics/Families/NSBetaPairFractional.lean)
  uses a feasible neighborhood of each tight one-sided estimate and a
  quadratic lower bound on the likelihood drop there. An approximate
  contrast suffices if its error can be made arbitrarily small after
  fixing the neighborhood and curvature. For diverging rates $R,S$ the
  interaction on bounded windows is $O(n/(RS))$. When it vanishes,
  the joint maximum lies within any prescribed scaled distance of the
  oracle pair with probability tending to one. The beta likelihood
  geometry gives strict global optimality. This argument does not require
  independent oracles. [Critical peaks and the two-critical law](../../lean/Asymptotics/Families/NSBetaPairCritical.lean)
  use the one-sided quadratic expansion and the joint critical score CLT.
* [Mixed independence](../../lean/Asymptotics/Families/NSBetaPairCriticalLaw.lean)
  uses the [rare-window criterion](../../lean/Asymptotics/Families/SupportMixed.lean).
  For a left fractional endpoint, the opposite score is a centered
  $1/(1-X)$. It has infinite variance but is bounded near zero.
  On each fixed rescaled left window the additional
  factor $1/\sqrt{\log n}$ in the score array therefore satisfies
  [the local bound](../../lean/Asymptotics/Families/SupportRareRows.lean).
  The fractional crossing event and the critical score separate in
  the limit. Reflection gives the other orientation.

**One regular edge.** For $k>2$ the log width contributes its own
quadratic term. For a gap $D\sim\mathrm{Beta}(k,j)$ the
[information calculation](../../lean/Asymptotics/Families/NSBetaPairInformation.lean)
gives
$$
 J=(k-1)E[D^{-2}]-(k+j-1)
   =\operatorname{Var}((k-1)/D)
   =\frac{j(k+j-1)}{k-2}.
$$
The [same log-gap expansion](../../lean/Asymptotics/Families/SupportCriticalLog.lean)
works at both Gaussian scales. A law of large numbers for the squared
inverse gaps and clearance of the root-$n$ window give the
[regular peak](../../lean/Asymptotics/Families/NSBetaPairRegular.lean).
The [joint limit](../../lean/Asymptotics/Families/NSBetaPairRegularLaw.lean)
uses the finite variance of the regular score for a fractional partner.
For a critical partner the mixed first absolute moment is finite.
Weighting by the critical inverse gap shifts its beta shape from two
to one while leaving the regular shape unchanged.

In each case `Located.exists_exact` supplies a measurable estimator
and `Located.transfer` applies to every estimator attaining the strict
global maximum with probability tending to one.

### Inclusive beta contacts

On true support $(0,1)$, hold the shapes at $(1,b)$ with $b>1$.
The [strict global maximizer](../../lean/Asymptotics/Families/NSBetaPairContact.lean)
has $\hat L=X_{(1)}$. Equality at the lower endpoint is allowed in
the likelihood. The other endpoint must exceed the maximum.
For each $n\ge 2$ a measurable choice exists and is unique almost surely.

The [joint laws](../../lean/Asymptotics/Families/NSBetaPairContactLaw.lean)
apply to every measurable sequence attaining this maximum with probability
tending to one. In `lower_global`, $n\hat L$ converges to an exponential
of rate $b$, independently of the limit of $R_n(\hat U-1)$.

| Opposite shape | $R_n$ | Opposite limit |
|---|---|---|
| $1<b<2$ | $n^{1/b}$ | Poisson score root of exponent $b$ |
| $b=2$ | $\sqrt{n\log n}$ | Standard normal |
| $b>2$ | $\sqrt n$ | Centered normal with variance $(b-2)/b$ |

The same likelihood arises from a generalized Pareto threshold $L$,
shape $-1/b$ and scale $(U-L)/b$. The [held-shape theorem](../../lean/Asymptotics/Families/GPDHeldShapeJointSupport.lean)
gives the joint limit for the threshold and width. Replacing the width
by $\hat U$ adds $(R_n/n)n\hat L=o_P(1)$ to the second coordinate.
Reflection gives `upper_global` for shapes $(b,1)$ with coordinates
$n(1-\hat U)$ and $-R_n\hat L$. For $(1,1)$, `uniform_global` gives
the sample range and independent unit exponentials for $n\hat L$
and $n(1-\hat U)$.

## Shape with both Tukey endpoints moving

On the true support $(0,2)$, take $0<s<1$ and let $f_s$ be the density
when shape varies at fixed endpoints. Put $d(x)=\min(x,2-x)$,
$S_s=\partial_s\log f_s$, $H_s=\partial_s S_s$ and $J=E_s S_s^2$.

* [Curvature](../../lean/Asymptotics/Families/TukeyShapeCurvature.lean)
  satisfies $H_s(x)/\log d(x)\to 2/s^3$ at either endpoint, also along
  convergent shape sequences inside $(0,1)$. Differentiating at fixed
  observation moves the quantile rank. Its derivative supplies half
  the leading coefficient. On compact shape intervals the curvature
  is bounded above and its absolute value is at most $C(1+|\log d|)$.
* The [information identity](../../lean/Asymptotics/Families/TukeyShapeInformation.lean)
  gives $E_s H_s=-J<0$ by differentiating the centered score integral.
  The [fixed-endpoint expansion](../../lean/Asymptotics/Families/TukeyShapeLAN.lean)
  follows from a strong law for continuous functions of shape.
* [Uniform shape concavity](../../lean/Asymptotics/Families/TukeyShapeConcavity.lean)
  holds eventually almost surely on a deterministic neighborhood. For
  every strictly feasible pair of shifts there, the second derivative
  in shape is at most $-cn$ for a common $c>0$. This includes arbitrarily
  small positive fitted gaps. The proof uses a one-sided bound in the
  tails and uniform continuity on the remaining compact interval.

For shifts $L,R$ the fitted support is $(-L,2+R)$ and the fitted
radius is $b=1+(L+R)/2$. Write $\ell_n(L,R,t)$ for the actual log
likelihood at location $1+(R-L)/2$, scale $bt$ and shape $t$. With
$W_n=n^{-1/2}\sum_i S_s(X_i)$, the [shape transfer](../../lean/Asymptotics/Families/TukeyShapeTransfer.lean)
gives almost surely
$$
 \ell_n(L,R,s+u/\sqrt n)-\ell_n(L,R,s)
 = uW_n-Ju^2/2+o(1).
$$
The error is uniform for $|u|\le K$ and $\max(|L|,|R|)\le d_n$ with
$\sqrt n\,d_n\to0$, provided $X_i+L\ge cX_i$ and
$2-X_i+R\ge c(2-X_i)$ for a fixed $0<c\le1$. This uses the
[mixed interaction bound](../../lean/Asymptotics/Families/TukeyMovingShape.lean).

**At $s=1/2$ the clearance condition drops out in probability.**
Set $r_n=\sqrt{n\log n}$. The [joint expansion](../../lean/Asymptotics/Families/TukeyShapeCritical.lean)
holds uniformly on every bounded $(z,w,u)$ window,
$$
 \ell_n(z/r_n,w/r_n,s+u/\sqrt n)-\ell_n(0,0,s)
 = zG_{Ln}+wG_{Rn}-(z^2+w^2)/2+uW_n-Ju^2/2+o_P(1).
$$
All trials in the window are strictly feasible with probability tending
to one. Feasibility on the doubled endpoint window keeps at least half
of every original gap on the smaller window. The [joint score theorem](../../lean/Asymptotics/Families/TukeyCriticalExpansion.lean)
gives independent centered Gaussian limits with variances $1,1,J$.

## Joint concavity and global uniqueness

**For every fixed compatible Tukey truth below shape one, the global
MLE exists and is unique with probability tending to one.** This holds
at arbitrary location and positive scale, for the full fit and for
every choice of held coordinates. The [combined theorem](../../lean/Asymptotics/Families/TukeyJointBelowOne.lean)
uses the [regular argument](../../lean/Asymptotics/Families/TukeyUniqueRate.lean)
below one half. The following argument covers $1/2\le s<1$.

Normalize the true support to $(0,2)$ once. At a trial $(t,a,m)$, with
$a>0$, the [inverse affine chart](../../lean/Asymptotics/Families/TukeyJointChart.lean)
sends $x$ to $y=ax+m$. The trial log density in normalized units is
$\log a+\log f_t(y)$. Its strictly feasible region is convex.
With true location $\mu_0$ and radius $b_0=\sigma_0/s$, the
[reporting map](../../lean/Asymptotics/Families/TukeyJointReport.lean) gives
$$
 \mu=\mu_0+b_0((1-m)/a-1),\qquad \sigma=b_0t/a,\qquad \lambda=t.
$$
The three possible holds are respectively $m+a=1$, $t=sa$ and $t=s$.
Every intersection is affine. This avoids a second derivative of the
shape constraint in the held-scale case.

For shape $t$ in a compact subinterval of $(0,1)$ with upper end $r$,
the [spatial bound](../../lean/Asymptotics/Families/TukeyJointPole.lean)
holds all the way to either contact,
$$
 \partial_y^2\log f_t(y)\le-\frac{1-r}{8d(y)^2}.
$$
Since the mixed derivative is $O(1/d(y))$, completing a square in the
[joint Hessian](../../lean/Asymptotics/Families/TukeyJointHessian.lean)
gives a bound in every direction $(u,v,w)$,
$$
 D^2\ell_x[(u,v,w),(u,v,w)]\le C u^2-k\frac{(vx+w)^2}{d(ax+m)^2},\qquad k>0.
$$
At truth both inverse second moments diverge, including the logarithmic
case $s=1/2$. The [affine curvature lemma](../../lean/Asymptotics/Edge/AffineCurvature.lean)
forces any direction with integrable curvature to satisfy $w=2v+w=0$.
For the remaining pure shape directions the mean is $-Ju^2$.
The [one-sided theorem](../../lean/Asymptotics/Edge/OneSidedCurvature.lean)
therefore gives a negative margin of order $n$ in every unit direction
on the feasible part of a fixed ball, eventually almost surely.
[Strict concavity](../../lean/Asymptotics/Families/TukeyJointConcavity.lean)
here is in the inverse affine chart. The written proof uses outward
displacements for its Hessian calculation.

Finally, [global separation](../../lean/Asymptotics/Families/TukeyWideWald.lean)
excludes every competitive fit outside the chart neighborhood, including
remote negative shapes when location is held. Together with attainment
this gives the [selection event](../../lean/Asymptotics/Families/TukeyJointUnique.lean).
With probability tending to one, every observation lies strictly inside
the fitted support and every relative local maximum in that window maps
to the unique global fit. Other local maxima far from truth remain possible.

## Critical Tukey global laws

At $\lambda_0=1/2$ the [global law](../../lean/Asymptotics/Families/TukeyCriticalLaw.lean)
gives joint convergence of the estimates and twice the maximized log
likelihood gain for **every fit with shape free**. It supplies existence
of a measurable sequence that maximizes with probability tending to one.
Every such sequence has the stated law. Location and positive scale at
truth are arbitrary. The separate selection theorem above gives uniqueness
on an event of probability tending to one.

Set $r_n=\sqrt{n\log n}$. The [linear coordinates](../../lean/Asymptotics/Families/TukeyCriticalChart.lean)
are $z_L=r_n m$ and $z_R=r_n(2-2a-m)$. The physical outward displacements
in units of the true radius $b_0=\sigma_0/\lambda_0$ are exactly
$L=z_L/(a r_n)$ and $R=z_R/(a r_n)$. Holding location sets $z_L=z_R$.
Holding scale imposes $t=a/2$, so
$$
  r_n(t-1/2)=-(z_L+z_R)/4.
$$
The shape error then vanishes at the root-$n$ scale and remains visible
at the endpoint rate. The [moving trial expansion](../../lean/Asymptotics/Families/TukeyCriticalWindow.lean)
uses these identities before maximizing.

**Why bounded windows suffice.** The [concave maximum theorem](../../lean/Asymptotics/Convex/MovingPeak.lean)
compares a candidate optimum with the sphere of any fixed radius around
it. Compactness and strict optimality in the limit give a strict gap on
the sphere along successful sequences. By concavity a better point farther
away would contradict this gap where the segment crosses the sphere.
Only the limiting optimum must eventually be feasible. A diagonal
subsequence argument allows the window size to grow and the error to
shrink while the exceptional probability goes to zero. The [application](../../lean/Asymptotics/Families/TukeyCriticalFit.lean)
uses global selection inside the chart and cancels the normalization
constant in the log gain.

Let $G_L,G_R,W$ be the independent Gaussian limits above. Set
$(Z_L,Z_R)=(G_L,G_R)$ with location free. With location held set
$Z_L=Z_R=(G_L+G_R)/2$. Put $C=(Z_R-Z_L)/2$, $D=(Z_L+Z_R)/2$ and
$U=W/J$ with scale free, $U=0$ with scale held. In the order used by
[the reported statistic](../../lean/Asymptotics/Families/TukeyCriticalReport.lean)
the limits are

| Statistic | Limit |
|---|---|
| $r_n(\hat L,\hat R,(\hat\mu-\mu_0)/b_0)$ | $(Z_L,Z_R,C)$ |
| $r_n(\hat\sigma/(\hat\lambda b_0)-1)$ | $D$ |
| Shape error, multiplied by $\sqrt n$ with scale free or $r_n$ with scale held | $U$ with scale free or $-D/2$ with scale held |
| $\sqrt n(\hat\sigma-\sigma_0)/b_0$ | $U$ |
| $r_n(\hat\sigma/b_0-\hat\lambda)$ | $D/2$ |
| Twice the gain over truth | $Z_L^2+Z_R^2+JU^2$ |

Lean proves the last quadratic identity directly. Its chi-square
interpretation follows by counting independent standard normal squares.
Pooling the endpoints contributes one square, and holding scale deletes
the shape square. With both location and scale held the shape variance
is $1/8$ at the endpoint rate. This last fit is outside the three tracked
critical rows with free shape.

## Fractional Tukey likelihood limits

**The actual likelihood ratios converge jointly in Lean at every
finite list of fixed endpoint shifts and convergent shape coordinates.** The [physical likelihood theorem](../../lean/Asymptotics/Families/TukeyFractionalPhysical.lean)
uses the [compensated factors and shape score](../../lean/Asymptotics/Families/TukeyFractionalLikelihood.lean)
from the same sample. The entire list shares two independent Poisson
processes and an independent Gaussian in the limit.

Write $s=\lambda_0\in(1/2,1)$, $\alpha=1/s$, $\beta=\alpha-1$ and
$r_n=n^s$. For an observation $X$ in the normalized support $(0,2)$,
the edge distances are $d_L=X$ and $d_R=2-X$. For either distance
$d$ and outward shift $v$, put $y_i=r_nd_i$. On the event
$y_i+v>0$ for every $i$, the compensated log factor is
$$
  B_n(v)=\beta\left(\sum_i\log(1+v/y_i)
                 -v\,\frac{n}{r_n}\,E[d^{-1}]\right).
$$
Use $\exp B_n(v)$ on that event and zero otherwise. Call this ratio
$Y_n(v)$. For each test triple $(u,v,z)$, the joint limit is
$$
  Y_{Ln}(u)Y_{Rn}(v)\exp(zW_n-Jz^2/2)
  \ \Rightarrow\
  Y_L(u)Y_R(v)\exp(zW-Jz^2/2),
$$
where $W\sim N(0,J)$. Here $Y_j(v)$ is zero at or beyond inward
contact and otherwise $\exp F_j(v)$ for the compensated Poisson
primitive in [equation (3)](../evaluations/2026-12-13-tukey-joint.md#limit-experiment-and-theorem).
Holding location uses $u=v$. With shape held use $z=0$. With scale
held the shape perturbation is of order $1/r_n$, so its root-$n$
coordinate tends to zero.

### Why contact needs no clipping in this limit

1. On a fixed window $(0,M]$, [any finite list of measurable marks](../../lean/Asymptotics/Edge/WindowMarks.lean)
   has a compound Poisson limit. Simple functions reduce the assertion
   to counts. Cap the **approximation error** at one to pass to general
   marks. The limiting window contains only finitely many points.
   [The joint window theorem](../../lean/Asymptotics/Families/TukeyFractionalWindows.lean)
   applies inverse-distance separation before removing this approximation.
2. For each shift, record both the log sum and the count $N$ of points
   with $y+v\le0$. The continuous function $(1-N)_+$ of an integer
   count is exactly the feasibility indicator. The [one-edge theorem](../../lean/Asymptotics/Edge/FractionalLikelihood.lean)
   carries this indicator and the log multiplied by it. This keeps the
   distinction between a forbidden trial and a feasible trial with
   very small likelihood.
3. For $M>|v|$, all omitted points are feasible. The elementary bounds
   $$\frac{v}{y+v}\le\log(1+v/y)\le\frac{v}{y}$$
   survive compensation. Thus the [log tail](../../lean/Asymptotics/Edge/FractionalLogTail.lean)
   is bounded by the two score errors already controlled at $v$ and
   zero, each multiplied by $v$. [WindowApprox](../../lean/Asymptotics/Edge/WindowApprox.lean)
   passes to growing dyadic windows. The one-edge proof works for
   any power edge satisfying the stated CDF and local density hypotheses
   with $1<\alpha<2$.

### Actual shape increments

At fixed test shifts the chance of seeing any scaled distance in a
narrow strip about contact can be made arbitrarily small. This follows
from the CDF alone. Off that strip [relative clearance](../../lean/Asymptotics/Edge/RelativeClearance.lean)
preserves both support decisions under small changes of the shifts.
Every feasible trial retains a fixed fraction of every gap. Consequently
[the physical shape gain](../../lean/Asymptotics/Families/TukeyFractionalShape.lean)
has the same quadratic approximation uniformly for bounded root-$n$
shape changes and nearby endpoint tests. The neighborhood size depends
on the allowed failure probability. It need not work simultaneously at
every possible contact.

### Fixed-shape remainder

Write $D=(u+v)/2$, $a=1-D/r_n$, $m=u/r_n$. In the inverse affine
chart the trial sends $x$ to $y=ax+m$. Its physical support is
$(-L,2+R)$ with $L=u/(ar_n)$ and $R=v/(ar_n)$. Let $G_n$ be its
fixed-shape log gain. For every fixed $u,v$ and $\epsilon>0$,
[the remainder theorem](../../lean/Asymptotics/Families/TukeyFractionalFixed.lean)
gives
$$
 P\{\text{both edge tests feasible},\
       |G_n-B_{Ln}(u)-B_{Rn}(v)|\ge\epsilon\}\longrightarrow0.
$$

The cancellation matters because $n/r_n$ diverges. Remove the two
poles by writing $g(x)=\log f_s(x)-\beta\log x-\beta\log(2-x)$.
After subtracting the two **uncompensated** marks the linear term per
observation is
$$
  r_n^{-1}\{(u-Dx)g'(x)-(1+2\beta)D\}.
$$
The Jacobian contributes $-D$ and the two logarithms contribute
$-2\beta D$. Reflection about one reduces the expectation of the
braces to the [centered radius identity](../../lean/Asymptotics/Families/TukeyFractionalRadiusTransfer.lean).
It equals $-(u+v)\beta E[X^{-1}]$, exactly the required compensation.
Splitting $g'$ at the midpoint lets the [weaker pole bound](../../lean/Asymptotics/Families/TukeyFractionalCenter.lean)
control the centered fluctuations.

With relative clearance the remaining error per observation is at most
$C r_n^{-2}\min(x,2-x)^{\alpha-3}$. Since $3-\alpha<2$, the
[sum of these errors](../../lean/Asymptotics/Families/TukeyFractionalPoleSum.lean)
vanishes in probability, even when the displayed bound has infinite
expectation. Truncation below a small multiple of $1/r_n$ costs an
arbitrarily small probability.

Adding the shape increment at $t=s+z_n/\sqrt n$ gives the finite-list
law for the physical ratios whenever $z_n\to z$. With probability
tending to one the two support decisions agree. When they reject the
trial both ratios are zero. On feasible tests the log error vanishes
in probability, so tightness of the comparison ratios controls the
additive error after exponentiation.

The exact held-scale chart has $t=sa$, hence
$z_n=-sD\sqrt n/r_n\to0$. In the [held-scale corollary](../../lean/Asymptotics/Families/TukeyFractionalPhysical.lean)
the Gaussian factor is one and both Poisson factors remain. This is
the likelihood on a different plane from holding shape, even though
the two limits agree.

## Fractional Tukey global laws

**All four joint fits have a Lean estimator law for $1/2<s<1$.**
The [global theorem](../../lean/Asymptotics/Families/TukeyFractionalLaw.lean)
applies at every true location and positive scale. It supplies a measurable
sequence attaining the global maximum with probability tending to one.
Every such choice has the same pointwise limit. The theorem also covers
the scale-only and shape-only fits. Location alone uses the
[opposite-displacement result](#what-is-proved-for-actual-fits).

Let $F_L,F_R$ be the independent Poisson log contrasts above, with
$W\sim N(0,J)$ independent of both. For separate endpoints take
$Z_j=\arg\max F_j$. For pooled endpoints set both $Z_j$ to the
maximizer of $F_L+F_R$. Write $C=(Z_R-Z_L)/2$, $D=(Z_L+Z_R)/2$ and
$b_0=\sigma_0/s$. The [reported coordinates](../../lean/Asymptotics/Families/TukeyFractionalReport.lean)
include the normalized location and radius errors at rate $r_n=n^s$,
with limits $C$ and $D$. The two normalized outward endpoint errors
then have limits $Z_L,Z_R$.

| Held | Endpoints | Additional joint limits |
|---|---|---|
| None | Separate | $\sqrt n(\hat\lambda-s)$ and $\sqrt n(\hat\sigma-\sigma_0)/b_0$ both tend in law to the same $W/J$ |
| Location | Pooled | Same Gaussian coordinate, with $C=0$ |
| Shape | Separate | $r_n(\hat\sigma-\sigma_0)/b_0\Rightarrow sD$ |
| Scale | Separate | $r_n(\hat\lambda-s)\Rightarrow-sD$ |

In every case $r_n(\hat\sigma/b_0-\hat\lambda)\Rightarrow sD$.
Twice the optimized log gain tends to
$$
  2F_L(Z_L)+2F_R(Z_R)+
  \mathbf1_{\{\text{scale and shape free}\}} W^2/J .
$$
The two scaled minimum distances to the true endpoints converge
jointly with all of these quantities to the first points of the
**same** two processes. This dependence matters when comparing a
fitted endpoint to the nearest observation.

### How the maximizer transfer works

1. The [fitting plane and limit peak](../../lean/Asymptotics/Families/TukeyFractionalPeak.lean)
   impose $u=v$ for held location and $z=0$ when either scale or shape
   is held. The [sample chart](../../lean/Asymptotics/Families/TukeyFractionalChart.lean)
   imposes $t=sa$ exactly for held scale. The limit domain is open
   relative to the plane, with a unique interior maximum almost surely.
2. [Global selection](#joint-concavity-and-global-uniqueness) puts the
   maximizing fit inside a concave window with high probability.
   At a feasible limit test a positive limiting ratio forces eventual
   feasibility along every converging sequence of tests. The [fit proof](../../lean/Asymptotics/Families/TukeyFractionalFit.lean)
   applies the [random-domain theorem](../../lean/Asymptotics/Convex/RandomDomain.lean)
   to recover the maximum and its height. This derives localization at
   the two rates without a prior tightness assumption on the rescaled fit.
3. [Interleave the likelihood tests](../../lean/Asymptotics/Families/TukeyFractionalProbes.lean)
   with support indicators at rational inward distances. Each such
   indicator records whether the scaled minimum exceeds the threshold.
   [Rational bracketing](../../lean/Asymptotics/Families/TukeyFractionalExtremes.lean)
   recovers both extreme observations. The [finite-test theorem](../../lean/Asymptotics/Basic/FiniteTests.lean)
   gives the joint law from these sequential implications.

## Tukey contact competition

**Location free, scale and shape held.** For $\sigma>0$ and fixed
$\lambda>1$, the [physical theorem](../../lean/Asymptotics/Families/TukeyContactPhysical.lean)
gives a measurable global maximizer. For $\lambda\ne2$ every such choice satisfies
$$
  n(\hat\mu-\mu_0)/\sigma \Rightarrow \mathrm{Laplace}(0,1).
$$
At two the entire feasible interval maximizes the likelihood. The
[uniform alias theorem](#global-clearance-limit) covers the different
problem where both scale and shape are free.

**Why the sign is enough.** Standardize the data to $x_i$, write $b=1/\lambda$,
$m=\min_i x_i$, $M=\max_i x_i$ and set $A=n(m+b)$, $B=n(b-M)$.
The feasible locations in scaled units run from $-B$ to $A$. The
[gaps converge jointly](../../lean/Asymptotics/Families/TukeyHeldJumpEndpoints.lean)
to independent mean-one exponentials. For $1<\lambda<2$, strict convexity
of the log density forces every maximum to an endpoint.
[The measurable comparison](../../lean/Asymptotics/Families/TukeyContactFit.lean)
chooses $A$ precisely when its log likelihood is higher. For $n\ge3$
[ties have probability zero](../../lean/Asymptotics/Families/TukeyContactTies.lean).
Fix two indices attaining the extrema and vary a third coordinate.
Strict convexity makes the difference strictly decreasing along that
section, so Fubini gives a null set.

[Reflect the data](../../lean/Asymptotics/Families/TukeyContactReflection.lean)
by $R(x)_i=m+M-x_i$. This preserves volume, fixes both gaps and swaps
the two likelihoods. On each piece with a given pair of extreme indices
the map is a linear involution. Put $d=m+M$ and let $g$ be the
one-observation location score. For the product density $\rho$, evenness
and a [supporting line](../../lean/Asymptotics/Families/TukeyContactDensity.lean)
give
$$
  \log\rho(Rx)-\log\rho(x)
  \ge d\sum_i g(x_i)=(A-B)\,\overline g_n=o_P(1).
$$
The [score is centered and integrable](../../lean/Asymptotics/Families/TukeyContactScore.lean)
throughout this interval. Its second moment is finite exactly above $3/2$.

To see why a one-sided bound suffices, discard the event
$|(A-B)\overline g_n|\ge\varepsilon$. On the rest, reflection costs at
most a factor $e^{-\varepsilon}$ in probability. Apply the same inequality
to each of the two winning events. The [split theorem](../../lean/Asymptotics/Families/TukeyContactSplit.lean)
applies to every reflection-invariant event. In particular
[`Contact.fair`](../../lean/Asymptotics/Families/TukeyContactLaw.lean)
gives, at fixed shape,
$$
 \sup_{E\ \mathrm{Borel}}
 \left|P\{(A,B)\in E,\ \hat\mu>\mu_0\}
       -\tfrac12P\{(A,B)\in E\}\right|\longrightarrow0 .
$$
Taking each gap above $t\ge0$ gives the two limiting tails $e^{-t}/2$.
For $\lambda>2$ the [bounded variation argument](../../lean/Asymptotics/Families/TukeyJumpVariation.lean)
already gives the same estimator law. The [written proof](../evaluations/2026-12-13-tukey-contact.md)
also gives the magnitude of the log likelihood difference, with a
Poisson limit below $3/2$ and a change in Gaussian normalization at $3/2$.
That stronger joint statement remains outside the Lean estimator theorem.

## Tukey uniform aliases

With both scale and shape free the uniform fit can win **exactly**.
A second distinction only appears on a finer scale. The support moves
inward by order $1/n$ in either branch. When the uniform fit loses, a
binding observation sits a further distance of order $n^{-3/2}$ inside
the fitted support. See the [written global theorem](../evaluations/2026-12-13-tukey-branch.md)
for the two fits and conversion to physical units.

### What the sample supplies

The [avoidance theorem](../../lean/Asymptotics/Threshold/Avoidance.lean)
applies to any fixed, square-integrable, finite-dimensional score with
a distributional limit for its normalized sum. If $nP(B_n)\to c$ then
the limiting score law on the event that all observations avoid $B_n$
has weight $e^{-c}$ and the same conditional distribution. Indeed the
mixed characteristic function error is controlled by
$\sqrt{nP(B_n)}(\int_{B_n}\|S\|^2\,dP)^{1/2}$ and a term tending to
zero from centering. This works even when the score diverges at the
endpoints. Applying the argument to each upper quadrant of a pair of
statistics gives independence of the limiting pair and the score.
[Uniform gaps](../../lean/Asymptotics/Threshold/UniformScore.lean)
use the union of the two deleted end intervals.

At either generating shape $\lambda_0=1,2$ put $b_0=\sigma_0/\lambda_0$,
$Y_i=1+(X_i-\mu_0)/b_0$ and $U_i=Y_i/2$. Define
$$
 S(u)=1+\tfrac12\log(u(1-u)),\quad I=\int_0^1 S(u)^2\,du,\qquad
 Z_n=n^{-1/2}\sum_i S(U_i).
$$
[Alias.joint](../../lean/Asymptotics/Families/TukeyAliasScore.lean)
applied to the transformed sample gives
$$
 (n\min_i Y_i,n\min_i(2-Y_i),Z_n)\Rightarrow(E_L,E_R,Z).
$$
The three variables are independent. The exponentials have rate $1/2$
and $Z$ is centered Gaussian with variance $I$. Lean proves $I>0$ and
uses the integral. The evaluation $1-\pi^2/12$ is in the written proof.
[Alias.projected_limit](../../lean/Asymptotics/Families/TukeyAliasTransfer.lean)
adds the optimizer, twice the gain and the exact boundary indicator
of the quadratic problem. Their limits are $V=Z_+/I$, $Z_+^2/I$ and
$1_{\{Z\le0\}}$. All these results concern observable statistics.

### Global localization at uniform truth

[Alias.principal_law](../../lean/Asymptotics/Families/TukeyAliasGlobal.lean)
identifies the sampling law at either generating shape with the law
at $p=(\mu_0,b_0,1)$. This keeps the data unchanged. A held coefficient
must be compatible with $p$. In particular a scale held at the original
shape-two value would exclude $p$.

For every fixed $\varepsilon>0$, [Alias.localization](../../lean/Asymptotics/Families/TukeyAliasGlobal.lean)
gives a $\delta>0$ such that, with probability tending to one, **every**
candidate $q=(\mu,\sigma,\lambda)$ on the slice satisfying
$L_n(q)\ge L_n(p)-n\delta$ has positive likelihood and
$$
 0<\lambda\le1,\qquad
 \max\left\{1-\lambda,\frac{|\mu-\mu_0|}{b_0},
        \left|\frac{\sigma}{\lambda b_0}-1\right|\right\}<\varepsilon .
$$
The comparison is simultaneous, so it also applies to data-dependent
candidates and tied maximizers. The tolerance depends on the neighborhood
and the fixed truth. This gives consistency in probability without a rate.

[Alias.global_fit and Alias.all_global](../../lean/Asymptotics/Families/TukeyAliasGlobal.lean)
give a measurable fit and attainment with probability tending to one.
When scale is free, every maximizer at shape one touches both sample
extremes if location is free, or at least one extreme if location is held.
Otherwise one could shorten the interval while still enclosing the sample.
Every observation lies strictly inside the support when the fitted shape
falls below one on this event. These facts identify the zero clearances
on the uniform branch before any calculation of its selection probability.

### Fixed-support expansion at uniform truth

Hold the true support $[\mu_0-b_0,\mu_0+b_0]$ fixed. Moving to shape
$s=1-\tau$ then requires scale $b_0s$. Put $v=\sqrt n\,\tau$.
[Alias.physical_expansion](../../lean/Asymptotics/Families/TukeyAliasPhysical.lean)
proves that for each $\varepsilon>0$ there is a deterministic
$\delta\in(0,1/2]$ such that almost surely, for all sufficiently large
$n$ and **every** $0\le\tau\le\delta$,
$$
 L_n(\mu_0,b_0s,s)-L_n(\mu_0,b_0,1)
 =v Z_n-\tfrac12 I v^2+R_n(s),\qquad |R_n(s)|\le\varepsilon v^2 .
$$
The reference log likelihood is $-n\log(2b_0)$. The bound works for
data-dependent shapes before their rate is known. Even for $v$ arbitrarily
close to zero the error cannot mask a strictly negative linear term.
[Alias.expansion_probability](../../lean/Asymptotics/Families/TukeyAliasExpansion.lean)
gives vanishing probability of any violation in unit coordinates. A
[general lemma](../../lean/Asymptotics/Local/UniformEvent.lean) reduces
the event for a continuous random function to a countable dense set.

Here is how the proof handles observations near the endpoints. Let $g_s(u)$
be the log density ratio at $Y=2u$ and $t$ the trial quantile rank.
The equation $2u=1+t^s-(1-t)^s$ yields $st\le u\le t^s$ and the
reflected inequalities. With $W(u)=1-\log u-\log(1-u)$,
[Alias.gain_bounds](../../lean/Asymptotics/Families/TukeyAliasEnvelope.lean)
and [Alias.gain_exact](../../lean/Asymptotics/Families/TukeyAliasCoefficient.lean)
give, throughout $1/2\le s\le1$ and $0<u<1$,
$$
 |g_s(u)|\le 2\tau W(u),\qquad
 g_s(u)=\tau S(u)+\tau^2 C_s(u),\qquad |C_s(u)|\le 8W(u)^2 .
$$
The second divided difference $C_s(u)$ extends continuously to $s=1$.
To identify its mean, use the normalized density ratio. For $s<1$,
$$
 \frac{e^{g_s(u)}-1-\tau S(u)}{\tau^2}
 \longrightarrow C_1(u)+S(u)^2/2 .
$$
The left side has mean zero and absolute value at most $16W(u)^2$.
Dominated convergence gives [Alias.coeff_mean](../../lean/Asymptotics/Families/TukeyAliasMean.lean),
$E C_1=-I/2$. A uniform strong law for $C_s$ on the whole strip and
continuity of its mean at one give the displayed remainder bound.
This proves the relative error needed from [(5)](../evaluations/2026-12-13-tukey-branch.md)
without a separate estimate of the cubic term.

### What transfers to a fit

Write $v=\sqrt n(1-\hat\lambda)$ and $d=2(L_{\max}-L_H)$, where $L_H$
is the best uniform log likelihood. With scale and shape free,
[Alias.global_profile](../../lean/Asymptotics/Families/TukeyAliasProfileLaw.lean)
gives a measurable rule returning a global maximum with probability
tending to one. Every such rule satisfies
$$
 (n\min_i Y_i,n\min_i(2-Y_i),Z_n,v,d,1_{\{\hat\lambda=1\}})
 \Rightarrow (E_L,E_R,Z,Z_+/I,Z_+^2/I,1_{\{Z\le0\}}).
$$
This covers both generating shapes and both free and held location.
The limit of twice the gain over the best uniform interval has equal
weights on zero and $\chi^2_1$. Lean gives the Gaussian representation.
[Alias.all_decide](../../lean/Asymptotics/Families/TukeyAliasDecision.lean)
shows that with probability tending to one there is a global fit and
**every** maximizer selects shape one exactly when $Z_n\le0$.
In particular, the exact selection probability tends to $1/2$.
Weak convergence of the shape alone would leave that mass undetermined.

[Alias.comparisons](../../lean/Asymptotics/Families/TukeyAliasComparisons.lean)
proves the following bounds simultaneously at every maximizer with
probability tending to one for a deterministic error $e_n\to0$,
$$
 v\ge0,\qquad \max(0,(Z_n)_+^2/I-e_n)\le d
 \le 2(Z_n+e_n)v-(I-e_n)v^2 .
$$
The upper error vanishes at $v=0$. This forces exact equality when
$Z_n$ is negative away from zero. An additive error alone would allow
arbitrarily small positive departures.
[Alias.all_optimal](../../lean/Asymptotics/Families/TukeyAliasOptimum.lean)
shows that the shape and gain errors relative to the quadratic optimizer
and height vanish in probability uniformly over the maximizing set.
[Alias.twiceGain_measurable](../../lean/Asymptotics/Families/TukeyAliasStatistic.lean)
uses the sample half-range for the free uniform radius and the largest
absolute deviation from the known center for the held radius.

### Global clearance limit

For an endpoint group $J$ let $k=|J|$. Free location gives two groups
of size one. Held location gives one group of size two, with the smaller
gap binding. Let $t$ be the clearance there in true halfwidth units and
$b$ the fitted to true halfwidth ratio. On the inward branch require
$y=t/b\in(0,2)$ and the log density derivative at $y$ divided by $n$
to approach $k/2$. [Alias.invert](../../lean/Asymptotics/Families/TukeyAliasClearance.lean)
obtains the clearance rate from this condition. At quantile $c/n^{3/2}$
the scaled position tends to $2c$ and the scaled derivative tends to
$V/(4c)$ along sequences with $v\to V>0$. Monotonicity traps the scaled
position at $V/k$.

[Alias.global_limit](../../lean/Asymptotics/Families/TukeyAliasFitBounds.lean)
verifies these conditions for both global fits. For either uniform
representation there exists a measurable rule that returns a global
maximum with probability tending to one. For every such rule the
[transfer theorem](../../lean/Asymptotics/Families/TukeyAliasTransfer.lean)
adds the following fitted coordinates jointly to the
three sample coordinates
$$
 \left(v,d,1_{\{\hat\lambda=1\}},(n h_J,n^{3/2}t_J)_J\right)
 \Rightarrow
 \left(V,Z_+^2/I,1_{\{Z\le0\}},(-\min_{j\in J} E_j,V/k_J)_J\right),
$$
where $h_J$ is outward displacement in true halfwidth units. The held
report repeats the same group in both slots.
[Alias.displacements](../../lean/Asymptotics/Families/TukeyAliasCoordinates.lean)
checks the identity between clearance minus the binding sample gap and
outward displacement for every nonempty sample. The spatial unit is
$b_0=\sigma_0/\lambda_0$, including at generating shape two.

The two free endpoint displacements have independent limits. Their
finer clearances both converge after scaling to the **same** random
variable $V$. With location held, only the nearer extreme binds and the
common radius changes both endpoints. The binding clearance limit is
$V/2$. On the uniform branch the clearances are exactly zero.

### Why only one observation per group matters

Let $D_i$ be $U_i$ on the left or $1-U_i$ on the right. For a held
center use $D_i=1-|2U_i-1|$ for the single group.
[Alias.distance_law and Alias.sparse](../../lean/Asymptotics/Families/TukeyAliasSpacings.lean)
show that each group gives an iid uniform sample. For $j$ attaining the
minimum the [unit spacing bound](../../lean/Asymptotics/Endpoint/UnitSpacing.lean)
gives
$$
 \frac{1}{n\sqrt n}\sum_{i\ne j}\frac{1}{D_i-D_j}\to_P0 .
$$
Folding before removing the minimum accounts for competition between
sides even when the two extremes almost tie. The proof needs only this
order, weaker than the written $O_P(n\log n)$ estimate.

Take a small outward step at one endpoint or, with location held, at both.
The fitted radius changes by $k/2$ times the step. Write $x_i$ for the
fitted distance to that side in fitted halfwidth units, using the nearer
side when folded, and $g$ for log density in these coordinates.
[Alias.path_deriv](../../lean/Asymptotics/Families/TukeyAliasMotion.lean)
and [Alias.axis_equation](../../lean/Asymptotics/Families/TukeyAliasStationary.lean)
give the exact first-order equation at an inward maximum,
$$
 \sum_i (1-k x_i/2)g'(x_i)=nk/2 .
$$
For $k=1$ the weight cancels the opposite singularity as $x_i$ approaches
two. For $k=2$ folding keeps $x_i\le1$. In either case
[Alias.force_other](../../lean/Asymptotics/Families/TukeyAliasForce.lean)
bounds each nonbinding term in absolute value by
$8(1-\hat\lambda)/(D_i-D_j)$ on the localization event. Since
$\sqrt n(1-\hat\lambda)$ is tight, their sum is $o_P(n)$.
At the binding observation replacing the weight by one costs at most
$4(1-\hat\lambda)$ with high probability. Thus
[Alias.binding](../../lean/Asymptotics/Families/TukeyAliasBinding.lean)
supplies the derivative condition on the inward branch and exact
contact on the uniform branch.

### Controlling the spatial likelihood

[Alias.spatial_sum and edge_mean](../../lean/Asymptotics/Families/TukeyAliasSpatial.lean)
give finite-sample bounds and the strong law for their common moment.
Let $g$ be the log density at fixed $\lambda\in(0,1)$ on $(0,2)$,
$a(x)=\min(x,2-x)$ and $M_p=\sum_i a(Y_i)^{-p}$ for $0<p<1$.
Then $M_p/n$ converges almost surely to a finite constant. Moving
each point within the open support by at most $D$ gives
$$
 \sum_i [g(Y'_i)-g(Y_i)]
 \le \frac{2(1-\lambda)}{\lambda p}D^p M_p .
$$
The reverse bound uses $D(1+D/\delta)$ in place of $D$ if all moved
points have margin at least $\delta>0$. It follows by reflection and
integration of $xg'(x)\le2(1-\lambda)/\lambda$.

### Paying for motion with the change in width

Work in true halfwidth units with the true center at zero. Let $(c,h)$
be the center and radius of the shortest admissible interval and $(m,r)$
those of a candidate. [Alias.Hull](../../lean/Asymptotics/Families/TukeyAliasHull.lean)
gives $h+|m-c|\le r$ for **every** enclosing candidate. For free location
the smallest interval joins the sample extremes. For held location the
intervals are concentric. Comparing with the truth gives $h+|c|\le1$.

Truncate the scaled sample gaps, $M_{3/4}/n$ and the quadratic peak at
a common $K\ge1$. Write $t=r-h$. Then $1-h\le K/n$ and the standardized
displacement is bounded by $4(t+K/n)$. The [likelihood identity](../../lean/Asymptotics/Families/TukeyAliasContrast.lean)
subtracts $n\log(r/h)$ from the gain on the moved sample. For
$1/2\le h\le r\le2$ this cost lies between $nt/2$ and $2nt$.
[Alias.spatial_cost](../../lean/Asymptotics/Families/TukeyAliasCost.lean)
bounds the spatial error in the required direction by $a(v+v^2+nt)$
for any fixed small $a>0$ once the neighborhood is sufficiently small.
Indeed with $y=t+K/n$, the factor $y^{3/4}=y^{1/4}\sqrt y$ supplies the
small constant, and $v\sqrt{ny}\le K(v+v^2+nt)$. The width cost absorbs
the $ant$ term.

For the [lower comparison](../../lean/Asymptotics/Families/TukeyAliasBounds.lean),
use $v=(Z_n)_+/I$ and enlarge the best uniform radius by $a/n$.
The width cost is at most $2a$ and the standardized margin is at least
$a/(2n)$. Thus the reverse spatial bound still has effective displacement
at most a constant times $y$ for fixed $a,K$. The comparison error can
be taken as $2a(2K^2+K+4)$. First choose $K$ by tightness, then $a$
by the desired accuracy, then the neighborhood and sample size.
[Alias.prepare](../../lean/Asymptotics/Families/TukeyAliasSample.lean)
controls the shared moment and expansion. [ProfileData.compare](../../lean/Asymptotics/Families/TukeyAliasWinner.lean)
uses global optimality to compare with both trial intervals.
The trial clearance serves only to bound the likelihood. The score
equation determines the finer $n^{-3/2}$ scale at the maximizer.
The stronger almost sure attainment and uniqueness conclusions of the
written proof remain separate from the estimator law.

### Lean targets for the clearance law

The following [cloud build](../../lean/README.md#cloud-setup) checks the
remaining steps and the global theorem for both fitting masks.

```sh
python3 dev/tools/cloud-lean-check.py \
  Asymptotics.Families.TukeyAliasBinding \
  Asymptotics.Families.TukeyAliasCoordinates \
  Asymptotics.Families.TukeyAliasFitBounds \
  Asymptotics.Families.TukeyAliasForce \
  Asymptotics.Families.TukeyAliasMotion \
  Asymptotics.Families.TukeyAliasSpacings \
  Asymptotics.Families.TukeyAliasStationary
```

### Lean targets for the profile law

The following [cloud build](../../lean/README.md#cloud-setup) checks
the profile comparisons and the exact decision and likelihood limits.

```sh
python3 dev/tools/cloud-lean-check.py \
  Asymptotics.Families.TukeyAliasBounds \
  Asymptotics.Families.TukeyAliasComparisons \
  Asymptotics.Families.TukeyAliasContrast \
  Asymptotics.Families.TukeyAliasCost \
  Asymptotics.Families.TukeyAliasDecision \
  Asymptotics.Families.TukeyAliasHull \
  Asymptotics.Families.TukeyAliasOptimum \
  Asymptotics.Families.TukeyAliasProfileLaw \
  Asymptotics.Families.TukeyAliasSample \
  Asymptotics.Families.TukeyAliasStatistic \
  Asymptotics.Families.TukeyAliasWinner
```

### Lean targets for global localization

The following [cloud build](../../lean/README.md#cloud-setup) from the
repository root checks the general argument and the Tukey proofs that
use the extended domain.

```sh
python3 dev/tools/cloud-lean-check.py \
  Asymptotics.Confine.LocalDensity \
  Asymptotics.Families.TukeyAliasGlobal \
  Asymptotics.Families.TukeyAliasCoefficient \
  Asymptotics.Families.TukeyAliasEnvelope \
  Asymptotics.Families.TukeyAliasExpansion \
  Asymptotics.Families.TukeyAliasMean \
  Asymptotics.Families.TukeyAliasPhysical \
  Asymptotics.Local.UniformEvent \
  Asymptotics.Families.TukeyBoundedCap \
  Asymptotics.Families.TukeyCriticalLaw \
  Asymptotics.Families.TukeyExactLimit \
  Asymptotics.Families.TukeyFractionalLaw \
  Asymptotics.Families.TukeyJointUnique \
  Asymptotics.Families.TukeyLocalization \
  Asymptotics.Families.TukeyNearLimit \
  Asymptotics.Families.TukeySeamSeparation \
  Asymptotics.Families.TukeyWideAffinity \
  Asymptotics.Families.TukeyWideAttain \
  Asymptotics.Families.TukeyWideGlobal \
  Asymptotics.Families.TukeyWideMoments \
  Asymptotics.Families.TukeyWideRadial \
  Asymptotics.Families.TukeyWideRule \
  Asymptotics.Families.TukeyWideWald \
  Asymptotics.Families.TukeyWindowFits
```
