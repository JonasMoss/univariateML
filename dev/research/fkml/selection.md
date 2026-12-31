# Exact FKML maximizers and contact selection

[Issue #165](https://github.com/JonasMoss/univariateML/issues/165).
Fix an iid FKML law with positive multiplicative scale, shapes in
$[-1,1]^2$ and the [inclusive endpoint convention](theory.md). Each of
the four coefficients is free or held at its true value. All statements
concern global maxima. The [numerical fitter](https://github.com/JonasMoss/univariateML/issues/114)
needs separate certificates for individual samples.

## Uniqueness for every mask

There are three different conclusions.

1. The **limiting criterion** has one optimum in the identified
   coordinates. Below contact the [joint law](asymptotics.md#extension-to-arbitrary-fkml-holds)
   uses strict concavity on the independent endpoint rows and the
   regular subspace. At [one contact](contact.md#limiting-constraints)
   the linear term fixes the remaining endpoint. These arguments give
   localization of near-optima. Two different finite-sample maximizers
   could still converge to the same point at every reported scale.
2. For **exact choices**, `FKMLUnique.choices_agree` gives almost sure
   eventual equality, hence agreement under any common rescaling,
   even for pathwise choices without measurability. This uses the next
   result. Approximate optimizers have no such guarantee.
3. For the **sample maximum**, `eventual_unique_iff` gives, almost surely
   for all sufficiently large $n$,
   $$
   \#\mathop{\rm argmax}\ell_n=1
   \quad\Longleftrightarrow\quad
   (a,b)\ne(1,1)\ \text{or location held or scale free}.
   $$
   In the positive cases `unique_highProbability` also bounds the
   outer probability of failure by a quantity tending to zero.
   The finite intersection covers all 15 nonempty free subsets together.

The Lean proof is in [FKMLUniqueSample](../../lean/Asymptotics/Families/FKMLUniqueSample.lean).
`winner_iff` matches the extended log total to the positive product
criterion. With $d$ free coefficients, `prefix_winners` pulls
[`ae_fkml`](../../lean/Asymptotics/Families/FKMLUnique.lean) back through
the absolutely continuous product laws of all prefixes with $n>2d$.
Observations are almost surely distinct. Distinct winners must be two
uniforms with location free and scale held. [`Strong.held_mle`](../../lean/Asymptotics/Families/FKMLStrong.lean)
gives existence for $n\ge3$ and consistency. At nonuniform truth one
consistent winner eventually excludes the pair of uniforms. For the
outer probability statement [`Strong.selection`](../../lean/Asymptotics/Families/FKMLStrongSelection.lean)
gives a measurable witness. There is no deterministic cutoff here for
eliminating the uniform exception at nonuniform truth.

At uniform truth and held scale, `uniform_winners` identifies exactly
the feasible uniforms for every $n\ge2$ almost surely. When location is
free the interval $[X_{(n)}-\sigma,X_{(1)}+\sigma]$ contains a neighborhood
of the true center (`uniform_interval`). It shrinks even though the
maximum remains nonunique.

### Comparison below contact

The following holds for each of the 15 subsets, including a free shape
at $-1$. R, C and F denote $[-1,1/2)$, $1/2$ and $(1/2,1)$. In every
row the **same** `eventual_unique` and `unique_highProbability` apply
directly to the physical sample. No limit theorem or Hessian hypothesis
is needed for that step.

| Shapes in either order | Lean source for the estimator comparison |
| --- | --- |
| RR | [`regular_mle` and its cone](asymptotics.md#regular-joint-mle-law-verified-in-lean) |
| RC, CC, CF | [Physical laws and the mask applications](physical_limits.md) |
| RF | [Mixed laws](mixed/README.md) and [joint reports](../../lean/Asymptotics/Families/FKMLMultiReport.lean) |
| FF | [Fractional holds](fractional_lean.md#combined-physical-and-shape-holds) |

The [written curvature argument](asymptotics.md#preliminary-localization-and-concavity)
proves high-probability uniqueness locally after confinement. The prefix
proof above independently covers arbitrary holds and also gives the
almost sure statement. The [below-contact lower-face argument](asymptotics.md#selection-at-the-lower-bounds)
uses an additional derivative comparison. Lean verifies both the
regular and mixed cases by comparing feasible inward steps.

### Regular lower faces

Assume $-1\le a,b<1/2$, any physical holds at truth and an a.e.
measurable choice that is a global maximum almost surely eventually.
Write $Z_n$ for the normalized four-coordinate score and $x(Z)$ for
its information projection onto the [held cone](../../lean/Asymptotics/Families/FKMLRegularLowerCone.lean).
For each free shape $j$ whose true value is $-1$,
[Lower.selection](../../lean/Asymptotics/Families/FKMLRegularLowerSelection.lean)
proves, with probability tending to one,
$$
  \hat\theta_j=-1\quad\Longleftrightarrow\quad x_j(Z_n)=0.
$$
The limiting probability is $P\{x_j(Z)=0\}$ for the centered normal
score with covariance equal to Fisher information. With only one
eligible shape, `single` gives $1/2$. With two, `joint` gives the
probability of both equalities on the same Gaussian vector. The two
marginals and this intersection determine all four pattern weights.

For the [Gaussian projection](../../lean/Asymptotics/Face/ActiveScore.lean)
let $r_j=\langle Z-Ix,e_j\rangle$. Then $r_j\le0$ and
$x_j r_j=0$. At a fixed active set subtract the information projection
of $e_j$ on its nuisance space. The remaining vector is nonzero, so
its Gaussian score vanishes with probability zero. Thus $x_j+r_j$
decides selection by its sign without an atom at zero.

At a binding sample fit, the projected coordinate is small by
[regular_mle](../../lean/Asymptotics/Families/FKMLRegularMLE.lean).
At a slack fit, even one arbitrarily close to the bound, the score
on a short two-sided line is [exactly zero](../../lean/Asymptotics/Families/FKMLRegularLowerStationary.lean).
The [inverse estimate](../../lean/Asymptotics/Families/FKMLRegularWeightedInverse.lean)
and [integrable tail envelope](../../lean/Asymptotics/Families/FKMLRegularWeightedTail.lean)
allow a second expansion [centered at the fitted probabilities](../../lean/Asymptotics/Families/FKMLRegularWeightedSample.lean).
An inward step $\delta/\sqrt n$ loses at most $C\delta^2$.
Choose $\delta$ small before comparing the two likelihood values in
the expansion at truth. This [bounds the residual from below](../../lean/Asymptotics/Families/FKMLRegularLowerSlope.lean)
at a slack maximum. The [probability transfer](../../lean/Asymptotics/Face/ActiveSelection.lean)
combines these two implications and controls simultaneous selection
by the null frontier of the intersection.

### A lower bound opposite a fast endpoint

Orient the fast shape $t$ to the left, with $1/2\le t<1$ and the free
opposite shape $r=-1$. Fix any subset of location, scale and $t$ at
truth. For an a.e. measurable, almost surely eventually maximizing
choice, [Lower.selection](../../lean/Asymptotics/Families/FKMLMixedLowerSelection.lean)
proves
$$
  P\big\{(\hat r=-1)\ \Longleftrightarrow\ (Y_2=0)\big\}\to1,
  \qquad P\{\hat r=-1\}\to\tfrac12 .
$$
Here $Y$ maximizes $\langle Z_n,v\rangle-\langle Iv,v\rangle/2$.
The [score](../../lean/Asymptotics/Families/FKMLMixedScore.lean) for
$Z_n$ is $(s_\sigma+s_\mu/t,s_t-s_\mu/t^2,s_r)$ in standardized
coordinates, and $I$ is its covariance. Number components from zero.
The [cone](../../lean/Asymptotics/Families/FKMLMixedLowerTest.lean)
requires $v_2\ge0$ and adds $tv_0=v_1$, $v_0=0$, $v_1=0$ for held
location, scale and fast shape respectively. There is only one
inequality, so the efficient Gaussian score has equally likely signs.

For a slack fit, [varying only the slow shape](../../lean/Asymptotics/Families/FKMLMixedLowerStationary.lean)
leaves the fast endpoint fixed and the other tail unbounded. Its
score vanishes. The singular log term [cancels](../../lean/Asymptotics/Families/FKMLMixedLowerEdge.lean)
in the difference near the fast endpoint. On the
[rest of the sample](../../lean/Asymptotics/Families/FKMLMixedLowerWindow.lean)
use the weighted regular expansion centered at the fitted probabilities.
Together these [bound the loss](../../lean/Asymptotics/Families/FKMLMixedLowerLoss.lean)
at an inward step $\delta/\sqrt n$ by $B\delta^2$.

The [two comparisons](../../lean/Asymptotics/Families/FKMLMixedLowerPath.lean)
use the same feasible trial near $Y$. Its endpoint shift $b$ comes
from a [location-only reference](../../lean/Asymptotics/Families/FKMLMixedLowerReference.lean)
when the endpoint can move, and is zero otherwise. The penalty for
the fitted shift $m$ dominates arbitrarily large multiples of
$n(m-b)^2$. This absorbs the error from the
[curved holds](../../lean/Asymptotics/Families/FKMLCriticalHeldCost.lean).
At a binding fit $Y_2$ must be small. At a slack fit the step bound
forces $(Z_n-IY)_2\ge-\varepsilon$ by choosing $\delta$ small before
the comparison errors. The [reference bounds](../../lean/Asymptotics/Families/FKMLMixedLowerProbability.lean)
hold with arbitrarily high probability by separation at rate
$\sqrt{n\log n}$ for $t=1/2$, and by the empirical pole equation and
tightness of the scaled minimum and pole score for $t>1/2$. Only the
reference needs relative clearance. The same Gaussian sign argument
as in the regular case now gives the exact decision in either orientation.

### One free shape

Hold both physical coordinates and one shape $t\in[-1,1]$ at truth.
The other shape $r$ is free in the fitted square, with $r_0<1/2$.
Orient the sample so that this free shape is on the right. For a free
left shape reflect the uniforms first. Write $J=E[S_r^2]$,
$Z_n=n^{-1/2}\sum S_r(U_i)$ and $C(v)=Jv^2/2-Z_nv$. Then $J>0$.
At $r_0=-1$, almost surely for all sufficiently large $n$,
$$
  \hat r_n=-1 \quad\Longleftrightarrow\quad Z_n\le0.
$$
In particular the probability of exact equality tends to $1/2$. This
includes the fixed critical value $t=1/2$, both ends of the held range
and the case $t=r_0=-1$. The result is pointwise in $t$.

The essential estimate is [`slow_expansion_square`](../../lean/Asymptotics/Families/FKMLSlowExpansion.lean).
Varying just one shape keeps the opposite quantile term fixed, so its
cost does not enter the inverse perturbation. The remaining estimates
there use $|t-1|\le2$ and $t\le1$. For the optimized gain $G$,
$X=\sqrt n(\hat r_n-r_0)$ and any fixed $R,\varepsilon>0$,
[`comparison`](../../lean/Asymptotics/Families/FKMLShapeComparison.lean)
gives almost surely eventually
$$
  G+C(X)\le\varepsilon X^2,\qquad
  -(G+C(v))\le\varepsilon v^2
$$
for every $|v|\le R$ in the tangent cone. The first bound uses consistency.
The second compares the global fit with feasible trials at their actual
likelihoods. Both hold for any almost surely eventually maximizing choice.
At the lower bound, taking $\varepsilon=J/4$ and $v=0$ excludes positive
$X$ for $Z_n\le0$. For $Z_n>0$, $v=\min(1,Z_n/J)$ defeats $X=0$.
[`lower_iff` and `lower_probability`](../../lean/Asymptotics/Families/FKMLShapeDecision.lean)
give this argument and the centered normal limit for the score. The
probability result assumes an a.e. measurable choice at each sample size.

## A single contact

Orient the contact to the left. Write $a_0=1$, $b_0=r<1$,
$\delta=1-\hat a$, $c=1/\hat a-1$ near truth, and
$D=(X_{(1)}-\hat L)/\sigma_0$, where $\hat L=\hat\mu-\hat\sigma/\hat a$.
On the right use $(\hat R-X_{(n)})/\sigma_0$ and swap the shapes.
Use the [physical sampling and measurability hypotheses](physical_limits.md)
including almost sure eventual maximization. A held shape equals its
true value once the fit is admissible. Consistency excludes every
other shape face separated from truth.

### What Lean verifies

* With **location and scale held**, even a free contact shape is exactly
  one. See [`shape_only_exact`](../../lean/Asymptotics/Families/FKMLContactShape.lean)
  and [`reduce_both_shapes`](../../lean/Asymptotics/Families/FKMLContactShapePair.lean).
  The endpoint is fixed, so $nD$ has the true sample-gap limit
  $\operatorname{Exp}(1/2)$ in rate notation. If $r=-1$ and the
  opposite shape is free, the [lower-face proof](../../lean/Asymptotics/Families/FKMLContactLowerSelection.lean)
  gives, almost surely eventually,
  $$
    \hat b=-1\quad\Longleftrightarrow\quad
    n^{-1/2}\sum_i S_b(U_i)\le0.
  $$
  `Regular.lower_iff` uses the quadratic error relative to the squared
  step. A nonpositive score rules out every positive step near truth.
  A positive score wins at a sufficiently short trial, however small
  the score. `left_lower_iff` and `right_lower_iff` transfer this
  decision. `left_lower_probability` and `right_lower_probability`
  give the limit $1/2$ by the centered score CLT.
* With **location or scale free and the contact shape held**,
  $D=0$ with probability tending to one. See [location pinning](../../lean/Asymptotics/Families/FKMLContactLocation.lean)
  when location is free, [scale pinning](../../lean/Asymptotics/Families/FKMLContactScale.lean)
  and [scale with opposite shape](../../lean/Asymptotics/Families/FKMLContactScaleOppositePin.lean).
  When **exactly one** of location and scale is free and $r=-1$ is
  estimated, the same score equivalence as above holds with probability
  tending to one. The limiting probability of exact binding is $1/2$.
  See [`left_shift_selection` and `right_shift_selection`](../../lean/Asymptotics/Families/FKMLContactShiftSelection.lean).
* For $-1\le r<1/2$ with a moving endpoint, the
  [regular projection](#the-regular-opposite-endpoint) decides both
  free boundaries. Lean gives the individual and joint limiting
  probabilities in terms of the Gaussian solution in both orientations.
* For $1/2\le r<1$ with the contact shape free, suppose both physical
  coefficients are free, or one is free and the opposite shape is free.
  Then [the inward score decides exact contact](#the-gaussian-decision-at-a-fast-opposite-endpoint)
  with high probability. The probability of exact equality to one tends
  to $1/2$ in all eight physical cases.
* For $1/2\le r<1$ held with the contact shape and just one physical
  coefficient free, the [signed endpoint root](#the-two-linked-decisions)
  decides exact equality in both orientations. The critical probability is
  $1/2$. At a fractional endpoint Lean identifies the two Poisson root
  probabilities. Their [closed forms](#evaluating-the-signs) use a
  separate characteristic function argument.
* With **location or scale free and the contact shape free**, the
  [stationary score proof](../../lean/Asymptotics/Families/FKMLContactSharpClearance.lean)
  gives `pin_iff` and `sharp_clearance`. In both physical orientations
  [`left_clearance` and `right_clearance`](../../lean/Asymptotics/Families/FKMLContactClearanceLaw.lean)
  give
  $$
  \Pr\{D\ge0,\ (D=0\Longleftrightarrow\delta=0)\}\to1,
  \qquad nD/\delta=O_P(1)
  $$
  with the quotient defined as zero on the face. `ClearanceLaw.scaled`
  gives $n b_n D=O_P(1)$ whenever $b_n\delta=O_P(1)$. The sharper
  [leading constant](#leading-clearance-on-a-slack-branch) gives
  $b_n(nD-\delta)\to_P0$ under the same hypothesis.

For the moving endpoint with contact shape held, let $x\ge0$ be
the step from $-1$, $J$ the scalar information and $Z$ the normalized
score. Profile location or scale at the sample minimum $m$. On $nm\le R$
the [shifted likelihood comparison](../../lean/Asymptotics/Families/FKMLContactLowerWindow.lean)
at a sufficiently small fitted step gives
$$
  0\le \ell(x)-\ell(0)
  \le \sqrt n Z x-\tfrac12 J n x^2+
         \tfrac12 J(x+n x^2)+C_R x .
$$
The [endpoint bound](../../lean/Asymptotics/Families/FKMLContactLowerTail.lean)
is crucial. Increasing the opposite shape from $-1$ shortens the
quantile, so the inverse moves right. For shifted probabilities $u$
near zero, including the fitted minimum $u=0$, the upper residual
is at most $Cux$. This retains a factor $x$ throughout the
[weighted expansion](../../lean/Asymptotics/Families/FKMLContactRegularShiftExpansion.lean).
Consequently $Z\le-\eta$ [forces equality](../../lean/Asymptotics/Families/FKMLContactShiftNegative.lean)
for fixed $\eta>0$ and large $n$. For $Z\ge\eta$ the projected
estimator approximation excludes equality with high probability.
Tightness removes the minimum window and the Gaussian limit removes
the score strip around zero.

For the free contact clearance bound localize the true minimum gap $m$ to $nm\le R$.
Only observations with $U_i\le(R+1)/n$ can be within $1/n$ of $m$.
Their count $N_R$ has expectation at most $R+1$. For all other terms
bound the reciprocal fitted gap by twice the reciprocal gap to
$m-1/n$. The [reciprocal sum](../../lean/Asymptotics/Families/FKMLContactFreeInverse.lean)
there is $O(n^{5/4})$ on this window. Off the face the contact score
vanishes. Its [positive part on a central interval](../../lean/Asymptotics/Families/FKMLContactLeftSum.lean)
forces $k n\le100\delta(2 C n^{5/4}+N_R/D)$ for fixed $k,C>0$.
The [initial rate](../../lean/Asymptotics/Families/FKMLContactWindow.lean)
absorbs the first term, giving the tight ratio. On the face the
[conditional pinning argument](../../lean/Asymptotics/Families/FKMLContactGapPin.lean)
handles the zero denominator.

Read $b_n$ from the [one-contact estimator laws](contact.md#one-contact-side).
Normally $b_n=\sqrt n$, giving $D=O_P(n^{-3/2})$. Exactly when the
opposite shape is held, $r\ge1/2$ and just one of location and scale
is free alongside the contact shape, use $b_n=\sqrt{n\log n}$ at
$r=1/2$ and $b_n=n^r$ for $r>1/2$.

### The regular opposite endpoint

The [regular contact cone](../../lean/Asymptotics/Families/FKMLContactRegularFaceCone.lean)
uses scale and the two shapes at a fixed contact. A free contact shape
moves scale with it when location is held. At a binding fit the
[projected inward coordinate](../../lean/Asymptotics/Families/FKMLContactRegularFaceBinding.lean)
is at most any fixed positive tolerance with high probability.
The comparison slice leaves the opposite shape unchanged. At contact
shape one it changes the contact shape by at most twice the clearance
margin on the localized event, negligible at root $n$.

For a slack fit, the [test direction](../../lean/Asymptotics/Families/FKMLContactRegularFacePath.lean)
keeps the fitted endpoint fixed. With location held we move scale
in proportion to the contact shape. Otherwise we keep scale fixed.
The test for the opposite lower bound changes just that shape.

Write $m$ for the minimum in true endpoint units. Keep the fitted
clearance at every observation except this minimum. There,
[replace the clearance](../../lean/Asymptotics/Families/FKMLContactRegularFaceSample.lean)
by $n^{-9/8}$ for the expansion. The [summed quadratic bound](../../lean/Asymptotics/Families/FKMLContactRegularFaceControl.lean)
uses the original uniforms for the integrable envelope. Along a step
of size $h/\sqrt n$ the replacement contributes $o(1)$ to the linear
term. At the true minimum we only need an upper bound on its inward
derivative. The [one-sided estimates](../../lean/Asymptotics/Families/FKMLContactRegularFacePoint.lean)
give $64h/\sqrt n$ for an interior minimum, however small its clearance.
At zero clearance the only possible slack test changes the opposite
shape, leaving the [contact density constant](../../lean/Asymptotics/Families/FKMLContactRegularFaceMinimum.lean).

[Stationarity on the original sample](../../lean/Asymptotics/Families/FKMLContactRegularFaceStationary.lean)
now bounds the loss in the modified likelihood by $Ch^2+o(1)$
on bounded windows. Comparing with the [quadratic expansion](../../lean/Asymptotics/Families/FKMLContactRegularFaceSlope.lean)
and then taking $h$ small gives the required lower bound on the
inward residual. The [actual fitted coordinates](../../lean/Asymptotics/Families/FKMLContactRegularFaceTransfer.lean)
differ from the comparison coordinates by $o_P(1)$ at root $n$.
Together these steps prove the [slack implication](../../lean/Asymptotics/Families/FKMLContactRegularFaceSlack.lean).

Thus in [both physical orientations](../../lean/Asymptotics/Families/FKMLContactRegularFaceSelection.lean)
the shape binds exactly when its projected score solution has zero
inward coordinate, with probability tending to one. The marginal
probability converges to the corresponding Gaussian projection mass.
It is $1/2$ for a single constraint. If both shapes can bind, the
intersection probability is computed with the same score vector.

### The Gaussian decision at a fast opposite endpoint

Write $Z=(Z_a,Z_b)$ for the normalized shape scores at fixed endpoints.
For the four masks below define $T=-(Z_a+wZ_b)$, with $B,C$ the
cross information and opposite shape information in these coordinates.
For a right contact apply the same rule to reflected observations.
[The physical theorems](../../lean/Asymptotics/Families/FKMLContactFastFaceSelection.lean)
give $\Pr\{(\hat a=1)\Longleftrightarrow(T\le0)\}\to1$. The
[score calculation](../../lean/Asymptotics/Families/FKMLContactFastFaceSign.lean)
proves centering and strictly positive variance, hence probability
$1/2$ for either decision.

| Free physical coefficients | Opposite shape | $w$ |
| --- | --- | ---: |
| Location and scale | Free | $-B/C$ |
| Location and scale | Held | $0$ |
| Location | Free | $-r^2$ |
| Scale | Free | $r$ |

A positive limiting $T$ gives a strictly negative projected contact
coordinate. For negative $T$ the residual derivative toward one is
strictly positive. To exclude an arbitrarily small slack optimum,
[vary the shapes with both endpoints fixed](../../lean/Asymptotics/Families/FKMLContactFastFaceStationary.lean).
A slack maximum has zero derivative. Restoring the actual contact from
the regularized minimum changes this derivative from below by at most
$o_P(\sqrt n)$. At the minimum the derivative is [bounded from below](../../lean/Asymptotics/Families/FKMLContactFastFacePoint.lean)
even for arbitrarily small positive clearance. Away from the minimum
the log odds change only through the left gap and the
[sum of the errors](../../lean/Asymptotics/Families/FKMLContactFastFaceSum.lean)
is $O_P((1+\log n)n^{2/5})$. The [gradient comparison](../../lean/Asymptotics/Families/FKMLContactFastFaceResidual.lean)
now excludes slackness outside a shrinking score strip.

### The two linked decisions

With one physical coefficient free, contact shape free and $r$ held,
let $Z$ be the normalized critical reference statistic at $r=1/2$
or the empirical fractional root above it. The [physical decisions](../../lean/Asymptotics/Families/FKMLContactLinkedFaceSelection.lean)
hold with probability tending to one.

| Physical hold | Exact binding event | Limit above $1/2$ |
| --- | --- | --- |
| Scale | $Z\le0$ | $\Pr\{Z_*\le0\}$ |
| Location | $Z\ge0$ | $\Pr\{Z_*\ge0\}$ |

Here $Z_*$ has the [Poisson root law](../../lean/Asymptotics/Families/FKMLContactLinkedFaceRoot.lean)
with exponent $1/r$. The signed critical laws are both standard
normal. Neither limiting law has an atom at zero.

At a slack fit the [profile equation](../../lean/Asymptotics/Families/FKMLContactLinkedFaceStationary.lean)
follows from the shape equation and the available spatial equation.
At the minimum the [adverse part of the derivative](../../lean/Asymptotics/Families/FKMLContactLinkedFacePoint.lean)
stays bounded. Away from the minimum monotonicity of the opposite
pole gives a [one-sided comparison](../../lean/Asymptotics/Families/FKMLContactLinkedFaceSum.lean).
Thus at a slack fit the signed score at zero cannot be
[strictly negative on the fast scale](../../lean/Asymptotics/Families/FKMLContactLinkedFaceBound.lean).
The [root comparison](../../lean/Asymptotics/Families/FKMLContactLinkedFaceSign.lean)
rules out slackness for a strictly outward root and rules out binding
for a strictly inward one.

### Exact selection with a moving endpoint

The following table evaluates the [indicator laws verified in Lean](#what-lean-verifies).
The Gaussian quadrant and Poisson sign calculations below are written
arguments. They use the joint local experiment and localization in
[the contact proof](contact.md#the-fixed-contact-experiment-and-optimization).
Take at least one of location and scale free. Read probabilities only
for the faces whose shapes are free.

| Free shape constraints at truth | Limiting probabilities of exact equality |
| --- | --- |
| Only $b\ge-1$ | $1/2$ at $-1$ |
| Only $a\le1$, except the fractional pairs below | $1/2$ at $1$ |
| $a\le1$, $1/2<r<1$ held, location free and scale held | $r$ at $1$ |
| $a\le1$, $1/2<r<1$ held, scale free and location held | $1-r$ at $1$ |
| Both $a\le1$ and $b\ge-1$ | Each face alone has probability $1/4$. Both together have probability $p$ below. |

Here a free opposite shape in the interior contributes no constraint.
With both bounds present let $J$ be the effective information in the
inward coordinates $(c,b+1)$ at the fixed contact. Eliminate unconstrained
nuisance coordinates by the Schur complement, after imposing holds.
Put $\rho=J_{12}/\sqrt{J_{11}J_{22}}$. Then
$$
 p=\tfrac14+\frac{\arcsin\rho}{2\pi},\qquad
 P(\text{neither})=\tfrac12-p,\qquad
 P(\text{a specified face})=p+\tfrac14.
$$

| Other free coefficients | $\rho$ | Both | Neither | Each marginal |
| --- | ---: | ---: | ---: | ---: |
| Location | 0.072765 | 0.261591 | 0.238409 | 0.511591 |
| Scale | 0.607579 | 0.353930 | 0.146070 | 0.603930 |
| Location and scale | 0.504956 | 0.334246 | 0.165754 | 0.584246 |

These are quadrature values. At $r=-1$, with $q=1-u$, the fixed-left
quantile in scale units measured from the endpoint is $u+u/q$.
Its velocities for $c,b+1$ and relative scale are
$u(1-\log u),(\log q+u)/q,u+u/q$. Use scores
$-(V/(1+q^{-2}))'$. Omit the scale velocity at held scale, subtract
it from the first velocity at held location, and profile scale when
both physical coordinates are free.

#### Why the indicators converge

Use the local coupling of the [joint law](contact.md#limiting-constraints),
passing to further subsequences as needed. The extra step is to bound
the directional derivative at a putative **slack** maximum, even when
the smallest fitted distance is arbitrarily small. A uniform additive
$o_P(1)$ bound on likelihoods would lose the sign for tiny steps.

Write $h$ for the physical outward contact movement in true scale
units, $y_i=(X_i-L_0)/\sigma_0$ and $m=\min_i y_i$. Thus $D=m+h$.
Keep $h$ fixed when testing a shape. In the notation of the contact
chart,
$$
 B=1+c-P(1+h),\qquad
 H=r(1/b+B)/P-1 \quad (r\ge1/2).
$$
Here $P=\sigma_0/\sigma$, $B=(\mu-\mu_0)/\sigma$, $b$ is the trial
opposite shape and $H$ the opposite outward movement in its own units.
For $r<1/2$ use $c,b$ when free, adding $P$ if both physical coordinates
are free. At held scale set $P=1$ and at held location set
$P=(1+c)/(1+h)$. For $r\ge1/2$ take $H$ as a separate coordinate
whenever possible. With both physical coordinates free solve for $P$
using the two equations. With one free and $b$ free solve for $b$.
These substitutions are smooth with nonzero denominators near truth.
When $b=r$ is held and just one physical coefficient is free,
$$
 H=r(c-h)\quad\text{at held scale},\qquad
 H=(1+h)/(1+c)-1\quad\text{at held location}.
$$
Consequently the scaled opposite movement in these pairs is respectively
$r b_n c+o_P(1)$ and $-b_n c+o_P(1)$ since $h=O_P(1/n)$.
If $c$ is held it is zero throughout.

Work first in the unrestricted chart $(h,H,w)$, suppressing $H$ for
$r<1/2$. The regular coordinates $w$ retain the free shape directions
before imposing holds. On the slice $h=0$ the normalized regular score
at localized points is
$$
 n^{-1/2}L_w=Z_n-I\sqrt n(w-w_0)+o_P(1).
$$
Indeed the regular Hessian law of large numbers on the slice applies
at $H=0$ up to the shape faces, by the
[contact log bounds](contact.md#bounds-near-a-contact) and
[slow tail bounds](asymptotics.md#local-bounds). When present, write
$R_n=\sqrt{n\log n}$ or $n^r$ for the opposite fast rate. On compact
scaled windows separated from the opposite support boundary the mixed
$w,H$ Hessian sums are $O_P(n)$. The singularity there is at most
inverse distance times a log polynomial, integrable because $r<1$.
Along the segment to zero the fitted distances are bounded below by
a positive multiple of the true ones after bounding the scaled minimum
and imposing positive scaled clearance. At criticality the scaled
minimum diverges in probability. Thus the regular score change divided
by $\sqrt n$ is $O_P(\sqrt n/R_n)=o_P(1)$. Also $L_H/R_n$ converges
to $F'$ at the limiting scaled movement. This follows by squeezing
between forward and backward slopes in $R_nH$ on that slice, using its
local concavity, local uniform convergence and differentiability of $F$
on the strict support domain. The localization result lets these compact
windows exhaust the fitted points in probability.

Now restore $h$ while holding the other unrestricted coordinates fixed.
The density of $y$ is bounded near zero. Conditional on $m$, the
remaining unordered observations have the law truncated above $m$,
with a uniformly bounded density near zero for small $m$. With
probability tending to one $m$ and the first spacing exceed $n^{-2}$.
Truncating at this spacing and applying Markov gives
$\sum_{y_i>m}1/(y_i-m)=O_P(n\log n)$.
For nonminimum observations near the contact the mixed derivative
with respect to $h$ and a slice coordinate is bounded by
$C(1+|\log x|)^K/x$, $x=y_i+h$, by the implicit log formulas.
On the segment $x\ge y_i-m$. Multiplication by $|h|=O_P(1/n)$
therefore gives at most a log polynomial in probability for the
summed change. On the opposite side the mixed derivative is integrable
as above, since the opposite endpoint stays fixed during restoration
when fast. The corresponding change is $O_P(1)$.

At the minimum every derivative at fixed $x$ except the own $c$
derivative is bounded. The $c$ derivative is bounded **above** uniformly
for $c>0$, and its original slice value is $O_P(1+\log n)$ in absolute
value. If $c=0$ and $D=0$, derivatives tangent to this face use the
inclusive density. Thus the scaled slice derivatives transfer with
$o_P(1)$ error, with a one-sided upper bound for the $c$ derivative.
Apply the chain rule along the displayed substitutions. For ordinary
root-$n$ directions this gives the residual gradient of the restricted
Gaussian criterion, since $H$ is fixed when independent. For the two
fast pairs the regular contribution divided by $b_n=R_n$ is negligible
from above and the limiting upper bound is $rF'$ or $-F'$ respectively.

Every strictly positive limiting inward coordinate forces eventual
slack on the coupling. At a zero Gaussian coordinate the residual
is strictly negative almost surely. For each possible subset of
binding constraints equality would be a nontrivial linear equation
on a nonsingular Gaussian. In a fast pair the same strict sign at
zero follows from the continuous law of $F'(0)$ below. A positive
fitted coordinate on such a branch would have zero directional
derivative, contradicting the upper bound. The directions used here
admit both signs locally at every slack fit, even if the other shape
binds. This proves joint indicator convergence with the estimator laws.

#### Evaluating the signs

With a single Gaussian constraint the efficient score is centered and
nondegenerate. With two, both bind exactly when the efficient score
$Z\sim N(0,J)$ has both components nonpositive. The Gaussian quadrant
formula gives $p$. Binding just the first requires $Z_2>0$ and
$Z_1-J_{12}Z_2/J_{22}<0$, independent signs, giving $1/4$. Exchange
the indices for the other event.

In a fast pair the outward opposite process has a decreasing derivative.
At held scale contact binds for $F'(0)<0$ and at held location for
$F'(0)>0$. The critical derivative is standard normal. For fractional
$r$, $F'(0)=(\alpha-1)D_*$ with $\alpha=1/r$ and
[compensated Poisson integral $D_*$](asymptotics.md#result).
The change of variable $x=1/y$ gives Lévy measure
$\alpha x^{-1-\alpha}dx$ on $x>0$. For $u>0$, twice integrating
the compensated exponential by parts (or taking the right half-plane
limit of the Laplace integral) gives
$$
 \log\phi(u)=\alpha\Gamma(-\alpha)(-iu)^\alpha=(-A+iB)u^\alpha,
 \qquad A>0,\quad B/A=\tan(\pi\alpha/2).
$$
The characteristic function is integrable, hence there is no atom.
Fourier inversion at zero and the damped sine integral give
$P(D_*>0)=1/2+\arctan(B/A)/(\pi\alpha)=1-1/\alpha$ using the
principal arctangent. This gives the complementary probabilities in
the table, including the reversal between the two holds.

#### Leading clearance on a slack branch

For one free contact shape and at least one free physical coefficient,
[the two physical theorems](../../lean/Asymptotics/Families/FKMLContactLeadingClearance.lean)
`left_leading_clearance` and `right_leading_clearance` give, for every
$\varepsilon>0$,
$$
 \Pr\{\delta>0,\ |nD/\delta-1|\ge\varepsilon\}\to0.
$$
This joint event needs no lower bound on the probability of slackness.
In terms of $c=\delta/\hat a$ the ratio has the same limit because
$\hat a\to_P1$. On the face the clearance vanishes with high probability.
Combining pinning with the ratio, `LeadingClearance.scaled` gives
$b_n(nD-\delta)\to_P0$ for any tight $b_n\delta$. This includes the
critical and fractional pairs and preserves any atom at zero.

The proof uses [stationarity in location or scale](../../lean/Asymptotics/Families/FKMLContactClearanceScore.lean)
at fixed shapes. Split the score into a smooth term and a singular
term at the contact. For the scale direction use the negative scale
score, so both multipliers tend to one at the minimum. On $nm\le R$
the [spacing bound](../../lean/Asymptotics/Families/FKMLContactClearanceSpacing.lean)
makes the total absolute contribution of the nonminimum singular
terms, divided by $n$, at most $24\delta(1+n^{2/5})=o_P(1)$.

The smooth terms [average to one half](../../lean/Asymptotics/Families/FKMLContactClearanceAverage.lean).
The [integrable bounds](../../lean/Asymptotics/Families/FKMLContactClearanceEnvelope.lean)
use a constant for $r<0$, a logarithm at $r=0$ and a multiple of
$1+(1-U)^{-r}$ for $r>0$. In the last case the fitted opposite gaps
[retain a positive fraction](../../lean/Asymptotics/Families/FKMLContactClearanceRetained.lean)
of the true gaps outside an event of arbitrarily small probability.
At a fractional endpoint the empirical pole equation controls the
smallest shifted gap, even when the fitted displacement is inward.

Thus the [minimum alone](../../lean/Asymptotics/Families/FKMLContactClearanceMinimum.lean)
supplies $1/2+o_P(1)$ after division by $n$. The
[conversion to clearance](../../lean/Asymptotics/Families/FKMLContactClearanceConstant.lean)
uses $\delta\log n=o_P(1)$ and works for arbitrarily small positive
deficits. Tightness of $nm$ removes the minimum window.

## Uniform check and evidence

At uniform truth with held location and free scale, the probability
of **both** fitted shapes equaling one tends to $1$, $1/2$, $1/2$,
$0$ as neither, just the left, just the right or both shapes are freed.
See [`Uniform.selection_probability`](../../lean/Asymptotics/Families/FKMLUniformSelection.lean).
In the last case both root-$n$ deficits have a common limit which
vanishes with probability $1/2$. Their difference on the finer scale
prevents joint equality. This is a direct check against reading a
selection probability from the projected limit alone. The existing
[separate indicators](contact.md#exact-shape-selection-with-both-shapes-free)
and [free-location and scale results](contact.md#free-location-and-scale-in-lean)
use additional comparisons.

Run from the repository root with the [Lean setup](../../lean/README.md).
Omit the package override for an ordinary local Lake setup.

```sh
bash dev/research/fkml/audit_selection.sh --packages=/workspace/lean-cloud/packages.json
bash dev/research/fkml/audit_physical.sh --packages=/workspace/lean-cloud/packages.json
python3 dev/research/fkml/selection_weights.py
python3 dev/research/fkml/atlas_check.py
```

* The [selection audit](audit_selection.sh) at
  [088357308](https://github.com/JonasMoss/univariateML/commit/088357308627e14fda958e06323e4c51aed23a38)
  builds `FKMLUniqueSample`, `FKMLShapeGain`, `FKMLRegularLowerSelection`,
  `FKMLMixedLowerSelection`, `FKMLContactRegularFaceSelection`,
  `FKMLContactLowerSelection`, `FKMLContactShiftSelection`,
  `FKMLContactFastFaceSelection`, `FKMLContactLinkedFaceSelection`,
  `FKMLContactLeadingClearance` (including
  `FKMLContactSharpClearance`) and `FKMLUniformSelection`. Its
  [typed applications](selection_checks.py) check all 15 nonuniform
  and 15 uniform masks, including the four intervals, the four centered
  uniform probabilities, four physical lower-face probabilities,
  four shifted sign decisions, eight Gaussian fast-endpoint decisions
  and eight linked critical and fractional decisions with their probabilities,
  twelve moving-contact clearance laws, their twelve leading constants,
  the gain and lower-face laws for each one-shape mask, sixteen regular
  single-bound probabilities, eight regular marginal and four joint
  results with both shapes eligible, and twelve binding implications
  at one contact in left orientation. For regular opposite shapes it
  also checks 24 physical binding decisions and six intersection
  probabilities. For a lower bound opposite a fast shape it checks
  eight masks in each orientation at each of the two rates. All 188
  passed. The
  [transitive audit](../../lean/AsymptoticsAudit.lean) of the imported
  Asymptotics modules reported `modules 869, theorems 10676, bad 0`.
  Only `propext`, `Classical.choice` and `Quot.sound` were allowed.
* The [physical audit](audit_physical.sh) at
  [c0edffc97](https://github.com/JonasMoss/univariateML/commit/c0edffc97d6e3a3cf99eb20ffa54f5d5d2ade680)
  passed all 165 applications
  and eight additional boundary checks, reporting
  `modules 849, theorems 10132, bad 0`. The [atlas](atlas_check.py)
  checked 21 mixed shape pairs.
* [Numerical cross-checks](selection_weights.py) differentiate the
  quantile velocities, integrate the scores and check the Gaussian
  quadrant and fractional sign formulas. These check the limit
  calculations only.

The [fixed-truth results](https://github.com/JonasMoss/univariateML/issues/165)
cover exact lower-bound decisions below contact and the
[leading clearance](#leading-clearance-on-a-slack-branch) at every
moving free contact, under the original physical holds.
[Moving truths](https://github.com/JonasMoss/univariateML/issues/166)
and median or IQR constraints require other arguments.
