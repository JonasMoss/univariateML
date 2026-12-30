# Joint fractional FKML maximum likelihood in Lean

[Issue #114](https://github.com/JonasMoss/univariateML/issues/114) ·
[Pointwise estimator laws](asymptotics.md) · [Contact edges](contact.md)

For shapes $(0.6,0.9)$ the two outward endpoint shifts have different
scales. Multiply the left shift by $0.6 n^{0.6}/\sigma_0$ and the right
by $0.9 n^{0.9}/\sigma_0$. The [global MLE theorem](../../lean/Asymptotics/Families/FKMLGlobalMLE.lean)
proves that these two scaled errors converge to independent Poisson
roots even though the fit estimates both shapes from the same sample.
Lean proves [global consistency and measurable selection](#local-and-global-scope)
with both shapes fitted over the full square $[-1,1]^2$. On a single
probability-one event the selector maximizes globally for every $n\ge3$.

## Joint law and likelihood gain

The [joint theorem](../../lean/Asymptotics/Families/FKMLJointTheorem.lean)
covers every measurable selection that maximizes globally with probability
tending to one (`FKMLJoint.mle`). The theorem `FKMLJoint.exists_mle`
also constructs such a selection. Write $t,r$ for the two true shapes,
$L,R$ for the true endpoints and $I$ for the covariance of the
[shape score at fixed endpoints](../../lean/Asymptotics/Families/FKMLJointScore.lean).
For $1/2<t,r<1$ the limit is

$$
\left(
\frac{t n^t}{\sigma_0}(L-\widehat L),
\frac{r n^r}{\sigma_0}(\widehat R-R),
\sqrt n\begin{pmatrix}\widehat t-t\\\widehat r-r\end{pmatrix}
\right)
\Rightarrow (A_{1/t},B_{1/r},Z),
\qquad Z\sim N_2(0,I^{-1}).
$$

The three blocks are mutually independent. The two entries of $Z$ can
be correlated. The Poisson roots $A$ and $B$ use separate point processes
even when $t=r$. Lean uses true left gap units, with a conversion to
right gap units for the second endpoint.

The proof uses the following steps.

1. [Window events and scores](../../lean/Asymptotics/Families/FKMLJointWindows.lean)
   separate the rare observations near either endpoint from the normalized
   score sum. [Threshold comparisons](../../lean/Asymptotics/Families/FKMLJointTransfer.lean)
   transfer the independence to the fitted endpoints.
2. [The population derivative](../../lean/Asymptotics/Families/FKMLJointPopulation.lean)
   equals $-I$. A [uniform strong law](../../lean/Asymptotics/Families/FKMLJointUniform.lean)
   controls the empirical derivative along the entire shape segment.
   [Endpoint displacement bounds](../../lean/Asymptotics/Families/FKMLJointMovement.lean)
   allow that segment to use the fitted endpoints.
3. The [score expansion](../../lean/Asymptotics/Families/FKMLJointAssembly.lean)
   has error $o_P(1+\|Z_n\|)$ for the scaled shape error $Z_n$.
   [Linearization](../../lean/Asymptotics/Families/FKMLJointLinear.lean)
   therefore gives tightness and the Gaussian limit without assuming a shape rate.

More precisely, `FKMLJoint.asymptotic_linearity` gives the representation
on the same uniform observations $U_i$ used to generate the sample.
Writing $s$ for the fixed-endpoint shape score,

$$
Z_n=I^{-1}\frac{1}{\sqrt n}\sum_{i=1}^n s(U_i)+o_P(1).
$$

For the same fit, [the gain expansion](../../lean/Asymptotics/Families/FKMLJointMLE.lean)
gives

$$
\ell_n(\widehat\theta)-\ell_n(\theta_0)
=G_{L,n}+G_{R,n}+\tfrac12 Z_n^\top I Z_n+o_P(1).
$$

The two $G$ terms are [separately optimized centered power log likelihoods](../../lean/Asymptotics/Families/FKMLJointGainOracle.lean)
on the original sample gaps. Lean evaluates real log sums in the endpoint
chart. The theorem
`FKMLJoint.gain_eq_global` verifies agreement with the extended global
log likelihood on events with probability tending to one.

## Likelihood-ratio limit

The [likelihood-ratio theorem](../../lean/Asymptotics/Families/FKMLJointLR.lean)
compares the unrestricted maximum with the likelihood at the true parameter.
Let $F_{1/t}$ and $F_{1/r}$ denote the centered power log likelihoods
from independent left and right Poisson processes. Their maximizing shifts
are $A_{1/t}$ and $B_{1/r}$ respectively. Then

$$
2\{\ell_n(\widehat\theta)-\ell_n(\theta_0)\}
\Rightarrow
2 F_{1/t}(A_{1/t})+2 F_{1/r}(B_{1/r})+Z^\top I Z.
$$

The three summands are independent. The Gaussian term has the usual
$\chi^2_2$ distribution because $Z\sim N_2(0,I^{-1})$. Lean states the
limit as the quadratic form itself. The two additional terms depend on
the true shapes, so a four-degree-of-freedom Wilks reference law does
not follow from the number of fitted coordinates.

* [Truncated likelihood records](../../lean/Asymptotics/Families/FKMLJointMarks.lean)
  include support violations as well as log increments. The two windows
  become disjoint, and the influence sum is asymptotically independent of
  their marks. [Removing the truncation](../../lean/Asymptotics/Families/FKMLJointRecords.lean)
  gives joint convergence for finite lists of trial shifts.
* The [paired maximization theorem](../../lean/Asymptotics/Convex/RandomDomainPair.lean)
  retains each optimizer together with its own gain and the common score
  vector. Each gain depends on the same Poisson process as its optimizer.
  [Applying it to the power criteria](../../lean/Asymptotics/Families/FKMLJointPeaks.lean)
  preserves this dependence.
* [Transferring the gains](../../lean/Asymptotics/Families/FKMLJointGainLaw.lean)
  replaces the influence sum by the fitted shape error and uses the gain
  expansion above. The public results are `FKMLJoint.power_joint`,
  `FKMLJoint.mle_gain` and `FKMLJoint.likelihood_ratio`.

The [joint report and gain theorem](../../lean/Asymptotics/Families/FKMLJointReportGain.lean)
(`FKMLJoint.mle_report_gain`) proves convergence of all four scaled fitted
coordinates together with the log gain. On a bounded set, agreement on a
finite collection of upper quadrants forces the fitted endpoint shifts
close to the two power maximizers. Tightness removes the bounded set
restriction. This is why a simulation of the joint limit must reuse each
Poisson realization for its root and gain, and the same Gaussian draw
for the shape errors and the quadratic term.

## Shape profiles and confidence sets

Suppose $1/2<t,r<1$ and both location and scale are free. Fit once over
the entire shape square and again under the proposed shape restriction.
The [profile theorem](../../lean/Asymptotics/Families/FKMLProfileWilks.lean)
gives the following null laws for twice the difference in optimized log
likelihoods. Each row uses the same data for both fits.

| Null hypothesis | Direction of free shape movement | Limit | Approximate 95% cutoff |
|---|---|---|---:|
| Left shape fixed at $t$ | $(0,1)$ | $\chi^2_1$ | 3.841 |
| Right shape fixed at $r$ | $(1,0)$ | $\chi^2_1$ | 3.841 |
| Equal shapes, with $t=r$ | $(1,1)$ | $\chi^2_1$ | 3.841 |
| Both shapes fixed at $(t,r)$ | $(0,0)$ | $\chi^2_2$ | 5.991 |

These results extend to the intersection of the square with any line
through truth. For direction $d$, write $P_d$ for projection onto its
span in the information inner product, with $P_0=0$. The restricted
shape error converges to $P_d Z$. Each endpoint has the same Poisson
root as in the unrestricted fit, up to an error vanishing in probability
on its own scale. The [two gain expansions](../../lean/Asymptotics/Families/FKMLProfileLR.lean)
contain the same sample power gains. They cancel in the difference, leaving

$$
2\{\ell_n(\widehat\theta)-\ell_n(\widehat\theta_{\rm null})\}
\Rightarrow (Z-P_d Z)^\top I(Z-P_d Z).
$$

For $d\ne0$, the [contrast identity](../../lean/Asymptotics/Families/FKMLProfileContrast.lean)
writes this as $(v^\top Z)^2/(v^\top I^{-1}v)$ for $v=(-d_2,d_1)$.
This explains why ordinary chi-square cutoffs work here even though the
likelihood ratio against a completely specified parameter includes two
additional Poisson gains.

[Measurable selection](../../lean/Asymptotics/Families/FKMLProfileSelection.lean)
works for any closed shape set containing truth, with almost sure
attainment for every $n\ge3$. The chi-square statement uses the line
or point restriction. The proof allows nonunique finite-sample optima.

To obtain a 95% confidence set for the left shape, retain each candidate
whose restricted maximum falls within about $1.921$ log likelihood units
of the unrestricted maximum. For the joint shape region use about $2.996$
units. The [coverage theorem](../../lean/Asymptotics/Families/FKMLProfileCoverage.lean)
uses the exact quantiles and proves limiting coverage $p$ for every
$0<p<1$. It defines membership by existence of a competitive restricted
fit and proves measurability in the completed sample law at truth.
Coverage is pointwise. The result gives no finite-sample guarantee or
connectedness guarantee. It concerns global maxima, so a numerical
profile still needs a reliable global search.

## Fixed location and scale

Keep both shapes free over the fitted square, with $1/2<t,r<1$ at truth.
The holds below refer to the location and scale in the original FKML
quantile. A fixed median or IQR would impose a different constraint.
Lean uses the affine normalization $\mu_0=1$, $\sigma_0=t$.

| Hold at truth | Direction $d$ of root-$n$ shape movement | Limit of twice the log likelihood difference | Approximate 95% cutoff |
|---|---|---|---:|
| Location | $(t,r)$ | $\chi^2_1$ | 3.841 |
| Scale | $(t^2,-r^2)$ | $\chi^2_1$ | 3.841 |
| Both | $(0,0)$ | $\chi^2_2$ | 5.991 |

The [joint limit and Wilks theorem](../../lean/Asymptotics/Families/FKMLHeldWilks.lean)
use the same independent endpoint roots $A_{1/t},B_{1/r}$ and projected
shape limit $P_d Z$ as the shape profiles above. In particular, fixing
location lets both shapes move together at first order. Fixing scale
makes the shapes move in opposite directions. These directions follow
by differentiating $L=\mu-\sigma/a$ and $R=\mu+\sigma/b$ at fixed
endpoints, since both endpoint errors vanish on the root-$n$ scale.

**When both are known**, the root-$n$ shape limit vanishes. The
[faster joint limit](../../lean/Asymptotics/Families/FKMLHeldRates.lean)
is

$$
\left(n^t(\widehat a-t),\ n^r(\widehat b-r)\right)
\Rightarrow \left(-t A_{1/t},\ -r B_{1/r}\right).
$$

For example, at $(0.6,0.9)$ the right shape converges faster than the
left. Each shape now determines its own endpoint. The two endpoint
gains still cancel when comparing against the unrestricted fit.

### Why the endpoint equations still work

Moving an endpoint while respecting a hold may require changing a shape.
The [constrained score equations](../../lean/Asymptotics/Families/FKMLHeldScores.lean)
therefore contain terms proportional to the fitted shape score. Three
steps show these are negligible on both endpoint scales.

1. The restricted maximum beats the truth. This bounds the sum of
   absolute log tail probabilities and gives a [linear bound](../../lean/Asymptotics/Families/FKMLHeldCoarse.lean)
   on the total shape score with probability tending to one.
2. The [pole comparison](../../lean/Asymptotics/Families/FKMLHeldWeights.lean)
   then bounds both sums of reciprocal fitted gaps by constants times
   $n$. Within the preliminary likelihood window this controls how much
   the shape score changes when replacing the true endpoints by the fit.
3. The [sharper bound](../../lean/Asymptotics/Families/FKMLHeldSharp.lean)
   is $o_P(n^c)$ for every $c>1/2$. Taking $c=t$ and $c=r$ recovers
   both Poisson roots. The [remaining score equation](../../lean/Asymptotics/Families/FKMLHeldTangent.lean)
   uses the tangent at the fitted shapes. The [projection proof](../../lean/Asymptotics/Families/FKMLHeldLinear.lean)
   allows that tangent to vary with the sample.

[Measurable selection](../../lean/Asymptotics/Families/FKMLHeldSelection.lean)
gives almost sure attainment for every $n\ge3$ and consistency in
probability. [Inversion of the tests](../../lean/Asymptotics/Families/FKMLHeldCoverage.lean)
gives pointwise limiting coverage $p$ for every $0<p<1$. For a single
hold, the unused coordinate of a candidate pair is ignored. These
statements require global fits and allow ties.

## Combined physical and shape holds

For $1/2<t,r<1$ the preceding results and the eight cases here cover
all 15 nonempty subsets of free FKML coordinates. Use the same normalized
truth and measure each endpoint error in the units above, before multiplying
by a power of $n$. The statistic compares the unrestricted fit to the
restricted fit at the true held values.

Write $F_L,F_R$ for the two independent Poisson log likelihoods,
$A,B$ for their respective maximizers and $G_L,G_R$ for their maximum
values. Let $W\sim\chi^2_2$ be independent of both paths. In these eight
models the restricted fit has no root-$n$ shape movement, so the full
Gaussian term $W$ appears in each likelihood ratio.

| Free coordinates | Count | Endpoint limit | Twice log likelihood difference |
|---|---:|---|---|
| One physical coordinate and one shape | 4 | $(A,B)$ | $W$ |
| Left shape alone | 1 | $(A,0)$ | $W+2G_R$ |
| Right shape alone | 1 | $(0,B)$ | $W+2G_L$ |
| Location alone or scale alone | 2 | Linked pair below | $W$ plus twice the lost endpoint gain |

In the first three rows scale the endpoints by $n^t,n^r$ separately.
For example, with location and left shape free, location fits the right
endpoint and the shape adjusts the left endpoint. With only left shape
free, the right endpoint cannot move. The [one-shape proofs](../../lean/Asymptotics/Families/FKMLCrossFit.lean)
give the endpoint law and bound the full parameter error by
$O_P(n^{-\min(t,r)})$. The [coverage proof](../../lean/Asymptotics/Families/FKMLCrossCoverage.lean)
inverts all six tests. When only one shape is free, the reference law
depends on the held shape.

### Location alone or scale alone

Scale **both** endpoint errors by $n^{\max(t,r)}$. Their coordinates
$(x,y)$ obey $y=cx$ with $c=-r/t$ for location and $c=1$ for scale.

* If $t>r$, the limit is $(A,cA)$ and the lost gain is $G_R$.
* If $r>t$, the limit is $(B/c,B)$ and the lost gain is $G_L$.
* If $t=r$, let $Z_c$ maximize $F_L(cz)+F_R(z)$ over the common feasible
  interval. Then $c=\pm1$, the limit is $(cZ_c,Z_c)$ and the lost gain is
  $G_L+G_R-F_L(cZ_c)-F_R(Z_c)$.

For example, at $(0.6,0.9)$ the right endpoint determines the fit.
The normalized shifts for location alone converge after scaling by
$n^{0.9}$ to $(-2B/3,B)$. The [unequal-shape estimator](../../lean/Asymptotics/Families/FKMLLinkedLaw.lean)
and [likelihood ratio](../../lean/Asymptotics/Families/FKMLLinkedLR.lean)
use a comparison at the faster endpoint's optimum. At equality the
[three maxima](../../lean/Asymptotics/Families/FKMLLinkedPeaks.lean)
must use the same paths. The [equal-shape theorem](../../lean/Asymptotics/Families/FKMLLinkedEqual.lean)
uses the [unique linked maximum](../../lean/Asymptotics/Families/FKMLLinkedLimit.lean),
whose gain lies strictly between zero and $G_L+G_R$ almost surely.

## Linked inversion

The null specifies **three** physical coordinates. With location free,
it specifies scale and both shapes (mask 1000). With scale free, it
specifies location and both shapes (0100). For each candidate with shapes
$t,r$ in $(1/2,1)$, form a reference variable by adding twice the lost
gain above to an independent chi-square variable with two degrees of
freedom. The Poisson terms in the loss use the same paths. In particular
the linked gain at equality cannot be simulated independently of the
two unlinked maxima.

[FKMLLinkedCoverage](../../lean/Asymptotics/Families/FKMLLinkedCoverage.lean)
proves that the reference distribution is atomless and that its quantile
has probability $p$ below or at it for every $0<p<1$ (`calibrated`).
The candidate belongs to `confidenceSet` if there exists a permitted
fit within half this quantile of every unrestricted log total. This
definition needs no simultaneous choice over candidate values. Theorems
`coverage` and `coverage_event` give pointwise limiting coverage $p$ and
null measurability of the inclusion event for $n\ge3$.

[FKMLLinkedPhysical](../../lean/Asymptotics/Families/FKMLLinkedPhysical.lean)
proves `coverage_iff` by cancelling the common finite log Jacobian, including
comparisons with zero likelihood. For iid quantile samples at any real
location and positive scale, `physical_coverage` and `physical_event`
give the corresponding assertions in original units. Theorem `mirror`
identifies the reflected observations almost surely and proves coverage
with shapes swapped and location negated. These are pointwise laws. They
give no uniform rule for switching reference laws as $t-r$ tends to zero,
or guarantee of a connected confidence set. See the
[typed checks and audit](asymptotics.md#optimized-likelihoods-in-lean).

## What is optimized

Write $t\in(1/2,1)$ for the shape on this side and $r\in[-1,1]$
for the opposite shape. For a uniform $p$ use $p$ on the left and
$1-p$ on the right. With the resulting oriented probability $u$, the
distance from the true endpoint in units $\sigma_0/t$ is

$$
 X=u^t+t\frac{1-(1-u)^r}{r}.
$$

Use $-\log(1-u)$ for the quotient at $r=0$. Set $\alpha=1/t$,
$D_i=n^t X_i$ and $C_n=n^{1-t}E[X^{-1}]$. For an outward shift
$z$ on the scaled axis the compensated log criterion is

$$
 L_n(z)=(\alpha-1)\left[\sum_i\log(1+z/D_i)-zC_n\right],
 \qquad z>-\min_i D_i.
$$

The likelihood ratio is zero outside this interval. The population
centering and the gaps use truth, so this is an oracle statistic.
For every nonempty sample of positive distances, the unique maximizer
solves $\sum_i(D_i+z)^{-1}=C_n$. The minimum shifted distance lies
between $1/C_n$ and $n/C_n$, giving a finite bracket even with ties.

## Checked results

All source links refer to modules in
[Asymptotics/Families](../../lean/Asymptotics/Families/).

| Result | Lean entry point |
|---|---|
| The gap CDF and density are asymptotic to $x^\alpha$ and $\alpha x^{\alpha-1}$ at zero. | [gap_edge and gap_density](../../lean/Asymptotics/Families/FKMLFractionalEdge.lean) |
| The two window counts converge jointly to independent Poisson counts with means $x_j^{1/t_j}$ for fixed cutoffs. | [fractional_counts](../../lean/Asymptotics/Families/FKMLFractionalCounts.lean) |
| A single feasible FKML log-density increment with score compensation has the limiting log mark. | [compensated_mark](../../lean/Asymptotics/Families/FKMLFractionalDensity.lean) |
| The power likelihood ratios converge jointly at any finite set of shifts. At $t=1/2$ the centered pole score at $v$ instead tends to $N(-v,1)$ on the $\sqrt{n\log n}$ scale. | [power_likelihood and critical_pole](../../lean/Asymptotics/Families/FKMLFractionalLaw.lean) |
| The finite root exists and beats every other feasible shift. | [finite_root](../../lean/Asymptotics/Families/FKMLFractionalRoot.lean) and [score_strict](../../lean/Asymptotics/Families/FKMLFractionalOptimal.lean) |
| The root and its optimized log gain converge jointly to $(H,F(H))$ in the [Poisson experiment](asymptotics.md#coordinates-and-scope). | [poleFit_gain](../../lean/Asymptotics/Families/FKMLFractionalOracle.lean) |
| With both shapes fractional, the two roots from shared uniforms converge jointly to the product of their respective laws. | [poleFit_pair](../../lean/Asymptotics/Families/FKMLFractionalPair.lean) |

## Residual test for two free endpoints

[approximate_pair](../../lean/Asymptotics/Families/FKMLFractionalTransfer.lean)
takes any measurable pair of scaled shifts. For each fixed $\epsilon>0$
the probability of either infeasibility or a score residual
$|L'_{n,j}(z_j)|\ge\epsilon$ on either side must tend to zero.
On the good event the upper-tail test at any fixed shift lies between
the compensated crossings at $+\epsilon$ and $-\epsilon$. Joint crossing
convergence and continuity at zero give the same independent root laws.
The errors may depend on each other and on the whole sample.

## From the four-parameter likelihood to independent endpoint limits

[**mle_endpoints**](../../lean/Asymptotics/Families/FKMLFractionalMLE.lean)
treats both shapes in $(1/2,1)$. The fitted vector is
$q=((h_L,h_R),a,b)$, with outward shifts in the two fixed true units
$\sigma_0/t$ and $\sigma_0/r$. In left units the span and scale are
$L=1+t/r+h_L+(t/r)h_R$ and $L/(1/a+1/b)$. The observation is a true
quantile transformed to left units. The density is zero outside the
open trial support. The sample criterion uses extended log likelihoods.

The [global theorems](../../lean/Asymptotics/Families/FKMLGlobalMLE.lean)
and the [local chart theorems](../../lean/Asymptotics/Families/FKMLFractionalChart.lean)
give the following versions of the endpoint law.

| Theorem | Scope |
|---|---|
| `exists_global_mle` | Constructs a measurable selector on the full fitted domain and proves attainment, consistency and the endpoint limit. |
| `global_mle` | Gives consistency and the same law for every measurable sequence maximizing globally with probability tending to one. |
| `exists_local_mle` | Constructs a measurable, consistent maximizing sequence on a closed ball around truth from the iid sample. |
| `local_mle` | Applies to every measurable selection maximizing with high probability on any sufficiently small compact neighborhood. |
| `mle_of_consistency` | Applies to a consistent, measurable sequence maximizing with high probability on a set containing a neighborhood of truth. |

All versions yield the same limit

$$
 (n^t\hat h_L,n^r\hat h_R)\Rightarrow(H_{1/t},H_{1/r}),
 \qquad H_{1/t}\perp H_{1/r}.
$$

The shapes can be fitted jointly. The conclusion covers the two endpoint
coordinates. The local ball depends on the true parameters. The theorem
requires neither a prescribed convergence rate nor a lower bound on
fitted clearance. It does not assert uniqueness for each sample.

### What Lean discharges

1. [cover_localize](../../lean/Asymptotics/Families/FKMLFractionalCover.lean)
   uses a polynomial net and a square-root likelihood bound. With high
   probability every candidate in $S$ within one log unit of truth or
   better satisfies $D=\|q-q_0\|\le K\sqrt{\log n/n}$.
2. `supported`, `both_scores` and `both_slices` derive strict sample support
   and both score equations from the same maximum. Differentiation uses
   [the inverse quantile](../../lean/Asymptotics/Families/FKMLFractionalDerivative.lean).
   The two slices share the fitted probabilities $u_i$ and $1-u_i$.
3. The [true endpoint score](../../lean/Asymptotics/Families/FKMLFractionalMean.lean)
   has mean zero. In true gap units subtract the centered pole
   $B=\beta(y^{-1}-E[1/y])$, where $\beta=1/t-1$. The remainder $F$ has
   [a moment of order above $1/t$](../../lean/Asymptotics/Families/FKMLFractionalIntegrable.lean),
   even when its variance is infinite. A [characteristic function bound](../../lean/Asymptotics/Families/FKMLFractionalMoment.lean)
   gives $\sum F_i=o_P(n^t)$ and $\sum B_i=o_P(n^{t+\delta})$ for every
   $\delta>0$.
4. Put $A=\beta((y+h)^{-1}-E[1/y])$ and let $e$ be the fitted score
   multiplied by a common factor. The [path comparison](../../lean/Asymptotics/Families/FKMLFractionalLocalization.lean)
   and [cutoff choice](../../lean/Asymptotics/Families/FKMLFractionalWindow.lean)
   yield $|e-A-F|\le n^{-\delta}|A-B|+n^{t-1-\delta}G$ on the window
   for some $\delta>0$ and integrable $G$. All $A_i-B_i$ have the same
   sign. Thus $\sum|A_i-B_i|=|\sum A_i-\sum B_i|$. Since $\sum e_i=0$,
   [absorb](../../lean/Asymptotics/Families/FKMLFractionalAbsorb.lean)
   moves the small multiple of $|\sum A_i|$ to the left. The resulting
   [residual](../../lean/Asymptotics/Families/FKMLFractionalResidual.lean)
   is $n^{-t}\sum A_i=o_P(1)$, as required on each side.

### How Lean discharges RegularChart

[regular_neighborhood](../../lean/Asymptotics/Families/FKMLFractionalChart.lean)
works for every open set containing truth inside one sufficiently small
ball. Its radius is existential. Each proof below uses both true shapes
strictly between $1/2$ and $1$.

**Affinity.** For a fixed trial probability $u$ evaluate the true CDF
at the trial quantile, obtaining $p$. Put $w=\sqrt{f_q/f_0}$ in true
probability coordinates. A [change of variables](../../lean/Asymptotics/Families/FKMLFractionalMass.lean)
gives $\int_0^p w^2\le u$, $\int_p^1 w^2\le 1-u$ and $\int_0^1 w^2\le1$.
The inequalities allow trial mass outside the true interval. The
[cutoff bound](../../lean/Asymptotics/Families/FKMLFractionalAffinity.lean)
gives $(p-u)^2\le 8(1-\int_0^1 w)$.

The [quantile derivatives](../../lean/Asymptotics/Families/FKMLFractionalProbe.lean)
detect every nonzero chart direction. At the left endpoint the singular
part of a directional derivative is $u^t(B+D\log u)$. It can agree
with a differentiable function at zero only when $B=D=0$. The
reflected argument separates the other shape. Together these identities
also force both endpoint displacements to vanish. If a quadratic
affinity bound failed, normalize a violating sequence of displacements
and pass to a convergent subsequence on the unit sphere. The cutoff
bound forces every probe derivative to vanish in the limiting direction,
contradicting its unit norm.

**Density envelope.** A uniform lower bound on quantile slope controls
the inverse clamped to $[0,1]$ even across a moving support boundary.
For $A=u^{1-a}$ and $B=(1-u)^{1-b}$ the density is $AB/(A+B)$ times
inverse scale. The [uniform Hölder bound](../../lean/Asymptotics/Families/FKMLFractionalHolder.lean)
therefore extends to the zero-density region. Taking square roots
halves the exponent. The resulting [root-ratio envelope](../../lean/Asymptotics/Families/FKMLFractionalEnvelope.lean)
is proportional to $1/\sqrt{f_0}$ and is integrable under truth.

**Fitted scores.** Write $y$ for the true gap and $v=y+h$ for the trial
gap. Multiply the fitted endpoint score by $\beta/[L(1/a-1)]$ so the
leading pole is $\beta/v$. The proof controls the product of gap and
score using [bounded coordinates](../../lean/Asymptotics/Families/FKMLFractionalPathShape.lean).
Changes in shape cost at most a constant times $D(1+|\log p|)$.
Changes of a positive gap are compared using $|x-y|/\max(x,y)$,
allowing arbitrarily different ratios.

* [Near the active edge](../../lean/Asymptotics/Families/FKMLFractionalPathNear.lean)
  compare the normalized scores at the original gap and integrate
  the [power-corrected score derivative](../../lean/Asymptotics/Families/FKMLFractionalPathDerivative.lean)
  along the gap segment. Its magnitude is bounded by
  $(24000/\eta)v^{\eta-2}$ on $0<v\le1/8$ for the chosen $\eta$.
* [Away from that edge](../../lean/Asymptotics/Families/FKMLFractionalPathFar.lean)
  reflection handles observations arbitrarily close to the other endpoint.
  The [integrable envelope](../../lean/Asymptotics/Families/FKMLFractionalPathAssembly.lean)
  includes $(1+|\log p|)/y$ and its reflected counterpart. The
  [paired estimate](../../lean/Asymptotics/Families/FKMLFractionalPath.lean)
  takes a common radius for the two orientations.

### Local and global scope

[compact_selection](../../lean/Asymptotics/Families/FKMLFractionalSelection.lean)
selects a maximizer of the continuous likelihood product on a compact
neighborhood and transfers the ordering to extended log likelihoods.
For any sufficiently small compact neighborhood of truth, localization
then proves consistency of every measurable maximizing selection.
The joint endpoint limit follows without assuming uniqueness.

In [global coordinates](../../lean/Asymptotics/Families/FKMLGlobalBase.lean)
the origin is the true left endpoint and the unit is $\sigma_0/t$.
The truth is $((1,t),t,r)$. Competitors have arbitrary location, positive
scale and shapes in $[-1,1]^2$. Shape zero uses the logarithmic limit.
A shape-one contact has density $1/(2\sigma)$.

1. [Normalization and identification](../../lean/Asymptotics/Families/FKMLGlobalMass.lean)
   give [strict Hellinger separation](../../lean/Asymptotics/Families/FKMLGlobalAffinity.lean)
   at each incorrect parameter.
2. [Joint upper semicontinuity](../../lean/Asymptotics/Families/FKMLGlobalUSC.lean)
   includes contacts. To take measurable local suprema of root ratios,
   [compact exclusion](../../lean/Asymptotics/Families/FKMLGlobalCompact.lean)
   uses the observation pair $(x,1/f_0(x))$. The true support is bounded.
3. A [uniform radial density bound](../../lean/Asymptotics/Families/FKMLGlobalRadial.lean)
   controls escaping locations and scales. For any open neighborhood of
   truth, [global consistency](../../lean/Asymptotics/Families/FKMLGlobalConsistency.lean)
   places **every** fit within one unit of the true total log likelihood
   or better inside that neighborhood with probability tending to one.
4. [Finite-sample attainment](../../lean/Asymptotics/Families/FKMLGlobalAttainment.lean)
   covers [ties below half](subsets.md#lean-coverage-of-existence), including
   any $n\ge3$ pairwise distinct observations. A uniform trial
   has positive likelihood. For distinct observations as $\sigma\downarrow0$, all but at most one
   factor are $O(\sigma)$, so the product is $O(\sigma^{n-2})$.
   Positive likelihood levels therefore stay away from zero scale.
   Large scale and escaping location also force the product to zero.
5. [Absence of ties](../../lean/Asymptotics/Families/FKMLGlobalDistinct.lean)
   holds almost surely for the entire iid observation sequence.
   The [measurable rule](../../lean/Asymptotics/Families/FKMLGlobalSelector.lean)
   selects a maximum whenever one exists. The [coordinate change](../../lean/Asymptotics/Families/FKMLGlobalBridge.lean)
   preserves the likelihood near truth, including zero likelihoods. This
   lets the global result use the local endpoint proof without uniqueness.

The fractional limit theorem uses consistency in probability. The separate
[strong consistency theorem](theory.md#strong-consistency-of-global-fits)
covers the entire closed square, all correct holds and vanishing average
log-likelihood tolerances. Contact and moving-shape truths remain outside these profile theorems.
