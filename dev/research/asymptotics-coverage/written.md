# The remaining written pointwise laws

19 December 2026 · [Full map](README.md) · [Row index](written.csv) · [Common proofs](pointwise-tools.md)

Of 842 global law rows, 840 point to Lean-labelled evidence under the
hypotheses of the cited theorems. The two remaining rows describe the same generalized beta ridge at upper shape one.
A row describes a truth and a fitting mask. Several rows can share one
experiment, and one row can contain exceptional truths. The index assigns
each row one primary proof route so that the counts add up.

The [two-endpoint results](two-endpoints.md) include the fractional
Tukey location estimator, the [three joint critical fits](two-endpoints.md#critical-tukey-global-laws),
the [four joint fractional fits](two-endpoints.md#fractional-tukey-global-laws)
and the [Laplace contact law](two-endpoints.md#tukey-contact-competition).
The [uniform alias law](two-endpoints.md#global-clearance-limit) completes
the 27 compatible Tukey estimator rows. The three other rows concern
incompatible truths.
The [two-endpoint beta laws](two-endpoints.md#nonstandard-beta-with-two-free-endpoints)
cover all pairs of held shapes at least one, including one or two
inclusive contacts on standardized support.

**All 15 tracked NIG estimator laws have Lean evidence.** The sixteenth
entry is incompatible because a finite held tilt excludes the Lévy
corner. The [boundary proofs](#nig-boundaries) also cover positive-rate
inverse Gaussian truth with location held, outside the original count.

**All 22 finite half-family rows now have Lean estimator laws.**
The last three hold [both moments](#global-fit-with-both-moments-held)
and estimate shape. The [half-Laplace case](#half-laplace-selection)
has a second-order law. The other nineteen comprise six rows with
[one moment held and shape free](#global-fit-with-one-moment-held), three
rows with [shape held](#global-fit-with-shape-held), three with
[mean and shape held](#global-fit-with-mean-and-shape-held), three with
[SD and shape held](#global-fit-with-sd-and-shape-held) and four all-free rows
at both [interior shape](#global-fit-with-interior-shape) and
[the lower bound](#global-fit-at-the-shape-bound).

Both [Bhattacharjee fits at uniform truth](#bhattacharjee-at-uniform-truth)
now have Lean laws for the estimates, gains and exact decisions. All
rows assigned to Gaussian endpoint smoothing have Lean evidence.
The [held-mean SGED law](#sged-with-mean-held-at-uniform-truth)
completes the five GED and SGED estimator laws at uniform truth.

The four [one-sided GB2 and Feller–Pareto laws](#gb2-and-fellerpareto-at-pareto-or-power-truth)
now have Lean proofs, including conditional limits of the original parameters.
The two [double Pareto fits](#gb2-and-fellerpareto-at-double-pareto-truth)
have a joint mixed-rate law and total gain over truth.

## Where to start

Each [index entry](written.csv) gives a written source relative to this
directory and one starting module under
[Asymptotics/Families](../../lean/Asymptotics/Families/). A starting
module can supply a chart, bounds, a related limit, or an argument to
adapt. Read the full evidence cell for companion proofs. The last column
below gives a target for assembly or further proof.

| Route | Rows | Shared argument and remaining decision |
|---|---:|---|
| `ridge` | 2 | The free-shape gamma row at upper shape one and the explicit ridge row share the same exponential truth. Selection, the product-rate CLT and the marginal Gumbel height are proved. The joint marked limit remains. |

Start with the [ridge likelihood](../evaluations/2026-12-13-genbeta-ridge.md).
At upper shape one, [the existing quotient theorem](../../lean/Asymptotics/Families/GenBetaSingularRidge.lean)
describes a fit restricted to the ridge. Freeing the upper shape adds a
score indexed by the log power. Lean proves [finite selection](../../lean/Asymptotics/Families/GenBetaRidgeSelection.lean)
with probability tending to one, strict comparison with both boundary
families and a [Gaussian product rate](../../lean/Asymptotics/Families/GenBetaRidgeProduct.lean).
The [ridge proof map](ridge.md) links selection to the
[Gumbel limit for the maximized log gain](extremes.md) and the remaining
[marked scan law](../evaluations/2026-12-13-genbeta-scan.md).

The [NIG guide](../evaluations/2026-12-13-nig-guide.md) explains why its
12 boundary rows require several arguments. All have Lean evidence.
The [smoothing theorem](../evaluations/2026-12-13-smoothing.md)
and the [two-piece half proof](../evaluations/2026-12-13-twopiece-half.md)
share the problem of exact support selection. Smoothing also requires
control of an infinite tail of marks.

## Generalized beta at gamma truth

Hold the endpoint $b$ fixed and observe iid $Y=\log(b/X)$ with gamma
shape $q_0>0$ and rate $r_0>0$. Write $a$ for power and $p$ for
lower shape. For $q_0\ne1$ the same Lean proof covers upper shape $q$
held at truth or estimated. The [global theorem](../../lean/Asymptotics/Families/GenBetaGammaGlobal.lean)
constructs measurable choices maximizing with probability tending to one.
It excludes distant finite and gamma fits and all feasible shifted
exponentials. The joint law applies to any measurable maximizing choices
with that probability, for both the full and gamma-restricted fit.

The coordinates are $r=pa+(q-1)a/2$, $q$ and $u=a^2$. Center
$(-Y,\log Y,(q_0-1)Y^2/24)$ to obtain the
[score](../../lean/Asymptotics/Families/GenBetaGammaScore.lean), let $J$ be its
covariance and take $Z\sim N(0,J)$. The root-$n$ limit maximizes
$Z^T h-h^T J h/2$ over $h_u\ge0$, with $h_q=0$ if held. Let $B$
be the restricted maximizer at $h_u=0$. The
[efficient direction](../../lean/Asymptotics/Families/GenBetaGammaAxis.lean)
$w$ has $w_u=1$, respects the hold and is $J$-orthogonal to the
restricted subspace. Write $d=w^TJw>0$ and $U=(Z^Tw)_+/d$.
Then the full limit is $B+Uw$. In the original coordinates,

$$
 n^{1/4}(\widehat a,\widehat{pa}-r_0)
 \Rightarrow (\sqrt U,-(q_0-1)\sqrt U/2).
$$

At zero power the product denotes the fitted gamma rate.
[Twice the gain](../../lean/Asymptotics/Families/GenBetaGammaGain.lean)
over the gamma fit tends to $dU^2$, a half point mass at zero and
half $\chi^2_1$. A [separate decision proof](../../lean/Asymptotics/Families/GenBetaGammaSelected.lean)
shows that the exact gamma flag agrees with the nonpositive efficient
sample score with probability tending to one. It converges jointly
with the estimates and gains to $1_{\{Z^Tw\le0\}}$. Thus each branch
has limiting probability $1/2$. On the finite branch the
[conditional law](../../lean/Asymptotics/Families/GenBetaGammaConditional.lean)
of $\widehat p/n^{1/4}$ tends to that of $r_0/\sqrt U$ given $U>0$.
The [profile score identity](../../lean/Asymptotics/Families/GenBetaGammaScoreFormula.lean)
gives the coefficient-of-variation comparison at rate $q/\bar Y$.
The full argument using fitted nuisance parameters and the uniqueness
claims are in the [written proof](../evaluations/2026-12-13-genbeta-gamma.md).

At $q_0=1$ the squared-power score vanishes. With $q$ held,
[only the product](../../lean/Asymptotics/Families/GenBetaUnitShapeLimit.lean)
is identified and its root-$n$ error tends to $N(0,r_0^2)$.
This completes the held row. With $q$ free, this truth is exactly the
[exponential ridge](../evaluations/2026-12-13-genbeta-ridge.md) in the
separate `shape2=1` row. One proof would finish both rows.

### Smaller endpoint

For the [shifted power law](../evaluations/2026-12-13-genbeta-power.md)
write $Y_i=c+X_i$, $c>0$, with exponential excesses of rate $r_0$.
For $0<p\le1$ and $e^{-ac}\le1/2$, the
[profile bounds](../../lean/Asymptotics/Families/GenBetaSoftProfile.lean)
compare the exact likelihood with the profiled left-gamma likelihood.
The explicit trial $q_*=np/\sum_i e^{-aY_i}$ loses at most
$3ne^{-ac}$ relative to the proxy, and no positive $q$ beats the proxy
by more than $2ne^{-ac}$. The error is
[uniformly](../../lean/Asymptotics/Families/GenBetaSoftWindow.lean)
$o(\tau)$ on bounded positive windows of $pa$ and $\tau=nr_0/a$.

For sufficiently large $a$ and $r_0/2\le pa\le1.01r_0$, the
[width bound](../../lean/Asymptotics/Families/GenBetaSoftWidths.lean)
puts the probability of any finite trial matching or beating the sharp
fit at the same rate with $\tau\notin(1,r_0M]$ at most $8400/(r_0M)$.
[Shape recovery](../../lean/Asymptotics/Families/GenBetaSoftRecovery.lean)
gives $q/q_*\to1$ for trials doing at least as well as $q_*$ as power
diverges with $p\le1$ and product bounded below.

The [global fit theorem](../../lean/Asymptotics/Families/GenBetaSoftResult.lean)
now supplies the missing localization and decision law. Its
[recovery lemma](../../lean/Asymptotics/Families/GenBetaSoftRecover.lean)
uses the empty region below $c$. Convergence of the log density above
$c$ pins down $pa$. Bounded power would then leave positive mass below
$c$. An [affinity gap](../../lean/Asymptotics/Families/GenBetaSoftAffinity.lean)
and [empirical comparison](../../lean/Asymptotics/Families/GenBetaSoftExclude.lean)
give this localization simultaneously for all competitive finite trials.
[Gamma competitors](../../lean/Asymptotics/Families/GenBetaSoftGamma.lean)
lose uniformly. The width gap and upper-shape bound give a
[compact search](../../lean/Asymptotics/Families/GenBetaSoftSearch.lean)
in $a,p,q/q_*$. It yields [measurable maximizing choices](../../lean/Asymptotics/Families/GenBetaSoftExist.lean)
with probability tending to one, with either tie preference.

Write $A=pa$, $\tau=nr_0/a$ and $\widehat c=\log q/a$ on the finite
branch. On the sharp branch use its fitted rate, zero width and
$\widehat c=\min_i Y_i$. Let $U_0=0$ and let $U_j$ for $j\ge1$ be
the successive arrivals of a unit-rate Poisson process. For $t>0$ put

$$
 B(t)=t\log\frac{t}{e^{1-\gamma}\sum_{j\ge0}e^{-U_j/t}},\qquad B(0)=0.
$$

Let $T$ maximize $B$, and take $E\sim\mathrm{Exp}(1)$ and $G\sim N(0,1)$
independently of each other and the arrivals. The
[joint estimator theorem](../../lean/Asymptotics/Families/GenBetaSoftLaw.lean)
gives, for every measurable choice maximizing with probability tending to one,

$$
 (\widehat\tau,nr_0(\widehat c-c),\sqrt n(\widehat A-r_0),1_{\{\widehat\tau=0\}})
 \Rightarrow (T,E+B(T)+(1-\gamma)T,-r_0 G,1_{\{T=0\}}).
$$

[Approximate maximization](../../lean/Asymptotics/Families/GenBetaSoftJoint.lean)
suffices to transfer the left gamma race. The [bulk comparison](../../lean/Asymptotics/Families/GenBetaSoftBulk.lean)
replaces the fitted inverse rate by the sample mean of excesses with
error $o_P(n^{-1/2})$. The [transition proof](../../lean/Asymptotics/Families/GenBetaSoftTransition.lean)
bounds the location error by the width times $|\log(q/q_*)|$.
[Conditional on finite selection](../../lean/Asymptotics/Families/GenBetaSoftConditional.lean)
the triple $(n\widehat p,\widehat a/n,\log\widehat q/n)$ tends to
$(T,r_0/T,cr_0/T)$ given $T>0$.

The [width law](../../lean/Asymptotics/Families/GenBetaSoftPositive.lean)
coincides with the scalar SGED optimizer law, giving $0<P(T=0)<1$.
[Opposite tie preferences](../../lean/Asymptotics/Families/GenBetaSoftProbability.lean)
have the same limiting decision probability. With probability tending
to one all winners therefore agree on the branch. The probability of
ordinary finite attainment for the original observations $b e^{-Y_i}$
tends to $1-P(T=0)$. When only the sharp branch wins, its value is
the unattained supremum over finite triples. Uniqueness within the
finite branch, the second-order rate correction, gain limits and the
numerical probability bounds remain in the [written proof](../evaluations/2026-12-13-genbeta-power.md).

### Smaller endpoint verification

The 21 targets below passed together. The axiom check of 88 public
theorems found only `propext`, `Classical.choice` and `Quot.sound`.
The GPD module now reuses the shared boundedness lemma in
[RelativeArgmax](../../lean/Asymptotics/Basic/RelativeArgmax.lean).

```sh
LEAN_NUM_THREADS=1 nice -n 10 taskset -c 1-3 python3 dev/tools/cloud-lean-check.py \
  Asymptotics.Families.GPDUnitProfile \
  Asymptotics.Families.GenBetaSoftAffinity \
  Asymptotics.Families.GenBetaSoftBounded \
  Asymptotics.Families.GenBetaSoftBox \
  Asymptotics.Families.GenBetaSoftBulk \
  Asymptotics.Families.GenBetaSoftConditional \
  Asymptotics.Families.GenBetaSoftExclude \
  Asymptotics.Families.GenBetaSoftExist \
  Asymptotics.Families.GenBetaSoftFit \
  Asymptotics.Families.GenBetaSoftGamma \
  Asymptotics.Families.GenBetaSoftJoint \
  Asymptotics.Families.GenBetaSoftLaw \
  Asymptotics.Families.GenBetaSoftLocal \
  Asymptotics.Families.GenBetaSoftPositive \
  Asymptotics.Families.GenBetaSoftProbability \
  Asymptotics.Families.GenBetaSoftRecover \
  Asymptotics.Families.GenBetaSoftResult \
  Asymptotics.Families.GenBetaSoftSearch \
  Asymptotics.Families.GenBetaSoftSharp \
  Asymptotics.Families.GenBetaSoftTransfer \
  Asymptotics.Families.GenBetaSoftTransition
```

### Generalized beta verification

The following check covers the gamma face.

All 40 targeted modules passed together. The axiom check of 172 public
theorem declarations found only `propext`, `Classical.choice` and `Quot.sound`.

```sh
LEAN_NUM_THREADS=1 nice -n 10 taskset -c 1-3 python3 dev/tools/cloud-lean-check.py \
  Asymptotics.Families.GenBetaFixedEmpiricalBound \
  Asymptotics.Families.NormalizedFaceMean \
  Asymptotics.Families.CenteredLogNormalizer \
  Asymptotics.Families.GenBetaGammaAffinity \
  Asymptotics.Families.GenBetaGammaAxis \
  Asymptotics.Families.GenBetaGammaChange \
  Asymptotics.Families.GenBetaGammaChord \
  Asymptotics.Families.GenBetaGammaChordEnvelope \
  Asymptotics.Families.GenBetaGammaChordRaw \
  Asymptotics.Families.GenBetaGammaConditional \
  Asymptotics.Families.GenBetaGammaDensity \
  Asymptotics.Families.GenBetaGammaEmpirical \
  Asymptotics.Families.GenBetaGammaEnvelope \
  Asymptotics.Families.GenBetaGammaExclude \
  Asymptotics.Families.GenBetaGammaExist \
  Asymptotics.Families.GenBetaGammaExpansion \
  Asymptotics.Families.GenBetaGammaFaceApprox \
  Asymptotics.Families.GenBetaGammaGain \
  Asymptotics.Families.GenBetaGammaGap \
  Asymptotics.Families.GenBetaGammaGaussian \
  Asymptotics.Families.GenBetaGammaGlobal \
  Asymptotics.Families.GenBetaGammaJoint \
  Asymptotics.Families.GenBetaGammaLogChord \
  Asymptotics.Families.GenBetaGammaMean \
  Asymptotics.Families.GenBetaGammaRecover \
  Asymptotics.Families.GenBetaGammaReport \
  Asymptotics.Families.GenBetaGammaResidual \
  Asymptotics.Families.GenBetaGammaScore \
  Asymptotics.Families.GenBetaGammaScoreFormula \
  Asymptotics.Families.GenBetaGammaSelected \
  Asymptotics.Families.GenBetaGammaShift \
  Asymptotics.Families.GenBetaGammaSteps \
  Asymptotics.Families.GenBetaGammaTilt \
  Asymptotics.Families.GenBetaGammaWindow \
  Asymptotics.Families.GenBetaSinh \
  Asymptotics.Families.GenBetaSinhChord \
  Asymptotics.Families.GenBetaSoftProfile \
  Asymptotics.Families.GenBetaSoftRecovery \
  Asymptotics.Families.GenBetaSoftWidths \
  Asymptotics.Families.GenBetaSoftWindow
```

## Skew-t at skew-normal truth

Write $t=1/\nu\in[0,1]$. The restricted fit sets $t=0$ and re-estimates
location, scale and slant. Both fits include infinite slants in the closure.
For every finite true slant, including zero, and every positive scale,
[SkewTFaceFit](../../lean/Asymptotics/Families/SkewTFaceFit.lean)
constructs measurable global maximizers almost surely for each $n\ge3$.
[SkewTFaceConfine.localize](../../lean/Asymptotics/Families/SkewTFaceConfine.lean)
puts all winners in any fixed neighborhood of the truth with probability
tending to one. It even allows a sufficiently small positive shortfall
per observation from the log likelihood at truth. The compact separation
step uses [square roots of likelihood ratios](../../lean/Asymptotics/Confine/PositiveTruth.lean)
so that a competing density can vanish.

**Nonzero true slant.** [SkewTFace.joint_law](../../lean/Asymptotics/Families/SkewTFaceJoint.lean)
gives the joint limit of the normalized score, both root-$n$ parameter
errors and both negative log gains over truth. The two estimators project
the same Gaussian vector in the information metric onto the half-space
and its boundary. The general [Face.peeling_nested](../../lean/Asymptotics/Families/FacePeelingJoint.lean)
theorem uses a single likelihood expansion for both fits. In particular,
for the optimized total log likelihoods, `lr_law` gives
$$
  2(\ell_{\rm full}-\ell_{\rm face})\ \Rightarrow\
  (\max\{0,Z\})^2,\qquad Z\sim N(0,1).
$$
**Exact selection.** Weak convergence alone gives the upper bound
$1/2$ on the limiting probability of a skew-normal winner. Positive
gains shrinking to zero could contribute to the atom. The additional
[selection theorems](../../lean/Asymptotics/Families/SkewTFaceSelection.lean)
prove that the full mass comes from exact selection. Write $Z_n$ for
the normalized score at truth, $I$ for the information matrix and
$w=I^{-1}e_4$. With probability tending to one, **every global winner**
obeys the same rule,
$$
  \hat t=0\ \Longleftrightarrow\ \langle Z_n,w\rangle\le0,\qquad
  \hat t>0\ \Longleftrightarrow\ \langle Z_n,w\rangle>0.
$$
The proof compares a selector preferring finite degrees of freedom
with one preferring the face. Both follow the score sign, so ties
between branches have vanishing probability. Each branch has limiting
probability $1/2$, even counting ties toward both. This leaves open
uniqueness within a branch in Lean.

**Why the sign decides.** The [curvature theorem](../../lean/Asymptotics/Families/SkewTFaceCurvature.lean)
holds for any fixed direction $w$, including at zero slant. For nearby
$q$ and feasible small steps $0<b\le a$, the one-observation log
density satisfies
$$
 b[\ell_x(q)-\ell_x(q+aw)]+a[\ell_x(q)-\ell_x(q-bw)]
 \le ba^2 B(x),\qquad E B(X)<\infty .
$$
At a maximum the total loss for the outward step $b$ is nonnegative,
even if the step has to be extremely short. Summing and dividing by
$b$ bounds the loss for the inward step $a=c/\sqrt n$ by a constant
times $c^2$ with high probability. A sufficiently negative efficient
score would force a loss of order $c$ by the local expansion. The
[sign argument](../../lean/Asymptotics/Face/SelectionStep.lean) thus
rules out an interior maximum, however close to the face.

The delicate term is the moving Student CDF. Translate each integration
variable to keep the upper endpoint fixed. The [three normalized kernels](../../lean/Asymptotics/Face/IntegralChord.lean)
each integrate to one, so applying $\log u\le u-1$ makes the extra
terms cancel after integration. To control the remaining error, let
$k_s$ be the Student density at reciprocal degrees of freedom $s$.
For every positive integer $N$ and $0\le s\le1/(2N)$,
$$
   k_s(y)(2N+y^2)^N
$$
is nonincreasing in $y^2$. This [relative tail estimate](../../lean/Asymptotics/Families/StudentConditionalTail.lean)
controls the conditional moments even far into a tail. We choose $N$
after finding the polynomial degree in the [translated kernel expansion](../../lean/Asymptotics/Families/SkewTFaceLines.lean).

**Zero true slant.** At a normal truth $N(\mu,\sigma^2)$, write $Z_3,Z_4$
for independent standard normals, $b=\sqrt{2/\pi}$ and
$A=\sqrt[3]{\sqrt6 Z_3/[b(2b^2-1)]}$. The cube root is real.
[SkewTSym.selected_law](../../lean/Asymptotics/Families/SkewTSymSelected.lean)
gives the joint law for any measurable choices of the two global
maximizers, allowing failure on events of vanishing probability.
The full fit has the following physical limits.

$$
\left(
 n^{1/6}\frac{\hat\xi-\mu}{\sigma},\
 n^{1/3}\left(\frac{\hat\omega}{\sigma}-1\right),\
 n^{1/6}\hat\alpha,\ \sqrt n\,\hat t,\ \mathbf1_{\{\hat t=0\}}
\right)
\ \Rightarrow\
\left(-bA,\ b^2 A^2/2,\ A,\ \sqrt{2/3}\,(Z_4)_+,\ \mathbf1_{\{Z_4\le0\}}\right).
$$

The restricted fit shares the first three limits. The joint report
also includes the normalized score, the two fits in centered coordinates
and their negative log gains over truth. In the [Lean chart](../../lean/Asymptotics/Families/SkewTSymFit.lean)
the adjusted scale is relative skew-normal standard deviation minus one
plus $t$. The skewness coordinate is $(4-\pi)\tau^3/2$, where
$\tau=b\alpha/\sqrt{1+(1-b^2)\alpha^2}$. These coordinates give information
$\operatorname{diag}(1,2,1/6,3/2)$. The [two projections](../../lean/Asymptotics/Families/SkewTSymProjection.lean)
differ only in the last coordinate. Twice the gain over the restricted
fit converges to $(Z_4)_+^2$, an equal mixture of a point mass at zero
and $\chi^2_1$.

**Which branch wins?** Compute the central moments $M_j$ with divisor $n$.
With probability tending to one, **every** global maximizer has finite
degrees of freedom exactly when $M_4/M_2^2>3$. Otherwise all select the
skew-normal face. Each event has limiting probability one half.
[SkewTSym.kurtosis_test, half_laws and likelihood_ratio](../../lean/Asymptotics/Families/SkewTSymResult.lean)
apply directly to the observed data. The [written calculation](../evaluations/2026-12-14-st-normal.md)
also discusses uniqueness within the winning branch and a finer
correction to the kurtosis comparison. Those claims remain written.

**Why the singularity is manageable.** The inverse cubic chart has
unbounded derivative at symmetry. The [remainder identity](../../lean/Asymptotics/Families/SkewTSymSplit.lean)
separates the skew-normal remainder from $t$ times a difference of
likelihood slopes in the physical parameters. For that second term,
continuity of the chart suffices. A [half-Hölder bound](../../lean/Asymptotics/Families/SkewTSymQuotient.lean)
and [tenth moments](../../lean/Asymptotics/Families/TenthChaining.lean)
give a fifth power of distance, enough for a four-dimensional index.
Together with the [mean expansion](../../lean/Asymptotics/Families/SkewTSymMean.lean)
this yields the [uniform local likelihood approximation](../../lean/Asymptotics/Families/SkewTSymExpansion.lean).

A physical step in $t$ also changes adjusted scale. The
[oblique chord argument](../../lean/Asymptotics/Families/SkewTSymSelectionStep.lean)
uses orthogonality to control that extra component. It proves exact
selection from the sign of the fourth Hermite score. This score equals
$-45$ times the Bhattacharjee fourth-order score, so the same
[empirical kurtosis comparison](../../lean/Asymptotics/Families/SkewTSymKurtosis.lean)
applies with reversed sign. [Face.joint_of_sign](../../lean/Asymptotics/Face/JointDecision.lean)
adjoins the indicator to the joint law whenever the deciding score is
continuous in the report and its limit gives zero probability to ties.

### Symmetric skew-t verification

The 30 targeted modules passed together. The axiom check of 151 public
theorem declarations found only `propext`, `Classical.choice` and `Quot.sound`.

```sh
LEAN_NUM_THREADS=1 nice -n 10 taskset -c 0-3 python3 dev/tools/cloud-lean-check.py \
  Asymptotics.Families.SkewTFaceSelection \
  Asymptotics.Chaining.PowerModulus \
  Asymptotics.Face.JointDecision \
  Asymptotics.Families.HalfHolderModulus \
  Asymptotics.Families.SkewTFaceTieRules \
  Asymptotics.Families.SkewTSymAffine \
  Asymptotics.Families.SkewTSymChart \
  Asymptotics.Families.SkewTSymExpansion \
  Asymptotics.Families.SkewTSymFit \
  Asymptotics.Families.SkewTSymJoint \
  Asymptotics.Families.SkewTSymKurtosis \
  Asymptotics.Families.SkewTSymMean \
  Asymptotics.Families.SkewTSymMeanBound \
  Asymptotics.Families.SkewTSymMeanChart \
  Asymptotics.Families.SkewTSymProjection \
  Asymptotics.Families.SkewTSymQuotient \
  Asymptotics.Families.SkewTSymQuotientBound \
  Asymptotics.Families.SkewTSymReport \
  Asymptotics.Families.SkewTSymResult \
  Asymptotics.Families.SkewTSymSelected \
  Asymptotics.Families.SkewTSymSelection \
  Asymptotics.Families.SkewTSymSelectionStep \
  Asymptotics.Families.SkewTSymSplit \
  Asymptotics.Families.SkewTSymStochastic \
  Asymptotics.Families.SkewTSymTaylor \
  Asymptotics.Families.SkewTSymTaylorEnvelope \
  Asymptotics.Families.SkewTSymTaylorIntegral \
  Asymptotics.Families.SkewTSymTaylorKernel \
  Asymptotics.Families.TenthChaining \
  Asymptotics.Families.TenthMoment
```

### Skew-t verification

Both targeted builds passed. The audits of 62 and 48 theorem declarations
found only `propext`, `Classical.choice` and `Quot.sound`.

```sh
LEAN_NUM_THREADS=1 nice -n 10 taskset -c 0-3 python3 dev/tools/cloud-lean-check.py \
  Asymptotics.Confine.PositiveTruth \
  Asymptotics.Families.SkewTFaceChart \
  Asymptotics.Families.SkewTFaceSeparation \
  Asymptotics.Families.SkewTFaceConfine \
  Asymptotics.Families.NonsmoothFaceLimit \
  Asymptotics.Families.Supp3STDirectLip \
  Asymptotics.Families.FacePeelingJoint \
  Asymptotics.Families.SkewTFaceFit \
  Asymptotics.Families.SkewTFaceDirect \
  Asymptotics.Families.SkewTFaceJoint \
  Asymptotics.Families.Supp3STSymmetric \
  Asymptotics.Face.SelectionStep \
  Asymptotics.Face.SelectionChord \
  Asymptotics.Families.SkewTFaceDecision

LEAN_NUM_THREADS=1 nice -n 10 taskset -c 0-3 python3 dev/tools/cloud-lean-check.py \
  Asymptotics.Face.PolynomialJet \
  Asymptotics.Face.IntegralChord \
  Asymptotics.Families.StudentKernelCurvature \
  Asymptotics.Families.StudentConditionalTail \
  Asymptotics.Families.StudentCDFChord \
  Asymptotics.Families.SkewTFaceLines \
  Asymptotics.Families.SkewTFaceCurvature \
  Asymptotics.Families.SkewTFaceSelection
```

## Huber likelihood windows

Both **global fits with all three parameters free** have Lean proofs.
For a standardized sample, let $(U,M)$ be the unique maximizing width
and the maximum of the drifted Gaussian curve on $[0,\infty)$. Both
are strictly positive almost surely. The table below applies to global
fits with $(U,M)$ in place of $(U_T,M_T)$. Gain is the total log
likelihood difference from the best fit on the true face.

* At Laplace truth, [HuberCore.result](../../lean/Asymptotics/Families/HuberCoreResult.lean)
  gives the squared cutoff law. [HuberCore.physical_result](../../lean/Asymptotics/Families/HuberCorePhysical.lean)
  gives the same $\sqrt U$ limit for both $n^{1/6}\hat\epsilon$ and
  $n^{1/6}\hat\sigma$, jointly with gain and the nuisance errors.
* At normal truth, [HuberTail.result](../../lean/Asymptotics/Families/HuberTailResult.lean)
  gives the fitted shift $-3\log U$, gain and nuisance errors. The
  [reference sequence](../../lean/Asymptotics/Families/HuberTailBase.lean)
  solves $n\phi(b_n)=b_n^5$ with $b_n>0$ for $n>0$.

Both proofs construct measurable choices and apply to every such choice
winning on the closed chart with probability tending to one. With
probability tending to one every winner is interior and the original
likelihood attains its maximum (`physical_winners`, `physical_attained`).
Finite-sample uniqueness and the finer normal corrections remain written.

### From fixed windows to the global maximum

A trial within any fixed total log likelihood loss of truth must stay
in a bounded width window with arbitrarily high probability. The
bounds apply simultaneously to all location and scale refits.

* [HuberCore.global_rates](../../lean/Asymptotics/Families/HuberCoreEscape.lean)
  controls $n(m^2+(s-1)^2+\epsilon^6)$, where $s$ is effective scale.
  The deterministic loss absorbs the empirical fluctuations on successive
  ranges of this quantity.
* [HuberTail.global_rates](../../lean/Asymptotics/Families/HuberTailGlobalRates.lean)
  bounds the shift from below. The loss for a large cutoff $a$ is of
  order $n\phi(a)/a^5$. This grows as the shift moves left. The
  [mixed term bound](../../lean/Asymptotics/Families/HuberTailMixedBound.lean)
  pays for the effect of nuisance refitting with part of that loss and
  the quadratic loss in the normal likelihood.

[HuberHalfLine](../../lean/Asymptotics/Families/HuberHalfLine.lean)
combines consistent window laws and proves that the limiting maximizer
is finite, positive and unique. [HuberHalfStability](../../lean/Asymptotics/Families/HuberHalfStability.lean)
then transfers the maximizing width and gain jointly with an independent
Gaussian vector. The same transfer handles both endpoints.

### Fixed cutoff windows

[HuberWindowFit](../../lean/Asymptotics/Families/HuberWindowFit.lean)
allows all locations and all positive scales on each fixed cutoff window.
In standardized coordinates the two versions of `window_fit` give the
joint law of the fitted cutoff, gain over the best unrestricted face,
and fitted nuisance errors. Write $u$ for the width coordinate and
$(U_T,M_T)$ for the maximizing width and maximum of the limiting
drifted Gaussian curve on $[0,T]$. The third column gives the limit
of the first two reported quantities. The last column gives the
independent limit of the root-$n$ location and scale errors.

| Truth | Width $u$ | Cutoff statistic and gain | Nuisance estimates |
|---|---|---|---|
| Laplace | $n^{1/3}\epsilon^2$ | $(\sqrt{U_T},M_T)$ for $n^{1/6}\hat\epsilon$ and gain | $N(0,I_2)$ using effective scale $\sigma/\epsilon$ |
| Normal | $e^{-t/3}$, $t=b_n(\epsilon-b_n)$ | $(-3\log U_T,M_T)$ for fitted shift and gain | $N(0,\operatorname{diag}(1,1/2))$ using ordinary scale |

[HuberWindowLaw](../../lean/Asymptotics/Families/HuberWindowLaw.lean)
gives existence of a measurable choice maximizing with probability
tending to one, and the limit for **every** such choice. The continuous
profile agrees with the unrestricted profile at all cutoffs simultaneously
with probability tending to one. On exceptional samples the construction
uses the rectangle $[-1,1]\times[1/2,3/2]$. At the exact normal decision
the reported shift is set to zero.

The reason refitting works uniformly is that subtracting the likelihood
at the true location and scale **at the same cutoff** removes the whole
cutoff term from the local expansion. At each cutoff the standardized
loss is convex. [HuberWindowBarrier](../../lean/Asymptotics/Families/HuberWindowBarrier.lean)
therefore applies one root-$n$ bound to all competitive nuisance pairs,
using the inverse-scale argument below.
[HuberWindowRefit](../../lean/Asymptotics/Families/HuberWindowRefit.lean)
then compares every maximizing pair with the feasible quadratic optimum
$I^{-1}Z_n$. The quadratic loss from moving away is at least half the
squared distance, giving uniform $o_P(1)$ error on the root-$n$ scale.

[HuberWindowGap](../../lean/Asymptotics/Families/HuberWindowGap.lean)
also rules out near-maximizers at the true face. For every $T>0$ and
failure probability $\eta>0$, some $\delta>0$ works for all sufficiently
large $n$. The outer probability that **any** trial with $u\le\delta$
comes within $\delta$ log likelihood units of the window optimum is
below $\eta$. This includes the exact face and arbitrary nuisance
parameters. In the normal chart this excludes the large positive
shift tail. The global bounds above control the other end.

### Fixed nuisance benchmarks

* At [Laplace truth](../evaluations/2026-12-14-huber-laplace.md),
  [HuberCoreFit](../../lean/Asymptotics/Families/HuberCoreFit.lean)
  gives the joint limit of the fitted cutoff and gain over truth on
  $0\le n^{1/3}\epsilon^2\le T$. The limit has a unique maximizer and
  a strictly positive maximum for each fixed $T>0$.
* At [normal truth](../evaluations/2026-12-14-huber-normal.md),
  [HuberTailFit](../../lean/Asymptotics/Families/HuberTailFit.lean)
  gives the joint limit of the maximizing shift $t=b_n(\epsilon-b_n)$
  and gain over truth for $t\in[A,\infty]$ at every fixed $A$.
  The exact normal face is included. A finite cutoff beats the specified
  truth with probability tending to one.

### Refitting location and scale

[HuberProfileFit](../../lean/Asymptotics/Families/HuberProfileFit.lean)
gives the joint limit of the fitted cutoff, the gain and the normalized
location and scale scores. In each of `HuberCore` and `HuberTail` there
are two versions.

* `plugin_limit` uses the same measurable location and scale estimates
  throughout the window. Their root-$n$ errors must be tight. They may
  depend on the same sample as the cutoff.
* `profiled_limit` reoptimizes location and scale at every cutoff,
  including the face. Use the same deterministic nonempty compact set
  $K_n$ at every cutoff, with positive scales. In standardized units it
  must eventually lie in $|m|,|s-1|\le R/\sqrt n$ for some fixed $R$.
  Here $s$ denotes effective scale $\sigma/\epsilon$ at the Laplace
  end and ordinary scale at the normal end.

In both versions the cutoff and gain retain their fixed-nuisance limit.
The gain is now relative to the corresponding plug-in or profiled face.
The probability that no cutoff improves on that face tends to zero.
The result allows any measurable cutoff choice maximizing with probability
tending to one. The limiting score vector is independent of the whole
limiting gain curve. Its covariance is $I_2$ at Laplace truth and
$\operatorname{diag}(1,2)$ at normal truth. These are score covariances.
A restricted nuisance maximizer can hit the boundary of $K_n$.

[HuberJointExpansion](../../lean/Asymptotics/Families/HuberJointExpansion.lean)
explains the cancellation. Uniformly over the cutoff window and bounded
root-$n$ perturbations $v$, the joint log likelihood gain over truth is
$$
 G_n(u)+v^\top Z_n-\tfrac12 v^\top I v+o_P(1).
$$
The same random quadratic appears at the face, where $G_n(0)=0$.
Its maximum cancels when forming the profile gain. The direct
[profile comparison](../../lean/Asymptotics/Families/HuberProfile.lean)
only needs the uniform change in $G_n$ under refitting.

[HuberRareScore](../../lean/Asymptotics/Families/HuberRareScore.lean)
and [HuberRarePath](../../lean/Asymptotics/Families/HuberRarePath.lean)
give a separate sufficient condition for independence. If a single
observation contributes $D_n$ to a path evaluation, it suffices that
$\sqrt n D_n\to0$ almost everywhere and $n E D_n^2$ converges to a finite
limit, given the marginal limits and square integrability. This makes
$E|\sqrt n D_n S|\to0$ for every fixed square-integrable score $S$.
The proof passes through finite linear combinations to the continuous
path and the full score vector.

### Beating the unrestricted face

[HuberBeatFace](../../lean/Asymptotics/Families/HuberBeatFace.lean)
proves `beat_fitted_face` at **both** endpoints. With probability tending
to one, the maximum over the entire true face is attained and a finite
Huber trial in the specified window beats it strictly. This comparison
allows every location and every positive scale on the face.

[HuberFaceBarrier](../../lean/Asymptotics/Families/HuberFaceBarrier.lean)
explains how the compact comparison suffices. On the event
$\|Z_n\|\le B$, take a box of radius $(2B+2)/\sqrt n$ in both nuisance
coordinates. When the uniform quadratic approximation error is below
one, every point on the boundary loses to truth. A more distant face
fit competitive with truth would give a competitive point on that
boundary. Indeed, the physical segment from $(0,1)$ to $(m,s)$ has
scale $d=1+t(s-1)$, and its standardized residual is the mixture of
the endpoint residuals with weights $(1-t)/d$ and $ts/d$. Convexity
of the loss and concavity of log inverse scale give the comparison.
Score tightness then removes the bound on $B$ in probability.

### Gaussian path and maximization

[HuberTailFunctional](../../lean/Asymptotics/Families/HuberTailFunctional.lean)
extends the compact Gaussian convergence argument to unbounded contributions.
Pointwise third absolute moments control finite projections. A uniform
second moment bound on increments gives tightness. For Huber the key
estimate in $u=e^{-t/3}$ is
$nE[(B_n(v)-B_n(u))^2]\le C_A(v-u)^2$, where $B_n$ is the single-observation
tail bump. For $0\le u\le v/2$ the second moment at $v$ suffices. For
$v/2<u\le v$ the cutoff difference is at most $6(v-u)/(vb_n)$, and
the first moment of the bump at $v$ controls the squared increment.

[HuberGaussianWindow](../../lean/Asymptotics/Families/HuberGaussianWindow.lean)
isolates the compact maximization step. For a continuous centered Gaussian
process with variance $ju^3$, strict increase of covariance with the
right endpoint gives uniqueness under continuous drift. Decorrelation
along a sequence approaching zero gives positive excursions arbitrarily
near zero under drift $-ju^3/2$. The Laplace application verifies these
conditions with $j=1/20$. The
[normal application](../../lean/Asymptotics/Families/HuberTailGeometry.lean)
verifies the same conditions with $j=12$.

Run the following from the repository root to check the Lean modules.

```bash
LEAN_NUM_THREADS=1 nice -n 10 python3 dev/tools/cloud-lean-check.py \
  Asymptotics.Families.Huber{CoreKernel,CoreProcess,CoreLikelihood,CoreCovariance,GaussianWindow,CoreFit} \
  Asymptotics.Families.Huber{TailProduct,TailCovariance,TailCLT,TailFDD,TailVector} \
  Asymptotics.Families.HuberTail{Base,Width,Increment,Row,Functional,Process,Moment,Drift,Geometry,Likelihood,Fit} \
  Asymptotics.Families.Huber{RareScore,RarePath,FaceScore,CoreJoint,TailJoint} \
  Asymptotics.Families.Huber{CoreRefitMoment,CoreRefitShift,CoreRefit,CorePlug,TailRefit} \
  Asymptotics.Families.Huber{NormalLAN,LaplaceLAN,JointExpansion} \
  Asymptotics.Families.Huber{Profile,CoreProfile,TailProfile,ProfileLimit,ProfileFit} \
  Asymptotics.Families.Huber{FaceBarrier,BeatFace} \
  Asymptotics.Families.Huber{CoreSlice,TailSlice,NuisanceArgmax} \
  Asymptotics.Families.HuberWindow{Barrier,Refit,Select,Choice,Law,Gap,Fit}

LEAN_NUM_THREADS=1 nice -n 10 python3 dev/tools/cloud-lean-check.py \
  Asymptotics.Families.Huber{CoreBalance,CoreChoice,CoreEnvelope,CoreEscape,CoreGlobalFit} \
  Asymptotics.Families.Huber{CoreHalfLine,CoreMatch,CoreNested,CorePhysical,CoreResult} \
  Asymptotics.Families.Huber{CoreShell,CoreShellChart,CoreShellMean,HalfLine,HalfStability} \
  Asymptotics.Families.Huber{SharpBound,TailChart,TailChoice,TailEscape,TailGlobalFit} \
  Asymptotics.Families.Huber{TailGlobalRates,TailHalfLine,TailMatch,TailMixed,TailMixedBound} \
  Asymptotics.Families.Huber{TailNested,TailResult,TailShell,TailShellDrift,TailShellMoment}
```

## Smoothing, minima and knots in Lean

Four double Pareto rows, three half-t rows, the translated exponential
EMG row, both skew-normal orientations, four skew-t half laws, both
Bhattacharjee fits at uniform truth and the five [Pareto IV and transformed
gamma rows](#pareto-iv-and-transformed-gamma) now have Lean evidence.
The main question is how to pass from convergence at fixed trials to what
**every** maximizing choice does, including the event of selecting a face exactly.

### Hard support versus smoothing

The [window theorem](../../lean/Asymptotics/Basic/SmoothingWinner.lean)
centres at the optimal hard fit and measures gain relative to it.
Confine every competitive smooth fit to a compact set of positive widths.
Then continuity on that set gives sample attainment. Moving-trial convergence
there and recovery at fixed smooth trials imply attainment in the limit.
With a unique limiting winner, `Window.all_winners` gives eventual agreement
on the exact hard decision and convergence of index and gain simultaneously
over all maximizers. This permits changing feasible sets.

Four arguments supply inputs to this theorem.

* [Uniform summation](../../lean/Asymptotics/Basic/SmoothingPenalty.lean)
  controls moving finite arrays on compact positive-width sets by the
  integral test, given an affine lower bound on depths.
* [Small widths](../../lean/Asymptotics/Basic/SmoothingGap.lean) lose to
  hard support under a first-mark penalty and a slope bound.
* [Single-edge confinement](../../lean/Asymptotics/Basic/SmoothingGapWindow.lean)
  uses convexity. For ordered depths bounded above by $A+Bi$, pair the
  first $m$ marks in reverse order. When each midpoint is at most the
  displacement $d$, their average penalty is at least $\psi(0)$ regardless
  of width. Taking $m$ near $2(d-A)/B$ defeats a gain bounded by $bd$
  when $bB<2\psi(0)$ and enough ranks are available. A fixed block
  then bounds width. This sufficient condition is stronger than the
  integral condition in the written theorem.
* [Uniqueness](../../lean/Asymptotics/Basic/SmoothingUnique.lean)
  follows from equality of the slopes of winning trials under single-mark
  variation, given the measurable envelope and identifying kernel hypotheses.
  The [pair construction](../../lean/Asymptotics/Basic/SmoothingUniquePair.lean)
  moves one arrival by varying two adjacent absolutely continuous iid spacings.

### Normal convolution decisions

At any normal truth with positive SD, the [EMG](../../lean/Asymptotics/Families/EMGNormalJointPhysical.lean)
and [Bhattacharjee](../../lean/Asymptotics/Families/BhattNormalJointReport.lean)
laws apply to every measurable closed fit that succeeds with probability
tending to one. Both include a measurable choice. The [EMG rule](../../lean/Asymptotics/Families/EMGNormalJointRule.lean)
uses only the observations. For Bhattacharjee the centre can also be held
at its true value. See the [written proof](../evaluations/2026-12-13-normal-convolutions.md)
for the additional uniqueness and gain over fully specified truth.

| Fit | Normal wins with probability tending to one on this event | Consequence |
|---|---|---|
| EMG | Negative sample skewness | The fitted normal is an unattained supremum of finite EMG likelihoods. |
| Bhattacharjee, mean free | Positive sample excess kurtosis | The fitted normal is a member with zero half-width. |
| Bhattacharjee, mean held | Positive excess kurtosis about the held mean | The same decision holds with the centre fixed. |

Each sign has limiting probability one half. The [score CLT](../../lean/Asymptotics/Families/EMGNormalMomentsLaw.lean)
has diagonal covariance $(1,2,2/3,1/1350)$ for the location, scale,
cubic and quartic scores. [Replacing the true moments by fitted moments](../../lean/Asymptotics/Families/EMGNormalMomentsSign.lean)
changes the decisions with probability tending to zero.
On the **same standard normal sample**, each pair of decisions for EMG
and Bhattacharjee has [limiting probability one quarter](../../lean/Asymptotics/Families/NormalFacePair.lean).
This is joint convergence of two sign decisions. The estimators also
share the Gaussian scale fluctuation.

**The joint law.** In true SD units let $Z$ be the standardized shape
score in the limit and $I$ its unstandardized information. Put
$T=(\max(Z,0)/\sqrt I)^{1/k}$. The [joint approximation](../../lean/Asymptotics/Families/NormalFaceApprox.lean)
and [Gaussian limit](../../lean/Asymptotics/Families/NormalFaceLimit.lean)
give the fitted mean and total SD at root-$n$ scale together with the
width, normal decision and twice the gain over the fitted normal.
The last three have limit
$(T,\mathbf1_{\{Z\le0\}},\max(Z,0)^2)$ after scaling width by
$n^{1/(2k)}$. [The gain law](../../lean/Asymptotics/Families/NormalFaceLimitGain.lean)
puts half the mass at zero and half on a squared standard normal.
[Transforming back](../../lean/Asymptotics/Families/NormalFaceLimitScale.lean)
also gives the following component SD errors.

| Model | $k$ | $I$ | Scaled width | Gaussian component SD error in true SD units |
|---|---:|---:|---|---|
| EMG | 3 | $2/3$ | $n^{1/6}/(s_0\hat\lambda)$ | $n^{1/3}(\hat\sigma/s_0-1)\Rightarrow-T^2/2$ |
| Bhattacharjee | 4 | $1/1350$ | $n^{1/8}\hat a/s_0$ | $n^{1/4}(\hat\sigma/s_0-1)\Rightarrow-T^2/6$ |

After removing this leading squared-width contribution, the corrected
root-$n$ limit equals the total SD fluctuation for EMG. Bhattacharjee
retains an additional $-T^4/72$ term.

**Why an exact decision is possible.** Let $d$ be the distance of the
trial mean and SD from the fitted normal moments, $r$ a bound on empirical
moment errors, and $u$ the first detectable power of the width ratio.
The [normal loss](../../lean/Asymptotics/Families/NormalFaceFit.lean)
is at least $c d^2$ in a fixed neighbourhood. The extra average gain over
the normal at the same trial moments is
$$
  u(z-bu)+R,\qquad |R|\leq \epsilon u(r+d+u).
$$
Here $z$ is the empirical shape score, $2b$ is its information, and
$\epsilon$ can be made arbitrarily small by shrinking the neighbourhood.
The factor $u$ controls even arbitrarily small positive shapes. A negative
score below $-\epsilon r$ excludes them all when $\epsilon$ is small.
A sufficiently positive score admits a strict improvement at the fitted
moments. The [quadratic comparison](../../lean/Asymptotics/Basic/BoundaryQuadratic.lean)
also controls the error relative to $\max(z,0)/(2b)$ and the optimized gain.
[The global argument](../../lean/Asymptotics/Families/NormalFaceDecision.lean)
first controls moment errors and removes a small interval around zero
in the scaled score, then chooses the neighbourhood.

* [EMG](../../lean/Asymptotics/Families/EMGNormalSample.lean) uses
  $u=(1/(\lambda s))^3$ with total SD $s$, and $b=1/3$.
  [A strict improvement](../../lean/Asymptotics/Families/NormalFaceMaximum.lean)
  confines all better trials away from zero width. [Compactness](../../lean/Asymptotics/Families/EMGNormalCompact.lean)
  gives a finite maximum. [The finite MLE exists](../../lean/Asymptotics/Families/EMGNormalAttainment.lean)
  with limiting probability one half. Every feasible [translated exponential](../../lean/Asymptotics/Families/EMGNormalExponential.lean)
  loses to the true normal with probability tending to one.
* [Bhattacharjee](../../lean/Asymptotics/Families/BhattMatchedEightSample.lean)
  uses $u=(a/\sigma)^4$ with Gaussian component SD $\sigma$, and $b=1/2700$.
  The [eighth-order expansion](../../lean/Asymptotics/Families/BhattEighth.lean)
  controls a ninth-order remainder. A [measurable closed maximizer](../../lean/Asymptotics/Families/BhattRule.lean)
  exists almost surely from sample size two under any atomless sampling law.
  At normal truth, [all global maximizers](../../lean/Asymptotics/Families/BhattNormalWin.lean)
  simultaneously have positive Gaussian scale and satisfy the sign rule
  with probability tending to one. No within-branch uniqueness is needed.

### Uniform GED and fixed-skew SGED

The [Poisson likelihood](../../lean/Asymptotics/Families/GedWinner.lean)
has a measurable, [almost surely unique winner](../../lean/Asymptotics/Families/GedWinnerWindow.lean)
for fixed positive endpoint weights, with or without the mean held.
For weights summing to one, either the uniform wins strictly or the
winning scaled reciprocal shape exceeds $1/2$. At a held mean the
[finite-sample contact bound](../../lean/Asymptotics/Families/GedWinnerContact.lean)
already keeps every competitive positive $n/\nu$ away from zero for fixed skew.

[Moving power sums](../../lean/Asymptotics/Families/GedMoving.lean)
give the [likelihood gain](../../lean/Asymptotics/Families/GedMovingGain.lean)
for moving positive widths. [GedMovingSelection.in_measure](../../lean/Asymptotics/Families/GedMovingSelection.lean)
proves joint convergence on the marked coupling, including the exact uniform
indicator, mean and SD errors, gain and endpoint coordinates. It assumes
measurable reports and arbitrarily high probability of exact maximization
with the selected point either uniform or inside a fixed compact subset
of the positive-width chart. [Localization](../../lean/Asymptotics/Families/GedLocal.lean)
now verifies compact containment for all competitive fits. The
[coupling](../../lean/Asymptotics/Families/GedTransferCoupling.lean)
retains the optimizer even if its tie rule depends on the order of the
observations. The [iid theorem](../../lean/Asymptotics/Families/GedTransferLaw.lean)
therefore applies to any measurable global fit successful with probability
tending to one.

For [any true interval](../../lean/Asymptotics/Families/GedAffineLaw.lean)
of length $B>0$, a measurable closed optimizer exists almost surely at
each $n\ge2$. The [reported joint limit](../../lean/Asymptotics/Families/GedAffineReport.lean)
covers mean and SD errors multiplied by $n/B$, $n/\widehat\nu$,
likelihood gains over the fitted and true uniforms, and the exact
uniform indicator. The shape range is $1\le\nu\le\infty$. The fixed
skew fraction is $1/(1+\xi^2)$. At $1/2$ the [symmetric likelihood](../../lean/Asymptotics/Families/GedPhysicalSymmetric.lean)
agrees exactly with the ordinary GED likelihood for every finite shape.
The two free-skew problems require separate arguments.

On the unit interval, write $p$ for the probability of a uniform winner
in the limiting Poisson problem. [Attainment](../../lean/Asymptotics/Families/GedTransferPreference.lean)
has limiting probability $p$ on the uniform branch and $1-p$ in the
ordinary finite family. Cross-branch ties have probability tending to zero.
[A strict finite win has positive limiting probability](../../lean/Asymptotics/Families/GedLocalPositive.lean).
The proof that $p>0$ remains [written](../evaluations/2026-12-13-ged-uniform.md).

### Free-skew SGED at uniform truth

**All parameters free.** The [closed chart](../../lean/Asymptotics/Families/SgedFreeChart.lean)
retains the outward displacements and the skew fraction $w$ even when
the total temperature $t=n/\nu$ vanishes. The quantities identified
in the limit are the two temperatures $p=wt$ and $q=(1-w)t$. A zero
temperature on one side imposes a support constraint there.

* [Contact](../../lean/Asymptotics/Families/SgedFreeEdge.lean) follows
  from Bernoulli's inequality at the first mark. Keeping the slack at
  each first mark gives a feasible [recovery sequence](../../lean/Asymptotics/Families/SgedFreeArgmax.lean).
  Every converging sequence of sample maximizers on a good coupled path
  maximizes the limiting objective, and its values converge.
* [Separation](../../lean/Asymptotics/Families/SgedFreeProduct.lean)
  reduces this optimization to two scalar Poisson profiles. Each
  temperature determines its optimal displacement uniquely.
* For every finite fit at least as good as the fitted uniform,
  [$t\ge e^{1-\gamma}$](../../lean/Asymptotics/Families/SgedFreeCutoff.lean)
  once both extremes are available and the range is positive. This
  includes the half-GED faces. For a single vanishing side, the
  [stationarity equations](../../lean/Asymptotics/Families/SgedFreeStationary.lean)
  and [power-sum inequality](../../lean/Asymptotics/Families/SgedFreeGap.lean)
  give $q^2\le p J_R(\nu/2)^2$ for interior optima with $\nu>2$.
  When $q$ has a positive limit the opposite sum stays bounded by
  [doubling the temperature](../../lean/Asymptotics/Families/SgedFreeDecision.lean).
  Thus $p\to0$ forces $p=0$ eventually, and likewise after reflection.
* [Compact-window selection](../../lean/Asymptotics/Families/SgedFreeSelection.lean)
  includes both hard-side indicators, the displacements, the two
  temperatures, the likelihood and the [reported moments](../../lean/Asymptotics/Families/SgedFreeMoments.lean).
  [Transfer in probability](../../lean/Asymptotics/Families/SgedFreeTransfer.lean)
  shares a [localization argument](../../lean/Asymptotics/Basic/CompactSelection.lean)
  with fixed skew. It requires measurable reports, tight successful
  fits and identified scalar winners on the marked coupling.

**The iid theorem.** [Global selection](../../lean/Asymptotics/Families/SgedDataRule.lean)
is measurable for every nonconstant sample, using [compact upper levels](../../lean/Asymptotics/Families/SgedUscCompact.lean)
and [upper semicontinuity](../../lean/Asymptotics/Families/SgedUsc.lean).
The [closed optimum](../../lean/Asymptotics/Families/SgedUscClosure.lean)
equals the ordinary supremum. [Localization](../../lean/Asymptotics/Families/SgedTight.lean)
includes the half faces by interior approximation. The [coupling](../../lean/Asymptotics/Families/SgedCoupling.lean)
preserves the joint law of a chosen estimator and the sorted data,
including when the choice depends on observation order.
The [unit-interval theorem](../../lean/Asymptotics/Families/SgedIid.lean)
and [affine theorem](../../lean/Asymptotics/Families/SgedAffineLaw.lean)
now give the [joint report](../../lean/Asymptotics/Families/SgedAffineReport.lean)
for any measurable closed fit that succeeds with probability tending
to one. The shape range is $1\le\nu\le\infty$. The log likelihood
gain is relative to the true uniform. See the [written law](../evaluations/2026-12-13-sged-uniform.md)
for the additional extended skew and shape transformations.

**Why the two decisions are independent.** The [marginal argument](../../lean/Asymptotics/Families/SgedThinLaw.lean)
identifies the arrivals at each endpoint by comparing two representations
of uniform order statistics. Remove a fixed prefix of the ordered sample
and rescale the remaining interval to unit length. The [rescaled right
distances](../../lean/Asymptotics/Families/SgedThinSplit.lean) depend
on exponential spacings disjoint from those determining the prefix.
The rescaling disappears in the limit. Passing first to the sample-size
limit and then increasing the prefix proves [independence of the entire
arrival sequences](../../lean/Asymptotics/Families/SgedScalarIndependent.lean).
The [joint limit](../../lean/Asymptotics/Families/SgedScalarProduct.lean)
is a function of two iid scalar Poisson optimizer pairs.

Let $\pi_0$ be the probability that one edge selects zero. Lean proves
[$\pi_0>0$](../../lean/Asymptotics/Families/SgedHard.lean) by keeping
the running average of spacings beyond the first arrival below $4/3$,
and [$\pi_0<1$](../../lean/Asymptotics/Families/SgedSoft.lean) by making
the second spacing large. The probabilities of a uniform, each translated
half-GED and an ordinary fit tend to $\pi_0^2$, $\pi_0(1-\pi_0)$ and
$(1-\pi_0)^2$ respectively. [Opposite tie preferences](../../lean/Asymptotics/Families/SgedAttainment.lean)
give the same probabilities for existence of each winning component.
Cross-component ties have vanishing probability. Several winners on a
single component are allowed.

The [conditional laws](../../lean/Asymptotics/Families/SgedConditional.lean)
apply the [binary decision theorem](../../lean/Asymptotics/Basic/ConditionalDecision.lean)
to bounded continuous tests of the full report. The [first arrivals](../../lean/Asymptotics/Families/SgedFirst.lean)
are jointly independent of the pair of winning temperatures.
Consequently, conditional on selection of the uniform, the scaled
mean and SD errors have the same limiting law as for fitting only the
uniform. With independent unit exponentials $E_L,E_R$, that limit is
$((E_L-E_R)/2,-(E_L+E_R)/\sqrt{12})$.

### SGED with mean held at uniform truth

The [joint iid theorem](../../lean/Asymptotics/Families/SgedMeanIid.lean)
covers any true uniform interval of length $B>0$, with mean fixed at
its midpoint and $1\le\nu\le\infty$. A [measurable closed fit](../../lean/Asymptotics/Families/SgedMeanRule.lean)
exists almost surely for each $n\ge2$. Every measurable choice that
maximizes with probability tending to one has the same limit. The
[report](../../lean/Asymptotics/Families/SgedMeanReport.lean) includes
the temperatures, skew fraction, physical and adjusted displacements,
moment errors scaled by $n/B$, and log likelihood relative to truth.
It converges jointly with the [first depths and best centered uniform
score](../../lean/Asymptotics/Families/SgedMeanHard.lean), the gain
over that score and the exact uniform indicator.

The adjusted displacements must coincide, $D_L-\gamma p=D_R-\gamma q=Z$.
That constraint couples the two optimizations. [Compact containment](../../lean/Asymptotics/Families/SgedMeanTight.lean)
and [recovery of feasible trials](../../lean/Asymptotics/Families/SgedMeanCluster.lean)
reduce the comparison to a three-variable problem. A first-mark penalty
bound gives [attainment](../../lean/Asymptotics/Families/SgedMeanWindow.lean)
even as a temperature vanishes. There is a [measurable maximizer](../../lean/Asymptotics/Families/SgedMeanSelector.lean).
Varying later arrivals proves [almost sure uniqueness](../../lean/Asymptotics/Families/SgedMeanUnique.lean).

**What happens when both temperatures vanish?** For $T=p+q>0$ the
limiting left fraction is $p/T$. At $T=0$ the [fraction proof](../../lean/Asymptotics/Families/SgedMeanFraction.lean)
gives zero if $E_L<E_R$ and one if $E_R<E_L$. A finite-shape half fit
[beats the centered uniform](../../lean/Asymptotics/Families/SgedMeanBeat.lean)
eventually on good coupled paths. Thus the [joint decision](../../lean/Asymptotics/Families/SgedMeanSelection.lean)
retains a skew limit even on this branch, and the probability of an
exact uniform tends to zero.

**Further refinements.** The [written argument](../evaluations/2026-12-13-ged-uniform.md#refinement-for-held-mean-and-free-skew)
distinguishes exact half fits from interior fits approaching a half
face. Lean includes [conditional comparisons](../../lean/Asymptotics/Families/SgedFreeHeld.lean)
and a [power sum derivative limit](../../lean/Asymptotics/Families/SgedFreeHeldPower.lean).
The full derivative and null-event arguments, the rule for exact half
selection, $(\log n)n/\widehat\nu\to|E_L-E_R|$ on the coupled zero
branch and $0<\Pr(T=0)<1$ remain written.

### NIG boundaries

**Positive-rate inverse Gaussian truth.**
[Global near fits](../../lean/Asymptotics/Families/NIGIGGlobal.lean)
now have a joint estimator and likelihood law. Let
$Y_i=\varepsilon(X_i-\mu_0)$ have the [IG density](../evaluations/2026-12-13-nig-ig.md#experiment-and-chart)
with shape $h_0>0$ and rate $t_0>0$, in either orientation $\varepsilon=\pm1$.
Fit all four ordinary NIG coefficients to the raw iid observations.
Use any measurable fit within $1/n$ of the global supremum of the
**total** log likelihood with probability tending to one. Such
[measurable choices](../../lean/Asymptotics/Families/NIGIGApproxExist.lean)
exist almost surely for $n\ge4$ even when the supremum occurs on a face.

In Lean the coordinate order is
$\theta=(\alpha\delta^2,\alpha-|\beta|,\varepsilon(\mu-\mu_0),1/\alpha)=(h,t,m,r)$.
Let $Z_n$ be the normalized score at $\theta_0=(h_0,t_0,0,0)$, $I$ its
covariance, $Z\sim N(0,I)$ and $V$ the projection of $I^{-1}Z$ onto
$v_r\ge0$ in the information metric. Then
$$
 (Z_n,\sqrt n(\hat\theta-\theta_0),2(\sup_{\rm finite}\ell_n-\ell_n(\theta_0)))
 \Rightarrow (Z,V,2Z^\top V-V^\top I V).
$$
The likelihood comparison uses the true density in the denominator.
The proof derives consistency and tightness. A uniform
[upper bound](../../lean/Asymptotics/Families/NIGIGExpansionCrossing.lean)
covers trials whose thresholds cross observations. A two-sided
[local expansion](../../lean/Asymptotics/Families/NIGIGLocal.lean)
on bounded root-$n$ windows and a
[relative comparison](../../lean/Asymptotics/Basic/RelativeArgmax.lean)
give the projected score approximation.

**Exact finite versus IG selection.** The [joint law](../../lean/Asymptotics/Families/NIGIGLikelihoodRatio.lean)
now includes the exact attainment indicator and the likelihood ratio
against a refitted IG. Write $K=I^{-1}$ and $U=KZ$. With probability
tending to one, the following statements hold simultaneously.

* An ordinary finite NIG maximizer exists exactly when $(KZ_n)_r>0$.
* A supported positive-rate IG dominates every ordinary trial exactly
  when $(KZ_n)_r<0$. Every such IG has the correct orientation.
* One of the two events occurs. Each has limiting probability $1/2$.

The [rule](../../lean/Asymptotics/Families/NIGIGRule.lean) searches
both orientations using only the raw observations. Its measurable
choices exist by [selection on sigma-compact graphs](../../lean/Asymptotics/Basic/SigmaCompactSelection.lean).
It gives finite trials priority in a tie and allows an arbitrary fallback
if neither event occurs. The joint limit above holds for every such rule,
with two additional coordinates
$$
 \left(1_{\{U_r>0\}},\frac{\max(0,U_r)^2}{K_{rr}}\right).
$$
The second is the limit of twice the difference between the global
ordinary supremum and the [IG supremum](../../lean/Asymptotics/Families/NIGIGRestrictedGain.lean)
over both orientations, all thresholds and all positive shapes and rates.
It has law $\tfrac12\delta_0+\tfrac12\chi^2_1$.
The [conditional laws](../../lean/Asymptotics/Families/NIGIGConditional.lean)
use the corresponding Gaussian half-spaces. On the finite branch the
[physical coordinates](../../lean/Asymptotics/Families/NIGIGPhysical.lean)
$(n^{1/4}\hat\delta,\hat\alpha/\sqrt n,\hat\beta/\sqrt n)$
converge to $(\sqrt{h_0 V_r},1/V_r,\varepsilon/V_r)$ given $U_r>0$.

Why does the atom at zero translate into exact boundary selection?
All [finite near-maximizers](../../lean/Asymptotics/Families/NIGIGUniform.lean)
are close to the projection simultaneously. On a negative score bounded
away from zero, compare the likelihood $L$ along scaled noise at fixed
nuisance coordinates. For $0<q\le d\le1$, a
[chord bound](../../lean/Asymptotics/Families/NIGIGChord.lean) gives
$$
 L(q)-L(0)\le \frac qd\{L(d)-L(0)+Cd^2\}.
$$
For small fixed $d$ the quadratic loss increases by at least a positive
constant times $d$. The bracket is strictly negative. This excludes
even arbitrarily small positive noise. Compactness gives
[attainment](../../lean/Asymptotics/Families/NIGIGAttain.lean) in the
window including zero. The [sign theorem](../../lean/Asymptotics/Families/NIGIGExact.lean)
allows ties within a branch. The written proof also addresses uniqueness.

**Positive-rate IG with location fixed.** This extra law is in the
[closure review](../law-closure/mixtures.md) outside the original 842 rows.
The [joint theorem](../../lean/Asymptotics/Families/NIGIGHeldGlobal.lean)
uses coordinates $(h,t,r)$, where $r=1/\alpha$ measures noise away
from IG. Holding the true threshold means dropping the location score
and restricting the information matrix before taking the inverse.
The projection keeps the inverse score when its noise coordinate is
positive and projects onto $r=0$ in the information metric otherwise.
[Exact selection](../../lean/Asymptotics/Families/NIGIGHeldProbability.lean)
gives limiting probability one half to each branch for both orientations.
The joint report also includes twice the likelihood gain over the
[refitted IG](../../lean/Asymptotics/Families/NIGIGHeldRestricted.lean)
at the same threshold. The [oriented theorem](../../lean/Asymptotics/Families/NIGIGHeldLaw.lean)
allows any almost everywhere measurable winning choice with probability
tending to one.

**Lévy truth.** At $t_0=0$ the normalized total
$T_n=n^{-2}\sum_iY_i$ has the [law of one observation](../../lean/Asymptotics/Families/NIGLevyStable.lean)
for every $n>0$. On the IG face with shape and threshold held at truth,
the [exact finite-sample law](../../lean/Asymptotics/Families/NIGLevyGain.lean)
of the fitted rate and doubled gain over zero rate is
$$
 (n^2\hat t,2\Delta\ell_n)
 = (h_0/(2T_n^2),h_0/T_n)
 \overset{d}{=} (G^4/(2h_0),G^2),\qquad G\sim N(0,1).
$$
The two coordinates use the same Gaussian draw.

The [profile](../../lean/Asymptotics/Families/NIGLevyProfile.lean)
also covers positive noise. For admissible trials with
$w=\bar Y-m>0$ and $D=\sqrt{w^2+hr}$, it gives
$\hat t=h/[D(D+w)]$ and gain $nh/(D+w)$ over zero rate at that base.
The [joint limit](../../lean/Asymptotics/Families/NIGLevyJoint.lean)
of $T_n$ and the Gaussian score has independent components for both
location masks. The proof uses a
[general independence criterion](../../lean/Asymptotics/Families/ScoreTailJoint.lean)
for sums and square-integrable scores.

The [global rate theorem](../../lean/Asymptotics/Families/NIGLevyGlobal.lean)
covers every measurable ordinary fit within $1/n$ of the total
log-likelihood supremum with probability tending to one. It applies to
raw data in either orientation with the threshold free or held at truth.
[Such choices exist](../../lean/Asymptotics/Families/NIGLevyFit.lean).
[Global exclusion](../../lean/Asymptotics/Families/NIGLevyNear.lean)
gives consistency, and the [profile gap](../../lean/Asymptotics/Families/NIGLevyApproxProfile.lean)
allows the same tolerance on the rate comparison. Consequently
$$
 (n^2\hat t,n\hat\eta,2\Delta\ell_n)
 \Rightarrow (h_0/(2T^2),h_0/T,h_0/T)
 \overset{d}{=} (G^4/(2h_0),G^2,G^2).
$$
Here $T$ has the law of $Y_1$ and the comparison holds the other
fitted coordinates fixed. The limit is independent of the Gaussian
score and its projected decision.

**Joint fit and exact selection at Lévy truth.** The
[global fit theorem](../../lean/Asymptotics/Families/NIGLevyJointFit.lean)
now includes the actual estimator and the finite-attainment indicator.
Write $r=1/\alpha$, $h=\alpha\delta^2$ and $m$ for the oriented threshold
error. Take $J$ to be the base score covariance in the free coordinates,
dropping $m$ before inversion if held. For $Z\sim N(0,J)$ independent
of $T$, put $U=J^{-1}Z$ and let $B$ be its projection onto $r\ge 0$
in the $J$ metric. With the held coordinate reinserted as zero,
$$
 (\sqrt n(\hat h-h_0,\hat m,\hat r),\mathbf 1_{\mathrm{finite}},
     n^2\hat t,n\hat\eta,2\Delta\ell_n)
 \Rightarrow
 (B,\mathbf 1_{U_r>0},h_0/(2T^2),h_0/T,h_0/T).
$$
The [exact decision](../../lean/Asymptotics/Families/NIGLevyExact.lean)
uses the sign of the corresponding sample score after inverse information
weighting. With probability tending to one, exactly one branch wins.
Each has limiting probability one half. Every winning positive-rate IG
has the correct orientation. [Measurable selectors exist](../../lean/Asymptotics/Families/NIGLevySelector.lean)
on raw observations. They prioritize ordinary NIG in ties and can choose
any winner within the selected branch. This does not establish uniqueness,
a comparison with a separately refitted submodel, or numerical convergence.

The [base comparison](../../lean/Asymptotics/Families/NIGLevyComparison.lean)
uses the same random gain $h_0/(2T_n)+o_p(1)$ at any consistent base.
It cancels when comparing a finite near-maximizer with a projected trial.
The [uniform bound](../../lean/Asymptotics/Families/NIGLevyUniform.lean)
then controls every finite trial within $1/(2n)$ of the supremum.
On the positive branch this rules out zero noise. On the negative
branch a [chord bound](../../lean/Asymptotics/Families/NIGLevyChord.lean)
excludes positive noise even arbitrarily close to zero in the untempered
likelihood. The [gain inequality](../../lean/Asymptotics/Families/NIGLevyExclusion.lean)
preserves this strict comparison after profiling.
At fixed shape and a threshold below every observation, let $A_n(r)$
be the optimized total tempering gain. For $r>0$,
$$
 0<A_n(0)-A_n(r)
 =\frac{nh^2r}{2w(D+w)^2}\le\frac{nh^2r}{8w^3}.
$$
Consequently if noise $r$ fails to improve the zero-rate likelihood,
it loses strictly to zero noise after the rate is fitted.

**Normal truth.** The [joint global law](../../lean/Asymptotics/Families/NIGNormalGlobal.lean)
covers all three masks. For a Gaussian of mean $M_0$ and SD $s_0>0$,
standardize observations by subtracting $M_0$ and dividing by $s_0$.
A held location has the form $M_0-s_0 k$ for any real $k$. When
tilt is also held it must equal $k/s_0$. The
[change of units](../../lean/Asymptotics/Families/NIGNormalTransport.lean)
preserves ordinary attainment on every sample.

| Held coefficients | Finite NIG | Gaussian | Right IG | Left IG |
|---|---:|---:|---:|---:|
| None | 1/2 | 0 | 1/4 | 1/4 |
| Location | 1/2 | 1/2 | 0 | 0 |
| Location and tilt | 1/2 | 1/2 | 0 | 0 |

These are probabilities of [actual attainment](../../lean/Asymptotics/Families/NIGNormalSelection.lean)
in the limit. With probability tending to one the sign of the efficient
shape score decides ordinary attainment. On the other sign, a free
location permits skew on the boundary and the cubic Hermite score
chooses its orientation. Holding location forces zero skew there.
The [face identities](../../lean/Asymptotics/Families/NIGNormalFaceLaw.lean)
identify the supported log densities. [Measurable rules](../../lean/Asymptotics/Families/NIGNormalSelector.lean)
exist and may choose any winner. The proof separates branches without
requiring uniqueness within a branch.

The joint statistic includes the root-$n$ moment errors, two doubled
log likelihood gains and all four component flags. The second moment
coordinate is relative variance, twice the log SD increment to first
order. The limit is the [information projection](../../lean/Asymptotics/Families/NIGNormalDecision.lean)
of the Gaussian score with the respective tangent constraints, together
with its gains and flags. If $U,V$ are the limiting signed skew and
nonnegative shape coordinates, the [triangle law](../../lean/Asymptotics/Families/NIGNormalLaw.lean)
is $(\sqrt n\,\hat\chi,n^{1/4}\hat\xi)\Rightarrow(U,\sqrt V)$.
The gain over specified truth is the squared information norm of
the projection. Against the [best compatible normal](../../lean/Asymptotics/Families/NIGNormalRefit.lean)
the [limit law](../../lean/Asymptotics/Families/NIGNormalMixture.lean)
mixes $\chi^2_1$ and $\chi^2_2$ equally in the free case, and zero
and $\chi^2_1$ equally in both held cases. The extra degree of freedom
comes from the independent skew score. The
[convolution identity](../../lean/Asymptotics/Families/NIGNormalConvolution.lean)
works for every number of independent Gaussian nuisance coordinates.

The [global exclusion](../../lean/Asymptotics/Families/NIGNormalConfine.lean)
recovers the normal moment chart from rational density traces.
A two-sided Taylor estimate would fail near moving thresholds.
A [one-sided bound](../../lean/Asymptotics/Families/NIGNormalPoleBound.lean)
suffices to localize all near maximizers at the root-$n$ scale.
On that window, [continuity and support](../../lean/Asymptotics/Families/NIGNormalWindow.lean)
give compact attainment. The [chord test](../../lean/Asymptotics/Families/NIGNormalSign.lean)
then excludes arbitrarily small positive shape on the negative-score
branch. The [written analysis](../evaluations/2026-12-13-nig-normal.md)
also discusses uniqueness and the remaining coefficient conversions.

**Skew-Cauchy truth.** The [global law](../../lean/Asymptotics/Families/NIGSideGlobal.lean)
covers all three masks. Write $H=|\beta_0|\delta_0^2$ and $S=H/G^2$
for standard normal $G$. The joint limit of the gap multiplied by $n^2$
and twice the gain over the refitted side is $(H/(2S^2),H/S)$.
The [Lévy identity](../../lean/Asymptotics/Families/NIGLevyGain.lean)
turns this into $(G^4/(2H),G^2)$. Both fits share the same projected
Gaussian side estimate, independent of $S$. A single subspace
specifies the free coordinates. It can be the whole space, the plane
fixing location, or the scale line. The
[orientation map](../../lean/Asymptotics/Families/NIGSideOrientation.lean)
covers either tail. [Measurable selections](../../lean/Asymptotics/Families/NIGSideSelector.lean)
exist and [ordinary global attainment](../../lean/Asymptotics/Families/NIGSideFinite.lean)
has probability tending to one. The proof allows ties.

**Cauchy apex.** The [global law](../../lean/Asymptotics/Families/NIGCauchyGlobal.lean)
covers all three masks, with [conversion to raw observations](../../lean/Asymptotics/Families/NIGCauchyPhysical.lean).
Order the sample by absolute magnitude and attach independent fair
signs. The [exact row coupling](../../lean/Asymptotics/Families/NIGCauchySample.lean)
gives a single sequence of exponential arrivals for the limiting
magnitudes. The [signed series](../../lean/Asymptotics/Families/NIGCauchySum.lean)
converges in that order. Its [standard Cauchy law](../../lean/Asymptotics/Families/NIGCauchyStable.lean)
gives the arcsine distribution of the limiting free tilt fraction.
The shape, tilt and gain over the refitted Cauchy use the same
[Poisson optimizer](../../lean/Asymptotics/Families/NIGCauchyRace.lean).
The [regular Gaussian score](../../lean/Asymptotics/Families/NIGCauchyIndependent.lean)
is independent of those three limits. [Global attainment](../../lean/Asymptotics/Families/NIGCauchyFinite.lean)
in the ordinary model has probability tending to one. Lean allows
ties and gives the first-order joint law for each mask. See the
[written analysis](../evaluations/2026-12-13-nig-cauchy.md) for the
next-order difference between the two regular fits.

### GB2 and Feller–Pareto at double Pareto truth

The [joint expansion and profiled width law](../evaluations/2026-12-13-gb2-edges.md#refitting-the-join-and-both-rates-in-lean)
allow the join and both tail rates to move. On each bounded cube-root
width interval, [the maximizing width and gain over the best sharp fit](../../lean/Asymptotics/Families/GB2CubicJointFit.lean)
have the same limits after local profiling. The full regular score
vector has an independent Gaussian limit. The nuisance search can be
any deterministic nonempty compact set within $o(n^{-1/3})$ of truth.
The [global bounds and attainment proof](../../lean/Asymptotics/Families/GB2CubicGlobal.lean)
give both rates for every competitive chart trial. With probability
tending to one, [a measurable choice attains the closed maximum](../../lean/Asymptotics/Families/GB2CubicSelect.lean)
and every winning density is finite GB2. The [half-line argmax](../../lean/Asymptotics/Families/GB2CubicHalfLine.lean)
is unique and strictly positive almost surely. The [global width law](../../lean/Asymptotics/Families/GB2CubicWidthLaw.lean)
keeps the gain over the unrestricted sharp fit and the independent
regular score. The [quadratic comparison](../../lean/Asymptotics/Families/GB2CubicTransfer.lean)
at the fitted width and at zero gives the [joint law](../../lean/Asymptotics/Families/GB2CubicJointLaw.lean)
for the regular vector, width and total gain. The [original-data result](../../lean/Asymptotics/Families/GB2CubicResult.lean)
covers both rows with the same measurable estimator. It gives the
[log rate law](../../lean/Asymptotics/Families/GB2CubicLogRates.lean),
the [physical parameter law](../../lean/Asymptotics/Families/GB2CubicPhysical.lean)
and comparison with every positive tuple with probability tending to one.

### GB2 and Feller–Pareto at Pareto or power truth

The [common experiment](../evaluations/2026-12-13-gb2-edges.md#lean-evidence-for-the-one-sided-laws)
covers the two one-sided truths in both masks after centering, taking
logs, reflecting the power case and standardizing the rate. The
[global theorem](../../lean/Asymptotics/Families/GB2EdgeSelected.lean)
constructs a measurable estimator from the sorted standardized sample.
The probability that a chart member attains the global maximum tends
to one. The joint law gives the contact relative to the minimum, both
widths, gain, rate, minimum and both exact zero-width indicators.
It [also holds](../../lean/Asymptotics/Families/GB2EdgeTransfer.lean)
for any measurable sorted-sample report satisfying the finite comparisons
with probability tending to one. All four [face probabilities](../../lean/Asymptotics/Families/GB2EdgeFaces.lean)
converge even when defined by existence of a global maximizer on that face. The limiting hard probability
[satisfies](../../lean/Asymptotics/Families/GB2EdgeHardMass.lean)
$0<p_{\rm hard}\le1-e^{-4}$ independently of any estimator assumptions.

[Consistency](../../lean/Asymptotics/Families/GB2EdgeConsistency.lean)
already follows from matching the fitted hard likelihood on the spacing
path. The [opposite orientations](../../lean/Asymptotics/Families/GB2EdgeEscapes.lean)
eventually lose even to the unit rate at the minimum. This supplies the
hypotheses for the [exact axis decisions](../evaluations/2026-12-13-gb2-edges.md#exact-decisions-on-both-open-axes-in-lean).
The [twice log likelihood gain](../../lean/Asymptotics/Families/GB2EdgeTruth.lean)
over fully specified truth tends in distribution to $2M+2E_1+Z^2$.

The [standardized estimator law](../evaluations/2026-12-13-gb2-edges.md#attainment-and-selection-in-lean)
needs no assumed maximizer. A [direct spacing proof](../../lean/Asymptotics/Families/GB2EdgeInterior.lean)
gives a strictly positive limiting probability of a finite GB2 fit,
both for existence of such a maximizer and for the selected estimator.
The [conditional law](../../lean/Asymptotics/Families/GB2EdgeConditional.lean)
recovers the power, both shapes and the log scale error jointly. The
[original-sample theorem](../../lean/Asymptotics/Families/GB2EdgeOriginal.lean)
starts with the Pareto or reflected power law above the fixed minimum.
The selector excludes failures from finite selection. On that branch it
[maximizes the original likelihood](../../lean/Asymptotics/Families/GB2EdgeMaximal.lean)
over all positive tuples. See the [formulas for both orientations](../evaluations/2026-12-13-gb2-edges.md#conditional-physical-laws-in-lean).

### GB2 and Feller–Pareto at lognormal truth

The [quadratic experiment](../../lean/Asymptotics/Families/GB2NormalQuadratic.lean)
has signed skew $x$ and nonnegative height $h$. Projecting to the face
at fixed adjusted scale takes $(u,v,x,h)$ to $(u,v+h/2,x,0)$.
[Completing squares](../../lean/Asymptotics/Families/GB2NormalQuadraticFit.lean)
controls the error in all four coordinates. A [directional derivative
bound](../../lean/Asymptotics/Families/GB2NormalQuadraticSlope.lean)
controls the additional error in the face comparison proportionally to
$h$, even for very small positive heights.

The [global law](../evaluations/2026-12-13-gb2-normal.md#global-estimator-law-in-lean)
gives the joint fit, both gains and exact decisions on standardized log
excesses. The finite fit wins with limiting probability $1/2$, each log
gamma orientation with $1/4$, and the lognormal with zero.
[Uniform log-concave separation](pointwise-tools.md#uniform-separation-for-log-concave-fits)
excludes every fixed chart complement and the three Pareto limits,
including endpoint contacts. [Parameter recovery](../../lean/Asymptotics/Families/GB2NormalIdentification.lean)
uses the quadratic equation for the negative slope.

[Measurable selection](../../lean/Asymptotics/Families/GB2NormalAttainment.lean)
on a fixed box now gives global attainment with probability tending to
one. The [six-moment reduction](../../lean/Asymptotics/Families/GB2NormalLAN.lean)
and [fitted lognormal baseline](../../lean/Asymptotics/Families/GB2NormalBaseline.lean)
supply the local comparisons. [GB2Normal.global_law and exists_global_law](../../lean/Asymptotics/Families/GB2NormalConfine.lean)
cover both rows without assuming consistency or uniqueness.

### EMG at translated exponential truth

[Rate profiling](../../lean/Asymptotics/Families/LeftEMGEdgeRecovery.lean),
[Gaussian penalties](../../lean/Asymptotics/Families/LeftEMGEdgePenalty.lean)
and [width exclusion](../../lean/Asymptotics/Families/LeftEMGEdgeGap.lean)
feed the [EMG window](../../lean/Asymptotics/Families/LeftEMGEdgeWindow.lean).
Write $c$ for the true rate, $M$ for the sample minimum,
$m_n=c(\bar X-M)$, $d=nc(\mu+\lambda\sigma^2-M)$ and $t=nc\sigma$.
The chart retains $d\le n/40$ and all positive widths plus the best hard fit.
The first sixteenth of the spacing ranks admits slope $B=6/5$ almost surely
with a path-dependent intercept. Eventually $b=11/10$ suffices for
competitive fits, and $bB<2\log 2$.

The [Gaussian kernel](../../lean/Asymptotics/Families/LeftEMGEdgeKernel.lean)
and [mark variation](../../lean/Asymptotics/Families/LeftEMGEdgeUnique.lean)
give [almost sure uniqueness](../../lean/Asymptotics/Families/LeftEMGEdgeWinner.lean),
including exclusion of hard versus smooth ties. The
[measurable selector](../../lean/Asymptotics/Basic/SmoothingSelector.lean)
gives a [sample fit](../../lean/Asymptotics/Families/LeftEMGEdgeSampleFit.lean)
which maximizes the chart likelihood over all rates when $m_n\ge19/20$.
The lower clamp on $m_n$ is eventually inactive on the spacing coupling.

For iid observations at any translated exponential truth,
[`iid_chart_law`](../../lean/Asymptotics/Families/LeftEMGEdgeLaw.lean)
gives the joint weak limit. Write $E$ for the first arrival, $(D,T)$ for
the winning displacement and width, $G$ for the gain over the hard fit
and $Z$ for an independent standard normal. At true endpoint $e$,
$$
 (nc(\widehat\mu-e),nc\widehat\sigma,\sqrt n(\widehat\lambda/c-1),
   nc(M-e)) \Rightarrow (E+D,T,Z,E).
$$
The same report includes the gain, exact hard decision, twice the log
likelihood ratio against truth and $n(\widehat\lambda/c-1/m_n)$.
Their limits are $G$, $1_{\{T=0\}}$, $2G+2E+Z^2$ and $D$.

**Passing to the full fit.** The [support gap](../../lean/Asymptotics/Confine/SupportGap.lean)
uses $\log u\le u-1$ on the true support. A competing density positive
below $e$ has expected likelihood ratio strictly less than one under the truth.
This gives an integrable upper bound even when the competitor's log
likelihood has no finite expectation. The [compactification proof](../../lean/Asymptotics/Families/LeftEMGEdgeConfine.lean)
excludes all smooth competitors with $\mu+\lambda\sigma^2>e+1/(40c)$
simultaneously with probability tending to one. Gaussian fits are
limits of these trials, and the hard fit at the minimum improves
strictly on the truth. Thus [every global maximizer](../../lean/Asymptotics/Families/LeftEMGEdgeFullFit.lean)
has a chart representation on the same event.

The [actual selector](../../lean/Asymptotics/Families/LeftEMGEdgeSelector.lean)
uses only the observations and gives the hard fit priority on ties.
[`iid_global`](../../lean/Asymptotics/Families/LeftEMGEdgeDecision.lean)
gives the joint law above and convergence of the exact hard selection
probability to $\Pr((D,T)=(0,0))$. The same law holds for
[any measurable maximizing report](../../lean/Asymptotics/Families/LeftEMGEdgeGlobal.lean)
with arbitrary fallback on an event of vanishing probability. After
subtracting the fluctuations common to all maximizing reports, the
[remaining coordinates](../../lean/Asymptotics/Families/LeftEMGEdgeResidual.lean)
converge on the spacing coupling. The event that two maximizing
reports differ by at least a fixed positive distance is [measurable](../../lean/Asymptotics/Families/LeftEMGEdgeDiameter.lean)
and symmetric, so its probability transfers to the original sample.

### Skew-normal at half-normal truth

The [global theorem](../../lean/Asymptotics/Families/SkewNormalGlobal.lean)
uses **the very same winner and value as EMG**. The reason is visible in
the [exact profile](../../lean/Asymptotics/Families/SkewNormalProfile.lean).
Use observations $Y_i$ measured inward from the true edge, minimum $m_n$,
scale $b$ and $c=\sqrt{2/\pi}/b$. Holding the transition width fixed
leaves the selection factors unchanged as the scale varies. At location
$l$ the maximizing squared scale is $R_n(l)=n^{-1}\sum_i(Y_i-l)^2$.
For $l=m_n+d/(nc)$ the [Gaussian gain](../../lean/Asymptotics/Families/SkewNormalBulk.lean)
$n\log(R_n(m_n)/R_n(l))/2$ tends to $d$. The remaining penalty is
the sum of negative log Gaussian CDFs at the normalized gaps, exactly
the penalty used in the EMG comparison.

The [inverse cumulative hazard](../../lean/Asymptotics/Families/SkewNormalQuantile.lean)
transports an exponential race to ordered half-normal data. The
[window proof](../../lean/Asymptotics/Families/SkewNormalWindow.lean)
bounds all competitive smooth trials away from width zero. A
[fourth-moment strong law](../../lean/Asymptotics/Basic/RowMean.lean)
allows the coupled rows to depend arbitrarily on one another.
[Replacing an initial block of clocks](../../lean/Asymptotics/Families/SkewNormalJoint.lean)
proves independence of the Gaussian score from the full limiting race.
The [first arrival is independent of the winner and gain](../../lean/Asymptotics/Families/SkewNormalAgreement.lean)
because only subsequent spacings enter the comparison. Almost sure
uniqueness makes this true even for a selector that sees the first arrival.

For either orientation, `translated_law` applies to any measurable choice
maximizing globally with probability tending to one. The
[ten reported coordinates](../../lean/Asymptotics/Families/SkewNormalReport.lean)
include the hard decision, log likelihood gain and the finer correction
$n(\hat r^2-R_n(0))\Rightarrow -2b^2(E+D)$. The theorem `iid_global`
also supplies a measurable global fit almost surely for every $n\ge 2$.
A [rule preferring finite slants](../../lean/Asymptotics/Families/SkewNormalAttainment.lean)
in ties proves that the [ordinary MLE exists](../../lean/Asymptotics/Families/SkewNormalFinite.lean)
with probability tending to $1-\Pr((D,T)=(0,0))$. The
[written proof](../evaluations/2026-12-13-sn-half.md) also gives bounds
on this probability and likelihood comparisons against a fixed truth.

### Skew-t at half-t and half-normal truth

For all four free coordinates and either orientation, the
[global law](../../lean/Asymptotics/Families/SkewTHalfGlobal.lean)
covers $1\le\nu_0\le\infty$. Measure location inward from the true edge.
Write $c$ for the density there and $\kappa=1/\nu$. The joint report is

$$
\left(ncY_{(1)},\ nc\hat h,
\frac{nc\hat\omega}{s\hat\alpha\sqrt{1+\hat\kappa}},
L_n^*-L_n^H,\ 1_{\{s\hat\alpha=+\infty\}},\ G_n\right)
\Rightarrow (E_1,D,T,M,1_{\{T=0\}},G).
$$

Here $G_n$ is the normalized log-scale and inverse-df score **at truth**.
Its [Gaussian limit](../../lean/Asymptotics/Families/SkewTHalfJoint.lean)
is independent of all arrivals. The [first arrival](../../lean/Asymptotics/Families/SkewTHalfIndependence.lean)
is independent of the winning offset $D-E_1$, width $T$, gain $M$ and
hard decision. Lean uses the offset in the optimization, so the hard
candidate is $(0,0)$. The [winner](../../lean/Asymptotics/Families/SkewTHalfUnique.lean)
is almost surely unique. At $\kappa_0=0$ it agrees almost surely with the
Gaussian smoothing winner, including its gain.

Three steps let the proof handle fitted degrees of freedom.

1. For a symmetric CDF, $u+v\le0$ gives
   $F(u)F(v)\le 1/4$. [Pairing opposite ranks](../../lean/Asymptotics/Families/SkewTHalfWindow.lean)
   therefore localizes the displacement even when the negative log CDF
   loses convexity. An [inverse-square tail bound](../../lean/Asymptotics/Families/SkewTHalfPenalty.lean)
   controls all remaining ranks along moving trials.
2. A [conditional coupling](../../lean/Asymptotics/Basic/ConditionalCoupling.lean)
   carries the chosen maximizers along with the ordered observations.
   This also handles tie choices depending on sample order. The
   [subsequence argument](../../lean/Asymptotics/Basic/MovingCoupling.lean)
   only needs consistency in probability and global optimality with
   probability tending to one.
3. Compare the global fit with the hard fit at the same scale and df.
   Replaying the limiting winner at any consistent competing nuisance
   pair proves [vanishing hard likelihood regret](../../lean/Asymptotics/Families/SkewTHalfRegretLaw.lean).
   Thus $L_n^H$ uses a [separately optimized hard fit](../../lean/Asymptotics/Families/SkewTHalfGain.lean).
   See `output_eq` and `translated_law` for the finite-sample identity
   and the joint limit.

[Measurable maximizers](../../lean/Asymptotics/Families/SkewTHalfReported.lean)
exist almost surely for every $n\ge3$. At **finite** true df, the
[ordinary finite MLE exists](../../lean/Asymptotics/Families/SkewTHalfFinite.lean)
with limiting probability $\Pr(T>0)$, including at $\nu_0=1$.

**The two nuisance estimates.** Let $I$ be the covariance of $G$.
In [standardized coordinates](../../lean/Asymptotics/Families/SkewTHalfChart.lean),
let $V$ maximize $G^T v-v^T I v/2$. The shape component is unrestricted
in the interior, nonnegative at $\kappa_0=0$ and nonpositive at
$\kappa_0=1$. The [joint estimator theorem](../../lean/Asymptotics/Families/SkewTHalfProjected.lean)
adds the two coordinates

$$
\sqrt n\left(\log(\hat\omega/\omega_0),\hat\kappa-\kappa_0\right)
\Rightarrow V.
$$

The [physical version](../../lean/Asymptotics/Families/SkewTHalfPhysical.lean)
also gives $n\hat h\Rightarrow D/c$ and
$n/(s\hat\alpha)\Rightarrow T\sqrt{1+\kappa_0}/(c\omega_0)$.

The fitted pair maximizes a likelihood with a smoothing term. To compare
it to the hard fit, take a trial [halfway towards the projected score](../../lean/Asymptotics/Families/SkewTHalfMidpoint.lean)
in the log-scale and inverse-df chart. Along that segment the leading
directional score retains at least half the quadratic curvature. If the
root-$n$ error from the projection stayed away from zero, this trial would
give a nonvanishing improvement in the hard likelihood. That contradicts
the regret bound. [Tightness and a uniform gradient expansion](../../lean/Asymptotics/Families/SkewTHalfApprox.lean)
make the argument apply to any measurable global choice.

**Exact selection needs more.** Even an arbitrarily small nonzero
displacement can change which model is reported. Keep the winning
displacement and width fixed while moving $\hat\kappa$ to $\kappa_0$.
The [loss from changing the smoothing term](../../lean/Asymptotics/Families/SkewTHalfPenaltyLip.lean)
is at most $O_P(1)|\hat\kappa-\kappa_0|$ on the smooth branch. The proof
bounds the contribution of distant mark $i$ by a constant times $i^{-3/2}$
per unit change in inverse df.
On a hard branch the smoothing loss is zero. Consequently the
[possible improvement in the hard likelihood](../../lean/Asymptotics/Families/SkewTHalfPinLaw.lean)
divided by $\sqrt n|\hat\kappa-\kappa_0|$ tends to zero in probability,
using zero at exact equality.

Away from a vanishing score margin the [efficient score decides contact](../../lean/Asymptotics/Families/SkewTHalfDecision.lean).
The [joint selection theorem](../../lean/Asymptotics/Families/SkewTHalfSelected.lean)
appends the exact inverse-df indicator at either endpoint. Its limiting
probability is $1/2$, independently of the edge decision. In particular
at half-normal truth the [ordinary finite MLE probability](../../lean/Asymptotics/Families/SkewTHalfNormalFinite.lean)
tends to $(1-p_H)/2$, where $p_H$ is the same hard probability as for
skew-normal. This accounts for ties by using a measurable rule that
prefers finite fits. The likelihood ratio against the fixed truth and
high-probability uniqueness of the sample optimizer remain in the
[written analysis](../evaluations/2026-12-13-st-half.md#joint-limit-and-face-probabilities).

### Bhattacharjee at uniform truth

Suppose $X$ is uniform on $[m-a,m+a]$. Fit a uniform interval convolved
with Gaussian noise. The half-width and noise scale are free. The centre
can be free or held at $m$. In either case the hard candidate is the
shortest admissible interval covering every observation.

The [joint law](../../lean/Asymptotics/Families/BhattUniformLaw.lean)
applies to any measurable choice that maximizes the closed likelihood
with probability tending to one. [Such choices exist](../../lean/Asymptotics/Families/BhattRule.lean)
almost surely for each sample size of at least two. Write $D_L,D_R$ for
the winning inward endpoint shifts from truth and $T$ for its noise
width in units of $2a/n$. Then

$$
\frac{n}{2a}(\hat m-m,\hat a-a,\hat\sigma)
\Rightarrow ((D_L-D_R)/2,-(D_L+D_R)/2,T).
$$

The same theorem reports the log gains over the best cover and over
truth, jointly with the indicator of exactly zero noise.

* The [marked race](../../lean/Asymptotics/Families/BhattRace.lean)
  sorts observations by depth from their nearer endpoint. The limits
  are half the successive sums of independent unit exponentials, marked
  by independent fair signs. A [conditional coupling](../../lean/Asymptotics/Families/BhattCoupling.lean)
  preserves choices even if the rule depends on sample order.
* [Entry](../../lean/Asymptotics/Families/BhattEntry.lean) holds eventually
  almost surely for every global maximizer. It uses compact confinement
  and a strict [square-root affinity bound](../../lean/Asymptotics/Families/BhattExclusion.lean)
  for narrower intervals. Inside the chart, pairing equal ranks from
  opposite edges and applying convexity gives a [common compact window](../../lean/Asymptotics/Families/BhattWindow.lean)
  for competitive smooth trials. The limiting winner is [almost surely unique](../../lean/Asymptotics/Families/BhattWinner.lean).
* With the centre held, doubling the common displacement from the hard
  fit and the width gives the one-edge EMG coordinates with exactly
  the same gain. With free centre, separate displacements must use
  **one common width**. [Issue #87](https://github.com/JonasMoss/univariateML/issues/87)
  tracks evaluation of the hard probabilities.
* [Two selectors with opposite tie preferences](../../lean/Asymptotics/Families/BhattUniformFinite.lean)
  give limiting probabilities $p$ for existence of a hard maximizer,
  $1-p$ for existence of an ordinary MLE and zero for their overlap,
  where $p$ is the hard probability for the chosen mask.

### Pareto IV and transformed gamma

With the Pareto IV threshold and scale held, limits 4 and 5 give the
same experiment. The log excesses $\log((X-\mu)/s)$ are exponential
with rate $\lambda_0$. [ParetoIVSharp](../../lean/Asymptotics/Families/ParetoIVSharp.lean)
proves that the sharp fit strictly beats every finite shape pair
almost surely for every $n\ge1$. The rate estimate is the reciprocal
sample mean of these log excesses. It satisfies
$n\lambda_0/\hat\lambda\sim\mathrm{Gamma}(n,1)$ exactly, and
$\sqrt n(\hat\lambda/\lambda_0-1)$ converges to a standard normal.

Freeing the scale lets the sharp endpoint follow an extreme observation.
[Pareto IV](../../lean/Asymptotics/Families/ParetoIVSelection.lean)
and [transformed gamma in both orientations](../../lean/Asymptotics/Families/TrGammaEdgeLaw.lean)
each have a joint law for the width, scale, rate, physical shapes and
exact sharp decision. Poisson spacings decide the fit independently of
the limiting Gaussian rate fluctuation. The ordinary shapes are recorded
as zero on sharp selection. The sharp endpoint is the sample minimum
except at the transformed gamma power truth, where it is the maximum.
With probability tending to one, a measurable choice attains the closed
optimum and all competitors on the [Weibull](../../lean/Asymptotics/Families/ParetoIVWeibull.lean)
or [lognormal](../../lean/Asymptotics/Families/TrGammaEdgeSelection.lean)
face respectively lose strictly.

**How often does a finite MLE exist?** Choose twice, breaking ties first
in favour of the sharp fit and then in favour of a finite fit. On samples
where both rules work, they disagree exactly when both branches attain
the optimum. [SelectionPriority.limits](../../lean/Asymptotics/Basic/SelectionPriority.lean)
shows that if both sharp probabilities tend to the same $p$ and failures
vanish in probability, then sharp attainment has limiting probability $p$,
finite attainment has limiting probability $1-p$ and joint attainment
has limiting probability zero. This leaves uniqueness within a branch open.
Each profile defines its own $p$. The numerical estimates,
likelihood gains and second-order rate corrections are outside these Lean results.

### Combining spacing decisions with regular scores

[`joint_sum`](../../lean/Asymptotics/Basic/IIDMixingSum.lean)
pairs a fixed measurable function of the entire iid sequence with
a normalized sum of integrable scores. Given a weak limit for the sum,
the joint limit is the product law. Replacing the first $\lfloor\sqrt n\rfloor$
observations by an independent copy leaves the normalized sum unchanged
in the limit by the strong law. The [subsequence transfer](../../lean/Asymptotics/Basic/PathwiseTransfer.lean)
then allows pathwise optimization along convergent subsequences of a
tight comparison variable in a space with compact closed balls.
The Gaussian score itself need only converge in distribution.

### Half-t

The [three estimator laws](../evaluations/2026-12-13-ht-fit.md)
have a free endpoint. At the optimum it equals the minimum $M$.
The limit of $n(M-\mu)$ is exponential with rate equal to the true
right-hand density at the endpoint, independent of the regular scores.
All three results give global attainment with probability tending to one,
existence of measurable choices and the limit for any such choice.
Exact fits can use arbitrary fallback on a vanishing event.

**Finite degrees of freedom.** Allow $\nu\ge1$ with scale known or fitted.
[Scale confinement](../../lean/Asymptotics/Families/HalfTMinScale.lean)
uses only an atomless law and an integrable benchmark. For the
[compact comparison](../../lean/Asymptotics/Families/HalfTMinFiniteConfine.lean),
equal endpoints let us fold the full Student Hellinger affinity.
Moving the endpoint left decreases the density throughout the true
support. Moving it right by a fixed amount eventually violates support.
Thus all feasible trials beating the truth concentrate even under Cauchy
tails, where a second moment argument would fail.

Write $Z=(Z_s,Z_a)\sim N(0,I)$ for the [limiting scores](../../lean/Asymptotics/Families/HalfTMinFinite.lean)
at the minimum in log scale and reciprocal degrees of freedom. Put
$b=I_{as}/I_{ss}$ for free scale and $b=0$ for held scale. Set
$Q=Z_a-bZ_s$, $J=I_{aa}-bI_{sa}$. The [projection](../../lean/Asymptotics/Families/HalfTMinFiniteProjection.lean)
has reciprocal-shape coordinate $V=Q/J$ for $\nu>1$ and
$V=\min(0,Q)/J$ for $\nu=1$. Its log-scale coordinate is
$U=(Z_s-I_{sa}V)/I_{ss}$ for free scale and zero for held scale.
[`finiteChoice.law`](../../lean/Asymptotics/Families/HalfTMinFiniteFit.lean)
gives the physical limits $\sigma U$ and $-\nu^2 V$ for the two
root-$n$ errors. At Cauchy truth the fitted shape equals one with
limiting probability $1/2$. The exact decision agrees with a nonnegative
empirical efficient score with probability tending to one. The sign
is reversed in the ordinary degrees-of-freedom coordinate.

**Half-normal truth with free scale.** [Global consistency](../../lean/Asymptotics/Families/HalfTMinGlobal.lean)
and the [physical law](../../lean/Asymptotics/Families/HalfTMinGlobalPhysical.lean)
cover every location and positive scale. Write $y_i=X_i-M$ and
$R^2=\sum y_i^2/n$. With probability tending to one the fit selects
the half-normal exactly when $\sum(y_i/R)^4\le 3n$. Its probability
tends to $1/2$. The limit of $\sqrt n/\widehat\nu$ now projects onto
the **nonnegative** half-line. This is the other end of the same
reciprocal-shape interval.

The likelihood gain formulas and the [misspecified subunit case](../evaluations/2026-12-13-ht-subunit.md)
remain written results. No finite-sample uniqueness claim is needed.

### Double Pareto

At Pareto or power truth use signed log excesses in true rate units.
For independent standard exponential spacings $E_0,E_1,\ldots$, put
$B_m=\sum_{k=1}^m E_k$, $A_m=\sum_{k=1}^m k E_k$ and
$D_m=B_m-2\sqrt{A_m}$. [Localization](../../lean/Asymptotics/Families/DPKnot.lean)
excludes distant ranks. A [tie](../../lean/Asymptotics/Families/DPKnotUnique.lean)
would force the last spacing to take one of at most two values given
its predecessors. Hence $M=\arg\max_{m\ge0}D_m$ is almost surely unique.

The [knot scores](../../lean/Asymptotics/Families/DPKnotProfile.lean)
match the finite likelihood profiles. In
[DPKnotDecision](../../lean/Asymptotics/Families/DPKnotDecision.lean),
`iid_agree` gives a shared unique maximizing knot for both masks with
probability tending to one. The second knot and the opposite face are
excluded on this event. The first knot ($M=0$ in the limit) represents
an unattained supremum. The joint law `face_law` gives both masks the
same limit $(M,E_0+B_M,\sqrt{A_M},D_M)$ for zero-based rank, scaled
signed log endpoint, scaled reciprocal escaping rate and gain.
The free fit also has an independent standard normal limit for the
root-sample-size relative error of the surviving rate. The result
`any_iid_law` allows arbitrary measurable maximizing choices on the
standardized sample. See the [orientation table and proof](../evaluations/2026-12-13-dblpareto-faces.md)
for the original units and the separate written argument for positive
probabilities at all later ranks.

### Checks for the estimator laws

The held-location positive-rate IG build checked these 16 modules. The audit of
110 theorem declarations found only `propext`, `Classical.choice` and
`Quot.sound`.

```bash
python3 dev/tools/cloud-lean-check.py \
  Asymptotics.Families.NIGIGHeld{Attain,Candidate,Comparison,Competitor,Confine,Decision} \
  Asymptotics.Families.NIGIGHeld{Geometry,Global,Law,Outcome,Probability,Quadratic} \
  Asymptotics.Families.NIGIGHeld{Rate,Reject,Restricted,Rule}
```

The Cauchy-truth NIG build checked these 26 modules. The audit of
302 theorem declarations found only `propext`, `Classical.choice` and
`Quot.sound`.

```bash
python3 dev/tools/cloud-lean-check.py \
  Asymptotics.Basic.PathLimit \
  Asymptotics.Families.NIGCauchy{Confine,Contrast,Coupling,Decision,Draw,Driver} \
  Asymptotics.Families.NIGCauchy{Events,Finite,Fit,Global,Independent,Magnitude} \
  Asymptotics.Families.NIGCauchy{Path,Physical,Rate,Recovery,Regular,Report} \
  Asymptotics.Families.NIGCauchy{Sample,Selector,Stable,Sum,Transport,Trial} \
  Asymptotics.Families.NIGCauchyWindow
```

The skew-Cauchy NIG build checked these 26 modules. The audit of
285 theorem declarations found only `propext`, `Classical.choice` and
`Quot.sound`.

```bash
python3 dev/tools/cloud-lean-check.py \
  Asymptotics.Basic.CompactLimit \
  Asymptotics.Basic.CompactTransfer \
  Asymptotics.Local.RelativeContrast \
  Asymptotics.Families.NIGSide{Base,Bessel,Bounds,Coercive,Confine,Contrast} \
  Asymptotics.Families.NIGSide{Decision,Envelope,Expansion,Finite,Fit,Global} \
  Asymptotics.Families.NIGSide{Improve,Joint,Mass,Optimum,Orientation,Recovery} \
  Asymptotics.Families.NIGSide{Regular,Report,Scale,Score,Selector}
```

The Gaussian-truth NIG build checked these 42 modules. The audit of
450 theorem declarations found only `propext`, `Classical.choice` and
`Quot.sound`.

```bash
python3 dev/tools/cloud-lean-check.py \
  Asymptotics.Families.NIGNormal{Attain,Base,Bessel,Bounds,Chord,Closed,ClosedLAN,Compact} \
  Asymptotics.Families.NIGNormal{CompactMax,Confine,Convolution,Cubic,Dominate,Exact,FaceLaw} \
  Asymptotics.Families.NIGNormal{Global,LLN,Law,Mixture,OneChord,Orientation,Physical,Pole} \
  Asymptotics.Families.NIGNormal{PoleBound,Rate,Ray,Recovery,Refit,RefitApprox,RefitLimit} \
  Asymptotics.Families.NIGNormal{Report,Scaled,Selection,Selector,Sign,Straight} \
  Asymptotics.Families.NIGNormal{StraightInverse,Transport,Triangle,Win,Window,Witness}
```

The joint Lévy estimator build checked these 28 modules. The audit of
231 theorem declarations found only `propext`, `Classical.choice` and
`Quot.sound`.

```bash
python3 dev/tools/cloud-lean-check.py \
  Asymptotics.Families.NIGLevy{Attain,Base,Best,Bonus,Chord,Comparison,Curvature,Events,Exact} \
  Asymptotics.Families.NIGLevy{Expansion,GainSmall,Geometry,JointFit,Limit,Local,Loss,Model} \
  Asymptotics.Families.NIGLevy{Projection,Reject,Rule,Selector,Strict,Tilt,Transfer} \
  Asymptotics.Families.NIGLevy{Uniform,Window,Wins,Witness}
```

The NIG selection and Lévy rate build checked these 40 modules.
The audit of 314 theorem declarations found only `propext`,
`Classical.choice` and `Quot.sound`.

```bash
python3 dev/tools/cloud-lean-check.py \
  Asymptotics.Basic.{ConditionalDecision,SigmaCompactSelection} \
  Asymptotics.Families.{NIGContinuationIGLaw,NIGSecondIGTrace} \
  Asymptotics.Families.NIGIG{Attain,Away,Chord,Close,Conditional,Decision,Exact,FaceClose} \
  Asymptotics.Families.NIGIG{LikelihoodRatio,Margin,NoiseTaylor,Opposite,Physical,Reject} \
  Asymptotics.Families.NIGIGRestricted{Gain,Law,Near,Sup} \
  Asymptotics.Families.NIGIG{Rule,SelectedLaw,Selector,SelectorOrientation,SetNoise,Uniform} \
  Asymptotics.Families.NIGLevy{ApproxDecision,ApproxProfile,Consistent,Decision,Exclusion,Fit,Global} \
  Asymptotics.Families.NIGLevy{Log,Near,Nearly,ProfileIid,Trial}
```

The earlier NIG build checked these 42 modules. The audit of 549 theorem
declarations found only `propext`, `Classical.choice` and `Quot.sound`.

```bash
python3 dev/tools/cloud-lean-check.py \
  Asymptotics.Basic.{ApproxSelector,ClosedGraphTransfer,LaplaceDetermination,RelativeArgmax} \
  Asymptotics.Families.{HalfFaceJointLaw,ScoreTailJoint,NIGNoiseDecision} \
  Asymptotics.Families.NIGCauchy{Arcsine,Kernel,Optimum,Race,Radial} \
  Asymptotics.Families.NIGIG{Approx,ApproxExist,Comparison,Competitor,Curvature,Fit,Gain,Global,Local,Near,Orientation,Sup} \
  Asymptotics.Families.NIGIGExpansion{,Compact,Crossing,Sample,Upper} \
  Asymptotics.Families.NIGLevy{Decision,Gain,Joint,Law,Profile,ProfileIid,Score,ScoreHeld,ScoreInverse,Stable} \
  Asymptotics.Families.NIGNormalDecision{,Gradient,Law}
```

The held-mean SGED build checked all 15 targets below. The audit of
161 theorem declarations found only `propext`, `Classical.choice` and
`Quot.sound`.

```bash
python3 dev/tools/cloud-lean-check.py \
  Asymptotics.Families.SgedMean{,Beat,Cluster,Fraction,Hard,Iid,Report,Rule,RuleRace} \
  Asymptotics.Families.SgedMean{Selection,Selector,SelectorEnvelope,Tight,Unique,Window}
```

The all-free SGED build checked these 33 modules. The audit of 304
theorem declarations found only `propext`, `Classical.choice` and
`Quot.sound`.

```bash
python3 dev/tools/cloud-lean-check.py \
  Asymptotics.Basic.ConditionalDecision \
  Asymptotics.Families.Sged{Affine,AffineLaw,AffineReport,Approx,Attainment,Branches,Conditional,Coupling} \
  Asymptotics.Families.Sged{Data,DataMeasurable,DataRace,DataRule,First,Hard,Iid,Prefer} \
  Asymptotics.Families.SgedScalar{,Independent,Law,Limit,Product,Split} \
  Asymptotics.Families.Sged{Slow,Soft,ThinLaw,ThinOrder,ThinSplit,Tight,TightRace,Usc,UscClosure,UscCompact}
```

The free-skew and lognormal comparison build covered 21 changed modules.
The audit of all 272 theorem declarations found only `propext`,
`Classical.choice` and `Quot.sound`. The second command checks downstream
fixed-skew results after sharing the compact-window transfer.

```bash
python3 dev/tools/cloud-lean-check.py \
  Asymptotics.Basic.CompactSelection \
  Asymptotics.Families.GB2Normal{Quadratic,QuadraticFit,QuadraticSlope,Score,ScoreTransfer} \
  Asymptotics.Families.GedMovingSelection \
  Asymptotics.Families.SgedFree{Argmax,Chart,Cutoff,Decision,Edge,Gap,Held,HeldPower} \
  Asymptotics.Families.SgedFree{Moments,MomentsChart,Product,Selection,Stationary,Transfer}
python3 dev/tools/cloud-lean-check.py Asymptotics.Families.{GedAffineLaw,GedPhysicalSymmetric,GedTransferPreference}
```

The joint estimator laws for the normal and uniform faces passed the
following 38-module build. The audit of all 438 theorem declarations
found only `propext`, `Classical.choice` and `Quot.sound`.

```bash
python3 dev/tools/cloud-lean-check.py \
  Asymptotics.Families.BhattNormalJoint{,Affine,Chart,Report} \
  Asymptotics.Families.EMGNormalJoint{,Affine,Optimal,Physical,Rule,Selector} \
  Asymptotics.Families.GedAffine{,Law,Report} \
  Asymptotics.Families.GedLocal{,Positive,Race} \
  Asymptotics.Families.GedPhysical{,Attainment,Closure,Compact,Preference,Rule,Score,Symmetric} \
  Asymptotics.Families.GedTransfer{Chart,Coupling,Law,Preference,Report,Summary} \
  Asymptotics.Families.NormalFace{Approx,Bound,Limit,LimitGain,LimitPhysical,LimitScale,Pair,Report}
```

The normal and uniform builds checked 28 changed modules and three downstream
Bhattacharjee modules. The axiom audit covered all 499 theorem declarations
in the 28 changed modules. It found only `propext`, `Classical.choice` and
`Quot.sound`.

```sh
python3 dev/tools/cloud-lean-check.py   Asymptotics.Basic.BoundaryQuadratic   Asymptotics.Families.NormalFace{Fit,Comparison,Decision,Maximum}   Asymptotics.Families.EMGNormal{Moments,MomentsLaw,MomentsSign,SampleDefs,Sample}   Asymptotics.Families.EMGNormal{Chart,Decision,Compact,Exponential,Attainment}   Asymptotics.Families.Bhatt{Eighth,MatchedEight,MatchedEightSample,Rule}   Asymptotics.Families.BhattNormal{Chart,Decision,Win}   Asymptotics.Families.Ged{Moving,MovingGain,MovingSelection,Winner,WinnerWindow,WinnerContact}   Asymptotics.Families.Bhatt{Preference,UniformLaw,UniformFinite}
```

The Pareto IV and transformed gamma build checked these 13 modules.
All 179 theorem declarations used only `propext`, `Classical.choice` and
`Quot.sound`.

```sh
python3 dev/tools/cloud-lean-check.py   Asymptotics.Basic.SelectionPriority   Asymptotics.Families.ParetoIV{Attainment,Decision,Free,Physical,Selection,Sharp,Weibull}   Asymptotics.Families.TrGamma{EdgeChart,EdgeLaw,EdgeSelection,Preference,Priority}
```

The Bhattacharjee build checked 28 family modules and the extraction
of [binary decision convergence](../../lean/Asymptotics/Basic/BinaryDecision.lean)
from `SkewTHalfIndependence`. All 352 theorem declarations in those 30
modules used only `propext`, `Classical.choice` and `Quot.sound`.
The build also rechecked the two downstream skew-t results.

```sh
python3 dev/tools/cloud-lean-check.py \
  Asymptotics.Basic.BinaryDecision \
  Asymptotics.Families.Bhatt{Agreement,Attainment,Blocks,Chart,Closed,Coupling,Cover,Depth} \
  Asymptotics.Families.Bhatt{Entry,Exclusion,Experiment,Interior,Inverse,Localization,Mass} \
  Asymptotics.Families.Bhatt{Moving,Preference,Race,Rule,Selector,Signs,Spread} \
  Asymptotics.Families.Bhatt{UniformFinite,UniformLaw,Unique,Win,Window,Winner} \
  Asymptotics.Families.SkewTHalf{Independence,Selected,NormalFinite}
```

The skew-t projection and exact selection build checked the 25 modules
below. All 243 theorem declarations used only `propext`, `Classical.choice`
and `Quot.sound`.

```sh
python3 dev/tools/cloud-lean-check.py \
  Asymptotics.Basic.MidpointRegret \
  Asymptotics.Families.SkewTHalf{Approx,ArgLip,BulkLip,Center,Chart,CompactLip,Cone} \
  Asymptotics.Families.SkewTHalf{Decision,DecisionBound,DensityLip,Gradient,Midpoint,NormalFinite} \
  Asymptotics.Families.SkewTHalf{Objective,PenaltyLip,Physical,Pin,PinLaw,Projected,Proxy} \
  Asymptotics.Families.SkewTHalf{Segment,Selected,Sign,TailLip}
```

The earlier skew-t edge build checked 32 changed modules and rechecked the skew-normal
and EMG results below. The audit of all 418 theorem declarations in the
32 modules found only `propext`, `Classical.choice` and `Quot.sound`.

```sh
python3 dev/tools/cloud-lean-check.py \
  Asymptotics.Basic.{ConditionalCoupling,IIDMixing,MovingCoupling,SmoothingGapWindow} \
  Asymptotics.Families.{LeftLayerRaceVariation,SmoothingPoissonWinner} \
  Asymptotics.Families.SkewTHalf{Agreement,Attainment,Bulk,BulkLaw,Coupling,Finite,Gain,Global} \
  Asymptotics.Families.SkewTHalf{Hard,Independence,Joint,Kernel,Law,Localization,Moments,Pair} \
  Asymptotics.Families.SkewTHalf{Penalty,Profile,Quantile,Race,Regret,RegretLaw,Reported} \
  Asymptotics.Families.SkewTHalf{Unique,Win,Window} \
  Asymptotics.Families.{SkewNormalGlobal,SkewNormalFinite,LeftEMGEdgeGlobal}
```

The skew-normal build checked 18 modules, including the shared moment
and spacing results. The audit found only `propext`, `Classical.choice`
and `Quot.sound` across all 311 theorem declarations.

```sh
python3 dev/tools/cloud-lean-check.py \
  Asymptotics.Basic.RowMean Asymptotics.Families.LeftLayerRaceScoreBound \
  Asymptotics.Families.SkewNormal{Agreement,Attainment,Bulk,Chart,Entry,Finite,Global,Joint} \
  Asymptotics.Families.SkewNormal{Law,Physical,Profile,Quantile,Race,Report,Selection,Window}
```

The global EMG and half-t build checked 32 modules. An audit of all 399
theorem declarations found only `propext`, `Classical.choice` and `Quot.sound`.

```sh
python3 dev/tools/cloud-lean-check.py \
  Asymptotics.Confine.SupportGap \
  Asymptotics.Families.LeftEMGEdge{Confine,Decision,Diameter,Far,Full,FullFit,FullReport} \
  Asymptotics.Families.LeftEMGEdge{Global,KL,Residual,Selector,Transfer,Truth} \
  Asymptotics.Families.HalfTMin{Global,GlobalCore,GlobalPhysical,KL,Scale} \
  Asymptotics.Families.HalfTMinFinite{,Bounds,Confine,Fit,Gradient,Hessian,Limit,LimitPhysical,Projection} \
  Asymptotics.Families.HalfTMinFiniteGlobal{,Core,Min,Select}
```

The selection build checked 22 modules. The audit of all 343 theorem
declarations in them found only `propext`, `Classical.choice` and `Quot.sound`.

```sh
python3 dev/tools/cloud-lean-check.py \
  Asymptotics.Basic.{IIDMixing,IIDMixingSum,PathwiseTransfer,SmoothingSelector} \
  Asymptotics.Families.DPKnot{Decision,Joint,Profile,Unique,UniqueRate,UniqueSample} \
  Asymptotics.Families.HalfTMinSelect{,Gradient,Local} \
  Asymptotics.Families.LeftEMGEdge{Joint,Kernel,Law,Sample,SampleFit,SampleLaw,Unique,Winner,Window}
```

The earlier target build also checks the three repaired NIG
inverse-Gaussian escape patterns. The axiom audit covered 371 theorem
declarations in these 17 modules and found only `propext`,
`Classical.choice` and `Quot.sound`.

```sh
python3 dev/tools/cloud-lean-check.py \
  Asymptotics.Basic.Smoothing{Gap,GapWindow,Penalty,Unique,UniquePair,Winner} \
  Asymptotics.Families.{DPKnot,HalfTMin,HalfTMinNormal} \
  Asymptotics.Families.LeftEMGEdge{Gap,Penalty,Race,Recovery,Window} \
  Asymptotics.Families.NIG{ContinuousTrace,DistinctEscape,FaceSeparation}
```

## What the envelope proof gives

Take any real function on the line. At all but countably many points,
any two differentiable functions touching it locally from below have
the same slope. No derivative of the envelope is required. If the two
slopes differ, choose two rational slopes strictly between them. After
subtracting either rational linear function, the envelope has a minimum
at the contact on one common interval with rational endpoints. Those
four rationals can certify at most one point, by comparing the two
minimum inequalities at any proposed pair of points.

[Envelope.countable_exceptions](../../lean/Asymptotics/Basic/EnvelopeSlope.lean)
proves this statement. For a jointly lower semicontinuous envelope the
[minimum graphs](../../lean/Asymptotics/Basic/MinGraph.lean) give a measurable
cover of the exceptional set, so Fubini applies even without a measurable
choice of optimizers. [Envelope.ae_pair](../../lean/Asymptotics/Basic/EnvelopePair.lean)
gives both slopes simultaneously for two atomless coordinates under a
product reference measure.

### Application to the half-family limit

With ordered arrivals $E_0,E_1,\ldots$ indexed from zero in Lean, the
best hard trial has value $E_0$. A positive width $A$ and join $D$ give

$$
D-A-\sum_i L\left(\frac{(D-E_i)_+}{A}\right).
$$

Here $L(x)=(x/c)^\nu$ or
$L(x)=(\nu+1)\log(1+(x/c)^2/\nu)/2$, with positive $c,\nu$.
Fix $s=E_{k+1}>0$, restrict $D\le s$ and put $j=D/s$, $a=A/s$, $u=E_0/s$.
Later marks cost zero. Vary $s$ while holding all ratios fixed.
Its slope gives $q=j-a$ on a positive trial and $u$ on the hard trial.
A positive trial matching or beating the hard value must have $q\ge u$ since the
costs are nonnegative. Then $j=q+a>u$, so the first penalty is strictly
positive and $q>u$. The scale slopes therefore exclude a tie between
the hard trial and a positive winner almost surely.

At fixed $q>u$, varying $u$ gives slope $v L'(1+(q-u)v)$ for $v=1/a$.
It increases strictly with $v$ for both losses, even for powers below
one. Hence the slopes determine the width and then the join. A contact
at any other mark needs no derivative.

* [ThinEdge.window_winner](../../lean/Asymptotics/Families/EdgeWindow.lean)
  gives **existence and uniqueness** almost surely on a finite window
  with positive last mark and a joint density. The [attainment proof](../../lean/Asymptotics/Families/EdgeAttain.lean)
  confines any strict improvement to a compact rectangle. The [change to ratios](../../lean/Asymptotics/Families/EdgeRatio.lean)
  preserves null sets.
* [ThinEdge.power_path and student_path](../../lean/Asymptotics/Families/EdgeGlobal.lean)
  give **at most one** winner almost surely for monotone divergent
  arrivals with absolutely continuous finite windows. Any two winners
  fit in a common window. Existence follows if the joins of all trials
  matching or beating the hard trial are bounded above. The two path
  theorems leave that bound and the verification of the arrival
  hypotheses for a particular process to the caller.

### Confinement and the Poisson winner

For every fixed $\nu>0$, [power_winner and student_winner](../../lean/Asymptotics/Families/EdgeWinner.lean)
give **exactly one maximizer almost surely** for the full infinite
criterion under independent rate-one exponential spacings. This includes
the hard trial. The proof uses the [power](../../lean/Asymptotics/Families/EdgePowerMass.lean)
and [Student](../../lean/Asymptotics/Families/EdgeStudentMass.lean) half-density
heights at zero for $c$. These make $\int_0^\infty e^{-L(t)}\,dt=1$.
The shape and scale cannot both be chosen arbitrarily in this step.

The main deterministic result is a bound valid for every $D\in\mathbb R$
and $A>0$ on a single path. Write $F(D,A)$ for the criterion above.
For $E_i/(i+1)\to1$, there are $1<r<b$ and a finite $K$ with

$$
rF(D,A)+(b-r)D+(r-1)A\le K.
$$

Here is why both coefficients can be made strictly positive.

1. [Integral bound](../../lean/Asymptotics/Families/EdgeIntegral.lean).
   Choose $T>0$ beyond which $L\ge2$. Up to $T$, the inequality
   $L\ge1-e^{-L}$ saves at least the unused tail mass
   $\delta=\int_T^\infty e^{-L(t)}\,dt>0$ over the bound $x-1$
   on $\int_0^x L(t)\,dt$. Take $1<b<\min(2,1+\delta/T)$.
   Then $\int_0^x L(t)\,dt\ge bx-1$ for every $x\ge0$, extending
   beyond $T$ by $L\ge2$.
2. [Grid comparison](../../lean/Asymptotics/Families/EdgeGrid.lean).
   Choose $1<r<b$. Unit rate gives $E_i\le M+ri$ for a finite $M$.
   For $D\ge M$ put $n=\lfloor(D-M)/r\rfloor$. Since $L$ is
   nondecreasing, the first $n$ marks cost at least
   $\sum_{j=1}^n L(rj/A)\ge bn-A/r$ by the right rectangle sum.
   [prefix_bound](../../lean/Asymptotics/Families/EdgeBound.lean) also works
   for finite data whenever those $n$ marks satisfy the same upper bound.
3. [Uniform bound](../../lean/Asymptotics/Families/EdgeConfine.lean).
   Substitute $rn>D-M-r$ to get the display with $K=b(M+r)$.
   For $D<M$ it follows directly from nonnegative costs. Every trial
   matching the hard value also satisfies $D\ge E_0+A$, so the
   competitive joins and widths are bounded.

The [clock construction](../../lean/Asymptotics/Families/EdgeClock.lean)
uses the strong law and a [linear change of coordinates](../../lean/Asymptotics/Families/EdgePrefix.lean)
from independent spacings to ordered marks. This discharges the arrival
hypotheses. [eventual_winners](../../lean/Asymptotics/Families/EdgeGlobal.lean)
gives exact equality of the rescaled finite-window maximizer set and
the full set for all sufficiently large windows. The cutoff depends on
the path. These windows are restrictions of the limiting criterion.

### From arrivals to iid samples

Work in the [unit broad-scale coordinates](../evaluations/2026-12-13-twopiece-half.md#coordinates)
with true shape $v$ and density height $c$. Put $Y_i=ncX_i$, $D=ncd$,
$A=na$ and write $w$ for the occupied width. For fitted shape $u$ let
$L_u(x)=\phi_u(x/c)$, keeping $c$ fixed at truth. The two
[half-density instances](../../lean/Asymptotics/Families/EdgeDensity.lean)
are normalized for every positive true shape. Restrictions on fitted
parameters and the availability of held moments still apply.

[power_sample and student_sample](../../lean/Asymptotics/Families/EdgeSample.lean)
give positive constants $\delta,\epsilon,C$. For every $n\ge1$ and
$B>0$, outside a set of outer probability at most $C/B$, **one bound
holds for all local trials at once**. The domain is
$|u-v|<\delta$, $D<\delta n$, $0\le A\le\delta n$, $0<w\le1+\delta$.
A hard trial ($A=0$) requires $D\le\min_iY_i$. Write $H$ for the change
in the broad-side log likelihood. If $H\le D+\epsilon|D|+U$, then

$$
H-n\log(1+A/(nw))-\sum_i L_u((D-Y_i)_+/A)
+\epsilon(|D|+A)\le C(B+2)+U.
$$

The sum is zero at an admissible hard trial. In particular, if the bulk
allowance is $U-a t^2$ with $a>0$ and the trial's gain is at least $-V$,
[Margin.competitive](../../lean/Asymptotics/Families/EdgeSample.lean)
bounds $\epsilon(|D|+A)+a t^2$ by $C(B+2)+U+V$. Here $t$ can be the
root-$n$ regular displacement. The bulk inequality is a premise of this
general result. The next section supplies it for held shape.

* [moving_gain](../../lean/Asymptotics/Families/EdgeMoving.lean) retains
  one slope strictly above one for all nearby shapes. Uniform continuity
  suffices on a compact residual interval. Monotonicity controls its tail.
* The [count bound](../../lean/Asymptotics/Families/EdgeSampleCount.lean)
  gives at least $z/r-B$ observations of depth at most $z$ throughout
  the local window. Thus the zero-based order statistic of rank $i$
  is at most $r(B+1+i)$ when this threshold is inside the window.
  [Sorting with ties](../../lean/Asymptotics/Families/EdgeOrder.lean) and
  the [finite grid estimate](../../lean/Asymptotics/Families/EdgeEmpirical.lean)
  yield the same two positive coefficients as on the infinite path.
  The proof uses an empirical count event directly.
* The [log normalizer](../../lean/Asymptotics/Families/EdgeNormalizer.lean)
  costs at least $(1-\epsilon)A$ locally. The [remaining margin](../../lean/Asymptotics/Families/EdgeMargin.lean)
  absorbs this error and the error in the join term.

### Broad-side expansion

[Equation (7)](../evaluations/2026-12-13-twopiece-half.md#2-broad-side-expansion-and-ordered-depths)
splits the occupied side into a change at a fixed join and a translation.
Let $\mathcal B_n(d,b,u)$ sum the log densities of the half family at
scale $b$ and shape $u$, evaluated at $(X_i-d)_+$. For both families
and every $v>0$, the [translation theorems](../../lean/Asymptotics/Families/BroadFamilies.lean)
give

$$
\left|\mathcal B_n(d,b,u)-\mathcal B_n(0,b,u)-ncd\right|
\le \epsilon n|d|.
$$

Almost surely, for each $\epsilon>0$ there is a neighborhood of $(0,1,v)$
on which this holds for all sufficiently large $n$. This includes
data-dependent choices, either sign of $d$, and $d=0$. The analytic
result allows moving shapes even below the GED fitting bound.

* [Clipped secants](../../lean/Asymptotics/Families/BroadContinuous.lean)
  extend continuously at zero displacement for every positive observation.
  For [concave powers](../../lean/Asymptotics/Families/BroadPower.lean),
  $1-z^u\le 1-z$ on $[0,1]$ controls an entire segment reaching the join.
  Over $v/2\le u\le 2v$ the smallest exponent in the
  [GED envelope](../../lean/Asymptotics/Families/BroadPowerEnvelope.lean)
  is $v/2-1>-1$. [Student](../../lean/Asymptotics/Families/BroadStudent.lean)
  has a constant envelope.
* [Integrating the negative density derivative](../../lean/Asymptotics/Families/BroadMean.lean)
  gives the coefficient $c$. The [local uniform strong law](../../lean/Asymptotics/Local/UniformSum.lean)
  then gives the [shift expansion](../../lean/Asymptotics/Families/BroadShift.lean).
  Only integrability of the envelope is needed. For GED $v\le 1/2$
  the spatial derivative has infinite second moment.

**Held shape.** Put $r=\log b$, $H=\mathcal B_n(d,e^r,v)-\mathcal B_n(0,1,v)$
and $Z_n=n^{-1/2}\sum_i S(X_i)$. The [joint expansion](../../lean/Asymptotics/Families/BroadExpansion.lean)
has the same almost-sure local quantifiers and gives

$$
\left|H-D-\sqrt n\,r Z_n+\tfrac12 n I r^2\right|
\le \epsilon n(|d|+r^2).
$$

| Half law | Log-scale score $S(x)$ | $I=E[S^2]$ |
|---|---|---|
| [GED](../../lean/Asymptotics/Families/BroadPowerScale.lean) | $v x^v-1$ | $v$ |
| [Student](../../lean/Asymptotics/Families/BroadStudentScale.lean) | $(v+1)x^2/(v+x^2)-1$ | $2v/(v+3)$ |

Both scores are centered and their variances equal the expected negative
second derivatives. The [scalar embedding](../../lean/Asymptotics/Basic/ScalarScore.lean)
turns these identities into the score hypotheses of the joint limit below
via `power_moments` and `student_moments`.

On the sample margin event above, [BroadExpansion.competitive](../../lean/Asymptotics/Families/BroadCompetitive.lean)
gives, eventually for all sufficiently local held-shape trials with gain
at least $-V$ and $w=e^r$,

$$
\epsilon(|D|+A)+\tfrac14 n I r^2
\le C(B+2)+2 Z_n^2/I+V .
$$

This includes admissible hard trials. The expansion radius can depend on
the sample path. The $C/B$ probability bound concerns the margin event
alone. Global localization still needs a separate argument.

### Joint limit on compact sets of positive widths

Assume [ScoreMoments](../../lean/Asymptotics/Basic/Gaussian.lean) for a
finite-dimensional score with information $J$. Let $Z_n$ be its normalized
sum. On any compact metric trial space take continuous $D,A,u,\eta$ with
$A,u>0$ and $D\le cR$ for some $R>0$. The [joint law](../../lean/Asymptotics/Families/EdgeJoint.lean)
and [field_limit](../../lean/Asymptotics/Families/EdgeField.lean) give weak
convergence in the uniform topology of

$$
D-A-\sum_i L_u((D-Y_i)_+/A)+\eta^\top Z_n-\tfrac12\eta^\top J\eta .
$$

The limiting marks come from a Poisson count of mean $cR$ and independent
uniform positions on $(0,cR)$, with an independent $Z\sim N(0,J)$ in
place of $Z_n$. Lean uses positions on $(0,R)$ multiplied by $c$ inside
the crossing mark.

**Actual likelihood at held shape.** Put $t=\sqrt n\log b$ and let
$G_n(D,A,t)$ be [heldGain](../../lean/Asymptotics/Families/EdgeHeld.lean),
the full log likelihood gain over truth in unit coordinates. For any
fixed bound on $|D|,A,|t|$, the [uniform comparison](../../lean/Asymptotics/Families/EdgeApprox.lean)
gives almost surely

$$
G_n(D,A,t)
= D-A-\sum_i L_v((D-Y_i)_+/A)+tZ_n-\tfrac12 I t^2+o(1)
$$

uniformly over the admissible trials in the box. The crossing terms
cancel in the difference. The [remaining errors](../../lean/Asymptotics/Families/EdgeBulkApprox.lean)
come from the broad expansion and the log normalizer. This includes
arbitrarily small positive widths and admissible hard trials, where the
sum is defined as zero.

On compact metric trial spaces with continuous $D,A,t$ and $A>0$,
[power_held_limit and student_held_limit](../../lean/Asymptotics/Families/EdgeHeldFamilies.lean)
give weak convergence of $G_n$ itself in the uniform topology. The
[proof](../../lean/Asymptotics/Families/EdgeLikelihood.lean) uses the joint
mark and score law above with $u=v$ and the one-coordinate information
$I$. The restriction to positive widths is needed for this continuous
function space. The [joint comparison](#global-fit-with-shape-held) uses a
separate component for the hard trial.

### Exact width exclusion at held shape

Let $Y=\min_i Y_i$. At width zero the [contact theorem](../../lean/Asymptotics/Families/EdgeHardContact.lean)
shows that the best admissible join at fixed broad scale is exactly $Y$.
The [selection theorems](../../lean/Asymptotics/Families/EdgeHeldFamilies.lean)
for both families give the following stronger comparison for any $v>0$.

Fix a bound $B$ on the join excess and $\epsilon>0$. There is a
deterministic $\delta>0$ such that for all sufficiently large $n$, outside
a set of outer probability at most $\epsilon$, simultaneously for
$1/2\le b\le1+\delta$, $D-Y\le B$ and $0<A\le\delta$,

$$
G_n(D,A,t) + A/4 \le G_n(Y,0,t).
$$

When $D\le Y+\delta$ the comparison holds up to $A\le n\delta$.
Thus [HardMargin.winner](../../lean/Asymptotics/Families/EdgeSelection.lean)
forces **both** $A=0$ and $D=Y$ for admissible trials with
$0\le A\le\delta$ under the same scale and join bounds that match
or beat contact. In particular the theorem
excludes positive winners whose scaled width tends to zero on bounded
sets. The comparison requires that moving the join to $Y$ at the same
broad scale is allowed by the fitting constraints.

The proof bounds the [first depth](../../lean/Asymptotics/Families/EdgeFirstDepth.lean)
by a constant $M$ with high probability. The probability that this
happens and some strictly larger observation has relative gap less than
$\rho\le1/2$ is [at most $2\rho M^2$](../../lean/Asymptotics/Families/EdgeRelativeGap.lean).
This gap keeps all remaining residuals at contact above $\rho X_i$.
An [integrable envelope](../../lean/Asymptotics/Families/EdgeJoinBound.lean)
bounds the cost of undoing a join excess $h=(D-Y)_+$ by $Kh$, even for
subunit powers. If $Kh\le A/4$ the normalizer alone pays the cost.
Otherwise the first crossing has argument at least $1/(4K)$. Positivity
of the loss controls small excesses, and growth at infinity handles
bounded excesses when $A$ is small. This [deterministic comparison](../../lean/Asymptotics/Families/EdgeExact.lean)
also allows nearby shapes whenever the same cost bound is available.

### Global fit with shape held

[ThinEdge.power_fit_limit and student_fit_limit](../../lean/Asymptotics/Families/EdgeFitFamilies.lean)
prove the joint estimator law in [equation (3)](../evaluations/2026-12-13-twopiece-half.md#the-limiting-experiment)
for **SGED 7 and 8 and SSTD 20**. Subtract the true endpoint, orient
the occupied half to the right and divide by the true broad scale.
Let $d,a,b$ denote join, thin width and broad width in these coordinates.
For any positive fixed shape $v$, a measurable global fit exists with
probability tending to one. Every measurable rule that maximizes outside
events of vanishing probability has the same joint limit.

$$
\left(nc\hat d,n\hat a,\sqrt n\log\hat b,
  \mathbf 1_{\{\hat a=0\}},nc X_{(1)},\ell_{\max}-\ell_{\rm true}\right)
\Rightarrow
\left(D_*,A_*,Z/I,\mathbf 1_{\{A_*=0\}},E_0,F_*+Z^2/(2I)\right).
$$

Here $E_0$ is the first arrival ($E_1$ in the written proof).
The triple $(D_*,A_*,F_*)$ gives the maximizing
join, width and value of the Poisson criterion above. The same arrivals
drive all four quantities. Independently, $Z$ is normal with mean zero
and variance $I$, where $I=v$ for GED and $I=2v/(v+3)$ for Student.

**Why the indicator survives.** The gap for small positive widths lets
us compare a compact set of positive widths with a separate hard branch.
Its join is random. For a cap $B>0$ and nonnegative depths $Y_i$, the
[hinge identity](../../lean/Asymptotics/Families/EdgeHinge.lean) gives

$$
\min(B,\min_i Y_i)=\max_{0\le x\le B}\left\{x-\sum_i(x-Y_i)_+\right\}.
$$

The right side rises up to the first depth and never increases afterwards.
It is continuous in the entire hinge sum under the uniform norm. Adding
these marks to the crossing penalties yields a [joint field limit](../../lean/Asymptotics/Families/EdgeBoth.lean).
The [exponential spacing representation](../../lean/Asymptotics/Families/EdgeClockLaw.lean)
realizes the marks on the same space as the [measurable Poisson winner](../../lean/Asymptotics/Families/EdgeChoice.lean).
On this disjoint trial space the branch indicator is continuous.

**Why global maximization suffices.** A [radial bound](../../lean/Asymptotics/Families/EdgeCompact.lean)
confines join and total width. A [strict population comparison](../../lean/Asymptotics/Families/EdgeStrict.lean)
and [uniform separation](../../lean/Asymptotics/Families/EdgeWald.lean)
give consistency of all competitive trials. Even the [opposite half](../../lean/Asymptotics/Families/EdgeOpposite.lean)
with $b=0$ loses to the truth with probability tending to one. A competitive
fit there could add a tiny positive $b$ at only a normalizer cost and
violate consistency. [Attainment and measurable choice](../../lean/Asymptotics/Families/EdgeFitExist.lean)
supply an actual sample rule.

The [window theorem](../../lean/Asymptotics/Basic/WindowWinner.lean)
bounds the probability of a closed set of reports by its limiting
probability plus two errors. A [sample winner](../../lean/Asymptotics/Families/EdgeFullSample.lean)
might escape the window, or some [limiting window winner](../../lean/Asymptotics/Families/EdgeFullWindow.lean)
might disagree with the infinite winner. Both errors can be made arbitrarily
small on the same window. This [transfer](../../lean/Asymptotics/Families/EdgeFitLimit.lean)
allows multiple sample maximizers and several indices for the same report.

**Scope.** The theorem uses iid observations in oriented units. Reflection,
conversion to public mean, SD and skew, and restrictions on finite moments
are described in the [coordinate formulas](../evaluations/2026-12-13-twopiece-half.md#coordinates).
In particular the SSTD row uses $v>2$ for a finite reported SD.
These formulas and the probability of each branch being strictly positive
are separate written conclusions. No numerical fitting algorithm is assumed.

### Free scale and shape

For the two-coordinate score at $(\log b,u)=(0,v)$, take the scale
score above and the shape score $g_v(x)-E[g_v(X)]$, where
$g_v(x)=-\partial_v\phi_v(x)$. The [centering identity](../../lean/Asymptotics/Families/BroadCenter.lean)
follows from differentiating the reciprocal normalizing constant under
the integral with [GED](../../lean/Asymptotics/Families/BroadPowerCenter.lean)
and [Student](../../lean/Asymptotics/Families/BroadStudentCenter.lean)
bounds. Lean verifies that the vector is the
[actual gradient](../../lean/Asymptotics/Families/BroadGradient.lean)
at each positive observation. Both [GED](../../lean/Asymptotics/Families/BroadPowerJoint.lean)
and [Student](../../lean/Asymptotics/Families/BroadStudentJoint.lean)
have finite positive-definite score covariance at every positive shape.
The [common proof](../../lean/Asymptotics/Families/BroadScore.lean)
reduces full rank to excluding an affine relation between the two
coordinates on the positive half-line.

[LocalLikelihood.quadratic_ae](../../lean/Asymptotics/Families/BroadJoint.lean)
gives a uniform almost-sure Taylor remainder in any finite dimension.
Its two-coordinate application combines with the translation theorem
to bound the error by $\epsilon n(|d|+\|q-(0,v)\|^2)$ for nearby
$q=(\log b,u)$. The [second information identity](../../lean/Asymptotics/Families/BroadInformation.lean)
follows by differentiating unit mass twice. For each finite $v>0$ the
[two expansion theorems](../../lean/Asymptotics/Families/BroadFreeFamilies.lean)
now verify all the derivative and domination hypotheses, including
for $v$ below the lower bound used in free fitting.

**A common sufficient condition.** Write $k(x,q)=\phi_u(x/b)$ for
$x\ge0$. Near $(0,v)$ suppose the log normalizer is twice continuously
differentiable and the kernel is jointly twice continuously differentiable
for positive observations, with $k(0,q)=0$. It suffices to find a
measurable weight $W\ge1$ and an integrable $B$ on the positive half-line
such that, locally uniformly in $q$,

$$
\|\partial_q k(x,q)\|+\|\partial_q^2 k(x,q)\|\le C W(x),
\qquad e^{-k(x,q)} W(x)^2\le B(x).
$$

[KernelRegular](../../lean/Asymptotics/Families/BroadRegular.lean)
turns this pair of bounds into both a Hessian envelope under the
sampling law and bounds for differentiation under Lebesgue integration.
The [calculus proof](../../lean/Asymptotics/Families/BroadCalculus.lean)
identifies the score by the Riesz isometry. Clipping at zero requires
only parameter derivatives there.

* For [GED](../../lean/Asymptotics/Families/BroadPowerBound.lean) use
  $W(x)=1+x^{3v}$. The positive lower bound on nearby shapes controls
  powers of $\log x$ at zero. The [tail bound](../../lean/Asymptotics/Families/BroadPowerWeight.lean)
  works for every fixed nonnegative power in the weight.
* For [Student](../../lean/Asymptotics/Families/BroadStudentBound.lean)
  use $W(x)=1+\log(1+x^2)$. Dividing the loss by $W$ gives a smooth
  function of the parameters and the two bounded inputs $1/W$ and
  $x^2/(1+x^2)$. Its derivatives stay bounded on a compact set.
  The [integrable envelope](../../lean/Asymptotics/Families/BroadStudentWeight.lean)
  uses a Student kernel with exponent $1/2+v/8$.

### Joint likelihood with shape free

[power_free_limit and student_free_limit](../../lean/Asymptotics/Families/EdgeFreeFamilies.lean)
give joint weak convergence of the capped first depth and both actual
log likelihood paths in the uniform topology on fixed compact trial
spaces. Write $q=(0,v)+r/\sqrt n$, $J$ for the score covariance and
$Q(r)=Z^T r-r^T J r/2$, where $Z\sim N(0,J)$ is independent of the
rate-one Poisson arrivals. For a cap $B=cR>0$, the limiting quantities are

$$
\left(Y,\quad F(D,A)+Q(r),\quad Y+Q(r')\right),
\qquad Y=\min(B,E_0).
$$

Here $F$ is the positive-width Poisson criterion above. The positive
branch has continuous coordinates $(D,A,r)$ with $D\le B$ and $A>0$.
The hard branch evaluates at the capped first depth and has its own
continuous coordinate $r'$. The [coupling](../../lean/Asymptotics/Families/EdgeFreeBoth.lean)
uses one clock and one Gaussian vector for the two branches.

The [uniform approximation](../../lean/Asymptotics/Families/EdgeJointApprox.lean)
keeps the trial shape in each crossing loss. On the positive branch
the minimum width is positive and the number of points below the cap
is tight. Thus [freezing the shape](../../lean/Asymptotics/Families/EdgeFreeze.lean)
in the crossing loss costs a uniformly vanishing amount in probability.
On the [hard branch](../../lean/Asymptotics/Families/EdgeFreeHard.lean)
the crossing loss vanishes exactly. For early sample sizes with a
nonpositive shape somewhere on a branch, its path is defined as zero.
Compactness makes that convention eventually irrelevant.

**A separate result for very small widths.** For every fixed bound on
$D-Y_n$, where $Y_n$ is the uncapped first sample depth, and every $\epsilon>0$,
there is a $\delta>0$ such that for all sufficiently large $n$, with
probability at least $1-\epsilon$, the following holds simultaneously
for all admissible trials with $|u-v|<\delta$, $1/2\le b\le1+\delta$
and $A\le\delta$. If a trial matches or beats hard contact at the same
shape and scale, then $A=0$ and $D=Y_n$.
[FreeMargin.winner](../../lean/Asymptotics/Families/EdgeFreeSelection.lean)
uses a [common join bound](../../lean/Asymptotics/Families/EdgeJoinUniform.lean)
for $v/2\le u\le2v$. For the comparison the shape normalizer
[cancels exactly](../../lean/Asymptotics/Families/EdgeFreeGap.lean).
This argument requires the same-scale, same-shape hard competitor
to be available.

### Global rates with free shape

[power_shape_localized and student_shape_localized](../../lean/Asymptotics/Families/EdgeShapeFamilies.lean)
cover a finite true shape $v\ge 1$ for GED or $v\ge 2$ for Student,
with the same lower bound on fitted shapes. Write $d$ for the join,
$a,b$ for thin and broad widths and $u$ for trial shape. For every
open neighborhood of $(0,0,1,1/v)$ there is a $\gamma>0$ such that,
with probability tending to one, **every** trial outside it in
$(d,a,b,1/u)$ loses more than $n\gamma$ in log likelihood against truth.
The comparison uses positive density at every observation. Zero
likelihood already loses. Either width may vanish on its own.

The [tail bound](../../lean/Asymptotics/Families/EdgeShapeConfine.lean)
first confines the join and log total width. The remaining chart includes
the limiting [uniform](../../lean/Asymptotics/Families/EdgeShapePower.lean)
and [Gaussian](../../lean/Asymptotics/Families/EdgeShapeStudent.lean) kernels.
[Normalization](../../lean/Asymptotics/Families/EdgeShapeMass.lean)
and [identification](../../lean/Asymptotics/Families/EdgeShapeIdent.lean)
give a strict expected gap for the half mixture with truth. The
[compact exclusion theorem](../../lean/Asymptotics/Confine/Joint.lean)
derives measurable local suprema from joint upper semicontinuity.
[ShapeKernel.localize](../../lean/Asymptotics/Families/EdgeShapeWald.lean)
then transfers the gap to the original likelihood.

For any almost everywhere measurable sequence of admissible finite-shape
fits with $b>0$ that match or beat truth with probability tending to one,
[power_free_rate and student_free_rate](../../lean/Asymptotics/Families/EdgeShapeFamilies.lean)
give joint tightness of

$$
  \left(n c d,\ n a,\ \sqrt n\log b,\ \sqrt n(u-v)\right).
$$

Here $c$ is the true peak. The [rate proof](../../lean/Asymptotics/Families/EdgeFreeRate.lean)
combines the sample count margin with positive definiteness of the joint
score covariance. The result applies to the inclusive hard branch too.
It assumes neither a consistent starting value nor uniqueness.
It does require comparison with truth, which must be checked separately
if a fitting constraint excludes truth.

### Global fit with interior shape

[power_free_fit_limit and student_free_fit_limit](../../lean/Asymptotics/Families/EdgeInteriorFamilies.lean)
prove the joint law for **SGED 26 and 27 at $v>1$ and SSTD 58 and 59
at $v>2$**. Both moments and shape are free. Use the same oriented units
as in the [held-shape result](#global-fit-with-shape-held). Write
$\hat r=\sqrt n(\log\hat b,\hat u-v)$ and let $J$ be the joint
score covariance for log broad width and shape. Then

$$
\left(nc\hat d,n\hat a,\hat r,\mathbf 1_{\{\hat a=0\}},
  ncX_{(1)},\ell_{\max}-\ell_{\rm true}\right)
\Rightarrow
\left(D_*,A_*,J^{-1}Z,\mathbf 1_{\{A_*=0\}},E_0,
  F_*+\tfrac12 Z^T J^{-1}Z\right).
$$

Here $Z\sim N(0,J)$ is independent of the Poisson arrivals. The
[regular pair](../../lean/Asymptotics/Basic/InverseInformationLaw.lean)
has covariance $J^{-1}$. Its two entries may be correlated.
Both branches optimize the [same quadratic](../../lean/Asymptotics/Families/EdgeInteriorWinner.lean)
at $J^{-1}Z$. Its optimized value therefore cancels when comparing branches.

[FreeFitLaw.same_edge](../../lean/Asymptotics/Families/EdgeInteriorCompare.lean)
makes the comparison explicit. With shape held or estimated, the scaled
join, scaled width, exact hard decision and first depth have the same
joint limiting distribution. In particular both probabilities of choosing
zero width converge to $\Pr(A_*=0)$. This does not assert agreement of
the two fits on the same sample.

**Which maximizers are covered?** The [physical rule](../../lean/Asymptotics/Families/EdgeInteriorBox.lean)
depends on the oriented observations, kernel and lower shape bound.
It selects a maximizer whenever one exists on the entire physical chart,
including infinite shape and either vanishing width. A compact neighborhood
of truth witnesses attainment with probability tending to one. The
[coordinate transfer](../../lean/Asymptotics/Families/EdgeInteriorExist.lean)
uses the true peak and shape only for standardization. Existence includes
the lower shape bounds in the inclusive chart.

The limit applies to every [measurable fit](../../lean/Asymptotics/Families/EdgeInteriorFit.lean)
that globally maximizes over admissible trials with finite shape and
positive broad width with probability tending to one. No uniqueness
assumption on the sample maximizer is required. The [sample window](../../lean/Asymptotics/Families/EdgeInteriorSample.lean)
uses tightness and exact exclusion of small positive winning widths.
The [limit window](../../lean/Asymptotics/Families/EdgeInteriorResult.lean)
captures the unique edge winner and the regular solution. The
[global transfer](../../lean/Asymptotics/Families/EdgeInteriorLimit.lean)
lets both errors tend to zero. The conversion to public coefficients
and the distinction between ordinary attainment and an inclusive
boundary fit are described in the [written analysis](../evaluations/2026-12-13-twopiece-half.md).

### Global fit at the shape bound

[power_bound_fit_limit and student_bound_fit_limit](../../lean/Asymptotics/Families/EdgeBoundFamilies.lean)
complete **SGED 26 and 27 at $v=1$ and SSTD 58 and 59 at $v=2$**.
Use the same oriented units, inclusive chart and global maximizing rules
as in the [interior theorem](#global-fit-with-interior-shape).
The finite-variance Student family excludes df two, so a fit there
records a maximum in the closure. Conversion to public coefficients
remains in the [written proof](../evaluations/2026-12-13-twopiece-half.md).

Write $U=J^{-1}Z$ and let $e$ select the shape coordinate. Replace
the regular pair $U$ in the joint limit by its
[projection in the information metric](../../lean/Asymptotics/Families/EdgeBoundOpt.lean)
onto nonnegative shape increments,

$$
V=U+\frac{\max(0,-U_2)}{e^TJ^{-1}e}J^{-1}e.
$$

The [joint limit](../../lean/Asymptotics/Families/EdgeBoundResult.lean)
has optimized gain $F_*+\tfrac12 V^T J V$ and includes the extra
indicator $\mathbf 1_{\{\hat u=v\}}\Rightarrow\mathbf 1_{\{U_2\le0\}}$.
The sign of $U_2$ splits the Gaussian probability equally and is
independent of the Poisson arrivals. The join, width, exact zero-width
decision and first depth keep their held-shape joint limit. For
$p=\Pr(A_*=0)$, [BoundFitLaw.same_edge](../../lean/Asymptotics/Families/EdgeBoundCompare.lean)
gives all four limiting probabilities.

| Fitted narrow width | Shape at bound | Shape above bound |
|---|---:|---:|
| Zero | $p/2$ | $p/2$ |
| Positive | $(1-p)/2$ | $(1-p)/2$ |

**Why exact selection follows.** A sequence of strictly positive shape
increments could converge to zero. To exclude this at strict projected
contact, hold the join and both widths fixed. At an interior maximizer
the shape derivative vanishes. On the high-probability windows the
[curvature estimate](../../lean/Asymptotics/Families/EdgeBoundLoss.lean)
then bounds the loss from increasing the scaled shape by $t$ by
$Ct^2$ for every $0\le t\le1$. The constant is uniform on each window.

Carry this comparison together with the decision indicator in a
[closed condition](../../lean/Asymptotics/Families/EdgeBoundWindow.lean)
on candidate maximizers. A [compact projection argument](../../lean/Asymptotics/Basic/ClosedWindow.lean)
passes the condition to the limiting field. When $U_2<0$ the limiting
loss has a strictly positive linear term, contradicting the quadratic
bound for small $t$. When $U_2>0$ the projected shape lies strictly
above the bound. The [remaining tie](../../lean/Asymptotics/Families/EdgeBoundSign.lean)
has Gaussian probability zero. These are pointwise limits at fixed truth.

### Global fit with mean and shape held

[power_mean_fit_limit and student_mean_fit_limit](../../lean/Asymptotics/Families/EdgeMomentFamilies.lean)
cover **SGED 14 and 15 for any held shape $v>0$ and SSTD 33 for held
df $v>2$**. Use the same oriented units as in the
[held-shape theorem](#global-fit-with-shape-held). The true broad width
is one. Write $H$ for the [unit half-law mean](../../lean/Asymptotics/Families/EdgeMomentMean.lean),
$c$ for the unit density at zero and $D=ncd$, $A=na$ for the scaled
join and narrow width. The [mean equation](../../lean/Asymptotics/Families/EdgeMomentScale.lean)
determines the broad width exactly,

$$
d+H(b-a)=H
\quad\Longleftrightarrow\quad
n(b-1)=A-\frac{D}{cH}.
$$

The [joint estimator law](../../lean/Asymptotics/Families/EdgeMomentReport.lean)
for every measurable global fit, allowing failure on events of vanishing
probability, is

$$
\left(\hat D,\hat A,n(\hat b-1),\mathbf 1_{\{\hat A=0\}},
  ncX_{(1)},\ell_{\max}-\ell_{\rm true}\right)
\Rightarrow
\left(D_*,A_*,A_*-\frac{D_*}{cH},\mathbf 1_{\{A_*=0\}},E_0,F_*\right).
$$

All the randomness on the right comes from one Poisson process.
The root-$n$ log scale vanishes, and the gain loses its Gaussian
contribution. The [common edge marginal](../../lean/Asymptotics/Families/EdgeFitCompare.lean)
shows that the join, narrow width, exact hard decision and first depth
have the same joint limit as with only shape held. In particular
$\Pr(\hat A=0)\to\Pr(A_*=0)$. The comparison is between distributions
at fixed truth. Conversion to public coefficients and the interpretation
of finite-skew attainment remain in the [written analysis](../evaluations/2026-12-13-twopiece-half.md#coordinates).

**What extends to other constraints?** [Family.closed_attainment](../../lean/Asymptotics/Families/EdgeMomentExist.lean)
gives one event of probability tending to one on which every closed
restriction through truth attains its maximum in the positive broad-width
chart. For a continuous scale equation the proof gives a measurable
choice. Physical consistency also excludes the opposite half.
[MomentFit.full_limit](../../lean/Asymptotics/Families/EdgeMomentLimit.lean)
applies to a general scale equation through truth if two further
conditions hold.

1. On every bounded edge window, all edge trials lift to the scale
   graph with uniformly vanishing root-$n$ log scale. A uniformly
   bounded $n(b-1)$ suffices. The [closed comparison](../../lean/Asymptotics/Families/EdgeMomentGraph.lean)
   records one competitor for each join and width. Compactness carries
   these comparisons to scale coordinate zero in the limiting field.
2. For every prescribed error probability and bounded window there is
   a fixed cutoff below which any winning scaled width must be exactly
   zero, with the join at the first observation, outside that error.

**Why exact contact survives the mean restriction.** At the hard
competitor $(Y,0)$, where $Y=ncX_{(1)}$, the scale must change too.
Its displacement from the candidate is bounded by
$(A+|D-Y|/(cH))/n$. The [empirical log-scale slope](../../lean/Asymptotics/Families/EdgeMomentScore.lean)
divided by $n$ can be made uniformly small with high probability near
truth. For $D<Y$, a positive fraction of observations in $[1,2]$
gives a [linear gain in the join](../../lean/Asymptotics/Families/EdgeMomentJoin.lean)
that absorbs this cost. For $D>Y$, the [first-observation comparison](../../lean/Asymptotics/Families/EdgeMomentMargin.lean)
absorbs the extra cost by increasing its slope bound. Both estimates
remain effective at arbitrarily small positive widths.

### Global fit with SD and shape held

[power_sd_fit_limit and student_sd_fit_limit](../../lean/Asymptotics/Families/EdgeSDFamilies.lean)
cover **SGED 19 and 20 for any held shape $v>0$ and SSTD 39 for held
df $v>2$**. They give a measurable global fit with probability tending
to one and the joint limit for every such fit in the oriented closure.
As with [mean and shape held](#global-fit-with-mean-and-shape-held),
the join, narrow width, exact hard decision, first depth and gain
converge jointly to $(D_*,A_*,\mathbf 1_{\{A_*=0\}},E_0,F_*)$.
There is a new rate transition in the broad width.

Let $H,J$ be the first two raw moments of the unit half law and
$g=J-H^2>0$. Lean verifies the [second moments and strict positivity](../../lean/Asymptotics/Families/EdgeSDVariance.lean).
The [SD equation](../../lean/Asymptotics/Families/EdgeSD.lean) in
[oriented units](../evaluations/2026-12-13-twopiece-half.md#coordinates)
is
$$
g(b-a)^2+Jab=g
\quad\Longleftrightarrow\quad b^2+qab+a^2=1,\qquad
q=J/g-2=H^2/g-1.
$$
Thus the linear term in the broad width vanishes exactly when the
unit half law has coefficient of variation one. With $\hat A=n\hat a$,
the [two orders of displacement](../../lean/Asymptotics/Families/EdgeSDReport.lean)
converge jointly with the edge fit,

$$
\left(n(\hat b-1),\ n^2(\hat b-1+q\hat a/2)\right)
\Rightarrow
\left(-q A_*/2,\ ((q/2)^2-1)A_*^2/2\right).
$$

| Held GED shape | Held Student df | First nonconstant broad-width limit |
|---|---|---|
| $0<v<1$ | $2<v<4$ | $n(\hat b-1)\Rightarrow -q A_*/2$ with $q<0$ |
| $v=1$ | $v=4$ | $n^2(\hat b-1)\Rightarrow -A_*^2/2$ |
| $v>1$ | $v>4$ | $n(\hat b-1)\Rightarrow -q A_*/2$ with $q>0$ |

[SDFitLaw.sharp](../../lean/Asymptotics/Families/EdgeSDSharp.lean)
proves that each displayed limit has an atom of mass strictly between
zero and one at zero. It also proves $\Pr(\hat b=1)\to\Pr(A_*=0)$.
On exact zero width the constraint forces $\hat b=1$, giving the lower
bound. The closed-set upper bound at zero for the correctly scaled
fluctuation gives the reverse inequality. These rates are pointwise
for the broad kernel width. Conversion to public coefficients remains
in the written analysis.

**Why only those two shapes?** Both [exceptional half laws](../../lean/Asymptotics/Families/EdgeSDCorners.lean)
have $H=1,J=2$. To prove uniqueness, write
$G(x,t)=\Gamma(x)\Gamma(x+2t)/\Gamma(x+t)^2$.
For GED, $J/H^2=G(1/v,1/v)$. For Student,
$J/H^2=(\pi/2)G((v-2)/2,1/2)$. In Euler's product for $G$, each
factor increases with $t/(x+k)$. The [product comparison](../../lean/Asymptotics/Families/EdgeSDGamma.lean)
preserves a strict gap at $k=1$ in the infinite limit. This proves
that $J/H^2$ decreases and [$q$ increases strictly](../../lean/Asymptotics/Families/EdgeSDRatio.lean)
with shape in both families.

**How the global fit uses the local root.** When $q<0$, there are
[two positive roots](../../lean/Asymptotics/Families/EdgeSDRoot.lean)
at $a=\sqrt{1+q^2/8}$. The [measurable selector](../../lean/Asymptotics/Families/EdgeMomentExist.lean)
optimizes on the full closed restriction. For $0\le a<1$ there is
exactly one positive root,
$$
b(a)=\sqrt{1+((q/2)^2-1)a^2}-qa/2.
$$
[Family.same_maxima](../../lean/Asymptotics/Families/EdgeFitRestriction.lean)
uses physical consistency to show that, with probability tending to
one, **all global maximizing sets agree** for any pair of restrictions
containing truth and agreeing in a fixed physical neighborhood. The
event works simultaneously for all such pairs at the given radius.
Thus the local graph suffices even when the global restriction has
several branches.

More generally, [MomentFit.width_limit](../../lean/Asymptotics/Families/EdgeSDTransfer.lean)
requires only $b(0)=1$ and $|b(a)-1|\le Ka$ near zero for a width-only
graph, under the stated likelihood and score hypotheses. The
[hard comparison](../../lean/Asymptotics/Families/EdgeSDSelection.lean)
first holds scale fixed, then changes the hard competitor's scale to
one. The empirical slope bound makes the second step cost at most
$A/8$, leaving a strict margin from the original $A/4$.

### Both width decisions have positive probability

[Family.contact_probability](../../lean/Asymptotics/Families/EdgeContactProbability.lean)
proves $0<\Pr(A_*=0)<1$ for every measurable Poisson winner in the
normalized family. These two arguments apply independently of the SD
constraint.

* **Positive width.** Put the join at the second arrival and take
  width equal to the first gap divided by $t>1$. Only the first point
  pays a penalty. With $L(t)=\phi_v(t/c)$, the [gap comparison](../../lean/Asymptotics/Families/EdgeSoftWinner.lean)
  gives $\Pr(A_*>0)\ge\exp\{-tL(t)/(t-1)\}$ for every $t>1$.
* **Zero width.** The [integral bound](../../lean/Asymptotics/Families/EdgeDenseWinner.lean)
  supplies $r>1$ such that $E_i\le E_0+ri$ for all $i\ge0$ makes every
  positive width strictly worse than hard contact. The last fractional
  cell of the integral matters. This [arrival event](../../lean/Asymptotics/Families/EdgeClockDense.lean)
  has positive probability. Almost surely $E_i-ri$ has a maximizing
  index, and the tail starting there satisfies the bound. If the event
  had probability zero, the same would hold at each deterministic shift
  of the iid spacings and hence for their countable union.

### Global fit with one moment held

[Four Lean theorems](../../lean/Asymptotics/Families/EdgeLineFamilies.lean)
cover **SGED 2 and 3 and SSTD 11** with mean held, and **SGED 5 and 6
and SSTD 16** with SD held. Shape is free. The lower bound is one for
GED and two for Student. The Student mean case includes the closure
at two. Holding finite SD requires df strictly above two at truth
and in every trial.

**What carries over.** The same [joint law](../../lean/Asymptotics/Families/EdgeLineLaw.lean)
holds for any constraint that, near truth, expresses log broad width
as a twice continuously differentiable function $G(d,a,u)$ of join,
thin width and shape. At $(0,0,v)$ this function vanishes. The full
[global comparison](../../lean/Asymptotics/Families/EdgeLineFit.lean)
uses the original restriction, including all its remote branches.
The unrestricted likelihood gap confines all competitors that beat
truth. A [compact local graph](../../lean/Asymptotics/Families/EdgeLineCompact.lean)
then gives a [measurable fit](../../lean/Asymptotics/Families/EdgeLineExist.lean)
that maximizes globally with probability tending to one. The existence
construction can use a neighborhood of the fixed truth. The conclusion
covers every measurable fit satisfying that same optimality condition.

**What changes.** Write $H$ and $g$ for the unit half-law mean and
variance. The [moment graphs](../../lean/Asymptotics/Families/EdgeLineMomentFamilies.lean)
give the [tangent vector](../../lean/Asymptotics/Families/EdgeLineMomentTangent.lean)
$q=(\partial_u G(0,0,v),1)$ with

$$
q_1 =
\begin{cases}
-H'(v)/H(v) & \text{mean held},\\
-g'(v)/(2g(v)) & \text{SD held}.
\end{cases}
$$

Here $q_1$ denotes the first component, indexed by zero in Lean.
Let $J$ be the two-dimensional score covariance for log broad width
and shape, $I_q=q^\top Jq>0$, and $Z\sim N(0,J)$ independent of
the Poisson arrivals. Set $T=q^\top Z/I_q$ in the interior and
$T=\max(0,q^\top Z/I_q)$ at the lower bound. The [optimal step](../../lean/Asymptotics/Families/EdgeLineOpt.lean)
gives the joint limits

$$
\sqrt n\,(\log\widehat b,\widehat u-v)\Rightarrow Tq,
\qquad
\ell_{\max}-\ell_{\rm true}\Rightarrow F_*+I_q T^2/2 .
$$

The [joint convergence](../../lean/Asymptotics/Families/EdgeLineLimit.lean)
includes the first depth, scaled join and width and the exact zero-width
indicator. [Both width decisions](../../lean/Asymptotics/Families/EdgeLineCompare.lean)
retain their Poisson probabilities. At the lower bound each divides
equally between exact shape contact and departure. At a fixed interior
truth the probability of shape contact tends to zero.

**Why the decisions survive.** There are three separate comparisons.

1. A [lift of each bounded trial](../../lean/Asymptotics/Families/EdgeLineLift.lean)
   keeps its edge and shape, making the scaled regular vector uniformly
   close to the tangent line. The $1/n$ edge displacement disappears
   at the regular scale.
2. [A strict small-width comparison](../../lean/Asymptotics/Families/EdgeLineSelection.lean)
   substitutes the hard trial at the first depth at unchanged shape.
   The change in broad scale has negligible likelihood cost by the
   [uniform scale slope bound](../../lean/Asymptotics/Families/EdgeLineFlat.lean).
3. The atom of the projected Gaussian cannot by itself distinguish
   exact shape contact from a tiny positive increment. An interior
   winner [maximizes locally along the graph](../../lean/Asymptotics/Families/EdgeLineLocal.lean),
   so the [curvature bound](../../lean/Asymptotics/Families/EdgeLineCurve.lean)
   limits the loss for a further scaled increment $h$ to $Ch^2$.
   A strictly negative directional score would give linear loss at
   the origin. The [closed comparison](../../lean/Asymptotics/Families/EdgeLineClosed.lean)
   thus forces exact contact on that limiting event.

### Global fit with both moments held

The [interior law](../../lean/Asymptotics/Families/EdgeBothFamilies.lean)
covers **SGED 12 and 13 for finite shape $v>1$ and SSTD 29 for
finite df $v>2$**. The [boundary theorem](#half-laplace-selection)
completes the two SGED rows at $v=1$. All three rows hold the mean and
SD at truth and maximize in the inclusive oriented chart. The
[conversion to the original location and units](../evaluations/2026-12-13-twopiece-half.md#conversion-with-held-moments)
remains a written calculation.

**Why the rate changes.** A free shape with one held moment left
one direction for Gaussian fluctuations. The second equation removes
that direction. To see that the two equations are independent, set
thin width $a=0$ and eliminate broad width $b$ by the SD constraint.
The mean then forces the join at shape $u$ to be

$$
j(0,u)=H(v)-\sqrt{g(v)}\,\frac{H(u)}{\sqrt{g(u)}}.
$$

The [strict derivative proof](../../lean/Asymptotics/Families/EdgeBothRatio.lean)
uses the gamma recurrence to split off a factor with strictly negative
derivative in the second-moment to squared-mean ratio. The remaining
factor is positive and nonincreasing. Thus $\partial_u j(0,v)<0$.
The [implicit function theorem](../../lean/Asymptotics/Families/EdgeBothImplicit.lean)
yields a [local graph](../../lean/Asymptotics/Families/EdgeBothChart.lean)
$(\log b,u)=G(d,a)$. Only the local chart uses this inversion.
[Global existence](../../lean/Asymptotics/Families/EdgeBothExist.lean)
retains all feasible branches and permits a selector localized at truth.

**Interior limit.** Each bounded edge trial lifts to a feasible fit
whose root-$n$ regular displacement tends to zero. The joint
[window proof](../../lean/Asymptotics/Families/EdgeLineLimit.lean)
now includes this zero tangent space. A [bound on both regular slopes](../../lean/Asymptotics/Families/EdgeBothFlatKernel.lean)
controls the cost of moving along the graph to the hard trial at
the first depth. This preserves [exact width selection](../../lean/Asymptotics/Families/EdgeBothSelection.lean).
The [full law](../../lean/Asymptotics/Families/EdgeBothLaw.lean)
gives, jointly with first depth, join, narrow width and hard indicator,

$$
\bigl(n(\log\widehat b,\widehat u-v),\ell_{\max}-\ell_{\rm true}\bigr)
\ \Rightarrow\ \bigl(DG(0,0)[D_*/c,A_*],F_*\bigr).
$$

Here $F_*$ is the optimal Poisson criterion. The
[derivative transfer](../../lean/Asymptotics/Families/EdgeBothDelta.lean)
applies to the fitted random arguments. Either width decision has
positive limiting probability. Shape contact has limiting probability
zero at each fixed interior truth. The [physical width and skew theorem](../../lean/Asymptotics/Families/EdgeBothWidth.lean)
adds $n(\widehat b-1)$ with the same limit as $n\log\widehat b$,
and $\sqrt{n\widehat a/\widehat b}$ with limit $\sqrt{A_*}$.
The latter statistic is $\sqrt n$ times the reciprocal skew on a right
half and $\sqrt n$ times skew on a left half.

### Half-Laplace selection

At $v=1$ with both moments held, $c=1$ and the shape bound cuts the
limiting edge domain down to $D\le A$. The first-order maximum is
zero throughout $0\le D=A\le E_1$, where $E_1$ is the first
rate-one Poisson arrival. The [exact fit theorem](../../lean/Asymptotics/Families/EdgeBothLaplace.lean)
selects the **upper endpoint**. With probability tending to one the
global maximizer exists and is unique. It has shape exactly one,
join at the sample minimum $y$ and strictly positive thin width

$$
\widehat a=\frac{y-1+\sqrt{2-(1-y)^2}}{2}.
$$

The [joint law](../../lean/Asymptotics/Families/EdgeBothLapLaw.lean)
for every measurable rule that maximizes with probability tending to
one is

$$
(ny,n\widehat d,n\widehat a,n(\ell_{\max}-\ell_{\rm true}))
\ \Rightarrow\ (E_1,E_1,E_1,E_1^2).
$$

The [sharp width theorem](../../lean/Asymptotics/Families/EdgeBothLapWidth.lean)
adds two coordinates to this same joint limit,

$$
\left(n^2(\widehat b-1),\sqrt{n\widehat a/\widehat b}\right)
\ \Rightarrow\ \left(-E_1^2/2,\sqrt{E_1}\right).
$$

The exact shape decision gives $\widehat b^2+\widehat a^2=1$,
so the broad width changes only at second order. In contrast to
the result with shape held and only SD fixed, the limiting width
error here has no atom at zero.

Three comparisons distinguish the endpoint from all other trials.

1. At shape one, $b=\sqrt{1-a^2}$ and $d=1+a-b$. Before the
   first crossing the [gain per observation](../../lean/Asymptotics/Families/EdgeBothLapGain.lean)
   increases strictly with small positive width. Dividing by $a^2$
   gives a ratio tending to one as $a\to0$ and the empirical mean
   tends to one. The [contact width](../../lean/Asymptotics/Families/EdgeBothLapRoot.lean)
   has derivative one in $y$ at zero.
2. At the same width, moving shape above one forces the join back.
   The [sample bound](../../lean/Asymptotics/Families/EdgeBothLapBound.lean)
   charges a positive constant times $n$ times that displacement.
   If the join crosses the minimum, the additional penalty at
   standardized distance $z$ satisfies $z^u\ge z-(u-1)$.
   The [strict comparison](../../lean/Asymptotics/Families/EdgeBothLapCompare.lean)
   absorbs the last term into the join loss. It applies even to an
   arbitrarily small crossing.
3. The [common localization theorem](../../lean/Asymptotics/Families/EdgeBothUniform.lean)
   bounds all trials competitive with truth in a single window with
   arbitrarily high probability. [Measurability](../../lean/Asymptotics/Families/EdgeBothSheets.lean)
   follows by splitting off zero width and projecting a countable
   union of closed sets in finite dimensions. This lets the
   [selection proof](../../lean/Asymptotics/Families/EdgeBothLapSelect.lean)
   cover every global optimizer at a fixed truth. No uniformity over
   moving truths is asserted.

## Verification

Run `python3 dev/research/asymptotics-coverage/global_map.py --check`
to compare row keys, sources, starting modules and route counts. The
twelve targeted Lean builds below passed. The audits covered 214 theorem
declarations in the first 39 modules, 107 in the next 16, 141 in the
following 19, 301 in the next 39, 151 in the 22 modules changed in
the fifth build, 133 in the next 15, 94 in the next 14, 103 in the
next 18, 88 in the next 21, 121 in the next 18, 176 in the
next 33 and 286 in the final 45. The last build also rechecked
`EdgeLineCompare`. These counts include shared modules
rechecked after refactoring. The fifth build rechecked the held-shape
family theorems after factoring out the common sample event. The ninth
also rechecked the interior and boundary comparisons after extracting
the common edge marginal. The audits found only
`propext`, `Classical.choice` and `Quot.sound`
among their transitive axioms.

```sh
python3 dev/tools/cloud-lean-check.py \
  Asymptotics.Basic.EnvelopePair \
  Asymptotics.Basic.EnvelopeSlope \
  Asymptotics.Basic.MinGraph \
  Asymptotics.Basic.ScoreNorm \
  Asymptotics.Basic.TouchSlopes \
  Asymptotics.Families.EdgeAttain \
  Asymptotics.Families.EdgeBound \
  Asymptotics.Families.EdgeClock \
  Asymptotics.Families.EdgeConfine \
  Asymptotics.Families.EdgeContinuous \
  Asymptotics.Families.EdgeDensity \
  Asymptotics.Families.EdgeEmpirical \
  Asymptotics.Families.EdgeFamily \
  Asymptotics.Families.EdgeField \
  Asymptotics.Families.EdgeGlobal \
  Asymptotics.Families.EdgeGrid \
  Asymptotics.Families.EdgeIntegral \
  Asymptotics.Families.EdgeJoint \
  Asymptotics.Families.EdgeLoss \
  Asymptotics.Families.EdgeMargin \
  Asymptotics.Families.EdgeMark \
  Asymptotics.Families.EdgeMoving \
  Asymptotics.Families.EdgeNormalizer \
  Asymptotics.Families.EdgeOrder \
  Asymptotics.Families.EdgePath \
  Asymptotics.Families.EdgePowerLoss \
  Asymptotics.Families.EdgePowerMass \
  Asymptotics.Families.EdgePrefix \
  Asymptotics.Families.EdgeProfile \
  Asymptotics.Families.EdgeRatio \
  Asymptotics.Families.EdgeSample \
  Asymptotics.Families.EdgeSampleCount \
  Asymptotics.Families.EdgeSpacings \
  Asymptotics.Families.EdgeStudentLoss \
  Asymptotics.Families.EdgeStudentMass \
  Asymptotics.Families.EdgeTouch \
  Asymptotics.Families.EdgeUnique \
  Asymptotics.Families.EdgeWindow \
  Asymptotics.Families.EdgeWinner
```

```sh
python3 dev/tools/cloud-lean-check.py \
  Asymptotics.Basic.ScalarScore \
  Asymptotics.Families.BroadBasic \
  Asymptotics.Families.BroadCompetitive \
  Asymptotics.Families.BroadContinuous \
  Asymptotics.Families.BroadExpansion \
  Asymptotics.Families.BroadFamilies \
  Asymptotics.Families.BroadMean \
  Asymptotics.Families.BroadPower \
  Asymptotics.Families.BroadPowerEnvelope \
  Asymptotics.Families.BroadPowerScale \
  Asymptotics.Families.BroadScale \
  Asymptotics.Families.BroadScaleTaylor \
  Asymptotics.Families.BroadShift \
  Asymptotics.Families.BroadStudent \
  Asymptotics.Families.BroadStudentScale \
  Asymptotics.Local.UniformSum
```

```sh
python3 dev/tools/cloud-lean-check.py \
  Asymptotics.Families.BroadCenter \
  Asymptotics.Families.BroadGradient \
  Asymptotics.Families.BroadJoint \
  Asymptotics.Families.BroadPowerCenter \
  Asymptotics.Families.BroadPowerJoint \
  Asymptotics.Families.BroadScore \
  Asymptotics.Families.BroadStudentCenter \
  Asymptotics.Families.BroadStudentJoint \
  Asymptotics.Families.EdgeApprox \
  Asymptotics.Families.EdgeBulkApprox \
  Asymptotics.Families.EdgeExact \
  Asymptotics.Families.EdgeFirstDepth \
  Asymptotics.Families.EdgeHardContact \
  Asymptotics.Families.EdgeHeld \
  Asymptotics.Families.EdgeHeldFamilies \
  Asymptotics.Families.EdgeJoinBound \
  Asymptotics.Families.EdgeLikelihood \
  Asymptotics.Families.EdgeRelativeGap \
  Asymptotics.Families.EdgeSelection
```

```sh
python3 dev/tools/cloud-lean-check.py \
  Asymptotics.Basic.CompactWinner \
  Asymptotics.Basic.WindowWinner \
  Asymptotics.Families.BroadInformation \
  Asymptotics.Families.EdgeAugment \
  Asymptotics.Families.EdgeBoth \
  Asymptotics.Families.EdgeBox \
  Asymptotics.Families.EdgeChoice \
  Asymptotics.Families.EdgeClockLaw \
  Asymptotics.Families.EdgeClockReport \
  Asymptotics.Families.EdgeClockReportCore \
  Asymptotics.Families.EdgeCompact \
  Asymptotics.Families.EdgeCompactPhysical \
  Asymptotics.Families.EdgeCompactRadial \
  Asymptotics.Families.EdgeConsistency \
  Asymptotics.Families.EdgeContactField \
  Asymptotics.Families.EdgeFitAttain \
  Asymptotics.Families.EdgeFitExist \
  Asymptotics.Families.EdgeFitFamilies \
  Asymptotics.Families.EdgeFitLimit \
  Asymptotics.Families.EdgeFitMeas \
  Asymptotics.Families.EdgeFullReport \
  Asymptotics.Families.EdgeFullSample \
  Asymptotics.Families.EdgeFullWindow \
  Asymptotics.Families.EdgeHardPath \
  Asymptotics.Families.EdgeHinge \
  Asymptotics.Families.EdgeLimitWindow \
  Asymptotics.Families.EdgeMixEnvelope \
  Asymptotics.Families.EdgeOpposite \
  Asymptotics.Families.EdgePhysical \
  Asymptotics.Families.EdgePhysicalIdent \
  Asymptotics.Families.EdgeRaceLimit \
  Asymptotics.Families.EdgeRaceMarks \
  Asymptotics.Families.EdgeRate \
  Asymptotics.Families.EdgeReport \
  Asymptotics.Families.EdgeSampleWindow \
  Asymptotics.Families.EdgeStrict \
  Asymptotics.Families.EdgeTransfer \
  Asymptotics.Families.EdgeTrials \
  Asymptotics.Families.EdgeWald
```

```sh
python3 dev/tools/cloud-lean-check.py \
  Asymptotics.Families.BroadCalculus \
  Asymptotics.Families.BroadFreeFamilies \
  Asymptotics.Families.BroadKernelSmooth \
  Asymptotics.Families.BroadPowerBound \
  Asymptotics.Families.BroadPowerWeight \
  Asymptotics.Families.BroadRegular \
  Asymptotics.Families.BroadSmooth \
  Asymptotics.Families.BroadStudentBound \
  Asymptotics.Families.BroadStudentWeight \
  Asymptotics.Families.BroadWeight \
  Asymptotics.Families.EdgeFreeBoth \
  Asymptotics.Families.EdgeFreeFamilies \
  Asymptotics.Families.EdgeFreeField \
  Asymptotics.Families.EdgeFreeGap \
  Asymptotics.Families.EdgeFreeHard \
  Asymptotics.Families.EdgeFreeLimit \
  Asymptotics.Families.EdgeFreePath \
  Asymptotics.Families.EdgeFreeSelection \
  Asymptotics.Families.EdgeFreeze \
  Asymptotics.Families.EdgeJoinUniform \
  Asymptotics.Families.EdgeJointApprox \
  Asymptotics.Families.EdgeSelection \
  Asymptotics.Families.EdgeFitFamilies
```

```sh
python3 dev/tools/cloud-lean-check.py \
  Asymptotics.Confine.Joint \
  Asymptotics.Families.EdgeFreeRate \
  Asymptotics.Families.EdgeShapeConfine \
  Asymptotics.Families.EdgeShapeConsistent \
  Asymptotics.Families.EdgeShapeFamilies \
  Asymptotics.Families.EdgeShapeGain \
  Asymptotics.Families.EdgeShapeIdent \
  Asymptotics.Families.EdgeShapeKernel \
  Asymptotics.Families.EdgeShapeMass \
  Asymptotics.Families.EdgeShapeMix \
  Asymptotics.Families.EdgeShapePeak \
  Asymptotics.Families.EdgeShapePower \
  Asymptotics.Families.EdgeShapeStudent \
  Asymptotics.Families.EdgeShapeUsc \
  Asymptotics.Families.EdgeShapeWald
```

```sh
python3 dev/tools/cloud-lean-check.py \
  Asymptotics.Basic.InverseInformationLaw \
  Asymptotics.Basic.ProductArgmax \
  Asymptotics.Families.EdgeInteriorBox \
  Asymptotics.Families.EdgeInteriorCompare \
  Asymptotics.Families.EdgeInteriorExist \
  Asymptotics.Families.EdgeInteriorFamilies \
  Asymptotics.Families.EdgeInteriorField \
  Asymptotics.Families.EdgeInteriorFit \
  Asymptotics.Families.EdgeInteriorLimit \
  Asymptotics.Families.EdgeInteriorMeas \
  Asymptotics.Families.EdgeInteriorResult \
  Asymptotics.Families.EdgeInteriorSample \
  Asymptotics.Families.EdgeInteriorWindow \
  Asymptotics.Families.EdgeInteriorWinner
```

```sh
python3 dev/tools/cloud-lean-check.py \
  Asymptotics.Basic.ClosedWindow \
  Asymptotics.Families.EdgeBoundCapture \
  Asymptotics.Families.EdgeBoundCells \
  Asymptotics.Families.EdgeBoundCompare \
  Asymptotics.Families.EdgeBoundCurve \
  Asymptotics.Families.EdgeBoundFamilies \
  Asymptotics.Families.EdgeBoundFit \
  Asymptotics.Families.EdgeBoundLimit \
  Asymptotics.Families.EdgeBoundLoss \
  Asymptotics.Families.EdgeBoundOpt \
  Asymptotics.Families.EdgeBoundResidual \
  Asymptotics.Families.EdgeBoundResult \
  Asymptotics.Families.EdgeBoundSign \
  Asymptotics.Families.EdgeBoundWeight \
  Asymptotics.Families.EdgeBoundWindow \
  Asymptotics.Families.EdgeBoundWinner \
  Asymptotics.Families.EdgeInteriorCompare \
  Asymptotics.Families.EdgeInteriorResult
```

```sh
python3 dev/tools/cloud-lean-check.py \
  Asymptotics.Families.EdgeBoundCompare \
  Asymptotics.Families.EdgeFitCompare \
  Asymptotics.Families.EdgeInteriorCompare \
  Asymptotics.Families.EdgeMoment \
  Asymptotics.Families.EdgeMomentCapture \
  Asymptotics.Families.EdgeMomentExist \
  Asymptotics.Families.EdgeMomentFamilies \
  Asymptotics.Families.EdgeMomentFlat \
  Asymptotics.Families.EdgeMomentGraph \
  Asymptotics.Families.EdgeMomentJoin \
  Asymptotics.Families.EdgeMomentLimit \
  Asymptotics.Families.EdgeMomentMargin \
  Asymptotics.Families.EdgeMomentMean \
  Asymptotics.Families.EdgeMomentReport \
  Asymptotics.Families.EdgeMomentScale \
  Asymptotics.Families.EdgeMomentScore \
  Asymptotics.Families.EdgeMomentSelection \
  Asymptotics.Families.EdgeMomentShift \
  Asymptotics.Families.EdgeMomentSlope \
  Asymptotics.Families.EdgeMomentWindow \
  Asymptotics.Local.UniformSum
```

```sh
python3 dev/tools/cloud-lean-check.py \
  Asymptotics.Families.EdgeClockDense \
  Asymptotics.Families.EdgeContactProbability \
  Asymptotics.Families.EdgeDenseWinner \
  Asymptotics.Families.EdgeFitRestriction \
  Asymptotics.Families.EdgeMomentExist \
  Asymptotics.Families.EdgeSD \
  Asymptotics.Families.EdgeSDCorners \
  Asymptotics.Families.EdgeSDFamilies \
  Asymptotics.Families.EdgeSDGamma \
  Asymptotics.Families.EdgeSDRate \
  Asymptotics.Families.EdgeSDRatio \
  Asymptotics.Families.EdgeSDReport \
  Asymptotics.Families.EdgeSDRoot \
  Asymptotics.Families.EdgeSDSelection \
  Asymptotics.Families.EdgeSDSharp \
  Asymptotics.Families.EdgeSDTransfer \
  Asymptotics.Families.EdgeSDVariance \
  Asymptotics.Families.EdgeSoftWinner
```

```sh
python3 dev/tools/cloud-lean-check.py \
  Asymptotics.Families.EdgeLineApprox \
  Asymptotics.Families.EdgeLineCapture \
  Asymptotics.Families.EdgeLineCells \
  Asymptotics.Families.EdgeLineClosed \
  Asymptotics.Families.EdgeLineCompact \
  Asymptotics.Families.EdgeLineCompare \
  Asymptotics.Families.EdgeLineContact \
  Asymptotics.Families.EdgeLineCurve \
  Asymptotics.Families.EdgeLineDerivative \
  Asymptotics.Families.EdgeLineExist \
  Asymptotics.Families.EdgeLineFamilies \
  Asymptotics.Families.EdgeLineFit \
  Asymptotics.Families.EdgeLineFlat \
  Asymptotics.Families.EdgeLineGap \
  Asymptotics.Families.EdgeLineGraph \
  Asymptotics.Families.EdgeLineLaw \
  Asymptotics.Families.EdgeLineLift \
  Asymptotics.Families.EdgeLineLimit \
  Asymptotics.Families.EdgeLineLocal \
  Asymptotics.Families.EdgeLineMargins \
  Asymptotics.Families.EdgeLineMoment \
  Asymptotics.Families.EdgeLineMomentFamilies \
  Asymptotics.Families.EdgeLineMomentTangent \
  Asymptotics.Families.EdgeLineObjective \
  Asymptotics.Families.EdgeLineOpt \
  Asymptotics.Families.EdgeLineResult \
  Asymptotics.Families.EdgeLineScore \
  Asymptotics.Families.EdgeLineSelection \
  Asymptotics.Families.EdgeLineSign \
  Asymptotics.Families.EdgeLineSlope \
  Asymptotics.Families.EdgeLineTight \
  Asymptotics.Families.EdgeLineTrial \
  Asymptotics.Families.EdgeLineWinner
```

```sh
python3 dev/tools/cloud-lean-check.py \
  Asymptotics.Families.EdgeBothChart \
  Asymptotics.Families.EdgeBothCompact \
  Asymptotics.Families.EdgeBothContact \
  Asymptotics.Families.EdgeBothDelta \
  Asymptotics.Families.EdgeBothEmpirical \
  Asymptotics.Families.EdgeBothExist \
  Asymptotics.Families.EdgeBothFamilies \
  Asymptotics.Families.EdgeBothFit \
  Asymptotics.Families.EdgeBothFlat \
  Asymptotics.Families.EdgeBothFlatFamilies \
  Asymptotics.Families.EdgeBothFlatKernel \
  Asymptotics.Families.EdgeBothGap \
  Asymptotics.Families.EdgeBothImplicit \
  Asymptotics.Families.EdgeBothJoin \
  Asymptotics.Families.EdgeBothLapBound \
  Asymptotics.Families.EdgeBothLapChart \
  Asymptotics.Families.EdgeBothLapCompare \
  Asymptotics.Families.EdgeBothLapEvent \
  Asymptotics.Families.EdgeBothLapGain \
  Asymptotics.Families.EdgeBothLapJoin \
  Asymptotics.Families.EdgeBothLapLaw \
  Asymptotics.Families.EdgeBothLapLimit \
  Asymptotics.Families.EdgeBothLapMean \
  Asymptotics.Families.EdgeBothLapRoot \
  Asymptotics.Families.EdgeBothLapSample \
  Asymptotics.Families.EdgeBothLapSelect \
  Asymptotics.Families.EdgeBothLapSelected \
  Asymptotics.Families.EdgeBothLapTrial \
  Asymptotics.Families.EdgeBothLapWidth \
  Asymptotics.Families.EdgeBothLaplace \
  Asymptotics.Families.EdgeBothLaw \
  Asymptotics.Families.EdgeBothLift \
  Asymptotics.Families.EdgeBothRatio \
  Asymptotics.Families.EdgeBothReport \
  Asymptotics.Families.EdgeBothSelection \
  Asymptotics.Families.EdgeBothSheets \
  Asymptotics.Families.EdgeBothUniform \
  Asymptotics.Families.EdgeBothWidth \
  Asymptotics.Families.EdgeLineCapture \
  Asymptotics.Families.EdgeLineExist \
  Asymptotics.Families.EdgeLineLimit \
  Asymptotics.Families.EdgeLineResult \
  Asymptotics.Families.EdgeLineTight \
  Asymptotics.Families.EdgeLineTrial \
  Asymptotics.Families.EdgeLineWinner \
  Asymptotics.Families.EdgeLineCompare
```
