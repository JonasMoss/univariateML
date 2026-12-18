# What to formalize next for pointwise likelihoods

14 December 2026 · source audit at `a185b5c8b`

[Programme](2026-11-30-pointwise-asymptotics.md) · [Global map](../research/asymptotics-coverage/README.md) · [Law closure](../research/law-closure/README.md) · [Current Lean routes](../lean/Asymptotics/README.md) · [Upstream file hashes](2026-12-14-pointwise-lean.sha256)

**First transfer.** The [extended selector](../lean/Asymptotics/Basic/ExtendedArgmax.lean)
works whenever the supremum is attained on a nonempty sigma-compact
domain. The [restriction theorems](../lean/Asymptotics/Confine/Restriction.lean)
transfer global near fits to compact sets and compact exact fits to
the global domain. [Birnbaum–Saunders](../research/asymptotics-coverage/fatigue.md#lean-result-and-proof-route)
uses a common exterior bound for all six proper holds.

**Moving endpoints, 15 December.** The [common proofs for steps 3–6](#common-proofs-after-the-first-transfer)
now cover [18 endpoint-only rows](../research/asymptotics-coverage/pointwise-tools.md#one-free-endpoint),
[nine joint Pareto scale rows](../research/asymptotics-coverage/pointwise-tools.md#pareto-threshold-and-scale),
[six joint Pareto upper-shape rows](../research/asymptotics-coverage/pointwise-tools.md#pareto-threshold-and-upper-shape)
and [15 joint beta rows](../research/asymptotics-coverage/pointwise-tools.md#one-beta-endpoint-with-free-nuisance-parameters).
Each fitting regime has regular, critical and fractional limits.
The [regular coordinate fits](../research/asymptotics-coverage/pointwise-tools.md#regular-coordinate-fits)
complete all 63 transfers. The common restriction and uniqueness theorems
also give two previously written GB2 rows. All 122 remaining local labels
refer to unbounded likelihoods. Further formalization can focus on the
written laws and the scope of earlier estimator theorems.

**Current audit, 18 December.** The [46 qualified law rows](../research/asymptotics-coverage/qualifications.md)
all have direct evidence. Of 842 law rows, 824 now point directly to
Lean-labelled evidence and 18 have written evidence. The original direct rows retain
their stated hypotheses. The audit also exposed a vacuous one-observation
premise in the GEV exact-fit theorems, now repaired.

**Written laws, 17 December.** The [proof map](../research/asymptotics-coverage/written.md)
groups the 28 rows into 10 routes. The [held-shape result](../research/asymptotics-coverage/written.md#global-fit-with-shape-held)
moves SGED 7 and 8 and SSTD 20 to Lean. One proof gives existence with
probability tending to one and the joint limit for any measurable global
fit in the oriented chart. It covers the exact hard decision as well as
the join, width, regular scale coordinate, first depth and optimized gain.

The four all-free rows (SGED 26 and 27, SSTD 58 and 59) now have Lean
proofs at both [interior shape](../research/asymptotics-coverage/written.md#global-fit-with-interior-shape)
and [the lower bound](../research/asymptotics-coverage/written.md#global-fit-at-the-shape-bound).
The limiting Poisson fit is unchanged. At the bound the independent
Gaussian pair is projected, and each width decision splits equally
between exact shape contact and an interior shape. Student df two is
a closure fit.

[Holding mean and shape](../research/asymptotics-coverage/written.md#global-fit-with-mean-and-shape-held)
covers SGED 14 and 15 and SSTD 33. The broad width now fluctuates at
rate $n$ and is determined by the Poisson winner. The proof includes
a general theorem on attainment for closed restrictions through truth
and a transfer for constraints with vanishing root-$n$ log scale.

[Holding SD and shape](../research/asymptotics-coverage/written.md#global-fit-with-sd-and-shape-held)
covers SGED 19 and 20 and SSTD 39. Local agreement of two restrictions
through truth implies equality of global maximizing sets with probability
tending to one. The broad width changes rate from $n$ to $n^2$ exactly
at GED shape one and Student df four. Both Poisson width decisions
have positive probability.

[One moment held and shape free](../research/asymptotics-coverage/written.md#global-fit-with-one-moment-held)
covers SGED 2, 3, 5 and 6 and SSTD 11 and 16. A common local graph
for log broad width gives a tangent line or ray, with the same edge
winner and exact decisions.

[Both moments held](../research/asymptotics-coverage/written.md#global-fit-with-both-moments-held)
completes SGED 12 and 13 and SSTD 29. At interior shape both regular
coordinates fluctuate at scale $1/n$ as functions of the edge. At
half-Laplace truth the first-order maximizers form a segment. The
second-order analysis gives a unique global fit with probability
tending to one and the squared first arrival as the limit of $n$
times the gain. The broad-width error multiplied by $n^2$ tends
to minus one half of that same square. This completes all 22 finite
half-family rows.

**Selection at moving supports.** The [comparison results](../research/asymptotics-coverage/written.md#smoothing-minima-and-knots-in-lean)
give the four double Pareto laws and a reusable way to combine random
spacing decisions with independent Gaussian limits. Global localization
and joint estimator laws are now proved for EMG at translated exponential
truth and half-t with free endpoint at half-normal and finite truth
within the fitted domain. The EMG proof controls the diameter of all
maximizing reports, including the hard decision. Both [skew-normal orientations](../research/asymptotics-coverage/written.md#skew-normal-at-half-normal-truth)
now use that same Gaussian smoothing experiment. A measurable choice
favoring finite slants in ties gives the limiting probability of ordinary
attainment. For the [four skew-t rows](../research/asymptotics-coverage/written.md#skew-t-at-half-t-and-half-normal-truth)
Lean now checks the joint estimator law and both exact decisions.
A midpoint comparison transfers the nuisance projection using vanishing
hard likelihood regret. A separate bound proportional to the inverse-df
displacement proves exact selection. The [two Bhattacharjee fits](../research/asymptotics-coverage/written.md#bhattacharjee-at-uniform-truth)
complete the smoothing rows. A fixed centre gives the same Gaussian
selection probability as EMG. A free centre gives a comparison between
two edges sharing a single width. [Issue #87](https://github.com/JonasMoss/univariateML/issues/87)
tracks numerical evaluation of these and related probabilities.
Keep the fixed-truth skew-t
likelihood ratio, half-t likelihood gains and projection under
misspecification below the Cauchy bound as separate written problems.

**One active bound.** The [general Lean result](../research/asymptotics-coverage/pointwise-tools.md#one-active-bound)
now yields the joint law of the fit and the exact selection indicator
for all five [skew Student fits with free degrees of freedom](../research/asymptotics-coverage/gb2.md#a-single-active-bound-and-skew-student).
The [moving-support comparison](../research/asymptotics-coverage/pointwise-tools.md#one-bound-with-moving-support)
covers the same decision at shape one in two Fréchet and three GEV
fits. The [regular Tukey results](../research/asymptotics-coverage/qualifications.md#six-regular-tukey-laws)
now cover the analogous bound and interior laws.

**Held positive shape, 16 December.** [The window proof](../research/asymptotics-coverage/pointwise-tools.md#fixed-positive-shape)
covers both Fréchet fits with threshold free at every held positive
shape and the corresponding GEV location-scale plane. A deterministic
profile comparison turns any feasible local maximum into the unique
global maximum. This avoids extending the exterior gap to shapes below one.

**Inclusive contact, 16 December.** [Eight more rows](../research/asymptotics-coverage/pointwise-tools.md#inclusive-contact)
now have direct Lean evidence. A strictly decreasing excess likelihood
reduces joint maximization to nuisance fitting at the minimum. This gives
a common selection and transfer theorem for the three joint Pareto fits.

**Full-sample fits, 16 December.** [Four joint laws](../research/asymptotics-coverage/pointwise-tools.md#full-sample-at-contact)
resolve the estimator mismatches. Nonstandard beta uses the full power fit.
For Feller–Pareto, a scalar comparison with the quadratic limit localizes
the global maximum after restoring the zero excess.

**GPD, 16 December.** [Four fits](../research/asymptotics-coverage/pointwise-tools.md#gpd-at-and-above-the-uniform-boundary)
have conditional fractional limits at arbitrary width. A single uniform
sample event identifies the four maximizing sets at shape minus one.

**Unit negative shape, 16 December.** [The shared comparison](../research/asymptotics-coverage/pointwise-tools.md#unit-negative-shape)
gives exact contact, the projected shape and the finer clearance from
profile inequalities. Both joint score limits are proved. The held
negative GEV fit has a complete law, including certain contact at $-1$.

**Joint GPD, 16 December.** [The uniform limit](../research/asymptotics-coverage/pointwise-tools.md#joint-gpd-at-uniform-truth)
is proved for the global fit at every positive width. The common argument
now gives the exact decision and clearance jointly with both reported
coefficients. The measurable selection also covers fractional truths.

**GEV with scale held, 16 December.** [The global law](../research/asymptotics-coverage/pointwise-tools.md#gev-with-scale-held)
now covers the lower shape bound as well as the fractional and critical
truths. At $-1$ the two gain comparisons yield the half probabilities
and the joint physical law for any measurable exact selector.

**GEV with location held, 16 December.** [The global law](../research/asymptotics-coverage/pointwise-tools.md#gev-with-location-held)
uses the exponent tangent $(0,1)$ and includes the scale change along
the endpoint path. The new attainment theorem covers the lower bound,
fractional and critical regimes almost surely at every $n\ge2$.

**GEV with all coefficients free, 16 December.** [The full proof](../research/asymptotics-coverage/pointwise-tools.md#gev-with-all-coefficients-free)
gives measurable exact fits from $n=2$ under any atomless IID law.
At $\xi=-1$ profiling gives a scalar projected exponent. Recovering
distance scale supplies the joint law for all three reported coefficients,
the endpoint, clearance and contact. The held-shape critical law now
also allows arbitrary true endpoints.

**Tukey lambda, 16 December.** The [common Lean argument](../research/asymptotics-coverage/pointwise-tools.md#tukey-lambda-below-one-half)
covers attainment in probability and consistency below one, including
held shapes outside the free range. The ambient score CLT now holds
throughout the regular region. The [six regular rows](../research/asymptotics-coverage/qualifications.md#six-regular-tukey-laws)
include the active shape bound, shape zero and held shapes below $-1$.

**Tukey localization, 16 December.** The [common ball theorem](../research/asymptotics-coverage/pointwise-tools.md#tukey-localization)
confines all trials within one total log unit of truth to a ball of
radius $K\sqrt{\log n/n}$. The proof uses a polynomial sample density
floor and finite-net likelihood tests. The entire ball keeps every
observation inside support, and the score conditions hold simultaneously
for all global maximizers. The global argument uses an exterior gap in
addition to the local Hellinger inequality.

**Tukey curvature, 16 December.** The [uniform Hessian theorem](../research/asymptotics-coverage/pointwise-tools.md#tukey-curvature)
holds in operator norm on the localization ball. An endpoint identity in
quantile coordinates proves the information equality across shape zero.
Strong monotonicity of the negative average score implies uniqueness of
the global fit with high probability and a root-$n$ rate for every fixed
compatible truth below one half, on every coordinate slice.

**Tukey estimator laws, 16 December.** [The score comparison](../research/asymptotics-coverage/pointwise-tools.md#tukey-estimator-laws)
gives the Gaussian and projected laws on every compatible slice. A
quadratic bound transfers the estimator limit to near maximizers.
The exact-fit law includes the doubled likelihood gain and, at an active
bound, the exact contact indicator. This completes the 46-row audit.

**Pareto IV and transformed gamma, 17 December.** The [five new laws](../research/asymptotics-coverage/written.md#pareto-iv-and-transformed-gamma)
reuse the Burr and log-gamma spacing limits. A shared [selection theorem](../lean/Asymptotics/Basic/SelectionPriority.lean)
uses opposite tie preferences to recover the probability of finite
attainment and show that ties between branches vanish in probability.

**Normal decisions, 17 December.** The [normal convolution proofs](../research/asymptotics-coverage/written.md#normal-convolution-decisions)
establish all three exact decisions and the one-half probabilities.
EMG uses cubic shape and Bhattacharjee quartic shape. The shared theorem
compares a trial with the normal fit at the same nuisance parameters.
Keeping a factor of the shape coordinate in the remainder distinguishes
exact selection from convergence to zero.

**Joint laws, 17 December.** The [common normal approximation](../lean/Asymptotics/Families/NormalFaceApprox.lean)
and affine transport now give three full normal-truth estimator laws.
At [uniform truth](../research/asymptotics-coverage/written.md#uniform-ged-and-fixed-skew-sged)
the fixed-skew optimizer transfers to iid samples on every finite
interval, covering three more rows. The [proof map](../research/asymptotics-coverage/written.md)
records what remains written beyond these six estimator laws.

**Free skew and lognormal comparisons, 17 December.** The
[all-free SGED transfer](../research/asymptotics-coverage/written.md#free-skew-sged-at-uniform-truth)
now reaches iid samples on any bounded nondegenerate interval. Lean
also gives the four conditional laws, positive branch probabilities,
vanishing cross-component ties and the chance of ordinary attainment.
The [held-mean SGED law](../research/asymptotics-coverage/written.md#sged-with-mean-held-at-uniform-truth)
completes the primary SGED estimator laws. The skew fraction has a limit
even when both temperatures vanish. Separate follow-ups are exact
half-family selection, the logarithmic correction at zero temperature
and strict bounds on the probability of that limiting event.
The [GB2 quadratic comparison](../research/asymptotics-coverage/written.md#gb2-and-fellerpareto-at-lognormal-truth)
handles both orientations. The [global lognormal theorem](../research/evaluations/2026-12-13-gb2-normal.md#global-estimator-law-in-lean)
now includes the physical likelihood error bounds and confinement
for GB2 and Feller–Pareto with minimum held. Its [log-concave separation
argument](../research/asymptotics-coverage/pointwise-tools.md#uniform-separation-for-log-concave-fits)
also applies to other full-support truths with integrable log density.

The [NIG selection law](../research/asymptotics-coverage/written.md#nig-boundaries)
covers translated and reflected positive-rate IG truth, including the
refitted likelihood ratio. The [held-location theorem](../lean/Asymptotics/Families/NIGIGHeldGlobal.lean)
covers the additional IG case in the closure review. A chord inequality resolves the exact decision
at arbitrarily small noise. At Lévy truth both masks have a
[joint estimator law](../lean/Asymptotics/Families/NIGLevyJointFit.lean).
The profiled gain cancels to first order in the base comparison. Its
strict decrease with noise also preserves exclusion on the negative
branch. The projected base and exact branch indicator have a joint
Gaussian driver independent of the tempering limit. The
[normal-truth law](../lean/Asymptotics/Families/NIGNormalLaw.lean)
now covers all three masks, including the exact branch and the refitted
normal likelihood ratio. An upper bound near the moving support
threshold gives localization before the two-sided expansion applies.
The [skew-Cauchy law](../lean/Asymptotics/Families/NIGSideGlobal.lean)
combines side estimation with the heavy-tail tempering statistic.
The [Cauchy apex](../lean/Asymptotics/Families/NIGCauchyGlobal.lean)
uses a signed exponential race independent of the limiting regular
score. All tracked NIG rows now have Lean evidence. The
[two-endpoint results](../research/asymptotics-coverage/two-endpoints.md)
now include fractional Tukey location and the standardized two-fractional
beta fit. For Tukey the [shape proofs](../research/asymptotics-coverage/two-endpoints.md#shape-with-both-tukey-endpoints-moving)
give the critical three-coordinate likelihood expansion and a negative
shape curvature bound uniform up to either moving contact. The
[selection theorem](../research/asymptotics-coverage/two-endpoints.md#joint-concavity-and-global-uniqueness)
uses an inverse affine chart to prove joint concavity and global
uniqueness with high probability, including the exact held-scale slice.
The [critical global law](../lean/Asymptotics/Families/TukeyCriticalLaw.lean)
transfers the quadratic maximum to all three estimator laws, the
shape-only corollary and the joint gains. For fractional shapes the
[joint Poisson theorem](../research/asymptotics-coverage/two-endpoints.md#fractional-tukey-likelihood-limits)
combines both compensated factors with the Gaussian score. Support
counts retain exact infeasibility. Relative clearance controls the
physical shape gain near fixed tests. The [fixed-shape remainder](../research/asymptotics-coverage/two-endpoints.md#fixed-shape-remainder)
now gives the physical likelihood ratio limit for finite lists of
fixed endpoint shifts and convergent shape coordinates. This includes
the exact held-scale plane. The [global fractional laws](../research/asymptotics-coverage/two-endpoints.md#fractional-tukey-global-laws)
use finite tests to obtain the estimates, twice the gain and both
sample extremes jointly.

**Contact competition, 18 December.** The [location law](../research/asymptotics-coverage/two-endpoints.md#tukey-contact-competition)
now covers all nonuniform shapes above one. Reflection gives the sign
throughout the U-shaped regime with only an integrable score. The
joint likelihood difference limits through three halves remain a
separate target.

**Uniform aliases.** The [joint gap and score limit](../research/asymptotics-coverage/two-endpoints.md#tukey-uniform-aliases)
and the spatial likelihood estimates are proved. [Global attainment and
localization](../lean/Asymptotics/Families/TukeyAliasGlobal.lean) now
cover shape one, including exact support contacts on the uniform branch.
The [profile theorem](../lean/Asymptotics/Families/TukeyAliasProfileLaw.lean)
proves the joint shape, gain and exact selection law for both fits.
[All maximizers agree on the branch](../lean/Asymptotics/Families/TukeyAliasDecision.lean)
with probability tending to one. The [global clearance theorem](../lean/Asymptotics/Families/TukeyAliasFitBounds.lean)
adds both fitted endpoints and the finer clearances, completing the
27 compatible Tukey estimator laws. The [proof guide](../research/asymptotics-coverage/two-endpoints.md#why-only-one-observation-per-group-matters)
explains why the two location masks share one spacing argument.
Eventual uniqueness at uniform truth remains a separate written result.

For regular Tukey lambda, separate
follow-ups are almost sure eventual attainment and the named chi-square
laws for the limiting quadratic forms. Preserve the distinction between
pointwise limits and inference uniform in a moving truth.

## What the counts say

The table and audit priorities below describe the original source
audit at `a185b5c8b`. The six held fatigue rows, 18 endpoint-only rows,
15 joint Pareto rows, 15 joint beta rows and nine regular fits have moved
from `lean-local` to `lean` in the [live inventory](../research/asymptotics-coverage/README.md).
Two additional GB2 rows moved from `written` to `lean`.

For the 842 estimator-law rows in [global.csv](../research/asymptotics-coverage/global.csv),
cross the mapped evidence with the source for the final verdict.

| Mapped evidence | Verdict refers back to coverage.csv | Other global source |
|---|---:|---:|
| `lean` | 639 | 46 |
| `lean-local` | 0 | 63 |
| `written` | 89 | 5 |

**203 rows to inspect first** comprise the 94 written cases, the 63
local Lean transfers and 46 Lean-labelled cases with a separate global
argument. A separate source can supply a bound, special case or
qualification. This count measures audit work. It cannot tell us how
many theorems are missing. Even within the 639, 16 have a scope note.
Existing limit theorems can assume measurable maximizing sequences.
Audit their existence separately.

The other verdicts are 178 unbounded, 27 incompatible and two supremum
cases. For the unbounded group, 108 cite the Pareto note, 65 the beta
note, one the fatigue note and four the original map. Check the
finite-sample proofs first. A diverging feasible likelihood path on every
sample in a probability-one set already settles the global question.

The [123 review entries](../research/law-closure/review.csv) and
[118 extra cases](../research/law-closure/extra.csv) are separate
inventories. They group multiple truths and reuse earlier results.
Neither is a count of missing Lean statements. The audit of active
bounds and aliases in the original 451 masks remains open.

## The first theorem

Let $L_n$ be total log likelihood, allowed to take $-\infty$ at
infeasible samples. Suppose that with probability tending to one
there are a benchmark $b_n$, a **fixed** compact $K\subseteq D$ and fixed
$\delta>0$ such that
$$
 \sup_{\theta\in D\setminus K} L_n(\theta)
 \le b_n-n\delta .
$$
Assume finite $b_n$ and an upper semicontinuous criterion bounded
above on $K$. For a prescribed slice $S$ closed relative to $D$,
require $\sup_S L_n\ge b_n$. On that event
a maximizer on $K\cap S$ is global, and every global maximizer lies
there. Indeed a sequence approaching the slice supremum must eventually
beat the exterior bound. Upper semicontinuity on the compact
intersection gives attainment. To claim equality to the ordinary
supremum, also approximate the winning value under the same holds
whenever the winner lies on the boundary.

* With $o_P(n)$ total loss the same gap gives localization. Apply
  separation away from the **set** of true representations to obtain
  consistency in law coordinates, allowing aliases.
* With $o_P(1)$ total loss one may use a compact near-maximizer theorem
  accepting that slack. For a compact theorem about exact fits,
  transfer exact fits by equality on events of probability tending
  to one. Patch the exceptional samples with a measurable compact
  choice if the theorem requires one everywhere.
* To identify an already constructed local root with all global fits,
  additionally prove uniqueness on the localized feasible set. A
  consistent local root alone gives no such comparison.

This is the [restriction argument](../research/asymptotics-coverage/gb2.md#a-global-restriction-theorem)
with an explicit benchmark. Reuse [Confine.Basic](../lean/Asymptotics/Confine/Basic.lean)
for `Excludes.mono`, `Excludes.extended_of_dom`, `Excludes.confines`
and the extended mean gap. [LocalRootExtended](../lean/Asymptotics/Families/LocalRootExtended.lean)
already bounds the log likelihood by a real square-root density ratio
contrast. Its compact lemma assumes continuity of that ratio. For
upper semicontinuous ratios, combine `compact_excludes_of_usc` with
measurability of the local suprema. On a compact metric parameter set,
exhaust a relatively open subset by countably many compact subsets.
For a jointly upper semicontinuous objective their supremum values
are measurable by the maximum theorem below. Separate measurability
alone would leave a gap.

**First acceptance test (implemented).** For [fatigue life](../research/asymptotics-coverage/fatigue.md)
prove the exterior comparison over the union of the three held planes.
Restrict it to each of the six nontrivial holds and reuse
[`compact_consistent_slice` and `exact_localMax_event`](../lean/Asymptotics/Families/FatigueMovingConsistency.lean).
The final theorem must start with the physical global fit and discharge
the gap. Its assumptions must exclude the unrestricted likelihood,
which can diverge. This is a test of the whole transfer, even if a
different proof of the six individual limits is shorter.

## What to reuse on the same pins

The [existing vendor policy](../lean/Vendor/README.md) pins
[PaperLib](https://github.com/google-deepmind/formal-papers/tree/73c76b4ba5589d4214cc55baeacc7d3984d29c86)
and [TauCeti](https://github.com/TauCetiProject/TauCeti/tree/d91980bdc255e6e50506be147ad9bcb88eb9fcc0).
Both are Apache-2.0. The [upstream manifest](https://github.com/google-deepmind/formal-papers/blob/73c76b4ba5589d4214cc55baeacc7d3984d29c86/lake-manifest.json)
uses the same TauCeti and Mathlib revisions as this project, with
Lean 4.36.0. The counts below are additional source files in import
order relative to the vendor list at the original audit.

| Additional files | Source and result | Use and remaining condition |
|---:|---|---|
| 4 | [UscMaximumSelection](https://github.com/google-deepmind/formal-papers/blob/73c76b4ba5589d4214cc55baeacc7d3984d29c86/PaperLib/MeasureTheory/Constructions/UscMaximumSelection.lean) · `exists_measurable_mem_erealArgmaxCorrespondence_of_upperSemicontinuousOn` | Select a Borel maximizer in a Polish space for a jointly upper semicontinuous extended-real criterion on the graph of an upper hemicontinuous feasible set with nonempty compact fibers. Use fixed compact boxes first. For a countable exhaustion select the first box attaining the global value, with a fallback on failure. |
| 2 | [WeakConvergence.Varadarajan](https://github.com/google-deepmind/formal-papers/blob/73c76b4ba5589d4214cc55baeacc7d3984d29c86/PaperLib/Probability/WeakConvergence/Varadarajan.lean) · `ae_tendsto_empiricalMeasure_of_finiteDimensional_of_aemeasurable` | Almost sure weak empirical convergence for real data under pairwise independence and a common law. For [NIG](../research/law-closure/extra-nig.md#global-attainment-and-consistency) or [GB2](../research/law-closure/extra-gb2.md#compactness-and-confinement) add the varying parameter by a point mass and prove the upper integral inequality. |
| 16 | [ExponentialSpacings](https://github.com/google-deepmind/formal-papers/blob/73c76b4ba5589d4214cc55baeacc7d3984d29c86/PaperLib/Probability/Distributions/OrderStatistic/ExponentialSpacings.lean) · `map_orderStatistic_pi_expMeasure_eq_map_expSpacingVector` | Exact joint finite-sample Rényi representation. Use one exponential sequence across sample sizes for [GB2](../research/law-closure/extra-gb2-scale.md#pareto-and-power) and quantile-transformed endpoint problems. The [all-ranks theorem](../lean/Asymptotics/Endpoint/ArrivalSums.lean) covers summable power tails. Compensation and asymptotic independence from the nuisance score remain open. |
| 4 | [GammaConvergence](https://github.com/TauCetiProject/TauCeti/blob/d91980bdc255e6e50506be147ad9bcb88eb9fcc0/TauCeti/Topology/Semicontinuity/GammaConvergence.lean) · `TendstoGamma.isMinOn_of_tendsto` | Negate the criterion, assign $+\infty$ off the feasible set, and establish the liminf inequality and recovery at every point. Every converging subsequence of minimizers then limits to a minimizer. `tendsto_iInf` additionally assumes equicoercivity. |
| 1 | [Scheffe](https://github.com/TauCetiProject/TauCeti/blob/d91980bdc255e6e50506be147ad9bcb88eb9fcc0/TauCeti/MeasureTheory/Integral/Scheffe.lean) · `tendsto_integral_norm_sub_of_tendsto_integral` | Almost everywhere density convergence and convergence of mass imply $L^1$ convergence. The [subsequence argument](../lean/Asymptotics/Geometry/MonotoneClosure.lean) for densities with boundedly many monotonicity intervals now uses this result. |

### Source check and build boundary

I traced the import closure of these five roots at the two pins and
checked the names of their direct Mathlib imports against the pinned
source tree. The 27 additional files total 9,620 lines. The
[SHA-256 list](2026-12-14-pointwise-lean.sha256) is ordered by the table
above, dependencies first within each group. All 27 files have since been
added unchanged at these pins, with no Lake configuration changes. I found no `sorry`, `admit`, `axiom`, `megatheorem` or
`native_decide` tokens in these files. That text scan cannot certify
transitive axioms, statement adequacy or successful compilation.

To stage the first group in a fresh temporary directory, run from
the repository root with `PAPER` and `TAU` pointing to clean upstream
checkouts at the pins above. Change 4 to 27 to check the entire list.

```sh
set -eu
stage=$(mktemp -d)
head -n 4 dev/roadmap/2026-12-14-pointwise-lean.sha256 > "$stage/checks"
while read -r digest path
do
    case "$path" in
        PaperLib/*) src=$PAPER ;;
        TauCeti/*) src=$TAU ;;
        *) exit 1 ;;
    esac
    mkdir -p "$stage/$(dirname "$path")"
    cp "$src/$path" "$stage/$path"
done < "$stage/checks"
(cd "$stage" && sha256sum -c checks)
```

The [vendor audit and reproduction commands](../lean/Vendor/README.md)
cover all five roots. The check allows only `propext`, `Classical.choice`
and `Quot.sound`. Of the new results, only the selection machinery is
needed in the first application.

### Checked targets for the first transfer

In addition to the five roots in the [vendor audit](../lean/Vendor/README.md),
we checked these nine targets together in the cloud setup.

```sh
python3 dev/tools/cloud-lean-check.py \
  Asymptotics.Basic.ExtendedArgmax Asymptotics.Confine.Restriction \
  Asymptotics.Families.FatigueExterior Asymptotics.Families.FatigueExteriorPath \
  Asymptotics.Families.FatigueExteriorSample Asymptotics.Families.FatigueComparison \
  Asymptotics.Families.FatigueMovingConsistency Asymptotics.Families.FatigueMovingLimit \
  Asymptotics.Families.FatigueGlobal
python3 dev/research/asymptotics-coverage/global_map.py --check
```

The seven new project modules and the refactored
`FatigueMovingConsistency` passed an axiom check on all 92 theorems,
including private helpers. Only the three standard axioms above were
allowed. This includes the dependencies of `FatigueMoving.global_limit`,
`global_near_limit`, `exists_global_fit` and `exists_global_rule`.
The full `Asymptotics` library was outside this targeted build.

## Common proofs after the first transfer

See the [statements, assumptions and build command](../research/asymptotics-coverage/pointwise-tools.md).
The eight new modules built together. All 147 theorem declarations,
including private helpers, passed the transitive axiom check allowing
only `propext`, `Classical.choice` and `Quot.sound`. This was a targeted
build. No inventory row changed in this step.

| Step | Checked in Lean | What would complete an application |
|---|---|---|
| 3. Moving support | One-sided Hessian law including infinite negative means, local strict concavity, agreement and transfer. Explicit bounds for the [Pareto](../research/asymptotics-coverage/pareto.md) and [beta](../research/asymptotics-coverage/beta.md) kernels. | For a free nuisance block, connect the line derivatives to the held chart, verify the population test, prove attainment and exclude distant competitors. |
| 4. Smooth faces | Exact sign decision from the full or restricted derivative. Half probability for a centered nondegenerate Gaussian. | Establish localization, the gradient expansion and score law for [transformed gamma](../research/law-closure/extra-gb2.md#transformed-gamma-truth-with-power-held) and [NIG at normal truth](../research/law-closure/extra-nig-normal.md). Keep the signed NIG scale-held direction separate. |
| 5. Changing feasible sets | Near-argmax comparison with aliases, face comparison and coupling transfer. Ordered exponential arrivals jointly with sums under a power bound. | Supply tightness, comparison trials, uniqueness of the report and exclusion of collapsing positive widths. For singular scores address compensation and [joint bulk convergence](../lean/Asymptotics/Endpoint/RareWindowMixed.lean). |
| 6. Closure | Weak convergence to a density gives total variation and Hellinger convergence under a uniform cut bound. Singular mass is confined to finitely many points. | Verify family cut counts, classify limits and check accessibility under each hold. The [lattice argument](../research/law-closure/topology.md) is separate. |

## Other source checks

* [LambdaClass, WaldEReal](https://github.com/lambdaclass/lean-extremevaluetheory/blob/97188239f14f8c367e4bb7b7af61d78b87c14825/ExtremeValueTheory/Statistics/WaldEReal.lean)
  on Lean 4.35.0, Apache-2.0 file header. `ae_tendsto_of_wald_ereal`
  gives almost sure compact consistency of approximate maximizers
  under an integrable upper bound, measurable local suprema and
  identification. It assumes compact parameters and a unique truth.
  Its 42-file project closure includes GPD material. Prefer porting
  the truncation lemma with attribution if the local surrogate fails.
* [Junwei Lu project, LSC Portmanteau](https://github.com/junwei-lu/Lean-Asymptotic-Statistical-Theory/blob/8e7f22c88cc3280e898005b6445d94c581dd8b4d/AsymptoticStatistics/ForMathlib/PortmanteauLscBridge.lean)
  on Lean 4.29.1, Apache-2.0. The nonnegative extended-real lemma
  applies to $C-L$ for a jointly upper semicontinuous $L\le C$
  on a confined chart, including $L=-\infty$. This avoids a compact
  observation-space assumption. For an integrable data-dependent
  upper bound, check lower semicontinuity of the difference or use
  a truncation and a separate tail law. The [same-pin PaperLib
  inequality](https://github.com/google-deepmind/formal-papers/blob/73c76b4ba5589d4214cc55baeacc7d3984d29c86/PaperLib/MeasureTheory/Integral/WeakSemicontinuity.lean)
  assumes a compact space and a real integrand bounded below.
* [Kaji, GaussianArgmax](https://github.com/kajitetsuya/lean-empirical-process/blob/8224ecc778542de65a87e1c6b266a4117b445dbf/EmpiricalProcess/Probability/GaussianArgmax.lean)
  on Lean 4.35.0, Apache-2.0. The single Mathlib-only file proves
  `ae_eq_of_isMax_add` under path continuity, covariance continuity
  and positive increment variances. Useful for the double Pareto
  Gaussian process when [injective tilt](../lean/Asymptotics/Families/RateupArgmaxUnique.lean)
  is inconvenient. It proves uniqueness conditional on attainment.
  [Weak.Argmax](https://github.com/kajitetsuya/lean-empirical-process/blob/8224ecc778542de65a87e1c6b266a4117b445dbf/EmpiricalProcess/Weak/Argmax.lean)
  handles near maximizers in outer probability on a fixed index
  space. Its conclusion alone cannot certify the exact branch.
* [PaperLib, KallenbergSimple](https://github.com/google-deepmind/formal-papers/blob/73c76b4ba5589d4214cc55baeacc7d3984d29c86/PaperLib/Probability/RandomMeasure/KallenbergSimple/PoissonLimit.lean)
  has a real vague-convergence theorem from box means and void
  probabilities for a diffuse locally finite intensity. Its closure
  adds 84 files relative to the current vendor list. Defer until
  ordered arrivals are insufficient. Singular compensated scores
  still need tail estimates and joint convergence with the bulk.
* [PaperLib, MaximumLikelihood.Consistency](https://github.com/google-deepmind/formal-papers/blob/73c76b4ba5589d4214cc55baeacc7d3984d29c86/PaperLib/Statistics/Asymptotic/MaximumLikelihood/Consistency.lean)
  constructs consistent **local** maxima under Cramér regularity.
  [The epi-convergence strong law](https://github.com/google-deepmind/formal-papers/blob/73c76b4ba5589d4214cc55baeacc7d3984d29c86/PaperLib/Probability/EmpiricalProcess/EpiConvergence/StrongLaw.lean)
  starts with a real-valued integrand integrable at each parameter.
  Neither directly supplies the global comparison for a moving support.
* [PaperLib, Bessel K near zero](https://github.com/google-deepmind/formal-papers/blob/73c76b4ba5589d4214cc55baeacc7d3984d29c86/PaperLib/Analysis/SpecialFunctions/ModifiedBessel/NearOrigin.lean)
  has the logarithmic small-argument correction to $1-zK_1(z)$.
  Check normalization against [our Bessel definition](../lean/UnivariateML/Generic/NIGBessel.lean)
  before using it for Cauchy truth. For large arguments start with
  [our existing cubic remainder](../lean/Asymptotics/Families/NIGBoundaryBesselSecond.lean).
