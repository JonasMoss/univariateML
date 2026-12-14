# Intrinsic geometry of statistical models and uniform inference

**Status.** Long-term goal agreed with Jonas on 14 December 2026. The
[first written results and evidence conventions](../research/geometry/README.md)
are available. Prioritize concrete examples of uniform inference.
Use the theory to derive procedures and quantify their limitations.
This note does not schedule a package release, a Lean build or an API change.

## Two goals

1. Study the Hellinger geometry of the laws for its own sake. Explain
   which features persist under a change of parameters. Seek principles
   shared across families, including models where likelihood maximization
   fails. A negative result or a counterexample can settle a question.
2. Use that understanding to obtain uniform inference, with a specified
   domain, coverage guarantee and size criterion. Understand which
   information a likelihood rule uses and what a better procedure might
   achieve under a stated loss.

The [pointwise programme](2026-11-30-pointwise-asymptotics.md) provides
fixed-truth results. The [inference plan](2026-10-30-inference-and-dqm.md)
and [ideas beyond pointwise limits](2026-12-01-inference-beyond-asymptotics.md)
provide application questions. A new family is most valuable when it
separates competing explanations or tests a general theorem.

## Programme

Use the [five questions about a space of laws](../research/geometry/README.md#five-questions-about-a-space-of-laws)
to organize work. Study the Hellinger completion and its small balls,
their metric tangents, and the statistical experiments over those
tangents. Then compare likelihood decisions and optimal decisions
under a specified loss. Uniform inference requires a single rule
for all possible centers. Keep track of which conclusions use only
the distances, which use sampling laws, and which use a decision
problem.

The [joint compactness theorem](../research/geometry/tangents.md#compactness-theorem)
covers arbitrary moving centers. The [representation theorem](../research/geometry/structure.md)
puts the Gaussian and Poisson observations on the entire tangent.
The [convex hull criterion](../research/geometry/gaussian.md)
identifies the directions in which every such realization must be
Gaussian. A [full sequence criterion](../research/geometry/tangents.md#which-experiments-occur-along-the-full-sequence)
characterizes which experiments occur at a fixed center in some model.

The [stability study](../research/geometry/stability.md) gives a
sufficient summable bound and an exact test using powers of two and
three. For centers within bounded magnified distance, invariance
under recentering is equivalent to transitivity of the experiment's
symmetries. For centers moving at any speed, stability follows outside
a meagre set if the model is complete and every fixed limit exists.

The [collection of limits near a law](../research/geometry/accessible.md)
is compact and connected under local subsequential compactness. The
[block argument](../research/geometry/accessible.md#how-far-can-we-trust-the-fixed-limit)
converts approximation rates on one bounded radius to guarantees
on how far the center can drift. The interval and Gaussian model
has a sharp transition where even all neighboring fixed limits miss
experiments and give incorrect [optimal testing errors](../research/geometry/accessible.md#a-difference-in-optimal-testing-error).

The [decision theorem](../research/geometry/decisions.md) links this
collection to the worst risk over all approaching truths. For compact
uniformly locally doubling models one rule attains the sharp local
limit superior simultaneously at every law, for the specified bounded
radial losses and for coverage at fixed Hellinger diameter. The
[adaptive diameter result](../research/geometry/decisions.md#choosing-the-diameter-without-knowing-the-center)
gives finite-sample honesty and sharp size in probability at levels
with no plateau. A [separate result on finite configurations](../research/geometry/decisions.md#the-range-of-risks-for-prescribed-configurations)
identifies the full range of limiting optimal risks for prescribed
distance matrices with vanishing slack.

The [functional extension](../research/geometry/functionals.md) keeps
target distances and relative normalizations over the same limiting
experiment. It covers a changing scale for a squared normal mean
and yields a sharp log-endpoint diameter for power beta at and
above shape two. See the [open threads](#open-threads) for deferred
work, including the noncompact case.

The [local modulus criteria](../research/geometry/modulus.md)
separate honest diameter rates, nondegenerate target limits and
learning the scale to vanishing relative error. They cover nuisance
compensation and power beta, with counterexamples for smooth flat
targets, plateaus and gaps in the set of laws.

## Research priorities

The immediate mathematical question is which parts of classical
asymptotic theory survive beyond a fixed regular chart. Uniform
inference remains the guiding application. A general characterization
or an obstruction can settle a question even without an algorithm
for computing an optimal rule. Keep the application threads in
this order.

1. Optimal uniform inference for functionals with unknown resolution.
2. Impossibility results, including the deferred Gleser–Hwang question.
3. Extensions beyond compactness and uniform local doubling.
4. Likelihood decisions compared with intrinsic optima.
5. Applications to individual families once they test a general claim.

## Next investigation

**Concrete cases come first.** The [worked endpoint examples](../research/geometry/endpoint-examples.md)
cover Tukey location with scale and shape free on the bounded
shape range above or at one, and joint beta endpoints with both
shapes crossing one. Each has a finite-sample argument and a
runnable procedure. The beta shape protection still costs a lot
of width at subunit shapes. The next practical comparison is
whether that price can be reduced at moderate sample sizes
while retaining guaranteed coverage. Keep the existing
[one-endpoint pivot](../research/evaluations/2026-12-14-geometry-power-calibration.md)
and the likelihood-based methods above one as benchmarks.

### Consolidated uniform inference theorem

The
[common proof](../research/geometry/transfer.md) now separates
localization from identification. The [adversarial review](../research/geometry/transfer-audit.md)
records the five checks and qualifications, including an exact-cutoff
counterexample with a known, monotone, diverging scale. The
[95 percent corollary](../research/geometry/transfer.md#what-this-means-for-a-95-percent-confidence-set)
ties the modulus criterion to sharp local expected diameter.
The previous 95 percent necessity question is resolved in these
notes by a [stronger iid testing bound](../research/geometry/overlap.md).

Reserve theorem-level literature comparison for later.
When resuming, start with the countable simultaneous risk theorem, checking the
literature on local asymptotic minimax theory and globalization,
then compare the 95 percent result with testing and modulus bounds.
Keep the question of computing the local optimizers separate.
The existing model-specific examples are stress tests.

### Efficiency beyond a regular chart

The [score and DQM study](../research/geometry/scores.md) separates
the Euclidean shape at one sampling scale, the location of the
signal in the observation space and fixed scores across scales.
It gives the Gaussian likelihood and convolution arguments on a
full Euclidean tangent. The example permits efficient local inference
even when every fixed influence function fails.

Start with [Strasser’s generalized convolution results](../research/geometry/sources.md#generalized-convolution-and-the-role-of-invariance).
Full shifts, dominated structure models and a Gaussian coordinate
varying freely at fixed nuisance already have classical answers.
For a random interval the invariant is the length. For a translated
Poisson endpoint it is the configuration relative to its first point.

The [translation study](../research/geometry/symmetry.md) now
identifies the conditional laws governing efficiency, including a
common rule across nuisance labels. A least attainable convolution
factor and one estimate optimal at every precision are independent
properties. The [uniform criterion](../research/geometry/precision.md)
tests simultaneous attainment across centers and tolerances with
finite lists, even without a group. Check the Janssen–Ostrovski
theorem statements and review the proofs before claiming novelty.

The [nested confidence theorem](../research/geometry/nested.md)
gives an exact worst shortfall with unknown centers. The
[location criterion](../research/geometry/nested-location.md)
reduces to unimodality for continuous conditional densities.
The translated Poisson endpoint admits nesting. In the linear
interval and Gaussian model, adding any positive Gaussian share
while keeping the Hellinger geometry fixed creates a conflict at
every specified pair of distinct widths. This works on the full
iid sequence. The [matching bounds](../research/geometry/nested-location.md#sharp-order-for-a-small-gaussian-share)
give order $\sqrt q$ as the Gaussian share $q$ tends to zero.
The lower bound already holds for each fixed pair of widths.

**Deferred calibration question.** When can the optimal nested width-indexed
reports be calibrated to nominal levels without knowing the
local scale? Distinguish marginal coverage at each fixed level
from guarantees for a level chosen after seeing the data. Retain
the leading constant in the linear split as a quantitative side
question. Keep track of the proof and literature reviews separately.

### Deferred question on fixed and moving scores

Return to the [moving Gaussian example](../research/geometry/scores.md#a-gaussian-shift-whose-information-moves)
and the [partition criterion](../research/geometry/scores.md#a-test-without-coordinates).
When can a statistic follow changing score directions without knowing
the base law? Compare pointwise efficiency, uniform efficiency over
moving truths and information loss under fixed summaries. Check how
the split depends on the chosen realization and subsequence. The
[two-endpoint comparison](../research/geometry/scores.md#all-three-signals-in-one-irregular-model)
shows why this distinction matters in a mixed experiment. Keep the
study of fixed influence functions separate from the question of
convolution along genuinely available Gaussian translations.

### Uniform inference results to retain

**How small can an honest report be when its local scale cannot
be learned?**

For expected diameter charged on every outcome the
[general theorem](../research/geometry/expected-diameter.md#the-theorem)
now reduces the sharp local worst-case value to limiting experiments.
One procedure attains all these bounds under the stated hypotheses.
For real targets the raw positive, uniformly doubling modulus works
directly. [Squaring the Gaussian interval](../research/geometry/expected-diameter.md#squaring-the-usual-interval)
solves the 95 percent problem in the units $w_P(1/\sqrt n)$.
A different radius can change the optimizer while preserving the rate.

The [tail result](../research/geometry/expected-diameter.md#how-often-must-a-report-exceed-a-given-size)
separates coverage from the chance of exceeding a given diameter.
It gives exact transfer under strict growth of the normalization
and bounds at possible jumps otherwise. At the 95 percent optimal
expected-size constant the squared mean has a positive lower bound
on exceedance at zero while away from zero the optimum is zero.

**Deferred decision problems.**
Can we use the [finite optimization problems](../research/geometry/expected-diameter.md#a-formula-for-finite-lower-bounds)
to get matching bounds when the worst case is near a singular law?
The exact tail optimum at zero and the expected diameter optimum
in units of a one-standard-error shift are open for the squared
mean. Investigate how changing the radius or requiring a single
rule to control both criteria affects optimality. Keep family
work deferred.

**What distances can miss.** Observing $[h-B,h+A]$ with independent
unit exponentials gives affinity $e^{-|h-k|}$ between locations $h,k$.
Indeed the density on intervals containing the parameter is the exponential
of minus their length. Integrating over intervals containing both locations
gives that affinity. A unit Gaussian white noise experiment with drift
$m_h=\sqrt8(\mathbf1_{[0,h]}-\mathbf1_{[h,0]})$ on the real line
(reversed intervals empty) gives exactly the same affinity since
$\|m_h-m_k\|_2^2=8|h-k|$. Distinct locations in the interval experiment
put positive mass on events impossible under the other location. Gaussian
shifts here are mutually absolutely continuous. Even approximate
simulation in that direction is impossible with vanishing error.
If the conditional probabilities of such an event under successive
kernels tend to zero in mean under one Gaussian law, boundedness
and absolute continuity force the same under the other.

**Current evidence.** The [source review](../research/evaluations/2026-12-14-tangent-sources.md)
now checks the two 1985 books at theorem level. Sections 4–6 of
Janssen, Milbrodt and Strasser give the direct link between independent
arrays and joint Gaussian and Poisson limits. The
[Hellinger energy calculation](../research/evaluations/2026-12-14-hellinger-energy.md)
translates their convergence criterion into finite measures on compact
simplices. It includes the atom at equality, activity, support changes,
directed contiguity and two cautions about the printed quantifiers.

**Related identification question.** Which structural assumptions allow joint experiments
to be recovered from smaller restrictions? Start with ordered increments.
Check when the Poisson marks have one change along the order and what
additional distances determine the Gaussian covariance. Require a
counterexample when an identification hypothesis is dropped. Keep
model-specific confidence procedures on hold.

**Computational question.** The [finite net construction](../research/geometry/decisions.md#the-price-of-a-hard-diameter-cap)
reduces coverage at a fixed cap to finitely many hypotheses and
actions on each patch. Investigate certified bounds on the resulting
decision problems before attempting practical calibration. Identify
when actions can be compressed and how the pilot constants affect
small samples.

## Open threads

Keep this table as the index of open geometry questions. Update the
row when a thread moves into scheduled work or gains a proof. Links
to dated notes retain the details without scheduling a package change.

| Thread | Where to resume |
|---|---|
| Noncompact models and truths escaping to infinity | [Issue 81](https://github.com/JonasMoss/univariateML/issues/81). Separate uniform local doubling, existence of a measurable pilot, control of patch selection and limits outside every compact subset. Check full location and scale families. |
| What metric compactness means | [Completion and compactness](../research/geometry/tangents.md). Hellinger compactness is compactness of the square roots in $L^2$ or of the laws in total variation. Uniform local doubling requires a common covering number and radius threshold. The sharp local dimensions can differ. |
| Recovering joint experiments from smaller restrictions | [Identification question](#next-investigation) and [energy criteria](../research/evaluations/2026-12-14-hellinger-energy.md). Try ordered increments and test counterexamples with indistinguishable binary restrictions. |
| Unique limits, exceptional centers and rates | [Stability](../research/geometry/stability.md) and [accessible experiments](../research/geometry/accessible.md). Seek checkable conditions for recentering to exhaust the limits and compare the fixed and moving center literature. |
| DQM and efficiency | [Deferred question on fixed and moving scores](#deferred-question-on-fixed-and-moving-scores). Compare partition recovery with the information loss literature. |
| Efficiency and nested confidence sets | [Precision theorem](../research/geometry/precision.md), [nesting theorem](../research/geometry/nested.md), [location experiments](../research/geometry/nested-location.md). Find sharp constants, investigate calibration when the scale is unknown and review [classical comparisons](../research/geometry/sources.md#nested-confidence-sets). |
| Rates for functionals | [Modulus criteria](../research/geometry/modulus.md). The [95 percent converse](../research/geometry/overlap.md) now has a written proof. Check the sharp confidence threshold, compare with classical moduli and determine the power-beta minimax curve below shape two. |
| Gleser–Hwang and prescribed resolution (deferred) | At a fixed coverage level, when does escape of target distances in units of a proposed resolution, among statistically overlapping alternatives, characterize failure of uniformly tight honest diameters? Compare the [two-point bound](../research/geometry/modulus.md#an-exact-criterion-for-honest-diameter-rates) with the [many-alternative example](../research/geometry/modulus.md#where-the-criteria-can-fail). Check contiguity, the assumptions needed for a converse, and links to Gleser–Hwang, Dufour and honest adaptation. |
| Adaptive diameter and computation | [Decision theorem](../research/geometry/decisions.md). Study [diameter tails under unknown scales](#next-investigation), plateaus at the target level, practical pilot constants and certified finite decision bounds. |
| Likelihood and optimal decisions | [Theorem targets](#general-theorem-targets). Transfer selected maximizers, handle ties and tails, and compare risk with the intrinsic benchmark. |
| Specific model tests | [Applications and remaining questions](#applications-and-remaining-questions). Two beta endpoints through shape one, nuisance compensation, NIG, Tukey aliases, Huber and choice of likelihood contact. |
| Proof review and formalization | [Sources](../research/geometry/sources.md) and [formalization priorities](#formalization-priorities). Check the literature, audit arguments independently and verify upstream dependencies before building. |

## General theorem targets

1. **Tangent experiments.** Under uniform convergence of finite
   Hellinger energies on a compact set, the [fourth-root check](../research/evaluations/2026-12-14-tangent.md#recognizing-a-gaussian-limit)
   detects exactly the Gaussian case for infinitesimal independent
   arrays. For general limits keep the joint changes on finite
   hypothesis sets. Find quantitative versions of the approximation
   when a localization argument needs more than compact convergence.
2. **Resolution and uniform inference.** Compare the
   [honest diameter theorem](../research/geometry/modulus.md#an-exact-criterion-for-honest-diameter-rates)
   with the literature on local entropy and moduli. Seek sharp
   constants where the present bounds give only the order.
3. **Likelihood and decisions.** Identify the additional assumptions for
   transfer of maximizers and risks. Separate localization, convergence
   of the likelihood process, selection among ties and control of loss
   tails. Use the [Tukey location result](../research/evaluations/2026-12-14-geometry-tukey.md)
   to test what the limit experiment alone says about an exact MLE.

## Applications and remaining questions

The [two-endpoint beta study](../research/geometry/README.md#two-moving-beta-endpoints)
settles the first comparison in writing. The metric, packing bounds
and confidence construction cover compact positive shape rectangles.
A separate theorem covers the constrained global fit, Gaussian and
Poisson experiments and uniform calibration inside a shape box above
one. The [numerical comparison](../research/evaluations/2026-12-14-twobeta-fit.md#numerical-check-of-joint-endpoint-coverage)
shows substantial small-sample undercoverage of a bootstrap rectangle.
The [finite-sample alternative](../research/evaluations/2026-12-14-twobeta-envelope.md)
pays for protection with a potentially large calibration grid.

**Beta through one.** The [four-rank construction](../research/geometry/beta-through-one.md)
gives a joint finite-sample bound on compact positive shape boxes,
and adaptive asymptotic widths below two. It handles independent
drift of both shapes. At shape pair $(0.5,0.5)$ and $n=100$ the
longer mean side relative to the known-shape reference was about
6.27 in the exploratory check. Improve that cost. A separate
question is uniform efficiency through two. Conditioning on both
shape sufficient statistics at candidate endpoints remains a
possible alternative. Quantify its retained endpoint information
and the cost of sampling the conditional law.

### Other examples to revisit

The [three comparisons](../research/geometry/README.md#three-comparisons)
give a conditional calibration, a sharp comparison of two models with
variance compensation, and the risk of selecting a Tukey contact.
Their assumptions suggest further questions.

| Direction | Concrete test | What would settle it |
|---|---|---|
| Nuisance compensation | Folded normal and Bhattacharjee with shared magnitude data | Extend the matched-path test to composite separated classes, allowing both scale and width to vary under each hypothesis. |
| Multiple approaches to the same law | NIG near normality and Tukey's uniform aliases | Compare pairs from different branches after optimizing nuisance. Determine which directions can actually be distinguished. |
| Information concentrating or escaping | Huber, then a shrinking smoothing layer | Derive a general condition giving a Gaussian signal after rescaling observations. Test where rare counts instead produce a Poisson limit. |
| Decision theory | Tukey location with scale free | The [length comparison](../research/geometry/endpoint-examples.md#what-estimating-the-scale-costs) is written. Compare the fully fitted selection rule uniformly along moving shapes. |

## Formalization priorities

Consult the [online Lean source audit](../research/evaluations/2026-12-14-geometry-lean.md),
the [entropy audit](../research/evaluations/2026-12-14-geometry-entropy-lean.md)
and the [pointed geometry audit](../research/geometry/sources.md#lean-source-audit)
before implementing general machinery. Recheck upstream declarations,
licenses, assumptions and the exact pins when work resumes.

1. Test narrow Statlib imports in an isolated build at the matching
   revision. Check the trusted dependencies of the particular theorems.
   Preserve the main project's pins. The source audit does not certify
   a build.
2. Prove the needed common-density identity including lost support and
   connect it to existing root-density integrals. Then target the
   radius-sensitive packing transfer with varying exponents. Use
   Mathlib's covering and packing definitions where possible.
3. Choose a general theorem after the literature review. Prioritize
   reuse across models and check whether the existing row CLT applies.
   Keep simple examples as tests of normalization,
   measurability and domain conventions. A general Donsker library
   becomes a priority only if a substantive theorem requires it.

## Verification

For each result publish a proof, counterexample or explicitly open
statement with its assumptions. Test limiting constants against direct
density integrals, and investigate the most adverse sequences allowed
by the claimed uniformity. Compare to prior work before claiming novelty.
Record checks of the mathematical procedure separately from tests of
the actual fitter. Follow [Lean project rules](../lean/AGENTS.md) for
any eventual machine-checked result.
