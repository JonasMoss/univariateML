# Intrinsic geometry of statistical models and uniform inference

**Status.** Paused on 14 December 2026. The [research overview](../research/geometry/README.md)
summarizes the results and how to reproduce the checks. Use this note
for unfinished questions. No fitter work, release or Lean build is scheduled.

## Two goals

Study the geometry of probability laws for its own sake. Separately,
use it to obtain uniform coverage with meaningful size as truths move
through singularities. A model is worth adding when it tests a general
principle, exposes a limitation or gives a useful procedure.

The [pointwise inventory](../research/asymptotics-coverage/README.md)
tracks fixed-truth estimator laws, including local roots. The
[inference plan](2026-10-30-inference-and-dqm.md) and
[ideas beyond pointwise limits](2026-12-01-inference-beyond-asymptotics.md)
cover the broader package questions.

## Where this phase ends

* The [guide](../research/geometry/guide.md) connects metric and
  statistical tangents, moving truths, decisions and model studies.
  The [array theorem](../research/evaluations/2026-12-14-tangent.md)
  and [energy criterion](../research/evaluations/2026-12-14-hellinger-energy.md)
  explain how to identify joint Gaussian and Poisson observations.
* The [common proof](../research/geometry/transfer.md) separates
  localization from identification. The [95 percent criterion](../research/geometry/transfer.md#what-this-means-for-a-95-percent-confidence-set)
  includes the converse via the [iid overlap bound](../research/geometry/overlap.md).
  A sharp threshold over **all** confidence levels remains open.
  The [audit](../research/geometry/transfer-audit.md) gives two
  counterexamples and the scope of the internal checks.
* [Tukey location and joint beta endpoints](../research/geometry/endpoint-examples.md)
  have finite-sample arguments, asymptotic comparisons and runnable
  research code. These applications still need independent proof review.
  See [sources and proof status](../research/geometry/sources.md) before
  citing any result as externally verified or new.

## Trigger to revisit

When concrete inference work resumes, start with **the cost of unknown
beta shapes at moderate sample sizes**. How much excess width is required
for joint coverage, and how much comes from the current construction?

1. Reproduce the [four-rank comparison](../research/geometry/beta-through-one.md#numerical-check)
   with the [seeded script](../research/geometry/check_endpoint_examples.py).
   At $(a,b)=(0.5,0.5)$ the larger ratio of mean side lengths to the
   known-shape reference was 6.27 at $n=100$, 2.63 at $1{,}000$ and
   2.01 at $10{,}000$. The reference is a specific calibration.
   Those ratios alone give no lower bound on the cost of adaptation.
2. Fix the comparison before tuning. Keep joint coverage at least
   95 percent over $[0.5,1.5]^2$ and arbitrary endpoints. Compare both
   expected side lengths in units of the true support width. Check
   asymmetric shapes, drift through one and fresh simulations separate
   from the exploratory grid. Report the computational cost.
3. Seek either a shorter rectangle with a finite-sample proof or a
   lower bound applying to all procedures under a stated width criterion.
   Possible approaches include tighter bounds on the nuisance shapes
   and conditioning on their two sufficient statistics at candidate
   endpoints. For conditioning, quantify the endpoint information left
   and the cost of sampling the conditional law. Compare with the
   [one-endpoint pivot](../research/evaluations/2026-12-14-geometry-power-calibration.md).
   [Likelihood methods through two](../research/geometry/guide.md#two-moving-beta-endpoints)
   use a different shape restriction. Uniform efficiency through two
   is a separate question.

## Open threads

These are deferred questions. Update the corresponding row when a proof
or scheduled issue supersedes it.

| Thread | Where to resume |
|---|---|
| Noncompact models and escaping truths | [Issue 81](https://github.com/JonasMoss/univariateML/issues/81). Separate uniform covering, existence of a measurable pilot, patch selection and limits outside every compact subset. Try full location and scale families. Which hypotheses are necessary for a particular target or loss? |
| Recovering joint experiments | [Three-hypothesis obstruction](../research/evaluations/2026-12-14-tangent.md#why-even-all-binary-experiments-can-miss-the-answer). Try ordered increments with one change per Poisson mark. Determine which additional distances identify the Gaussian covariance. Seek quantitative array bounds and counterexamples when hypotheses fail. |
| Exceptional centers and rates | [Stability](../research/geometry/stability.md) and [accessible experiments](../research/geometry/accessible.md). When does recentering a fixed experiment exhaust all moving limits? |
| Fixed and moving scores | [Partition criterion](../research/geometry/scores.md#a-test-without-coordinates) and [mixed example](../research/geometry/scores.md#all-three-signals-in-one-irregular-model). Can a statistic track changing score directions without knowing the base law? Separate uniform efficiency, fixed summaries and dependence on the realization or subsequence. |
| Functional rates | [Modulus criteria](../research/geometry/modulus.md). Find the sharp confidence threshold and the power-beta minimax curve below two. Can limits for expected size allow zero relative weights by normalizing at the largest scale in a ball? |
| Gleser–Hwang and prescribed resolution | Does divergence of target distances in proposed units among statistically overlapping alternatives characterize failure of uniformly tight honest diameters? Compare the [two-point bound](../research/geometry/modulus.md#an-exact-criterion-for-honest-diameter-rates) and [many-alternative example](../research/geometry/modulus.md#where-the-criteria-can-fail). Check contiguity, assumptions for a converse and links to Dufour and honest adaptation. |
| Sharp size and computation | Use [finite lower bounds](../research/geometry/expected-diameter.md#a-formula-for-finite-lower-bounds) for the [count experiment](../research/geometry/expected-diameter.md#can-the-singularity-itself-raise-the-optimum) and [squared mean](../research/geometry/expected-diameter.md#squaring-the-usual-interval). Resolve the latter's tail optimum at zero, expected optimum at one standard error and joint control of both costs. Seek certified finite bounds, fewer actions and practical pilot constants. |
| Precision, nesting and calibration | [Precision](../research/geometry/precision.md), [nesting](../research/geometry/nested.md) and [translation examples](../research/geometry/nested-location.md). Determine the leading constant for small Gaussian share. Calibrate widths to levels under unknown scales and plateaus. Separate marginal guarantees from post-selection of a level. |
| Likelihood and optimal decisions | Transfer actual maximizers and risks. Check localization, process convergence, ties and loss tails separately. The [Tukey comparison](../research/geometry/endpoint-examples.md#what-estimating-the-scale-costs) leaves the fully fitted selection rule along moving shapes open. |
| Other model tests | [Comparisons](../research/geometry/guide.md#three-comparisons) and [model studies](../research/geometry/guide.md#model-studies). Extend folded normal versus Bhattacharjee to composite alternatives with free scales and widths. Compare NIG branches near normality and Tukey aliases after nuisance optimization. Use Huber to distinguish rescaled Gaussian signals from rare counts. |

## Literature review

Detailed comparison with the classics is lower priority than the
concrete work. For a paper, check the simultaneous risk theorem against
local asymptotic minimax theory and globalization, the 95 percent result
against testing and modulus bounds, and the [translation results](../research/geometry/symmetry.md)
against [generalized convolution](../research/geometry/sources.md#generalized-convolution-and-the-role-of-invariance)
including Strasser and Janssen–Ostrovski. The [array source review](../research/evaluations/2026-12-14-tangent-sources.md)
already records the relevant checks of the two 1985 books.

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
