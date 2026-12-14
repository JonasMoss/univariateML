# Intrinsic geometry of statistical models and uniform inference

**Status.** Long-term goal agreed with Jonas on 14 December 2026. The
[first written results and evidence conventions](../research/geometry/README.md)
are available. Pause new family studies and confidence procedures.
Use the existing examples to test general statements.
It does not schedule a package release, a Lean build or an API change.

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

## Next investigation

**When does the local Hellinger geometry determine the limit experiment,
and what extra information is needed when it does not?**

Start with a useful obstruction. Observing $[h-B,h+A]$ with independent
unit exponentials gives affinity $e^{-|h-k|}$ between locations $h,k$.
Indeed the density on intervals containing the parameter is the exponential
of minus their length. Integrating over intervals containing both locations
gives that affinity. A unit Gaussian white noise experiment with drift
$m_h=\sqrt8(\mathbf1_{[0,h]}-\mathbf1_{[h,0]})$ on the real line
(reversed intervals empty) gives exactly the same affinity since
$\|m_h-m_k\|_2^2=8|h-k|$. Distinct locations in the interval experiment
put positive mass on events impossible under the other location. Gaussian
shifts here are mutually absolutely continuous. A kernel preserves absolute
continuity, so the two experiments cannot be equivalent.

**First deliverable.** Extend the [literature review](../research/evaluations/2026-12-14-geometry-literature.md)
to classical convergence criteria for triangular arrays of experiments
and the representation of infinitely divisible experiments. Record the
precise hypotheses and conclusions of the closest theorems. Check what
allows passage from finite parameter sets to Le Cam distance on compacts,
including moving base laws and support changes. Identify the remaining
gap, if any, before starting a proof or a Lean implementation.

## General theorem targets

These are questions. The scope of each implication needs proof.

1. **Tangent experiments.** For iid rows with
   $nH^2(P_{n,h},P_{n,k})\to D(h,k)$, seek a checkable condition under
   which the limit is a Gaussian shift with squared drift distances
   $8D(h,k)$. Investigate a Lindeberg condition on relative square-root
   density increments. When it fails, track the joint distribution of
   large increments on finite parameter sets and mass lost or gained
   at the support boundary. Determine which data specify the remaining
   Poisson or singular components. Test the criterion on the two
   experiments above, Huber and the mixed beta limit.
2. **Resolution and uniform inference.** For an estimand $\tau$ on laws
   define $\omega_P(r)=\sup_{H(P,Q)\le r}d(\tau(P),\tau(Q))$.
   Compare the [existing testing bound](../research/evaluations/2026-12-14-geometry-testing.md#a-uniform-finite-sample-bound)
   with the general literature on local entropy and moduli. Seek matching
   lower and upper bounds on honest confidence diameters at radii
   $c/\sqrt n$ and $C/\sqrt n$ along all truth sequences. State what
   localization is needed and when changing the constant in the radius
   preserves the order of the modulus.
3. **Likelihood and decisions.** Identify the additional assumptions for
   transfer of maximizers and risks. Separate localization, convergence
   of the likelihood process, selection among ties and control of loss
   tails. Use the [Tukey location result](../research/evaluations/2026-12-14-geometry-tukey.md)
   to test what the limit experiment alone says about an exact MLE.

## Deferred applications

The [two-endpoint beta study](../research/geometry/README.md#two-moving-beta-endpoints)
settles the first comparison in writing. The metric, packing bounds
and confidence construction cover compact positive shape rectangles.
A separate theorem covers the constrained global fit, Gaussian and
Poisson experiments and uniform calibration inside a shape box above
one. The [numerical comparison](../research/evaluations/2026-12-14-twobeta-fit.md#numerical-check-of-joint-endpoint-coverage)
shows substantial small-sample undercoverage of a bootstrap rectangle.
The [finite-sample alternative](../research/evaluations/2026-12-14-twobeta-envelope.md)
pays for protection with a potentially large calibration grid.

**Deferred beta question.** Obtain a practical joint endpoint region with finite-sample
protection and adaptive size **through shape one**, including both shapes
moving. Use the [one-ended pivot](../research/evaluations/2026-12-14-geometry-power-calibration.md)
and the metric construction as benchmarks. Avoid relying on the
unrestricted MLE. For a candidate interval write $Y_i$ in its unit
coordinates. Conditioning on $\sum\log Y_i$ and $\sum\log(1-Y_i)$
removes both shape parameters by sufficiency. The open questions are
how much endpoint information survives, how to sample on this
conditional space, and whether the accepted sets have controlled
diameter on every sequence. First test a rectangle around $(1,1)$,
then allow one shape to drift through two. Compare with a grid test
using a statistic defined even for subunit shapes. Record simulation
cost, worst excess coverage and normalized diameters.

### Other examples to revisit if a general theorem requires them

The [three comparisons](../research/geometry/README.md#three-comparisons)
give a conditional calibration, a sharp comparison of two models with
variance compensation, and the risk of selecting a Tukey contact.
Their assumptions suggest further questions.

| Direction | Concrete test | What would settle it |
|---|---|---|
| Nuisance compensation | Folded normal and Bhattacharjee with shared magnitude data | Extend the matched-path test to composite separated classes, allowing both scale and width to vary under each hypothesis. |
| Multiple approaches to the same law | NIG near normality and Tukey's uniform aliases | Compare pairs from different branches after optimizing nuisance. Determine which directions can actually be distinguished. |
| Information concentrating or escaping | Huber, then a shrinking smoothing layer | Derive a general condition giving a Gaussian signal after rescaling observations. Test where rare counts instead produce a Poisson limit. |
| Decision theory | Tukey location with scale free | Determine how estimating support length changes the minimax rule and the loss of choosing a likelihood maximizer. |

## Formalization priorities

Consult the [online Lean source audit](../research/evaluations/2026-12-14-geometry-lean.md)
and the [entropy audit](../research/evaluations/2026-12-14-geometry-entropy-lean.md)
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
