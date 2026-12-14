# Intrinsic geometry of statistical models and uniform inference

**Status.** Long-term goal agreed with Jonas on 14 December 2026. The
[first written results and evidence conventions](../research/geometry/README.md)
are available. This note records the follow-up research directions.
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

## Two moving endpoints and the next test

The [two-endpoint beta study](../research/geometry/README.md#two-moving-beta-endpoints)
settles the first comparison in writing. The metric, packing bounds
and confidence construction cover compact positive shape rectangles.
A separate theorem covers the constrained global fit, Gaussian and
Poisson experiments and uniform calibration inside a shape box above
one. The [numerical comparison](../research/evaluations/2026-12-14-twobeta-fit.md#numerical-check-of-joint-endpoint-coverage)
shows substantial small-sample undercoverage of a bootstrap rectangle.
The [finite-sample alternative](../research/evaluations/2026-12-14-twobeta-envelope.md)
pays for protection with a potentially large calibration grid.

**Next test.** Obtain a practical joint endpoint region with finite-sample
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

## Further tests of the principles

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
3. Choose between the endpoint comparison and the triangular-array
   transition theorem by expected reuse and proof risk. Reuse the
   existing row CLT. Keep simple examples as tests of normalization,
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
