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

## Trigger to revisit

Start the next investigation with **two moving endpoints and drifting
shapes in the nonstandard beta family**. The single-edge proof and
the [existing two-edge likelihood analysis](../research/evaluations/2026-12-13-beta-edges.md)
now give both ingredients for a comparison. Work in units of the true
interval width. First allow both exponents to range over a compact
positive box, including one and two, for the metric alone.

* Prove or disprove a uniform comparison with the sum of the two
  endpoint moduli and the regular shape term. Account for normalization
  on the changing interval. Check for cancellation on the interior and
  near each end, then derive packing bounds on the identifiable quotient.
* For the likelihood study use a fixed compact fitted shape box strictly
  above one, with truths separated from its outer constraints. Let one
  exponent approach two while the other stays fractional, then allow
  both to approach two at unrelated speeds. Decide when the limiting
  edge experiments separate from each other and from the bulk scores.
  Keep the unrestricted likelihood failure for subunit shapes visible.
* For inference, first obtain a conservative joint confidence set using
  the metric result. Compare its diameter with a two-point lower bound.
  Seek an asymptotically exact procedure on an explicit domain. State
  whether local root selection or global maximization is required.

## Further tests of the principles

| Direction | Concrete test | What would settle it |
|---|---|---|
| Sharp calibration over a full fractional-to-regular range | Power beta with free shape fitted above one | Prove uniform coverage on a fixed compact truth interval straddling two, or exhibit a sequence invalidating the proposed calibration. The current Gaussian band shrinks on the fractional side. |
| Nuisance compensation | Folded normal and Bhattacharjee, then skew-t | Find coordinates with two-point bounds, or give two paths defeating a candidate chart. Determine whether normalized chords converge strongly. |
| Multiple approaches to the same law | NIG near normality and Tukey's uniform aliases | Compare pairs from different branches after optimizing nuisance. Determine which directions can actually be distinguished. |
| Information concentrating or escaping | Huber, then a shrinking smoothing layer | Derive a general condition giving a Gaussian signal after rescaling observations. Test where rare counts instead produce a Poisson limit. |
| Decision theory | Tukey location with scale and shape held | Establish the limit experiment and local minimax risk. Check the midrange versus the contact MLE, with tail control before passing to uncapped risk. |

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
