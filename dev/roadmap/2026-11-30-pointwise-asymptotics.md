# Pointwise asymptotics as a repository goal

**Status:** long-term goal (Jonas, 2026-11-30). Not scheduled; method undecided.

## Idea

For every family, say what the MLE does as $n\to\infty$ when the truth sits at
each point of the closed model: interior, each face, each limit model. Two
ingredients, both needed:

1. **Model geometry.** The closure of the family (faces, limit models, blow-up
   points), the tangent cone at each boundary point, Hellinger and KL behaviour
   along each approach, rates. The NIG shape triangle
   ([GH-family entry](2026-11-30-gh-family.md)) is the worked sketch: regular
   interior, a cusp at the normal apex, regular one-sided side edges, a
   collapsed Cauchy edge with rate $n$, blow-up corners.
2. **How ML actually behaves.** Escape probabilities at each face, which limit
   model the fit reports, finite-$n$ constrained optima (for NIG, normal data
   are predicted to escape to the shifted inverse Gaussian edge, not to the
   normal), and agreement between the asymptotic picture and the outcome type.

This extends the interior classification in the
[inference plan](2026-10-30-inference-and-dqm.md#pointwise-interior-classification-2026-11-04)
to the boundary. Related reading: `local/literature/` (Self and Liang 1987,
Dacunha-Castelle and Gassiat 1997, Drton 2009, Battey slides 2026).

## Trigger to revisit

When the NIG fitter (TASK-601.3) lands: NIG is the pilot, because one closure
holds five boundary types.

## Verification

Per boundary type: a simulation of escape frequencies and LR distributions
against the predicted limit, then a written derivation, then Lean where cheap.
