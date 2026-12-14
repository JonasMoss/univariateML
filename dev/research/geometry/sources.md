# Sources and proof status for spaces of laws

[Programme](README.md) · 14 December 2026

## What is established here?

The notes give written arguments for [joint compactness](tangents.md),
[a common Gaussian and Poisson representation](structure.md),
[the convex hull criterion and realization theorem](gaussian.md),
[scores, quadratic mean expansions and efficiency](scores.md),
[stability across scales and moving centers](stability.md),
[the collection of limits near a law](accessible.md),
[simultaneous minimax decisions](decisions.md),
[decisions for functionals](functionals.md),
[normalizations from the local modulus](modulus.md) and
[optimal expected diameter](expected-diameter.md).
The scope is iid sampling of standard Borel observations, proper
pointed limits and comparison by kernels on bounded neighborhoods.
The general realization argument allows arbitrary compact countable
models and subsequences. The [cone construction](gaussian.md#a-full-sequence-for-cones)
has stronger conclusions under an additional hypothesis.

The [score note](scores.md) uses the earlier mixture representation,
orthogonal projections, the triangular array CLT and the classical
likelihood tilt and Gaussian convolution arguments. The
[replay](check_scores.py) checks the moving Gaussian example and
the support calculation. For comparison see van der Vaart,
*Asymptotic Statistics*, chapters 7 and 8, Pollard,
*Hellinger differentiability*, and Le Cam and Yang,
*On the preservation of local asymptotic normality under information
loss*. These are reading leads. The distinction to check is between
one given differentiable chart, approximating an entire local model
by partitions, and retrieving a sequence of scores from its metric
tangent. No priority search or independent review has been done for
these statements. See the [existing Lean audit](../evaluations/2026-12-14-geometry-entropy-lean.md#external-candidates-to-revisit)
for score and convolution imports before any formalization.

The stability proofs use the Baire category theorem for complete
metric spaces, the density of irrational rotations, Arzelà–Ascoli
on bounded intervals and the comparison results linked in the note.
The interval and Gaussian example develops the
[earlier equal-affinity comparison](../../roadmap/2026-12-14-intrinsic-geometry.md#next-investigation).
The note on [all approaching truths](accessible.md) uses the same
comparison and block arguments, plus elementary compactness and a
direct binary testing calculation. No separate priority search was
made for these arguments.

The [decision theorem](decisions.md) additionally assumes a compact
uniformly locally doubling model. Its compactness argument for
randomized rules uses the compact hyperspace theorem, Prokhorov's
theorem, disintegration and the Portmanteau inequality. It uses the
[testing bound](../evaluations/2026-12-14-geometry-testing.md#a-uniform-finite-sample-bound)
for a finite-range pilot. The [earlier transfer argument](../evaluations/2026-12-14-tangent.md#scope-of-the-inference-claim)
gives the conditioning step. The proof supplies the extra comparison
between sample sizes and the argument for growing patches. The
[random interval example](decisions.md#a-solvable-nonregular-model)
uses the posterior calculation in the [Tukey study](../evaluations/2026-12-14-geometry-tukey.md#4-optimal-risk-and-fixed-length-inference).
The [decision replay](check_decisions.py) verifies finite grid examples
and evaluates bounds. Comparisons with prior work on local asymptotic
minimax theory, globalization of experiments and amplification of
samples remain to be made. No priority claim is intended.

The [functional extension](functionals.md) uses the law theorem's
localization argument, with separate conditions on the target and
the variation of its scale. The endpoint application uses the
[metric proof](../evaluations/2026-12-14-geometry-edge.md#power-beta),
[uniform diameter bounds](../evaluations/2026-12-14-geometry-power-calibration.md#uniform-diameter-proof)
and [Gaussian transition theorem](../evaluations/2026-12-14-geometry-transition.md#local-experiment-and-metric).
The projection comparison uses the planar isodiametric inequality.
The [functional replay](check_functionals.py) tests formulas and
normalizations. A comparison with the literature on adaptive
confidence sets and local moduli remains open.

The [modulus criteria](modulus.md) use the same testing bound,
product affinity and functional compactness argument. The
[modulus replay](check_modulus.py) checks the examples. For a
literature comparison start with Donoho and Liu, *Geometrizing
Rates of Convergence, II*, and Cai and Low, *An Adaptation Theory
for Nonparametric Confidence Intervals*. These are reading leads.
No theorem-level comparison was made in this pass. Check in
particular which moduli are centered at an individual law, which
compare two classes, and which quantifiers on honesty and diameter
are used.

The [expected diameter proof](expected-diameter.md) uses the testing
estimate's moment bounds and a mixture of overlapping local rules
on the full data. The finite experiments use the joint compactness
theorem. Their dual formula uses convex duality with strict
feasibility. The squared normal mean calculation uses a diffuse
prior and Gaussian sufficiency. The [replay](check_expected_diameter.py)
integrates the interval length directly and checks primal and dual
values on two binary experiments. The tail comparison uses sample
amplification and the Gaussian likelihood ratio test. The replay
checks the overlap and the resulting exceedance bound. The
[equal-geometry comparison](expected-diameter.md#can-the-singularity-itself-raise-the-optimum)
uses Gaussian moments and integrated coverage at one shared
observation. The replay compares the affinities and integrates
both the forced inclusion probabilities and the attaining randomized
report at zero. No priority search was made.
Compare with work on minimum expected length under uniform coverage,
variable length intervals and minimax confidence procedures before
claiming novelty. Pay attention to the truth-dependent denominator.

The proofs have not undergone independent review or Lean verification.
The [numerical replay](check_tangents.py) checks constants for examples
only. The classical theory of infinitely divisible experiments already treats Gaussian
and Poisson components. The purpose of the common representation
here is to expose the **linear contraction and positivity constraint**
in the intrinsic Hilbert space of the limiting distances.

## Statistical experiments and changing index sets

* The [statistical source review](../evaluations/2026-12-14-tangent-sources.md)
  gives the checks against Janssen, Milbrodt and Strasser, especially
  Sections 4–6, and Strasser, including Corollary 53.8 and Sections
  60–61. The [array argument](../evaluations/2026-12-14-tangent.md)
  includes identification on all faces of the weight simplex and
  the [energy note](../evaluations/2026-12-14-hellinger-energy.md)
  relates the coordinates to the classical convergence criteria.
* For a related way to compare different index sets, Mémoli, Vose
  and Williamson, *Geometry and Stability of Supervised Learning
  Problems*, use a correspondence of predictors and a coupling of
  data distributions. Their [risk distortion definition](https://github.com/AlexenderSokolov/cross-theory-formal-database/blob/3b9207c03d9dc146f393f68bcb683bbc4583979a/editable-corpus/sources/155482/source0.tex#L894-L904)
  controls integrated absolute differences of losses. Here a relation
  of laws controls metric distortion and supplies the labels for
  two Markov kernels controlling total variation. This comparison
  was checked in the linked TeX source. A search of publicly
  indexed source code is incomplete as a literature search.

## Metric geometry

The finite net, diagonal and packing arguments are given directly.
For background consult Burago, Burago and Ivanov, *A Course in Metric
Geometry*, chapter 7. Leads for a closer comparison are

* Chen and Rossi, [Locally rich compact sets](https://arxiv.org/abs/1406.7643),
  for the range of possible magnifications,
* Le Donne, [Metric spaces with unique tangents](https://arxiv.org/abs/1012.2210),
  for uniqueness questions,
* Ishiki, [On the Assouad dimension and convergence of metric spaces](https://arxiv.org/abs/1911.07455),
  for changes of scale and covering bounds.

These are reading leads. Only bibliographic metadata was checked
for the three preprints. Direct arXiv PDF access returned HTTP 403.
No theorem in the argument depends on a particular formulation in
those papers. The comparison still to make is between fixed and
moving centers, exact balls and balls with slack, and the hypotheses
needed for results at one specified center.

## Lean source audit

The following declarations were inspected online at pinned revisions.

* Mathlib has [an estimate from approximate subsets](https://github.com/leanprover-community/mathlib4/blob/fc4f59e577feb1a4956671bc04ac18aaaf8cd842/Mathlib/Topology/MetricSpace/GromovHausdorff.lean#L534-L540),
  [total boundedness from diameter and covering bounds](https://github.com/leanprover-community/mathlib4/blob/fc4f59e577feb1a4956671bc04ac18aaaf8cd842/Mathlib/Topology/MetricSpace/GromovHausdorff.lean#L730-L738)
  and [completeness of the Gromov–Hausdorff space](https://github.com/leanprover-community/mathlib4/blob/fc4f59e577feb1a4956671bc04ac18aaaf8cd842/Mathlib/Topology/MetricSpace/GromovHausdorff.lean#L936-L940).
  These concern compact unpointed spaces. Our rows can be noncompact
  and we use increasing balls with a distinguished center.
* A [pointed approximation](https://github.com/google-deepmind/formal-papers-2022/blob/a21e82040a1aeee5094971a08c6eac4fb58fe3d4/arxiv/2204.06649/Papers/arxiv_2204_06649/Defs.lean#L185-L199)
  and [its convergence definition](https://github.com/google-deepmind/formal-papers-2022/blob/a21e82040a1aeee5094971a08c6eac4fb58fe3d4/arxiv/2204.06649/Papers/arxiv_2204_06649/Defs.lean#L242-L249)
  are in Google DeepMind's formalization of Osorio Acevedo and
  Sánchez Sanabria. The map preserves the origin and controls
  distortion on the open $1/\epsilon$ ball with density on a
  smaller ball. To compare with our relations, select a match
  on a large ball and allow extra error for the choice of match.
  Conversely fill in missing partners using density on a smaller
  ball. The source imports PaperLib and carries a
  [paper attribution and license notice](https://github.com/google-deepmind/formal-papers-2022/blob/a21e82040a1aeee5094971a08c6eac4fb58fe3d4/arxiv/2204.06649/Papers/arxiv_2204_06649/Defs.lean#L1-L14).
* PaperLib has [all-scale doubling](https://github.com/google-deepmind/formal-papers/blob/6fbdced1be1cb1154052f19f5ca64052e32dc819/PaperLib/Topology/MetricSpace/Doubling.lean#L74-L85),
  [iteration](https://github.com/google-deepmind/formal-papers/blob/6fbdced1be1cb1154052f19f5ca64052e32dc819/PaperLib/Topology/MetricSpace/Doubling.lean#L165-L199),
  [packing](https://github.com/google-deepmind/formal-papers/blob/6fbdced1be1cb1154052f19f5ca64052e32dc819/PaperLib/Topology/MetricSpace/Doubling.lean#L252-L260) and
  [properness](https://github.com/google-deepmind/formal-papers/blob/6fbdced1be1cb1154052f19f5ca64052e32dc819/PaperLib/Topology/MetricSpace/Doubling.lean#L425-L430).
  The compactness theorem needs uniform control only below a
  fixed radius, so check the range of radii before applying a lemma.

The inspected [paper project](https://github.com/google-deepmind/formal-papers-2022/blob/a21e82040a1aeee5094971a08c6eac4fb58fe3d4/arxiv/2204.06649/lake-manifest.json)
and [PaperLib project](https://github.com/google-deepmind/formal-papers/blob/6fbdced1be1cb1154052f19f5ca64052e32dc819/lake-manifest.json)
use the same Lean 4.36.0 and Mathlib `fc4f59e577fe` pins checked
for this project. Both repositories have Apache 2.0 licenses at
the root. Recheck file-specific notices, dependencies and axioms
before reuse. No code was copied, imported or compiled.

A useful first formal target is the lineality argument for a
positive affine family of square roots with $L^2$ increments.
It isolates a geometric implication without requiring a library of
pointed spaces or a construction of Poisson random measures first.
For the statistical infrastructure see the earlier
[Lean audit](../evaluations/2026-12-14-geometry-lean.md) and
[covering number audit](../evaluations/2026-12-14-geometry-entropy-lean.md).
