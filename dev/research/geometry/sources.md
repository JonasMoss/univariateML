# Sources and proof status for spaces of laws

[Programme](README.md) · 14 December 2026

## Worked endpoint procedures

The [Tukey interval](endpoint-examples.md) uses uniform spacings,
the oscillation estimate of the [known-nuisance calculation](../evaluations/2026-12-14-geometry-tukey.md)
and diffuse priors. The [two-endpoint beta construction](beta-through-one.md)
uses conditional uniform order statistics, monotone likelihood
ratios and an independent-window Poisson comparison with drifting
shapes held fixed for the lower bound. Its finite guarantee uses
whole-cell quantile bounds. The [research code](endpoint_examples.py)
uses floating point and the [seeded replay](check_endpoint_examples.py)
checks the arithmetic, coverage implications and simulated costs.
Those tests do not certify outward rounding or global correctness
of numerical special functions. These applications postdate the
transfer audit. Independent mathematical review, literature
comparison and formal verification remain open.

## Consolidated uniform inference proof

The [synthesis](transfer.md) gives a common proof of localization
by combining the finite-net testing pilot with the overlapping
weights from the expected-diameter argument. It separates this
from risk transfer by kernels. The [proof audit](transfer-audit.md)
records independent agent reviews, their scope, corrections and
counterexamples. External review, comparison with published
results and formal verification remain open.

The [95 percent converse](overlap.md) uses the Hellinger tilt,
an elementary characteristic-function calculation, convexity and
two polynomial inequalities with a [rational certificate](check_overlap.py).
The numerical constants certify a sufficient margin. Compare
the result to sharp iid testing bounds at fixed product affinity
and to the modulus literature before claiming novelty.

## What is established here?

The notes give written arguments for [joint compactness](tangents.md),
[a common Gaussian and Poisson representation](structure.md),
[the convex hull criterion and realization theorem](gaussian.md),
[scores, quadratic mean expansions and efficiency](scores.md),
[stability across scales and moving centers](stability.md),
[the collection of limits near a law](accessible.md),
[simultaneous minimax decisions](decisions.md),
[decisions for functionals](functionals.md),
[normalizations from the local modulus](modulus.md),
[optimal expected diameter](expected-diameter.md),
[efficiency under translations](symmetry.md),
[one estimate at every precision](precision.md) and
[nested confidence sets](nested.md).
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

The [internal review](transfer-audit.md) covers the transfer arguments.
External proof review and Lean verification remain open.
The [numerical replay](check_tangents.py) checks constants for examples
only. The classical theory of infinitely divisible experiments already treats Gaussian
and Poisson components. The purpose of the common representation
here is to expose the **linear contraction and positivity constraint**
in the intrinsic Hilbert space of the limiting distances.

## Generalized convolution and the role of invariance

**Reading guide, 14 December 2026.** The question of convolution
beyond Gaussian shifts has an established literature. The main
reference here is Helmut Strasser (1985),
[*Mathematical Theory of Statistics*](https://doi.org/10.1515/9783110850826).
The references below use printed pages. I checked the theorem
statements in the private searchable text of the book, including
the surrounding definitions. The formulas below use additive real
coordinates to avoid ambiguities in the extracted typesetting.
No book text is stored here.

* **Full shifts.** Definition 38.12 and Theorem 38.15, pp. 190–191,
  give Boll's convolution theorem. For an ordinary dominated
  location family on the full real line, an estimator whose error
  law is constant under translation has error law $P*Q$, where $P$
  is the input noise law. Gaussianity is unnecessary. The group
  result assumes amenability. Strasser credits C. H. Boll (1955),
  *Comparison of Experiments in the Infinite Case*, Stanford thesis.
  Theorem 55.12, p. 283, relates this to comparison of shift
  experiments, including an approximate version credited to
  Torgersen (1972).
* **Gaussian linear targets.** Theorem 38.26, p. 199, treats
  estimation of a linear function on a Gaussian shift subspace.
  Remark 83.14, p. 444, explains the link to Hájek's asymptotic
  convolution theorem via equivariance of limiting rules.
* **Structure models.** Assumption 39.2, p. 201, requires a measurable
  equivariant coordinate $T$ for the group action. For a dominated
  structure model Theorem 39.19, p. 207, conditions on the maximal
  invariant $S$ to give a mixture of full shifts. Definitions
  39.22–23, Remark 39.24 and Theorem 39.25, pp. 210–211, give the
  convolution formula below for an amenable group. Corollary 39.26,
  p. 212, gives a convolution kernel with the same output laws.
  Corollary 39.27 and Lemma 39.28, pp. 212–213, relate optimal
  equivariant decisions to minimax decisions under the stated loss
  hypotheses. See also the Hunt–Stein discussion in §48.
* **Further reading.** Arnold Janssen and Vladimir Ostrovski,
  [*The Convolution Theorem of Hájek and Le Cam – Revisited*](https://arxiv.org/abs/1309.4984).
  The [archived abstract](https://github.com/HeinrichHartmann/arxiv_meta/blob/1d3cff6680c912137a7f243d363079dd33fb5cb4/2013/2013-09-20.json)
  explicitly covers non-Gaussian limits, sparse parameter spaces
  and endpoints of densities with jumps. Only the abstract was
  verified here. Check the precise assumptions before applying
  its results to an endpoint process.

### What the structure theorem gives

For a dominated real translation model write the observation in
coordinates $(T,S)$ where shifting by $h$ adds $h$ to $T$ and
leaves $S$ unchanged. Let $\mu$ be the law of $S$ and let $P_s$
be the conditional law of $T-h$ given $S=s$. If the distribution
of an estimate minus $h$ is the same $L$ for every $h\in\mathbb R$,
then Theorem 39.25 gives a probability kernel $Q_s$ such that
$$
 L=\int(P_s*Q_s)\,\mu(ds).
$$
One can reproduce the error law by adding noise to $T$ drawn
conditionally on $S$ independently of $T$. This is an equality
of output laws. It need not describe the joint distribution of
the original estimator and observation. To use this for an
asymptotic problem first represent the limiting rule by a kernel
in the experiment and verify the required equivariance. A general
metric tangent alone supplies neither the group nor the target action.

**Random interval.** In the [interval experiment](decisions.md#a-solvable-nonregular-model)
observe $[h-B,h+A]$ for independent unit exponentials. Take its
midpoint for $T$ and length for $S$. The experiment is dominated
by planar Lebesgue measure on ordered endpoints. The joint density
of $S$ and $T-h$ is $e^{-s}$ on $s>0$, $|T-h|<s/2$, by a unit
Jacobian. Thus $\mu(ds)=se^{-s}ds$ and $P_s$ is uniform on
$[-s/2,s/2]$. Every equivariant error law is a mixture of these
uniforms convolved with length-dependent noise. Under squared
loss the midpoint attains $E[S^2]/12=1/2$ by conditional centering.

There is **no single attainable error law** that is a convolution
factor of every equivariant error law here. The two endpoint
estimates have errors $-B$ and $A$. A common factor would need a
lower and an upper support bound, by considering each independent
sum with any fixed support point of its residual factor. But a
mixture as above cannot have bounded support since the uniform
width exceeds any proposed bound with positive probability.
This argument permits randomization and concerns attainable
factors. A point mass is always a formal convolution factor.

**Translated Poisson process.** For the [fractional endpoint](../evaluations/2026-12-14-twobeta-poisson.md#coordinates-and-limit-experiment)
write the intensity as $C(y-h)_+^{a-1}dy$ with $1<a<2$, reversing
the outward sign. On the full line the minimum is almost surely
finite and equivariant. Recenter the configuration at that minimum
to obtain the invariant. Restrict to locally finite configurations
with a finite attained minimum, a common invariant sample space.
Domination follows by mixing the laws at rational shifts since
the family is continuous in total variation. Indeed the squared
$L^2$ distance of intensity roots is a finite constant times
$|h-k|^a$ by scaling (the squared difference decays as $y^{a-3}$
at infinity), so the Poisson affinity tends to one. The structure
theorem applies to this one-parameter limit. The
[conditional support argument](symmetry.md#translated-fractional-poisson-process)
establishes dependence on the recentered configuration and rules
out a least attainable factor without computing the whole law.
A Poisson count indexed by a nonnegative mean
is a different experiment and has no such given translation action.

**Mixed experiments.** If $X\sim N(h,\Sigma)$ for all
$h\in\mathbb R^k$ with nonsingular $\Sigma$, and independently
$Y\sim R_\eta$, fix $\eta$ and integrate the rule over $R_\eta$.
For target $Ah+b(\eta)$ and error law constant in $h$, Gaussian
convolution gives $N(0,A\Sigma A^\top)*Q_\eta$ on that slice
(after centering by $b(\eta)$, with full row rank $A$).
The same original rule must work on all slices. Separate
factorizations do not show that arbitrary residual laws can be
realized simultaneously. A Gaussian factor in a representation
also need not be freely translatable on the actual label set.
The [common kernel theorem](symmetry.md#one-rule-across-nuisance-values)
gives the joint restriction and identifies a sufficient condition
on the actual label set for the independent Gaussian reduction.

### What the new arguments use

The [translation study](symmetry.md) gives direct proofs using
averaging on cubes, normalized likelihoods, uniqueness of Haar
measure on the line and disintegration on standard Borel spaces.
It separates the least attainable factor question from simultaneous
minimaxity over absolute-error thresholds. The [uniform extension](precision.md)
uses the functional decision theorem's compactness and sample
extension arguments with continuous bounds for finite lists of
losses. The finite test uses convex separation. The
[replay](check_symmetry.py) checks examples only.

These are written arguments pending independent and formal review.
Priority is unchecked. Compare the classical literature on Pitman
estimation, Hunt–Stein averaging, equivalence via posterior laws
and simultaneous risk bounds before making any attribution of
novelty. The Janssen–Ostrovski comparison above remains limited
to the abstract.

## Nested confidence sets

The [uniform theorem](nested.md) combines the compactness and
sample extension arguments of the functional and precision notes
with constraints on the cumulative report. The [location study](nested-location.md)
uses the normalized likelihood representation in the translation
note and the [exact iid reduction](stability.md#exact-reduction-of-the-observations).
It gives direct proofs of the interval recursion, the continuous
density converse, the Poisson limit argument and the two-width
obstruction. Standard inputs include convergence of bounded
conditional-expectation martingales, Gaussian shift likelihoods,
Brownian scaling, independent increments and Brownian growth
sublinear in time. The finite-window argument also gives a direct
way to pass log-concavity to the conditional limit.

The [deterministic replay](check_nested.py) enumerates a finite
problem with different scales and duplicate target values. It
checks the recursion and the conditional three-bump shortfall
on grids and evaluates the Poisson likelihood in two ways on
nine grids. These checks do not validate the limiting arguments
or give a numerical bound on the probability of the Brownian
event. The written proofs await external review and formal
verification. Priority remains unchecked. Literature comparisons
to make include invariant confidence procedures, shortest intervals
and concentration functions, highest density regions, weak closure
of log-concave laws and the classical change-point likelihood
experiment.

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
