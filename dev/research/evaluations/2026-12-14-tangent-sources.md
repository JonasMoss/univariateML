# What is already known about tangent experiments?

14 December 2026 · [Programme](../../roadmap/2026-12-14-intrinsic-geometry.md) ·
[General argument](2026-12-14-tangent.md) ·
[Earlier reading guide](2026-12-14-geometry-literature.md)

**Finding.** The classification of infinitesimal arrays into Gaussian
and Poisson components belongs to classical statistics. The first
question for this project is how to recognize those components from
calculations on the original densities, with the same conventions at
moving supports and for drifting truths. A pairwise Hellinger expansion
gives the total size of a change. One also needs to know how much of
it comes from observations for which the relative change is large.

**Evidence.** The first pass used public archives. A second pass
checked the relevant pages directly in the two 1985 books. References
below are to printed pages. The [energy calculation](2026-12-14-hellinger-energy.md)
relates their normalizations to our results. Neither completeness of
the literature search nor novelty is claimed.

## Independent arrays and the Gaussian part

Helmut Strasser, *Tangent vectors for models with independent but
not identically distributed observations*, revised 28 September 1988.
The [archived text](https://github.com/standardgalactic/zetetics/blob/525c3351a322696e64021baae989ee73f545b24f/stack/Strasser%201988,%20tangent%20vectors%20non-iid,%20article.txt#L1561-L1655)
is a text extraction, with occasional broken mathematical typography.
The important result for the present problem is in the auxiliary
section 7. Its assumptions are broader than the fixed-reference
formulation at the start of the paper.

Write $Q_{ni}=f_{ni}P_{ni}+Q_{ni}^{\perp}$, using independent
observations in each row $1\le i\le n$. Here and below sums over
$i$ run along a row. For centered functions $a_{ni}=g_{ni}/\sqrt n$,
assume
$$
 \limsup_n\sum_i P_{ni}a_{ni}^2<\infty,\qquad
 \sum_i P_{ni}(a_{ni}^2\mathbf1_{|a_{ni}|>\epsilon})\to0
 \quad(\epsilon>0).
$$
Theorem 7.1, equations (22)–(25), takes
$$
 \sum_i P_{ni}(\sqrt{f_{ni}}-1-a_{ni}/2)^2\to0,
 \qquad \sum_i Q_{ni}^{\perp}(\Omega_{ni})\to0
$$
and obtains, under the reference row,
$$
 \log\prod_i f_{ni}(X_i)=
 \sum_i a_{ni}(X_i)-\tfrac12\sum_i P_{ni}a_{ni}^2+o_P(1).
$$
The expansion is in probability, allowing exceptional zeros.
[Theorem 7.4](https://github.com/standardgalactic/zetetics/blob/525c3351a322696e64021baae989ee73f545b24f/stack/Strasser%201988,%20tangent%20vectors%20non-iid,%20article.txt#L1878-L1940)
gives the converse for such a Lindeberg array. The author refers to
section 74 of his *Mathematical Theory of Statistics* (1985) for
sufficiency. The paper also gives a weak Gaussian shift limit in
[Theorem 5.5](https://github.com/standardgalactic/zetetics/blob/525c3351a322696e64021baae989ee73f545b24f/stack/Strasser%201988,%20tangent%20vectors%20non-iid,%20article.txt#L1179-L1199)
for its particular parametrized model.

**Translation.** Center $2(\sqrt{f_{ni}}-1)$ under $P_{ni}$.
Its uncentered mean is $-2H^2(P_{ni},Q_{ni})$. Under bounded
row sums and vanishing maximal squared distance, the sum of squared
means tends to zero. Large relative root changes give exactly the
Lindeberg check once the singular mass is included. This yields a
route to joint normality on finite sets by polarization and the
vector CLT. The converse for a *specified expansion* has a different
premise from observing only convergence in Le Cam distance. The
[quarter-power criterion](2026-12-14-tangent.md#recognizing-a-gaussian-limit)
handles the latter directly.

## Identifying a limit from more than pairwise distances

B. Buchmann and G. Müller (2012), [Limit experiments of GARCH](https://doi.org/10.3150/10-BEJ328),
*Bernoulli* 18, 64–99. The [appendix](https://github.com/orzuk/Saranga/blob/135009cdc6adbeacdc423f9eafa375bd4725eaa1/corpus/silver/tex_pool/1203.0186v1.tex#L2922-L3010)
distinguishes convergence on each finite subexperiment from convergence
in deficiency distance on the whole parameter set. Their
[identification argument](https://github.com/orzuk/Saranga/blob/135009cdc6adbeacdc423f9eafa375bd4725eaa1/corpus/silver/tex_pool/1203.0186v1.tex#L2340-L2359)
invokes Strasser (1985), Corollary 53.8, for equality of Hellinger
transforms. The original result is verified below. A transform
with all simplex weights records much more than its pairwise midpoint
values. The [Atlas Lean roadmap](https://github.com/facebookresearch/atlas-lean/blob/2921d1ae59af668cab4b330ef1a033ca0f8ff16f/graph/roadmap/Probability/statistical-estimation/asymptotic-efficiency-and-adaptive-estimation/weak-convergence-of-experiments/hellinger-transform-characterizes-experiment-type.md) also highlights
weights on proper faces. It is a statement and proof sketch. We give
a separate proof using log ratios on each face, including the vertices.

The [existing finite coupling](2026-12-14-geometry-transition.md#4-from-likelihood-convergence-to-experiment-convergence)
uses likelihood vectors under a dominating reference. For moving
supports the mixture of the **whole row laws** always dominates a
finite experiment and gives bounded likelihoods. This observation
also separates the two compactness questions. Finite likelihood
vectors live on a compact simplex. A compact continuum of local
parameters needs a uniform bound on nearby trial laws as well.
Neither step requires a functional central limit theorem for the
log likelihood.

**Strasser (1985), [Mathematical Theory of Statistics](https://doi.org/10.1515/9783110850826).**
The following passages were checked directly.

* Corollary 53.8, p. 272, identifies equivalence of experiments by
  equality of the standard measures or of the Hellinger transforms
  on every finite parameter subset.
* Definition 60.1, Theorems 60.2–60.3 and Corollary 60.4, pp. 302–303,
  give weak convergence via the finite restrictions and pointwise
  convergence of the full transforms. The [compact extension](2026-12-14-tangent.md#weighted-affinities-and-compact-parameter-sets)
  adds a uniform modulus and uses contraction in total variation.
* Theorem 18.11, p. 89, identifies **directed** contiguity of a
  convergent binary sequence with absolute continuity in the same
  direction in its limit. Definitions 61.1–61.2 and Theorem 61.3,
  p. 305, concern mutual contiguity for every fixed pair and mutual
  equivalence of limit laws. These assertions leave sequences of
  moving pairs to be checked separately.

## Infinite divisibility and Poisson components

A. Janssen, H. Milbrodt and H. Strasser (1985),
[Infinitely Divisible Statistical Experiments](https://doi.org/10.1007/978-1-4615-7261-9),
Lecture Notes in Statistics 27 (JMS). The shortest route to the
array theorem goes through sections **3–6**. The following statements
were checked against the printed pages.

| JMS | What to use |
|---|---|
| 3.1, 3.3, 3.5–3.7, pp. 25–28 | The sum of intensities on a finite restriction maps to the simplex of relative densities. The exponent integrates the weighted geometric mean minus the arithmetic mean. Discard the uniform mark. The Lévy measure has finite integrated squared distance to that mark. |
| 3.9, p. 30, and 12.3, p. 111 | Finite Lévy measures on each finite restriction characterize compound Poisson experiments within the Poisson class. The broader class has a representation by generalized Poisson processes. |
| 4.1–4.3, p. 32, and 5.4, p. 39 | Boundedness keeps each fixed pair of product laws away from perfect separation asymptotically. Infinitesimality requires the maximal coordinate Hellinger distance to vanish for each pair. |
| 4.4–4.9, pp. 33–36 | For bounded sequences of Poisson experiments check weak convergence of the matrix of centered quadratic weights times the Lévy measures on each simplex. Its atom at equality gives Gaussian covariance and its remainder gives vague convergence of the Lévy measures away from equality. The transform uniquely identifies the Poisson measure and Gaussian contrast quadratic form. |
| 5.9–5.11, pp. 44–45 | Infinitesimal arrays are weakly asymptotically equivalent to accompanying Poisson experiments on the disjoint union of observation spaces. Under boundedness every weak accumulation point splits into independent Gaussian and Poisson factors. |
| 6.1–6.5, pp. 47–49 | Gaussianity of all weak accumulation points is equivalent to vanishing likelihood-ratio tail sums at each fixed threshold for **every ordered pair**. Convergence then needs convergence of the pairwise Hellinger sums. Remark 6.5 gives the same factor four in the anchored Gram kernel as our theorem. |
| 6.7–6.9, pp. 50–51, discussion p. 52 | For all limits to be Poisson, the row sum of squared likelihood-ratio deviations restricted to a neighborhood of one must vanish as the neighborhood shrinks after the row limsup. The criteria throughout section 6 assume boundedness and infinitesimality. Pairwise tests of the class do not determine the joint Poisson law. |
| 9.9, p. 68, 9.15, pp. 75–76, 9.17–9.18, pp. 80–81 | Regularity here means a nonzero common submeasure on every finite restriction. The generator theorem uses continuous semigroups of regular experiments. Corollary 9.17 is the direct transform formula. For infinitely divisible experiments regularity agrees with pairwise imperfection. |
| 10.12 and 10.14, pp. 94 and 98 | The arbitrary-index formulation uses a regular continuous semigroup and a projective representation. The finite-set calculation here needs no construction of that representation. |

**Scope.** These overlap directly with our written result. In
particular JMS 4.4–4.9 plus 5.9 supply the joint convergence argument
needed to interpret [binary Hellinger energy](2026-12-14-hellinger-energy.md#binary-recovery-and-projection-from-a-larger-experiment).
The [two quantifier checks](2026-12-14-hellinger-energy.md#two-cautions-about-quantifiers-in-the-printed-statements)
give counterexamples to using 6.11, p. 54, and 17.6, pp. 142–143,
without qualification. These checks do not affect the preceding route.

## Online Lean source check

The [formalization of Leskelä's paper](https://github.com/google-deepmind/formal-papers-2024/blob/ddfd8d4fc6153b3db68d4d48a269a10cba85e6a3/arxiv/2404.00294/README.md)
at `ddfd8d4f` has [Lean 4.36.0](https://github.com/google-deepmind/formal-papers-2024/blob/ddfd8d4fc6153b3db68d4d48a269a10cba85e6a3/arxiv/2404.00294/lean-toolchain)
and [Mathlib fc4f59e5](https://github.com/google-deepmind/formal-papers-2024/blob/ddfd8d4fc6153b3db68d4d48a269a10cba85e6a3/arxiv/2404.00294/lake-manifest.json#L54-L61),
matching the project. The [repository license](https://github.com/google-deepmind/formal-papers-2024/blob/ddfd8d4fc6153b3db68d4d48a269a10cba85e6a3/LICENSE)
is Apache 2.0. For sigma-finite intensities the actual declaration
[`ehellingerSq_poissonPPLaw`](https://github.com/google-deepmind/formal-papers-2024/blob/ddfd8d4fc6153b3db68d4d48a269a10cba85e6a3/arxiv/2404.00294/Papers/arxiv_2404_00294/PoissonDivergences.lean#L938-L966)
uses the convention
$$
 H^2(\mathrm{PPP}(\lambda),\mathrm{PPP}(\mu))
 =1-\exp\{-\tfrac12\int(\sqrt{d\lambda}-\sqrt{d\mu})^2\}.
$$
This is the point pattern law. The README describes extra assumptions
for a counting path representation and repairs to other source
statements. The [Rényi identity](https://github.com/google-deepmind/formal-papers-2024/blob/ddfd8d4fc6153b3db68d4d48a269a10cba85e6a3/arxiv/2404.00294/Papers/arxiv_2404_00294/PoissonDivergences.lean#L758-L797)
is binary. A transform on three or more laws needs an additional
argument. No code was imported, compiled or checked for transitive
axioms. See the [previous audit](2026-12-14-geometry-entropy-lean.md)
for the other dependencies.

A second source gives concrete
[binary deficiency definitions](https://github.com/google-deepmind/formal-papers-2026/blob/704d409a167f1834d9c4b31e8c03bba27373ed83/arxiv/2603.18080/Papers/arxiv_2603_18080/AsymptoticGDP.lean#L81-L114)
using Markov kernels and half of Mathlib's `tvDist`. Its
[Gaussian approximation](https://github.com/google-deepmind/formal-papers-2026/blob/704d409a167f1834d9c4b31e8c03bba27373ed83/arxiv/2603.18080/Papers/arxiv_2603_18080/AsymptoticGDP.lean#L889-L913)
is for a specific pair of shuffle laws with vanishing Gaussian scale.
It does not establish the general finite-set or compact convergence
criterion. The [StatLean Gaussian module](https://github.com/StatLean/Stat-Lean/blob/b972a0814e305fc132179660e3b2f9f1bfaf5b92/StatLean/AsymptoticStatistics/Experiment/GaussianShift.lean#L12-L40)
addresses finite-dimensional shift laws and the tilted Gaussian
identity. These are source leads only.

## What remains

The next structural question is when restrictions to smaller
parameter sets recover the joint Lévy measures under additional
assumptions. Keep the Gaussian distances explicit. For later inference
work a separate question is how to verify local approximations
**uniformly over unknown base laws** and localize from the data without
losing the desired risk or coverage. A family of kernels allowed to
depend on the true base law is insufficient for that task.
The [metric testing proof](2026-12-14-geometry-testing.md#a-uniform-finite-sample-bound)
and the [argmax theorem](../stratified-argmax/2026-12-06-stratified-argmax.md)
address separate pieces of the problem.
