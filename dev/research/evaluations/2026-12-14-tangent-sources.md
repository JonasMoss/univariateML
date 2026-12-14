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

This review distinguishes a source read at theorem level from a
bibliographic lead. Direct requests to the scholarly indexes, arXiv
and university sites tested here were blocked. I used accessible
public GitHub archives and checked the following passages. In
particular, I could check the contents of the key monograph but
could not inspect its theorem statements. The accompanying argument
is self-contained on the statistical reductions. No novelty or
exhaustiveness claim follows from this search.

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
transforms. This is a secondary citation to the book. A transform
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

## Infinite divisibility and Poisson components

A. Janssen, H. Milbrodt and H. Strasser (1985),
[Infinitely Divisible Statistical Experiments](https://doi.org/10.1007/978-1-4615-7261-9),
Lecture Notes in Statistics 27. The [TIB catalogue record](https://github.com/sciknoworg/llms4subjects/blob/f1133960a3adb88aca6e6ea3508bebc22c5909dd/supplementary-datasets/tibkat-supplementary-dataset/all-subjects/wo-dcterms/Book/en/3A165542775X.jsonld#L8-L36)
identifies exactly where to check the general theory.

| Sections | What to compare in a full-text check |
|---|---|
| 1–6 | Gaussian and Poisson experiments, convergence of triangular arrays and identification of the limit. Check the infinitesimal condition and the topology on the measures representing large changes. |
| 9–10 | Lévy–Khintchine representation for standard measures and arbitrary regular infinitely divisible experiments. Check the meaning of regularity and uniqueness when some densities vanish. |
| 11–12 | Generalized Poisson processes and standard Poisson experiments. Compare the intensities on each face with the finite-mixture coordinates below. |
| 17–19 | Convergence to experiments with independent increments, likelihood processes and densities with jumps. Distinguish a process indexed by observation time from a likelihood field indexed by parameters. |

The distinction matters. Infinite divisibility of a statistical
experiment does not require every pair of its laws to be equivalent.
Taking logarithms under one reference and discarding everything off
its support would erase some of the Poisson observations. The
[finite-set representation](2026-12-14-tangent.md#the-mixed-limit)
keeps that mass. We do not attribute its exact normalization or
hypotheses to an unread theorem.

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

The main uncertainty about prior work is the exact overlap with
Janssen–Milbrodt–Strasser, especially sections 5, 6 and 10. The
mathematical question left after the general argument is how to
verify a common compact approximation **uniformly over unknown base
laws**, and how to localize to it from the data without losing the
desired risk or coverage. A family of local kernels allowed to depend
on the true base law is insufficient for that task. The
[metric testing proof](2026-12-14-geometry-testing.md#a-uniform-finite-sample-bound)
and the [argmax theorem](../stratified-argmax/2026-12-06-stratified-argmax.md)
address separate pieces of the problem.
