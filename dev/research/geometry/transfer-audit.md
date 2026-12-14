# Proof audit for uniform inference

[Consolidated theorem](transfer.md) · [Programme](README.md) ·
[Open questions](../../roadmap/2026-12-14-intrinsic-geometry.md#open-threads) · 14 December 2026

**Conclusion.** Localization is common to all the decision problems
reviewed. Identification at a hard cutoff is the step most vulnerable
to a false generalization. We found no counterexample to the core
claims with their stated assumptions. We found two failures if
assumptions are dropped, and strengthened the 95 percent modulus
converse. The arguments are written research proofs with independent
agent checks. They have no external peer review, priority determination
or Lean verification.

## What was checked

Five separate reviews covered the foundations, the bounded-loss and
rate arguments, size under honest coverage, simultaneous and nested
procedures, and the proposed synthesis. The synthesis review included
the statements and proofs of the two abstract theorems. The iid
overlap certificate received a second independent derivation check.
The following are the main points where quantifiers or hypotheses
matter.

| Step | Challenge | Resolution |
|---|---|---|
| [Statistical compactness](tangents.md#compactness-theorem) | Different kernels for different labels would be useless to a statistician | One coupling of mixtures supplies common kernels. Total variation continuity extends finite nets to balls. Keep the same matches for target marks. |
| [Testing pilot](decisions.md#two-uses-of-a-preliminary-estimate) | A third truth may charge sets null under a testing pair | Choose a dominating mixture over a countable dense set and specify the bounded contrast everywhere. |
| [Localization](transfer.md#proof-of-localization) | Selecting a local rule from the same data can bias its risk | Slowly varying weights admit deterministic upper bounds on the good event. Control conditional losses on the complement. |
| [Scalar optimization](transfer.md#optimizing-a-single-cost-subject-to-coverage) | A supremum of upper semicontinuous functions can fail to be upper semicontinuous | Prove a shrinking-set bound before taking a diagonal sequence of nearly worst balls. |
| [Limit identification](transfer.md#identifying-the-bounds-from-experiments) | Checking transfer only at one loose bound cannot identify the optimal value | Check every relevant constant ceiling. Use positive slack in the forward bound until the final limit. |
| [Expected diameter](expected-diameter.md#localization-with-the-whole-sample) | Total variation does not bound discrepancies of unbounded size costs | Restrict reports on patches, control pilot moments and compare bounded actions on fixed nets. Repair using a strictly honest reference of bounded cost. |
| [Real widths](nested.md#the-theorem) | Success at a truth need not be monotone with a truth-dependent scale | Use finite step families in the samples and cofinal successful widths in a limit. |
| [Translation examples](nested-location.md#the-same-hellinger-geometry-with-opposite-answers) | A positive gap on one configuration need not imply positive average loss | The perturbation holds throughout an event of positive probability. The small-share proof uses a tube independent of the share. |
| [Honest rate](modulus.md#an-exact-criterion-for-honest-diameter-rates) | The elementary two-point TV bound only proves the converse at higher confidence | The [iid overlap lemma](overlap.md) crosses the required 0.10 threshold with strict margin. |

## Why the ceilings matter

The moving-ball condition alone fails for arbitrary discontinuous
bounds. Take Bernoulli laws indexed by $t\in[1/4,3/4]$, action
$a\in[0,1]$ and losses $a,1-a$. Let $b_1$ be zero on rational
$t$ and one elsewhere, $b_2=1-b_1$. At each center the constant
report $a=b_1(t)$ meets both ceilings on *every* ball with those
fixed ceilings. Yet the two local upper risks of any one sequence
sum to at least one at each center. Meeting the bounds would
therefore force equality with both discontinuous functions.
Local upper risks are upper semicontinuous, a contradiction.
This explains the minorant qualification in [Theorem 1](transfer.md#one-theorem-for-simultaneous-risk-bounds).

## Why a hard cutoff needs care

Here is an iid counterexample to replacing strict growth by mere
monotone divergence in the general exact-cutoff statements.
All the model laws are ordinary normals $N(t,1)$ with
$$
 t\in\{0\}\cup\{t_k=2^{-2^k}: k\ge1\},\qquad
 n_k=t_k^{-2}.
$$
Take the mean as target. Use the common scale
$a_n=(1+1/k)/t_k$ for $n_k\le n<n_{k+1}$ and one before the
first block. It is nondecreasing and diverges, with long plateaus.
The model is compact and doubling since
$H^2=1-\exp(-(t-u)^2/8)$ makes $H$ comparable to Euclidean
distance on this bounded set. Since $a_n\le2\sqrt n$, polynomial
growth and the first two [functional scale conditions](functionals.md#conditions-on-the-scale)
hold and the scale is known.

**What every limit sees.** In block $k$ each point larger than
$t_k$ has magnified separation from every other point at least
a positive constant times $(t_{k-1}-t_k)/t_k\to\infty$.
Hence a fixed-radius ball is eventually either a singleton or
contained in $[0,t_k]$. Its target diameter in row units is at
most $1+1/k$. Every finite list in every accessible limit has
diameter at most one, hence the same holds for the whole limit.
Reporting the entire target in the limit gives zero failure at
cap one and zero probability of exceeding one under any coverage
constraint. The midpoint gives zero point failure at radius $1/2$.

**What the sample can do.** At $n_k$ the separation of $0,t_k$
in target units is $1+1/k>1$. A report cannot succeed at both
truths under the joint cap one. The same holds for a point estimate
at radius $1/2$. The sufficient statistic $\sqrt{n_k}\bar X$ has
laws $N(0,1)$ and $N(1,1)$ at the two truths. Any such rule
induces a test by choosing the first truth if it succeeds there.
Thus its local worst-case failure near zero is at least
$\Phi(-1/2)\approx0.30854$ by the equal-prior error. For separate
coverage $1-\alpha$, at truth zero the chance of **exceeding**
one is at least $2\Phi(-1/2)-2\alpha-o(1)$ by the two-truth
coverage argument. At 95 percent this is strictly positive.

The sample localization formula still holds. The error would be
replacing it with the single-cutoff limit value without a margin.
Strict growth across sample sizes is sufficient. It is not a
necessary condition in every model. For example the
[tail comparison](expected-diameter.md#how-often-must-a-report-exceed-a-given-size)
also gives equality at left continuity. This example uses a
deliberately chosen normalization. It does not claim a failure for
every normalization obtained from the modulus.

## What is redundant and what remains open

* The two-pilot proofs in [decisions](decisions.md) and
  [functionals](functionals.md) remain alternative constructions.
  One full-sample pilot with randomized weights suffices for the
  consolidated proof. Sample extension still supplies slack for
  positive hard thresholds. Neither pilot knows the truth.
* The [Gaussian and Poisson representation](structure.md),
  [Gaussian directions](gaussian.md), [stability](stability.md),
  [connectedness of accessible limits](accessible.md),
  [scores](scores.md) and [translation theory](symmetry.md) give
  structure, ways to solve limit problems and examples. They
  are independent of the localization proof. No classification
  of the limits into familiar families is needed.
* The [modulus criteria](modulus.md) address existence of an
  appropriate unit, nondegeneracy and learnability separately.
  One does not have to estimate the unit for (1) of the
  [synthesis](transfer.md). The proof of adaptive size in probability
  above the strict threshold does use learnability.
* Compactness and uniform local doubling are sufficient here.
  Their necessity for a specific loss or target is open. The
  [noncompact extension](https://github.com/JonasMoss/univariateML/issues/81)
  is separate. For expected size a finite-list argument may be
  able to normalize by the largest scale on each fixed ball,
  allowing zero relative weights in a limit. This would need a
  separate account of the resulting marked experiments.
* Exact attainment at plateaus, post-selection of confidence
  levels, efficient computation of the kernels and risk of the
  actual MLE require additional arguments. Nothing here guarantees
  pointwise optimality on each truth sequence, simultaneous
  coverage after arbitrary data-dependent selection of a level,
  or uniform approximation in a computational budget.

## Reproduction and status

Run the scripts named `check_*.py` in this directory with Python 3.
They exercise particular calculations. In particular
[check_overlap.py](check_overlap.py) uses exact rational arithmetic
for the two polynomial certificates in the overlap proof. The
other scripts check examples and finite calculations. They do
not exhaust all models or validate the limiting arguments.
The [source guide](sources.md) lists comparisons still needed.
