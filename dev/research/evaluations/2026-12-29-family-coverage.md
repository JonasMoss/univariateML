# How much theory do the ten recent fitters have?

29 December 2026 · [Coverage issue #151](https://github.com/JonasMoss/univariateML/issues/151)
· [Reproduce the counts](2026-12-29-family-coverage.py)
· [Additional proofs from this review](2026-12-29-geometry-checks.md)

**Follow-up.** This page records the audit at `feae8617b`. The
[board](../../BOARD.md) now accounts for every fitter. Its
[supplement](../existence-atlas/README.md#supplement) covers the 95
additional subsets. The PGW, board and closure checks below now pass,
and the R warning has been added. See also [GIG boundary selection](2026-12-29-gig-faces.md),
[Ferguson uniqueness](2026-12-29-ferguson-uniqueness.md),
[Ferguson confidence intervals](2026-12-29-ferguson-endpoint.md),
[variance-gamma location](2026-12-29-vg-location.md),
[generalized hyperbolic limits](2026-12-29-gh-geometry.md) and
[sinh–arcsinh conditional limits](2026-12-29-sas-geometry.md). The
[classical hyperbolic study](2026-12-29-hyperbolic-geometry.md) also
gives selection laws at three types of boundary.
The [q-Gaussian analysis](2026-12-29-qgauss-geometry.md) addresses
generic uniqueness and moving endpoints including uniformity.
The [two teaching examples](2026-12-29-singular-experiments.md)
now have separate estimators and rate results despite MLE failure.

**None has a complete study across all the questions below.** Power
generalized Weibull (PGW) has the deepest formal coverage. Generalized
inverse Gaussian (GIG) has a short route from an exact existence and
uniqueness criterion to interior asymptotics. Four families settle the
unrestricted problem by proving unboundedness for every nonempty sample.
A fifth, the sine example, has a finite unattained supremum almost surely
for $n\ge2$. Asking for a Gaussian limit for these unrestricted MLEs would
presuppose an estimator that does not exist.

This review covers the ordinary fitters from #130, #131 and #143 through
#150 at `feae8617b`, including the signed squared normal branch. The
[main snapshot](https://github.com/JonasMoss/univariateML/tree/b357df777)
has the first nine. The [R diagnostic follow-up](https://github.com/JonasMoss/univariateML/commit/bc13c176c)
changes one error path. FKML has [separate research](../fkml/README.md)
and probability functions, with a public fitter tracked in
[#114](https://github.com/JonasMoss/univariateML/issues/114).
The counts exclude modifiers and fully held evaluations.

## How to read the evidence

- **One sample.** Existence concerns a finite optimum on the specified
  parameter domain. Distinguish a pole, an unattained finite bound,
  an estimated face, a tie and a search that ran out of work. Under
  the [uniqueness rule](2026-12-21-uniqueness-audit.md) some results
  hold almost everywhere above a stated number of distinct values.
  A numerical certificate concerns a particular computation.
- **Fixed truth.** Identify the global estimator, prove consistency or
  give the contrary result, then give the rate and law. At a boundary
  also ask which face wins. A local Hessian cannot answer those questions.
- **[Model geometry](../../roadmap/2026-11-30-pointwise-asymptotics.md#idea).**
  Keep the held values fixed. Classify aliases, weak and Hellinger limits,
  contact with support, tangent cones, information and distances to faces
  after optimizing over the nuisance parameters. Likelihood escapes only
  describe paths competitive on the observed sample.
- **[Intrinsic geometry](../geometry/guide.md#evidence-to-record-for-a-new-result).**
  Compare moving pairs of laws. Establish local packing, limiting
  experiments, target-specific rates and the scope of uniform inference.
  The general programme is paused. I found no complete family application
  of that checklist for these ten. This is a research objective, separate
  from the package fitter contract.

## Evidence before this review

The rows below summarize the written results and their stated scope.
The last column identifies gaps under [#151](https://github.com/JonasMoss/univariateML/issues/151).
A missing table entry can coexist with a complete proof of a particular case.

| Family and number of free subsets | Finite sample and uniqueness | Fixed truth and geometry already studied | Main limit of the evidence |
|---|---|---|---|
| [q-Gaussian](2026-11-12-qgauss-theory-report.md#every-hold-subset) · 7 | All free, maximum multiplicity below half suffices for attainment. Above half the likelihood is unbounded. Equality needs a collapse comparison. Held uniform plateaus and the Cauchy semicircle give actual ties. | [Local classification](2026-11-12-qgauss-theory-report.md#inference-regimes) includes the normal seam, regular interior above $-1/3$, logarithmic divergence at $-1/3$ and moving support below. The active upper bound is a separate constraint. | General best-shape uniqueness, global consistency and joint endpoint and shape laws. [Profile bounds](2026-12-27-qgauss-fit.md) certify individual comparisons. |
| [Power generalized Weibull](2026-11-25-pgw-math-report.md#attainment-by-held-coefficients) · 7 | Full criterion with concentration and two finite faces. [All-free ties are null at seven or more levels](2026-12-21-uniqueness-audit.md#power-generalized-weibull). | Seven interiors and two all-free face rows, plus [held scale and held shape corollaries](../law-closure/beta.md#three-pointwise-corollaries). Written closure for all seven. | Check the transfer from the ideal estimator to the [numerical fit](2026-12-28-pgw-fit.md), including incomplete comparisons. The stored paths have shifted. |
| [Classical hyperbolic](2026-12-28-hyperbolic-theory.md) · 15 | Competitive escapes classified. Compare against normal, Laplace, shifted or reflected exponential and one-sided GIG traces. Some held fits are strictly concave. | Compact shape chart. Interior quadratic-mean differentiability and full information rank on every slice. | [Global isolation](2026-12-28-hyperbolic-global.md) is sample-specific. [Other held fits](2026-12-28-hyperbolic-holds.md) can be numerical. General uniqueness, complete law closure and face selection remain separate. |
| [GIG](2026-12-28-gig.md) · 7 | Constants with at least two free coefficients give unboundedness. Otherwise the two compatible gamma face tests decide attainment. Even equality in the inward test excludes a finite tie. Strict concavity gives uniqueness when attained. | Log-scale exponential family, full-rank information and gamma or reciprocal-gamma limits. | Joint nuisance and face laws, including the heavy inverse moments. No entries in the shared tables. |
| [Generalized hyperbolic](2026-12-28-gh.md) · 31 | Unrestricted spike. An interior tilt-only root is unique. Index 1 and $-1/2$ inherit the classical hyperbolic and NIG decisions with the corresponding holds. | GIG mixture, scale-collapse exponents and subfamily reductions. | General conditional fits lack exhaustive boundary comparisons and global uniqueness. The [NIG sketch](../../roadmap/2026-11-30-gh-family.md) does not cover varying index. |
| [Variance-gamma](2026-12-28-vg.md) · 15 | Unrestricted spike. Unique tilt-only fit when the likelihood is finite. With fixed rates and index 1 the maximizing location can be a whole quantile interval. | Gamma-difference representation and a GH face. A cusp can force a search over data locations. | General conditional selection, ties and irregular location laws. Smooth curvature at a data hit and finite Fisher information have different thresholds. |
| [Sinh–arcsinh normal](2026-12-29-sas.md) · 15 | Unrestricted spike. At fixed location and scale the shape fit exists uniquely for **nonconstant** samples. Freeing both shapes on constant data allows divergence. | Exact normal reduction. A path gives log likelihood $mt-n\log t+O(1)$ at a hit of multiplicity $m$. | Other conditional global comparisons, full closure and pointwise laws. The dossier's shape claim needs the constant-sample qualification. |
| [Sine-modulated exponential](2026-12-29-teaching.md#sine-modulated-exponential) · 1 | For finite binary64 inputs, two distinct values imply nonattainment. One distinct value gives an infinite progression. Neither gives a unique fit. | Almost surely unattained for iid continuous draws from $n=2$. The weak exponential limit falls short of the likelihood supremum. | Separate arbitrary exact real configurations from binary64. A local frequency experiment or a constrained estimator needs its own analysis. |
| [Ferguson](2026-12-29-teaching.md#ferguson) · 1 | A finite maximum always exists. Some isolated spikes can be certified. Arbitrary-sample uniqueness is unresolved. | Every sequence of exact MLEs tends almost surely to one at every fixed truth. | Consistency fails below one. Moving truths and uniform inference need more than fixed-truth convergence. See the R warning gap below. |
| [Signed squared normal](2026-12-29-teaching.md#signed-squared-normal) · 3 | Free location gives an unbounded likelihood even at fixed scale. At fixed location a hit gives an infinite density by convention. Otherwise the free scale has a unique optimum. | At the true held location $S=\sum_i\lvert X_i-\mu\rvert$ gives $\hat\sigma=S/n$ and $S/\sigma\sim\chi_n^2$. | Exact conditional inference is available mathematically. Unknown location needs another estimator. |

### Additional deductions in the companion note

The [written arguments](2026-12-29-geometry-checks.md) go beyond the saved
inventory. They have not been added to the Lean grades.

- For **Ferguson**, at each fixed truth the unique MLE eventually equals
  the sample maximum almost surely. The gap to one is of order $1/n$ for
  positive truths and $1/\sqrt n$ at zero. Moving toward one at distance
  $a/n$ gives a rare-event experiment on finite lists of alternatives.
- For **sinexp**, Fisher information is $\pi^2/3$ at each finite frequency.
  The weak limit at infinity stays separated in Hellinger distance.
  For **ssqnorm** the free-location separation scale is $n^{-2}$ in scale
  units. With true location held, the chi-squared pivot gives an exact interval.
- For **GIG**, the inverse mean map proves interior asymptotic normality
  for all seven subsets. With nuisance parameters fixed, the gamma face
  changes Hellinger rate at shape two and inward score behavior at one.
  For **VG**, even a finite central density can give infinite location
  information when $1/2<\lambda\le3/4$.

## What the tables measure

For $k$ coefficients there are $2^k-1$ choices of a nonempty free
subset. A subset can include several truths and both regular and
irregular parameter values. The [comparison script](2026-12-29-family-coverage.py)
joins on family and sorted held names, counting a subset only once
per table. The ten families have **102** subsets. PGW supplies the
**seven** present in each table. The other **95** are outside these
inventories. This difference measures indexing only.

| Saved source | Rows in file | Ten-family overlap |
|---|---:|---|
| [Existence atlas](../existence-atlas/atlas.csv) | 523 | Eight PGW rows including one fully held evaluation. The saved stage is `dpqr`. |
| [Uniqueness audit](2026-12-21-uniqueness-audit/regimes.csv) | 523 | Same eight. The board accepts an almost-everywhere result under its rule. |
| [Global verdicts](../asymptotics-coverage/global.csv) | 1,049 | Nine PGW rows across seven subsets, all `law` with Lean-labelled evidence under the cited hypotheses. |
| [Law closure](../law-closure/slices.csv) | 496 | Seven PGW subsets. The [review](../law-closure/review.csv) adds two held-face cases. |
| [Regular charts](../regular-mle/coverage.csv) | 422 | Seven PGW interiors. This table deliberately selects regular charts. |

The [pointwise inventory](../asymptotics-coverage/README.md) and
[closure study](../law-closure/README.md) retain historical counts.
Their scope should stay explicit. The gradients and asymptotics
of an ideal optimizer do not certify a finite-precision implementation.

## What broke and what passed

**The board cannot be regenerated from the current dossiers.** The
[PGW limits](../../../univariateML-cpp/include/cppunivariate/distributions/pgw/README.md)
now list concentration first. The two reviewed path strings in
[proofs.csv](../existence-atlas/proofs.csv) match current positions 2
and 3. Position 1 formerly meant Gompertz and 2 meant the threshold.
The historical global point labels also use that older numbering.
The [board](../../BOARD.md) reports 82 finished among 88, with 523
regimes. These are historical counts. A failed regeneration provides
no new grade. The closure index separately requires the current dossier
set to equal the original 88, so it also fails. See
[#151](https://github.com/JonasMoss/univariateML/issues/151).

**Covariance and bootstrap are different paths.** None of the 14
`inference_numeric` records across the ten families enables numerical
covariance. The [schema](../../../univariateML-cpp/include/cppunivariate/distributions/README_SCHEMA.md#regularity)
gives `regularity: []` a stronger meaning than “unreviewed”.
In particular [Ferguson](../../../univariateML-cpp/include/cppunivariate/distributions/ferguson/README.md)
declares an empty list. With the package loaded, this probe returned
an interval without a regularity warning.

~~~r
set.seed(131)
fit <- mlferguson(c(-.1, .999, .999, .4))
confint(fit, parm = "theta", reps = 10)
~~~

Ten replications exercise the warning path only. The finite-sample
winner is certified and unique. Its repeated-sampling behavior still
makes ordinary percentile inference suspect. `vcov(fit)` refused.
The generic uniqueness check blocked `confint` for `mlferguson(0)`
and `mlsinexp(rep(.25, 3))`. See [#152](https://github.com/JonasMoss/univariateML/issues/152).
The corresponding empty list for VG also needs review where the
location information diverges. This does not assert that those fits
pass the separate uniqueness guard.

**Cross-family regression.** At `feae8617b` the shared fully held R
path turned `mlqgauss(c(-.5,.5), mu=0, sigma=1, eta=-4)` into a
`univariateML_nomle` condition. The [fix for #150](https://github.com/JonasMoss/univariateML/commit/bc13c176c)
restores the evaluation error and keeps the signed squared normal's
explicit pole diagnosis. The ten-family R development run went from
one failure to **2,052 passes, eight empty filtered tests skipped, no
failures or warnings**. The rerun used the generated package and
existing compiled library with the updated R source. The reference
likelihood check passed all ten. These checks do not establish coverage
probabilities or replace a proof.

### Reproduction

Run from the repository root. The comparison reads the files as saved.
Add `--csv` for the 102 rows, including the number of pointwise entries
for each subset.

~~~sh
python3 dev/research/evaluations/2026-12-29-family-coverage.py
python3 dev/research/evaluations/2026-12-21-uniqueness-audit/audit.py --check
python3 dev/research/asymptotics-coverage/global_map.py --check
python3 dev/validation/existence_keys.py
python3 dev/validation/inference_availability.py --check
just quality qgauss pgw hyperbolic gig gh vg sas sinexp ferguson ssqnorm
~~~

These commands reproduce the three failed checks at the reviewed snapshot.

~~~sh
python3 dev/tools/existence_atlas.py --check
python3 dev/tools/board.py --check
python3 dev/research/law-closure/index.py --check
~~~

For the R development run, start from a generated package
(`just regen` on a fresh checkout).

~~~sh
cd univariateML-r
UMVL_DISTRIBUTIONS_DIR="$PWD/../univariateML-cpp/include/cppunivariate/distributions" \
UMVL_TEST_TIER=dev TESTTHAT_CPUS=1 PKG_BUILD_EXTRA_FLAGS=false MAKEFLAGS=-j1 \
UMVL_TEST_FAMILIES=qgauss,pgw,hyperbolic,gig,gh,vg,sas,sinexp,ferguson,ssqnorm \
Rscript ../bindings/r/scripts/test_local.R
~~~

## Where to start

For [#151](https://github.com/JonasMoss/univariateML/issues/151), make
the proof sources reproducible first. Preserve historical labels, check
each PGW path by meaning and give unreviewed fits an explicit status.
The highest-yield first family is **GIG**. Its interior already follows
from strict concavity and an invertible mean map. The gamma boundary
separates the finite-score, finite-information and actual face-selection
questions. It also supplies the mixing law for GH. For the intrinsic
programme, **Ferguson** gives a compact family with rapid local packing
growth and a concrete moving-truth experiment.
