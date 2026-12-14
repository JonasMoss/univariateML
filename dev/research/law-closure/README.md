# Probability-law closure for the pointwise programme

Level III · 14 December 2026 · written mathematics

[Slice index](slices.csv) · [Pointwise review](review.csv) ·
[General theorem](topology.md) · [Original pointwise results](../asymptotics-coverage/README.md) ·
[Roadmap](../../roadmap/2026-11-30-pointwise-asymptotics.md)

**Which fixed data-generating laws must a pointwise theory handle?**
For a family and a specified set of held coefficients, keep those values
fixed throughout a sequence. Classify all probability limits on the
original observation space, even if the path can never maximize a
finite-sample likelihood. This gives the domain on which to ask for
estimator laws. The [intrinsic geometry project](../geometry/README.md)
asks about moving truths and uniform inference.

The original 1,049 rows concern 451 masks. There are **496 nonempty
free-coordinate subsets across 88 base dossiers**. The seven chapters
below give written weak-closure rules for all 496. The
[Hellinger theorem](topology.md) converts them to the intrinsic closure.
The new count includes 45 mathematical slices outside the atlas.
It does not measure the number of laws, estimators, implementations
or formal proofs. The older tables stay fixed for comparison.

## How to read the classification

1. Find the family and held set in [slices.csv](slices.csv). A mask
   describes which coefficients are held. Their actual values matter.
   Include all ordinary laws satisfying those holds, even at legal
   finite endpoints. A fully held evaluation has singleton closure.
2. Apply the indicated chapter's rules with the **same** held values
   at every step. Take the union, identifying equal laws. Some
   parameter paths give identical laws, and some provide new
   representations of an ordinary member. An example is the uniform
   at Tukey shapes one and two when scale can adjust. Fitted bounds
   can exclude one of the representations.
3. On the 68 continuous families keep precisely the absolutely
   continuous limits for Hellinger or total variation. Every other
   weak limit carries an atom. On the 20 integer families keep every
   weak limit, including atoms. The [proof](topology.md) uses a
   uniform bound on the number of monotone pieces of a density
   and a subsequence argument. It also applies to the finite union
   of the continuous families. It gives no rate of approximation.
4. For estimator behavior check the [global map](../asymptotics-coverage/global.csv)
   and the [review list](review.csv). A weak limit with an atom in
   a continuous family needs its own likelihood convention. A path
   giving a density in the closure may have unbounded likelihood,
   an unattained supremum or a finite winner at data from that density.

| Chapter | Families | Masks | Key reduction |
|---|---:|---:|---|
| [Elementary models](elementary.md) | 32 | 106 | Quantile spacings and fixed affine kernels |
| [Gamma and grouped families](gamma.md) | 12 | 48 | Log gamma and cell boundaries |
| [Shape families](shapes.md) | 11 | 101 | Standardized radial laws, moments, slant and support |
| [GB2 and shifted families](gb2.md) | 9 | 95 | Log-gamma ratios with a moving threshold |
| [Mixtures and convolutions](mixtures.md) | 9 | 51 | Couplings, Laplace transforms and two NIG charts |
| [Count laws](counts.md) | 9 | 45 | Adjacent mass ratios, tightness and growing designs |
| [Beta and Weibull transforms](beta.md) | 6 | 50 | Gamma ratios, log distances and mixed limits |

Of the 451 atlas masks, 444 have atlas stage `fit` and seven are
`dpqr` for PGW. The extra 45 split across NIG (12), Feller–Pareto (10),
GB2 (8), ST (6), GEV (3) and one each in beta-binomial, generalized
beta, GPD, LST, SSTD and Tukey lambda. These are mathematical restrictions
with no claim of public fitter support. Use the fitted domains for
estimated shapes unless an extension is expressly identified. For CMB
the [literal cap and unbounded ideal design](counts.md#conwaymaxwellbinomial)
give different answers. Generic truncation and zero modification are
separate models outside this inventory.

## What changed for maximum likelihood?

* **A law that loses every finite comparison.** At Lévy or Poisson–Lévy
  truth the ordinary inverse Gaussian or Poisson inverse Gaussian fit
  has a finite mean estimate with probability tending to one. Its ratio
  to sample size converges to the latent Lévy law. An estimated shape
  has independent Gaussian error at the square-root rate. Twice the
  gain over the infinite-mean face tends to a chi-square with one degree
  of freedom. See [one proof for four cases](levy.md).
* **What a hold changes.** In EMG at normal truth the reciprocal rate
  has order $n^{-1/2}$ with location held, $n^{-1/4}$ with only scale
  held and $n^{-1/6}$ with both free. At translated exponential truth
  with endpoint held, the Gaussian width is positive with high probability
  and has order $1/(n\sqrt{\log n})$. In SN and ST a held endpoint
  instead gives exact slant selection at half-law truths. See
  [the comparisons and joint laws](held.md). The same chapter
  treats [Student at normal truth](held.md#student-at-normal-truth)
  and [Huber on restricted slices](held.md#restricting-a-separated-likelihood-process).
* **Moving supports.** Pareto III with threshold $-n$, scale and power
  both $n$ converges to a logistic law. Yet the unrestricted likelihood
  is unbounded on every sample. See the [GB2 classification](gb2.md).
  Generalized beta with the upper shape held above one has two different
  selection rules at its extra faces, a projected Gaussian and a
  [Poisson spacing comparison](beta-fits.md).
* **Lost mass versus atoms.** The [fatigue mixture](mixtures.md#birnbaumsaunders)
  and [generalized beta mixture](beta.md#the-two-small-shape-mechanisms)
  retain all probability and acquire an atom. They belong only to the
  weak list. A sequence sending positive probability off to infinity
  has no probability limit on this space.

Other pointwise extensions include the [two held PGW cases](beta.md#three-pointwise-corollaries),
[unknown-size beta-binomial and truncated geometric fits](counts.md#what-changes-for-pointwise-maximum-likelihood),
and [held kinks and triangular modes](elementary.md).

## What remains

[review.csv](review.csv) records **selected additions or qualifications**
for the 451 existing masks. The cases group orientations, exceptional
values and sometimes entire rows of a chapter's table. The chapter
supplies the precise compatibility conditions. The list omits routine
point collapses and many finite aliases. An absent entry makes no
assertion of completeness.

| Status | Entries | Interpretation |
|---|---:|---|
| `written` | 37 | Pointwise argument in these notes |
| `covered` | 6 | Chapter points to an existing result |
| `unbounded` | 40 | A samplewise divergence argument applies |
| `weak-only` | 18 | Mixed or two-point limits of densities, outside Hellinger closure |
| `review` | 22 | Check theorem scope or supply a global estimator proof |

**Next pass.** Start with the 22 `review` entries. The remaining skew
half-laws require checking whether the join can move, including the
constraints imposed by a held moment. The SGED uniform cases share
a fixed-width constraint. For fixed-threshold GB2 the held numerator and
denominator cases are related by reciprocal transformation. Growing
CMB needs a separate comparison against finite designs. Check existing
theorem hypotheses before assigning new verdicts. Then reconcile the
45 extra slices, finite active bounds, aliases and exceptional held
values against the estimator evidence. A complete classification of
equivalences between different families is a separate question.
There is no claim here of pointwise MLE completeness over all new
truths, uniformity, transfer to numerical fitters or new Lean proofs.

## Reproduce the checks

From the repository root, with PyYAML, NumPy and SciPy available, run

```sh
python3 dev/research/law-closure/index.py --check
python3 dev/research/asymptotics-coverage/global_map.py --check
OPENBLAS_NUM_THREADS=1 OMP_NUM_THREADS=1 python3 dev/research/law-closure/check_limits.py
```

[index.py](index.py) enumerates the parameter subsets directly from
dossier front matter, checks the atlas and pointwise keys, and reproduces
both CSVs. Omit `--check` to regenerate. The review rules are hand
coded from the chapters. [check_limits.py](check_limits.py) checks
the count-mixture identity by independent quadrature, selected quantiles,
moments and Laplace transforms, and the held-endpoint EMG width and gain
on deterministic quantile samples. These are examples and consistency
checks. The mathematical arguments are in the chapters.
