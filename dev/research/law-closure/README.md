# Probability-law closure for the pointwise programme

Level III · 14 December 2026 · written mathematics

[Slice index](slices.csv) · [Pointwise review](review.csv) · [Extra fits](extra.csv) ·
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
The [supplement](../existence-atlas/README.md#supplement) records the
110 additional subsets separately, with partial results and open questions
identified. The index checks that the two sets of families together
cover every eligible dossier.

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
   and the [review list](review.csv) for atlas masks. For all other
   masks use the [extra fits](extra.csv). A weak limit with an atom in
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

## The 22 estimator comparisons

All 22 entries flagged for review in the initial Level III pass now
have written arguments or an explicit match to an earlier theorem.
They concern ideal global likelihoods, with limits included as specified
in each proof. The original pointwise totals are unchanged.

| Entries | Truth and fit | Selection rule |
|---:|---|---|
| 4 | [GB2 and Feller–Pareto with a beta shape held](gb2-fits.md) | Half-space Gaussian at transformed gamma. Poisson spacings at Pareto or power. Reflection handles both orientations. |
| 4 | [Uniform in SGED with SD held](sged-fits.md) | Power has order $n\log n$. With mean and skew free, the larger gap from the extreme to the next observation determines which half wins. With either also held, the ordinary fit wins asymptotically. |
| 3 | [Two-piece normal at half-normal truth](snorm-fits.md) | With one moment held the fit depends on Poisson spacings. With both held the exact half law wins eventually almost surely. |
| 4 | [Moving endpoint in SN and ST](slant-fits.md) | One CDF penalty on Poisson arrivals decides slant. The radial parameters have an independent Gaussian or projected Gaussian limit. Three ST entries are within the earlier theorem. |
| 4 | [ST at skew-normal truth](st-normal.md) | Exact skew-normal selection tends to one half except at symmetry with scale alone held. There two nonnegative coordinates give probability $1/4+\arctan(\sqrt3/2)/(2\pi)$. |
| 2 | [Growing CMB with free odds](cmb-free.md) | At positive dispersion the infinite design wins half the time asymptotically. At geometric truth the sample maximum wins with probability tending to one. |
| 1 | [Growing CMB with held odds](cmb-held.md) | At a matching geometric ratio the maximum wins. Otherwise the infinite face wins asymptotically half the time, with $\log D$ of order $\sqrt n$ on finite selection. |

**Why exact selection needs an argument.** Convergence of a fitted
width to zero can describe a finite sequence approaching a boundary
or selection of the boundary itself. In the SGED comparison the
leading likelihood gains at the two half laws agree. The next spacing
breaks this tie. In growing CMB at geometric truth, discarding the
normalizer beyond the largest count would erase the term deciding the
winning size. These distinctions can matter even when the likelihood
difference tends to zero.

## The 45 extra slices

All 45 masks outside the atlas now have written global pointwise
results for ordinary and accessible density truths, including all
count laws on the beta-binomial slice. [extra.csv](extra.csv) gives
118 cases. A case is a group of compatible truths with one rule.
For example, the two orientations of a half-Student count once,
while free and fixed df have different rules. Use the cited proof
for exact domains, sign conventions, joint limits and rate constants.
For shifted laws, endpoints in the index are measured after subtracting
the held threshold.

| Masks | Cases | Proofs and common argument |
|---:|---:|---|
| 18 | 46 | [GB2 and Feller–Pareto](extra-gb2.md) reduce to one log-gamma ratio. A compactness lemma handles every fixed-threshold hold. [Held scale](extra-gb2-scale.md) changes the accessible endpoint and the smoothing comparison. |
| 12 | 28 | [NIG](extra-nig.md) uses two compact shape charts. At [normal truth](extra-nig-normal.md) the derivative of the restricted chart determines whether a signed direction survives. |
| 8 | 20 | [ST, LST and SSTD](extra-student.md) share a score argument. At finite slant and df it covers every ST mask, including the fitted df floor. |
| 4 | 18 | [GEV and GPD](extra-extremes.md) include a common endpoint proof for three GEV curves, plus an entire maximizing interval for uniform GPD. |
| 3 | 6 | [Beta-binomial, generalized beta and Tukey lambda](extra-single.md) give exact size recovery, a concave power fit and a common displacement of both Tukey endpoints. |

**What transfers under a hold?** The [restriction lemma](held.md#restricting-global-fits-and-exact-face-decisions)
separates localization from the exact selection decision. A uniform likelihood gap away
from truth still excludes the same candidates on a smaller set,
provided the restricted family can attain or approach the comparison
value. First check this at any support contact. Then restrict the
local likelihood **before maximizing**. The achievable local directions
can change both the estimator rate and the probability of an exact
boundary fit.

* At normal truth, holding NIG tilt gives a one-sided direction
  and limiting normal selection probability $1/2$. Holding physical
  scale instead leaves a signed direction. The ordinary fit wins
  with probability tending to one and both tail coefficients have
  magnitude of order $n^{3/2}$.
* At Pareto truth with GB2 scale fixed at the endpoint and shape3
  held, the sharp law wins for shape3 at most one and loses for
  shape3 above one on every sample strictly above the endpoint.
  Freeing shape3 makes both outcomes possible asymptotically.
* At GEV shape $-1$, estimating just shape eventually selects the
  exact bound almost surely. Estimating just location or scale
  eventually places the upper endpoint at the sample maximum.

## Scope of the review and remaining work

[review.csv](review.csv) records **selected additions or qualifications**
for the 451 existing masks. The cases group orientations, exceptional
values and sometimes entire rows of a chapter's table. The chapter
supplies the precise compatibility conditions. The list omits routine
point collapses and many finite aliases. An absent entry makes no
assertion of completeness.

| Status | Entries | Interpretation |
|---|---:|---|
| `written` | 56 | Pointwise argument in these notes |
| `covered` | 9 | Chapter points to an existing result |
| `unbounded` | 40 | A samplewise divergence argument applies |
| `weak-only` | 18 | Mixed or two-point limits of densities, outside Hellinger closure |

**Next pass.** Within the original 451 masks, check the estimator
evidence against finite active bounds, aliases and exceptional held
values. The 118 cases overlap earlier proofs where those already
covered additional holds. Do not add these counts to the historical
pointwise totals. The inventories do not certify completeness at every
intersection, equivalence across families, uniformity, transfer to
numerical fitters or new Lean proofs.

## Reproduce the checks

From the repository root, with PyYAML, NumPy, SciPy and mpmath available, run

```sh
python3 dev/research/law-closure/index.py --check
python3 dev/research/law-closure/extras.py --check
python3 dev/research/asymptotics-coverage/global_map.py --check
OPENBLAS_NUM_THREADS=1 OMP_NUM_THREADS=1 python3 dev/research/law-closure/check_limits.py
OPENBLAS_NUM_THREADS=1 OMP_NUM_THREADS=1 python3 dev/research/law-closure/check_selections.py
python3 dev/research/law-closure/check_extra.py
```

[index.py](index.py) enumerates the parameter subsets directly from
dossier front matter, checks the atlas and pointwise keys, and reproduces
the slice and review CSVs. [extras.py](extras.py) matches every extra
mask to the cases in [extra.csv](extra.csv) and checks the proof files.
Omit `--check` to regenerate in that order. The case rules are hand
coded from the chapters. [check_limits.py](check_limits.py) checks
the count-mixture identity by independent quadrature, selected quantiles,
moments and Laplace transforms, and the held-endpoint EMG width and gain
on deterministic quantile samples. [check_selections.py](check_selections.py)
checks the skew-t expansion and selection probability, the two GB2
likelihood comparisons, the SGED half fits with unequal second gaps,
and the CMB design score and cutoff gain. [check_extra.py](check_extra.py)
checks the restricted normal scores against NIG Bessel densities, two
GB2 endpoint comparisons and the GEV inward score at the lower shape
bound. These are examples and consistency
checks. The mathematical arguments are in the chapters.
