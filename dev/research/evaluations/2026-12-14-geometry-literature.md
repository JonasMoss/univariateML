# Reading guide for intrinsic geometry and uniform inference

14 December 2026. This is a starting bibliography with an explicit
record of what was checked. Use $H^2(P,Q)=1-\int\sqrt{pq}$ for
probabilities. The [stratified argmax note](../stratified-argmax/2026-12-06-stratified-argmax.md)
uses twice this squared distance. Its sections 2.1 and 3.2 discuss a bracketing
route to MLE localization. Ordinary covering bounds for a testing
procedure do **not** by themselves verify those hypotheses.

For independent arrays, Gaussian and Poisson limits and convergence
in Le Cam distance see the [tangent experiment review](2026-12-14-tangent-sources.md).

## Which parts of the endpoint problem have precedents?

* **R. L. Smith (1985)**, [Maximum likelihood estimation in a class of
  nonregular cases](https://doi.org/10.1093/biomet/72.1.67).
  The publisher abstract checked in the [earlier literature audit](2026-11-07-lit-check-report.md)
  treats an endpoint with density of order $y^{\alpha-1}$ and unknown
  nuisance parameters. It distinguishes the regimes above, at and
  below two. Cite for this fixed-exponent classification. The
  [Smith comparison](2026-12-02-smith-write-report.md) records the
  limits of our access to the original proofs.
* **A. Bücher and J. Segers (2017)**, [On the maximum likelihood
  estimator for the Generalized Extreme-Value distribution](https://arxiv.org/abs/1601.05702).
  Sections 1 and 3 were checked in the same audit. Their treatment of
  regular GEV estimation explains why moving support requires care
  even above the critical exponent. The distinction between local
  maxima and maximizers on compact parameter domains matters.
* **Y. Lin, R. Martin and M. Yang (2019)**, [On optimal designs for
  nonregular models](https://arxiv.org/abs/1802.10024).
  [Publication record](https://github.com/Ryanna-github/stateacher/blob/7e5db3260c29669a61c90dc5b7610c265ea0fcd9/Data/NCSU-DS/NCSU-DS-Ryan-Martin.md)
  checked. Read next for Hellinger information. Compare directional
  expansions from one base law with the pairwise bounds between two
  varying laws needed for local covering. The exact hypotheses and
  normalization still need checking.
* **Y. Shimizu and T. Otsu**, [Optimal testing in a class of nonregular
  models](https://arxiv.org/abs/2403.16413v2).
  The [version 2 abstract](https://github.com/ehijano/rss_fetch/blob/c7aa981b0ee6796e2bf6b46cc46780b1b76e4246/rss_data/econ.EM/2025-10-06_econ.EM.xml)
  describes a limit experiment for parameter-dependent support and
  inversion of two-sided tests. Its optimality claim concerns power.
  Uniform coverage across changing exponents is a separate question.

**Open comparison.** The [earlier pivot report](2026-12-03-asymp-pivot-report.md#non-uniformity-and-the-two-boundary-regimes)
already identifies the inverse-logarithmic window and the failure of
regular Wald coverage in the held-shape power-beta model. For external
work, check whether the true exponent may vary with sample size on both
sides of two, whether it is known to the estimator, which normalization
is used, and whether the conclusion is about likelihood ratios, a
particular root, a global maximizer or coverage. A fixed-shape CLT with
a shape-dependent constant cannot establish that result alone. This
limited search did not verify a corresponding drifting-exponent theorem.
No priority claim follows.

## From metric geometry to testing

* **A. Theertha Suresh (2021)**, [Robust hypothesis testing and
  distribution estimation in Hellinger distance](https://proceedings.mlr.press/v130/theertha-suresh21a.html).
  [Proceedings PDF](https://github.com/mlresearch/v130/blob/e52e6a2aea4760e5679714fd6fc86fa956c25a2c/theertha-suresh21a/theertha-suresh21a.pdf)
  checked, especially Theorem 1 and its proof. Given fixed candidate
  densities $p,q$, the test averages $(p-q)/(p+q)$ under an unknown
  sampling law. With a sufficiently large fixed ratio between distances
  to the candidates, the sample requirement is of order
  $H^{-2}(P,Q)\log(1/\delta)$ for error $\delta$. This is a useful
  building block. A confidence set over a continuum additionally
  requires simultaneous control of competitors and a measurable rule.
* **Z. Jia, Y. Polyanskiy and Y. Wu (2023)**, [Entropic
  characterization of optimal rates for learning Gaussian mixtures](https://proceedings.mlr.press/v195/jia23a.html).
  [Proceedings PDF](https://github.com/mlresearch/v195/blob/4990d15dd6d29c2f937121aacc8acffceebc6270/jia23a/jia23a.pdf)
  checked, especially Theorem 1 and the proof of Corollary 11.
  They separate the Le Cam–Birgé upper bound using local Hellinger
  entropy from a Fano lower bound using KL comparison. The latter
  deserves special attention here. Deleting support of positive
  probability can make one directed KL infinite at arbitrarily small
  Hellinger distance. For a first lower bound use a pair of laws and
  their product affinity instead.
* **Further foundations.** The preceding paper identifies Le Cam (1973),
  *Convergence of estimates under dimensionality restrictions*, and
  Birgé (1983), [Approximation dans les espaces métriques et théorie de
  l'estimation](https://doi.org/10.1007/BF00532480), as antecedents.
  Compare also Baraud and Birgé, [Rho-estimators revisited](https://arxiv.org/abs/1605.05051)
  ([preprint record](https://github.com/ChanChiChoi/tiny-crawler/blob/9efbc9e5255a669847b1b6a35e0c60d6df0914ec/paperMeta4arxiv_byArchive/arxiv-stat-2016.txt)).
  These are reading leads. Check the entropy condition, estimator,
  constants and measurable-selection conventions before importing a
  theorem.

**Access limits.** This pass searched accessible GitHub archives,
including PMLR proceedings, arXiv metadata and abstracts, and consulted
the linked repository audits. Direct arXiv, journal, DOI and scholarly
index requests were blocked in this environment. Full-text checks in
this pass are limited to the two PMLR papers indicated above.
