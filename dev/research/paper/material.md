# Material for the existence paper

Results, examples and literature findings for the
[existence paper](../../roadmap/2026-11-02-ml-difficulties-paper.md) (#175),
in the order of its outline. The note holds only what no dossier, atlas row or
retained note states. Current family results are in the
[existence atlas](../existence-atlas/overview.md) and take precedence.

**Status.** *Proved*: the argument is given or linked. *Certified*:
inequalities on one sample, conditional on computed comparisons.
*Numerical*: an optimization or simulation. **Literature** entries record what
was read by 8 November 2026. "Not located" is a search result, not a claim of
novelty.

## 1. Introduction

Two worked cases carry the argument.

- **Negative binomial and Poisson.** With a positive mean, comparing the variance
  (divisor $n$) with the mean decides existence completely
  ([dossier](../../../univariateML-cpp/include/cppunivariate/distributions/nbinom/README.md#existence-and-uniqueness-proof)).
- **Student and normal.** The inward slope at the normal is $n(K-3)/4$, with $K$
  the sample kurtosis. $K>3$ excludes the normal. $K\le3$ does not select it: 30
  equally spaced points on $[-10^{-4},10^{-4}]$ and 10 on $[0.9999,1.0001]$ have
  $K=2.3333$, normal log likelihood $-23.278$ and $t_2$ log likelihood $54.072$
  (numerical, in the C++ `std` tests). By continuity such samples form an open set.

A statement about existence therefore concerns a family together with its fitting
domain and its held coefficients. Three questions stay separate: whether a path
to a limit exists, whether that limit wins on this sample, and whether the
computation established the comparison.

## 2. Closure and outcome set

The general theory, with gap, excess and deficit, is in
[relaxed-likelihood.tex](../relaxed-likelihood.tex). The atlas uses the
following version for an arbitrary compactification.

### Likelihood closure lemma

Let $K$ be compact and metrizable, $\Theta\subset K$ dense, and $L_x$ upper
semicontinuous on $\Theta$ with values in $[0,\infty]$. Let $L_x^*$ be its upper
semicontinuous envelope on $K$. Then
$$\sup_\Theta L_x=\max_K L_x^* .$$
If the maximum is finite and attained only outside $\Theta$, every maximizing
sequence has a subsequence converging to a maximizing boundary point.

*Proof.* The envelope equals $L_x$ on $\Theta$ by upper semicontinuity. No
envelope value exceeds $\sup_\Theta L_x$, and an upper semicontinuous function
attains its maximum on a compact set. A maximizing sequence has a convergent
subsequence, and upper semicontinuity makes its limit a maximizer. $\square$

Compactness of a set that eventually contains the sequence is enough. Two
warnings belong beside the lemma.

- The envelope is that of the **joint** likelihood. The limsup taken separately at
  each observation may combine incompatible paths.
- The lemma does not equate $L_x^*(z)$ with the likelihood of a limit law. That
  needs a separate argument, above all at support endpoints.

### The likelihood at a face can differ from the limit density

Take the Fernández–Steel skew $t$ with mean and standard deviation held, let one
half-width shrink and hold $\nu$. Each observation at the half-$t$ endpoint
carries the factor $(1+\rho^2)^{-(\nu+1)/2}$ relative to the closed half-$t$
density, where
$$h_\nu=\frac{\Gamma((\nu-1)/2)}{\sqrt\pi\,\Gamma(\nu/2)},\qquad
v=\frac1{\nu-2}-h_\nu^2,\qquad \rho=\frac{h_\nu}{2(\nu-2)v}.$$
The factor is $0.6042$ at $\nu=3$. At the joint normal corner it is
$e^{-\rho_N^2/2}=0.5474$ with $\rho_N=\sqrt{2/\pi}/\{2(1-2/\pi)\}$. With $\nu$
free the full endpoint density is reachable at finite $\nu$. For the Azzalini skew
$t$, a location held at the endpoint halves the density of each tied observation,
while a free location does not. Proved in the
[skew theory report](../evaluations/2026-11-07-skew-theory-report.md).
Literature: not located (Schoups and Vrugt 2010, Appendix A, read).

## 3. Geometry of the boundary

### Lomax near the exponential

The [Lomax dossier](../../../univariateML-cpp/include/cppunivariate/distributions/lomax/README.md)
proves that a finite MLE exists exactly when $\psi(u)\le0$ for some
$0<u<\bar u$, where $\psi(u)=n^{-1}\sum_i\log(e^{-u}+uy_i)$ and $y_i=x_i/\bar x$.
Put $c^2=n^{-1}\sum_i(y_i-1)^2$ and $\gamma=n^{-1}\sum_i(y_i-1)^3$. The dossier
lacks the next four statements.

1. **Expansion** (proved). As $u\to0$,
   $\psi(u)=\tfrac12(1-c^2)u^2+\tfrac16(2\gamma-1)u^3+O(u^4)$. Hence the MLE exists
   when $c>1$, and also when $c=1$ and $\gamma<1/2$. *Proof.* With
   $\delta_i=y_i-1$, write $e^{-u}+uy_i=1+z_i$ where
   $z_i=u\delta_i+u^2/2-u^3/6+O(u^4)$. Expand $\log(1+z_i)$ and average, using
   $\sum_i\delta_i=0$. $\square$
2. **A failing variance rule on an open set** (proved). Let
   $k=\lfloor n/2\rfloor\ge1$ observations equal $\varepsilon<1$ and the other
   $n-k$ equal 1. Then $c<1$ for every $\varepsilon\in(0,1)$, and the MLE exists
   for small $\varepsilon$. *Proof.* With $w=k/n\le1/2$,
   $c^2=w(1-w)(1-\varepsilon)^2/(1-w+w\varepsilon)^2<1$. As $\varepsilon\to0$,
   $\psi(u)\to-wu+(1-w)\log\{e^{-u}+u/(1-w)\}$, which is negative for large $u$.
   Continuity of $c$ and $\psi(u)$ in the data gives an open set of samples, which
   has positive probability under every exponential and Lomax law. $\square$
3. **Monotonicity** (proved). Since $y\mapsto\log(e^{-u}+uy)$ is concave, a
   mean-preserving spread lowers $\psi$ and cannot destroy existence. For a pair,
   the MLE exists when the larger observation exceeds $28.809$ times the smaller.
   The constant is numerical. Two exponential observations meet the condition with
   probability $0.0671$.
4. **How often the rule errs** (numerical, $10^4$ samples per setting). The rule
   "no MLE when $c<1$" was wrong for 7.0% of exponential pairs, up to 31% of Lomax
   pairs with $\kappa=0.5$, at most 1.1% of samples of size 3 or 5, and none of
   size 20 or 50.

| Sample | $c$ | $\min\psi$ | Gain over exponential |
|---|---:|---:|---:|
| $(1,100)$ | 0.9802 | $-0.214$ | 0.5901 |
| $(0.001,4,6)$ | 0.7481 | $-0.386$ | 1.3383 |
| $(0.001,1,2)$ | 0.8158 | $-0.183$ | 0.6524 |
| $(1,29)$ | 0.9333 | $-5.1\times10^{-4}$ | 0.0019 |
| $(1,1,1,12,12)$ | 0.9979 | $-5.5\times10^{-6}$ | $1.9\times10^{-4}$ |
| $(1,10)$ | 0.8182 | none negative | no MLE |

Literature: del Castillo and Daoudi (2009) prove existence for $c>1$ and
conjecture on p. 687 that the condition is necessary. The conjecture is false by
item 2. Grimshaw (1993) already noted that the generalized Pareto profile score
can have two zeros on the heavy-tailed side. The inverse Pareto results follow by
taking reciprocals.

### Slopes that are infinite or carry no information

- **Uniform face of the GED** (derived, checked numerically). For distinct
  observations put $R=(\max x-\min x)/2$ and $\eta=1/\nu$, and profile location and
  scale. Only the two extremes contribute at leading order:
  $$\ell_p=-n\log(2R)+n\eta\{\log\eta-\log(2/n)+\gamma_E-1\}+o(\eta).$$
  The inward slope is $-\infty$ on every such sample, so the uniform is always a
  strict local maximum. It wins on some samples, such as $(1,2,4,7)$, and loses on
  others.
- **Half-normal faces of the two-piece normal** (derived). Reopening the empty side
  with $r=\xi^{\mp2}$ changes the profile at rate $-n$. Every nonconstant sample
  therefore has a strict local maximum at both half-normal faces. A local
  optimizer that ends there has learned nothing about the global fit. The same
  slope holds at half-$t$ and half-GED faces with fixed shape.
- **Scale held in the GED** (derived by Stirling's formula in the
  [hold study](../evaluations/2026-10-29-p0-locscale.md)). With $k$ observations
  at the location and the standard deviation held, the likelihood still diverges
  as $\nu\to0$ when $k/n>1-A/B=0.13792$, where $A=\tfrac32\log3$ and
  $B=3\sqrt3/e$. With free location this covers every distinct sample of size
  2 to 7.

### Collapse: why the common bound is one

Suppose collapse at an atom of multiplicity $k$ gives
$\ell=\{c(n-k)-k\}\log\sigma+O(1)$. It diverges exactly when $c<k/(n-k)$. Over
all $n$ and $k<n/2$ the supremum of $k/(n-k)$ is 1 and is not attained, as
$n=2k+1$ shows. So $c\ge1$ is the weakest restriction that works for every sample
without a half atom (proved). It explains the fitted domains of Student, half-$t$,
Fréchet, GEV and Tukey lambda in the
[parameter rules](../../roadmap/2026-10-29-parameter-rules.md).

### Counts with extra zeros

The atlas states the zero-truncated and zero-inflated criteria as comparisons with
the Poisson face
([modifier atlas](../existence-atlas/modifier-overview.md)). These facts make
better examples. Proofs are in the
[ZINB report](../evaluations/2026-11-07-zinb-theory-report.md).

- For a zero-inflated Poisson fit with rate $\lambda_*$, put
  $C=\sum_i x_i(x_i-1)/2-\lambda_*\sum_i x_i/2$. $C>0$ proves a finite ZINB maximum.
- $(0,0,0,4)$ has variance 3 and mean 1 and no finite ZINB maximum. The variance
  rule of the ordinary negative binomial does not transfer.
- If the zero fraction is at most $e^{-\bar x}$, inflation is zero and the variance
  rule applies.

### Multiplicity

Exact ties and several maxima are in the dossiers of
[GPD](../../../univariateML-cpp/include/cppunivariate/distributions/gpd/README.md#joint-maxima-need-not-be-unique),
[paralogistic](../../../univariateML-cpp/include/cppunivariate/distributions/paralogis/README.md),
[beta negative binomial](../../../univariateML-cpp/include/cppunivariate/distributions/bnbinom/README.md),
[beta prime](../../../univariateML-cpp/include/cppunivariate/distributions/betapr/README.md#nonuniqueness-of-conditional-maxima),
[skew GED](../../../univariateML-cpp/include/cppunivariate/distributions/sged/README.md) and
[half-t](../../../univariateML-cpp/include/cppunivariate/distributions/ht/README.md).
Three examples are not there.

- **Skewing creates a mode** (numerical). Six observations in the `sstd` tests, with
  mean 0, $\nu=3$ and $\xi=10$ held, have scale maxima at $\log\sigma=3.7647$ and
  $5.8948$, with log likelihoods $-50.43$ and $-38.81$. At $\xi=1$ the scale score
  is strictly monotone.
- **One inflation, two explanations** (proved, exact tie by continuity). With 99
  zeros and one count of 10, size 10 and inflation $\pi$ held, the likelihood has
  two maxima in the probability. Their order changes near $\pi=0.7684$. The zeros
  come from the inflation or from a base law concentrated at zero.
- **Half-$t$ frequency** (numerical). 32 of 1200 heterogeneous samples had a
  multimodal shape profile. This is not a prevalence under one design.

## 4. What software does, and how to read its failures

- **A parameter cap undercounts escapes** (numerical, skew normal, $n=50$). An
  independent profile search finds infinite shape estimates in 31% and 64% of
  samples at true shape 5 and 10. A local optimizer that counts
  $|\hat\alpha|>100$ finds 9% and 39% on the same samples. Azzalini and
  Arellano-Valle (2013) report 13.9% and 34.5% with that rule. Many profiles
  have a finite local maximum, dip, and then climb to the half-normal face at rate
  $1/\alpha$. The authors' code was not available
  ([study](../evaluations/2026-10-29-sn.md)).
- **A tolerance proportional to $n$ is not an existence test** (certified, 65
  digits). The sample with 5000 zeros, 3958 ones, 4063 twos and 1979 fours has a
  unique ZINB maximum at $r=8108.24$. It beats the ZIP face by
  $4.67\times10^{-5}$ in total log likelihood. An allowance of $10^{-8}n$ reports
  ZIP. In $(\log r,-r\log p,\pi)$ the Hessian has condition number about
  $5\times10^8$.
- **A search range can remove the fit from view.** A Student grid ending at 1000
  missed a finite maximum near 2047
  ([seam report](../evaluations/2026-12-01-lst-seam-report.md)).
- **A failed line search can look like a fit.** On DAX returns in raw units, with
  standard deviation near $0.01$, the old Student optimizer failed at its first
  step. The wrapper returned the starting values as estimates
  ([report](../evaluations/2026-10-29-scaleq-report.md)).
- **Domains in other packages.** fGarch's `gedFit` and `sgedFit` ran `nlminb` with
  lower shape bound 0, where the likelihood is unbounded (source read 28 October
  2026). Renext's `flomax` refuses samples with $c<1$, although many have an MLE.
  Recheck versions before publication. Density defects in extraDistr and actuar
  are in the [upstream notes](../upstream/).

### Figures

The [scripts and figures](../failure-gallery/) cover ten failures. Rerun them
against the release used in the paper.

| Script | Shows | Caution for the caption |
|---|---|---|
| `fig01-dnormgamma.R` | Counts on two adjacent integers | With a fixed latent spread the escape probability tends to zero. At $\sigma=0.2$ it is still 99.9% at $n=1000$ |
| `fig02-bhatt.R` | Normal member with zero uniform width | $K>3$ makes the normal a local maximum only |
| `fig03-genbeta.R` | Escape to a shorter power law | |
| `fig04-tlambda.R` | $\ell=k\lambda\log2-n\log\lambda+O(1)$ | The fitted domain is $[-1,1]$ |
| `fig05-slash.R` | Half the sample tied, finite interior winner | |
| `fig06-ht.R` | Two shape maxima | |
| `fig07-sn.R` | Dip and climb to the half-normal | |
| `fig08-std.R` | Normal escape and collapse at a tie | |
| `fig09-spikes.R` | Pareto II, GPD and GED spikes | The GED panel uses 40 normal draws |
| `fig10-exp-pois.R` | Lomax gap and NB profile | $c>1$ is sufficient for a Lomax MLE and is not necessary |

## 5. Certified fitting

Certificates and stopping rules are described in
[work budgets](../../design/work-budgets.md) and the
[accuracy contract](../../design/accuracy-contract.md). The paper should keep
these distinctions.

- A certificate is a set of inequalities that imply the global outcome, together
  with the computed comparisons they need. Without outward rounding it is
  conditional on those comparisons. More digits corroborate a comparison and do
  not prove it.
- A tie stop means that the stated arithmetic cannot order two candidates. An
  exact tie needs its own proof.
- An exhausted budget says nothing about existence.

## 6. What an escape means statistically

- With a Poisson truth, the NB fit escapes in 61%, 56%, 52% and 51% of samples at
  $n=20,100,500,2000$, tending to one half. The simulations, the cusp of Burr at
  Pareto and the beta-binomial corner are in
  [relaxed-likelihood.tex](../relaxed-likelihood.tex). Tangent geometry is in
  [boundary-points.tex](../boundary-points.tex).
- **Small samples** (numerical, 100 samples per size). For normal data the
  Bhattacharjee fit selects its normal member in 21, 40 and 46 samples at
  $n=20,100,1000$. At $n=20$ it selects the uniform limit in 73.
- **A family can be well posed and still a poor default** (numerical). With a free
  tuning constant, Huber fits escape to the normal for 60 to 72% of normal samples
  at $n=20,100,1000$ ([hold study](../evaluations/2026-10-29-p0-locscale.md)). The
  package therefore requires the constant.

## 7. Open problems

**Sampford's 1955 conjecture.** Sampford left necessity of his endpoint conditions,
and uniqueness, for the two-parameter zero-truncated NB as conjectures. Known here
([report](../evaluations/2026-11-07-ztnb-conjecture-report.md)):

1. (Proved.) At a fixed positive mean, truncated NB laws decrease in convex order
   as size grows and dominate the truncated Poisson. If the positive counts lie
   below their fitted truncated Poisson in convex order, no finite-size maximum
   exists. This covers samples on two adjacent positive integers.
2. (Proved.) The curvature inequality that would settle the conjecture reduces to
   laws on $\{1,j,j+1\}$. For $h_r(x)=\sum_{i<x}i/(r+i)$ and
   $b_r(x)=\sum_{i<x}i/(r+i)^2$, with sums from $i=1$, the second-difference ratio
   $\Delta^2b_r/\Delta^2h_r=(r+x)^{-1}+(r+x+1)^{-1}-r^{-1}$ decreases in $x$.
   This gives a supporting plane through the three points.
3. (Numerical.) The remaining scalar inequality was positive at 1,012 points, with
   $j$ up to $1.8\times10^6$. It is unproved even for $j=2$.

A proof would give existence and uniqueness criteria for the truncated law, and
$C>0$ as the exact ZINB criterion when zeros are in excess. The atlas still lists
two distinct finite sizes as undecided. No later settlement was found.

Other open comparisons are listed as frontiers in the atlas.

## 8. Catalogue and literature

The catalogue is generated from the atlas. The table gives the literature status of
results that the paper might present as new. Search logs are in the
[first](../evaluations/2026-11-07-lit-check-report.md) and
[second](../evaluations/2026-11-08-showcase-lit-report.md) reports.

| Result | Status | Prior work found |
|---|---|---|
| NB exists iff $v>m$, unique | Proved in the dossier | Known. Brøns and Jensen (1988 preprint) read. Levin and Reeds (1977) not accessible. Wang (1996), abstract, reports a major problem in Aragón, Eberly and Eberly (1992). A separate [gap](../evaluations/2026-11-07-nb-proof-report.md) was found in the 1991 preprint |
| PIG exists iff $v>m$, unique | Lean | Not located. Willmot (1987) seen as metadata only; Carlson (2002) not retrieved |
| Kumaraswamy profile strictly concave | Proved in the dossier | Partly known. Jones (2009) gives the profile |
| Burr with scale held, unique | Lean | Partly known. Wingo (1983, 1993), abstracts only, treat modality and uniqueness |
| Fréchet with shape held exists iff $\lambda(n-k)>k$ | Lean | Not located. Bücher and Segers (2016), Lemma 2.1, holds the location. Smith (1985), Cheng and Iles (1987), and Hall and Wang (2005) not compared |
| GPD scalar profile | Proved in the dossier | Known. Grimshaw (1993), equation 2.1 |
| GPD tie of an interior fit and the uniform | Proved in the dossier | Partly known. Grimshaw treats several roots, not this tie |
| Truncated NB with probability held, unique size | Written proof | Not located |
| ZINB with free inflation and size or probability held | Written; not unique for some sizes with inflation held | Partly known. Haslett et al. (2022), Section 3.2; Ridout, Demétrio and Hinde (1998) |
| ZIP face score $C$ | Proved | Partly known. Ridout, Hinde and Demétrio (2001), abstract, give the score test |
| BNB swap of size and beta | Lean and written | Known as nonidentifiability: Ueki (2023), Section 2.2. Excluding the diagonal not located |
| Student with two shape maxima | Certified | Partly known. Fernández and Steel (1999), abstract, treat unbounded likelihood |
| One-observation paralogistic, SGED tie, beta-prime tie, three-point Student collapse | Dossiers | Not located |
| GED unbounded as $\nu\to0$ | Lean | Known. Tumlinson (2015) |
| Student escape to the normal | Lean criterion | Partly known. Hasannasab et al. (2021), Section 3, prove existence with location fixed |
| Several Cauchy location roots | Classical | Reeds (1985), abstract |

### Prior classifications

A search on 29 November 2026 (70 web searches) found no source that classifies
attainment, escapes and the full maximizing set by family and by which
parameters are held. NIST Dataplot is the closest catalogue.

| Family | Prior work | How it compares |
|---|---|---|
| GEV, all free | [Zhang and Shaby](https://arxiv.org/abs/2008.06400), Theorem 1.1 and Remark 1 | For true shape above $-1/2$, the local maximum is almost surely the unique global maximum on $-1/2<\xi<n-1$ once $n$ is large. The sample $(0,t^*,1,2-t^*)$ has two global fits on our domain $[-1,1]$. There is no contradiction: one of them is at $-1$. |
| Skew normal, location and scale held | [Martínez et al.](https://www.idescat.cat/sort/sort321/32.1.3.martinez-etal.pdf), Proposition 3 | Agrees: unique with residuals of both signs, escape in the skew with one sign |
| Lomax, all free | [Hołyński (2024)](https://repositum.tuwien.at/bitstream/20.500.12708/199484/1/Holynski%20Tomasz%20-%202024%20-%20Statistical%20inference%20based%20on%20empirical%20integral...pdf), section 4.5.5; [Nombebe et al.](https://www.mdpi.com/2079-3197/11/3/44) | Gives the profile and compares methods. The exact existence test and the sample with two global fits were not found. |
| Generalized gamma, all free | [Lawless (1980)](https://stat.cmu.edu/technometrics/80-89/VOL-22-03/v2203409.pdf), section 2 | Profiles at fixed shape and includes the normal limit. Joint ties were not found. |
| CMP | [Conditional CMP estimation](https://www.jstage.jst.go.jp/article/tqs/7/3/7_137/_pdf) | Proves uniqueness for another criterion, the conditional likelihood |
| Ex-Gaussian | [ExGUtils](https://www.frontiersin.org/journals/psychology/articles/10.3389/fpsyg.2018.00612/full) | Fitting methods only |
| Hypergeometric, sizes free | [Hodgson et al. (2024)](https://arxiv.org/abs/2402.14220) | Uses a prior and the marginal likelihood |
| Triangular, endpoints held | [Triangular and polygonal likelihood](https://arxiv.org/abs/1602.03692), section 1; [Hjort (2026)](https://arxiv.org/abs/2611.01030), section 2 | Agrees that the mode can be taken at an observation |
| Unknown shift | [Cheng and Iles (1983)](https://doi.org/10.1111/j.2517-6161.1983.tb01268.x), abstract | Early account of failed likelihood with a free threshold |

### Machine-checked prior work

A search on 29 November 2026 (Lean, Isabelle, Rocq, HOL Light, Metamath) found no
machine-checked classification like ours. Individual results exist. Only
public text and source were read; nothing was rebuilt.

- [Lumenary Scientia](https://scientia.lumenary.academy/en/math/lessons/statistics/):
  `bernoulli_mle`, the interior case of `binom` with size held. The page calls itself
  AI-drafted and awaiting human review.
- [Coretto (2026)](https://arxiv.org/abs/2609.04481): `normalLogLik_unbounded_above`
  for one observation, the constant-sample failure of `norm`, and consistency of the normal fit.
- [StatLean](https://github.com/StatLean/Stat-Lean): consistency and asymptotic
  normality, given a sample maximizer.
- [LMLExplore](https://github.com/LeanMachineLearning/LMLExplore): exponential-family
  lemmas that would imply several one-parameter fits.
- For comparison of methods: [KAPPA](https://arxiv.org/abs/2610.35596),
  [Statopia](https://arxiv.org/abs/2611.11110),
  [AutoformBot](https://arxiv.org/abs/2605.29955), the
  [Isabelle density compiler](https://isa-afp.org/entries/Density_Compiler.html) and
  [concentration inequalities in Rocq](https://drops.dagstuhl.de/entities/document/10.4230/LIPIcs.ITP.2025.21).

Recheck before a priority claim: Statopia's compiled `MLE` module, whose source was not
found; Lean Zulip and GitHub code search, which needed a login; and full
source searches of AFP, Rocq, HOL Light and Metamath.

### References not carried by a dossier

- Azzalini and Arellano-Valle (2013). *Journal of Statistical Planning and Inference* 143, 419–433.
- Bücher and Segers (2016). [arXiv:1511.07613v2](https://arxiv.org/abs/1511.07613).
- Cheng and Iles (1987). [doi:10.1111/j.2517-6161.1987.tb01430.x](https://doi.org/10.1111/j.2517-6161.1987.tb01430.x).
- Fernández and Steel (1999). [doi:10.1093/biomet/86.1.153](https://doi.org/10.1093/biomet/86.1.153).
- Hall and Wang (2005). [doi:10.1111/j.1467-9868.2005.00523.x](https://doi.org/10.1111/j.1467-9868.2005.00523.x).
- Hasannasab, Hertrich, Laus and Steidl (2021). [doi:10.1007/s11075-020-00959-w](https://doi.org/10.1007/s11075-020-00959-w).
- Haslett, Parnell, Hinde and de Andrade Moral (2022). doi:10.1111/insr.12479.
- Jones (2009). [doi:10.1016/j.stamet.2008.04.001](https://doi.org/10.1016/j.stamet.2008.04.001).
- Reeds (1985). [doi:10.1214/aos/1176349554](https://doi.org/10.1214/aos/1176349554).
- Ridout, Demétrio and Hinde (1998). International Biometric Conference, Cape Town.
- Ridout, Hinde and Demétrio (2001). [doi:10.1111/j.0006-341X.2001.00219.x](https://doi.org/10.1111/j.0006-341X.2001.00219.x).
- Sampford (1955). [doi:10.1093/biomet/42.1-2.58](https://doi.org/10.1093/biomet/42.1-2.58).
- Schoups and Vrugt (2010). [doi:10.1029/2009WR008933](https://doi.org/10.1029/2009WR008933).
- Smith (1985). [doi:10.1093/biomet/72.1.67](https://doi.org/10.1093/biomet/72.1.67).
- Ueki (2023). [doi:10.1080/02664763.2022.2064439](https://doi.org/10.1080/02664763.2022.2064439).
- Wang (1996). doi:10.1016/0167-7152(94)00259-2.
- Wingo (1983). [doi:10.1002/bimj.19830250109](https://doi.org/10.1002/bimj.19830250109). Wingo (1993). [doi:10.1016/0026-2714(93)90126-J](https://doi.org/10.1016/0026-2714(93)90126-J).
