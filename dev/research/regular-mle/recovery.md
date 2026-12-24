# When does consistency of the law recover the local chart?

[Raw table with recovery filter](raw_table.html) · [CSV](raw_table.csv) · [Closure chapters](../law-closure/README.md) · [Local geometry](strict.md#2-intrinsic-geometry)

This is a written pointwise audit using the existing subsequence classifications. Work within **one family and one fitted mask**, respecting holds, domain restrictions and the [rank guards](rank.md). Take ordinary compatible truths. The target is coverage of a Hellinger neighborhood by the designated local chart. A constrained patch can have coverage without filling its tangent space. No family claim here has been added to Lean.

## The useful implication

Write $P$ for the truth. Let $U$ be any sufficiently small parameter neighborhood in the designated patch. Call a fitted law bad if it has **no** representative in $U$. The following are equivalent for real observations, including integer data.

1. Every sequence of fitted laws converging weakly to $P$ eventually has a representative in $U$.
2. There are finitely many continuity points $t_j$ of the true CDF and $\epsilon>0$ such that
   $\max_j |F_Q(t_j)-F_P(t_j)|<\epsilon$ implies $Q$ has a representative in $U$.

Indeed (2) implies (1). For the converse enumerate a countable dense set of continuity points. If (2) fails, choose a bad law matching the first $n$ cuts to within $1/n$. Monotonicity and approximation from both sides give convergence at every continuity point, hence weak convergence. This contradicts (1).

In particular (1) gives the Hellinger cover in [StrictChart](../../lean/Asymptotics/Intrinsic/Graph.lean#L150), because each CDF difference is at most total variation, which is at most $H$ in our convention. For direct coverage alone one can replace weak convergence in (1) by Hellinger convergence and use the sequential criterion in that metric. Weak convergence is convenient because the existing closure proofs classify just such sequences. For the Hellinger closure of the fitted model the same local conclusion holds if a smaller patch has compact image inside the designated chart, by approximating closure laws and taking limits. This last statement concerns laws only.

**How to check (1).** Start with any bad sequence. Read the closure chapter as a classification of paths, extracting subsequences in the extended coordinates. Rule out every escaping path whose limiting law could equal $P$. On a convergent finite path identify the limiting coordinates, allowing exact symmetries that preserve the fitted mask. A symmetry must carry the nearby laws back into the chosen patch, not just match at the truth. If the sequence itself converges in coordinates modulo that symmetry, the stronger reported-coordinate conclusion follows after relabeling. A list of distinct closure laws without the corresponding path analysis would not suffice.

## A quantitative consequence

See the [intrinsic equivalence and stress tests](diagnostics.md) for the exact assumptions, and the [empirical CDF restriction](cdf-fit.md) for the statistical use.

At a full-rank regular truth the cuts can be chosen so that for some finite $C$ and **every** fitted law in this model
$$
 H(P,Q)\le C\max_j|F_Q(t_j)-F_P(t_j)|\le C H(P,Q).
$$
The constants and cuts may depend on the truth and mask. The claim is anchored at $P$, with no uniform bound over changing truths.

For a $d$-dimensional open ambient chart, let $A$ be the injective derivative of the doubled root. The density derivative in direction $u$ is $\sqrt p\,Au$ in $L^1$ by factoring the difference of squares. On $\{p=0\}$ the root derivative vanishes by two-sided differentiability and nonnegativity (use positive and negative difference quotients). Thus no nonzero $u$ annihilates the density derivative. Its integrals over half-lines at continuity points determine this signed measure. The cut derivatives therefore span the dual, so choose $d$ independent ones. Differentiability and the least singular value give a local lower bound $c\|h\|$ on the maximum cut difference, while $H\le C'\|h\|$. Restrict this estimate to feasible points. Add the finitely many separating cuts from (2) for this patch. Outside it use $H\le\sqrt2$ and the fixed cut gap. The number of extra cuts is unspecified. This argument gives an alternative to checking all remote likelihood ratios for **geometric separation**. A likelihood maximizer still needs a consistency argument.

## Audit

| Closure proof | Ordinary recovery, viable | Exchange | Size one | Local fit only |
|---|---:|---:|---:|---:|
| [Elementary](../law-closure/elementary.md) | 78 | 0 | 0 | 0 |
| [Gamma and grouped](../law-closure/gamma.md) | 43 | 0 | 0 | 0 |
| [Shape](../law-closure/shapes.md) | 109 | 0 | 0 | 0 |
| [GB2](../law-closure/gb2.md) | 57 | 0 | 0 | 20 |
| [Mixtures](../law-closure/mixtures.md) | 38 | 0 | 0 | 1 |
| [Count laws](../law-closure/counts.md) | 22 | 2 | 3 | 0 |
| [Beta transforms](../law-closure/beta.md) | 38 | 0 | 0 | 11 |
| **Total** | **385** | **2** | **3** | **32** |

The last column also has ordinary local geometry. It is separated because ordinary global likelihood is unbounded. The 385 include 12 interior-and-bound and 9 bound-only screens. The 627 X rows are outside this audit. Counts are generated by joining the [slice index](../law-closure/slices.csv) to the [regular ledger](coverage.csv) on family, held and free, then treating the exceptional masks below explicitly in raw_table.py. The script checks bookkeeping only.

### Ordinary paths

* **Elementary.** Fixed affine kernels recover location and positive scale by two quantiles, also after a fixed monotone transform at an ordinary truth. Double Pareto needs both log tails. Losing one gives a one-sided law. Direct or inverse exponential-excess limits at infinite shape have exponential or inverse-exponential kernels, distinguishable by the tail or behavior at zero. For GEV and GPD the ratio of the second to first quantile derivative in the base coordinate gives shape. Divergent shape gives only collapse under tightness. The Fréchet Gumbel limit has full support. A triangle is identified by its support and mode. The count laws use masses or the characteristic function argument of the chapter.
* **Gamma.** Escaping ordinary gamma and its fixed transforms give collapse or loss of tightness. For transformed gamma, powers and Pareto limits have a finite boundary away from zero, and lognormal has distinct log tails. For Prentice coordinates the lognormal limit as $Q\to0$ is the chart itself. The standardized log-gamma convergence forces the location and scale to their true values. Sign and tail orders distinguish nonzero shape. For grouped gamma and normal the escaping latent paths give at most two adjacent cells. Two bin CDFs identify the normal. Equal gamma bin integrals would force a zero of the density difference in every bin, impossible for a nonzero log ratio $a+b\log x+cx$. Discrete Weibull uses survivals at one and two. Discrete Laplace has fixed location.
* **Shapes.** The common radial compactification separates half laws by support, uniforms by boundedness, and Student limits at two and infinity by tail order. At a finite ordinary two-piece law the mode, side masses and side penalties recover the radial chart and hence the reported coordinates. This step uses the finite limiting chart, without assuming convergence of moments under weak convergence. For slant models infinite slant loses one side, finite slant is identified by the two tail coefficients or Gaussian decay rates. Huber escape gives normal or Laplace, distinguishable by the finite join. Tukey's uniform alias at one and two is outside the regular shape range below one half. Small-shape collapse arguments apply as in the chapter.
* **GB2.** At finite threshold, write $y=x-\mu$. The support fixes $\mu$. The leading contact power $p/t-1$, the first correction of order $y^{1/t}$ with nonzero coefficient, and the tail exponent $q/t$ determine $p,t,q$, then the correction coefficient determines scale. Gamma powers, inverse gamma powers and lognormal differ at a tail or at contact. A bounded power has a finite upper endpoint and a double Pareto has a kink. The subtle [shifted Pareto alias](../law-closure/gb2.md#finite-threshold-limits) requires a free threshold and contact exponent $p/t=1$, excluded by the moving-edge guard $p/t>2$. At threshold minus infinity the chapter gives affine log-ratio limits, with full support or a one-sided exponential, never an ordinary polynomial upper tail on a lower half-line. Tied shapes are covered by the separate tied-shape calculation.
* **Mixtures.** For fatigue, the escaping normal has full support and the half-atom mixture has an atom. At finite shape the endpoint and the coefficients of $\sqrt y,1/\sqrt y$ in the normal quantile identify the chart. The convolution multipliers are bounded on tight paths. Identify their finite limits by the third or fourth cumulant of the limiting law. Folded normal uses the nonnegative location convention. Inverse Gaussian and PIG escape gives atoms, Poisson or infinite-mean laws as applicable. NIG finite interior has two strictly positive exponential tail rates with the Bessel polynomial factor, excluding one-sided, Gaussian and zero-rate limits. The two rates give $\alpha,\beta$, and mean and variance then recover $\mu,\delta$. Gompertz limits at the exponential face and shifted Gompertz at zero shape are distinguished by the hazard and survival tail respectively.
* **Beta transforms.** A nonstandard beta has bounded support with no atoms. Extra gamma and normal limits are unbounded. Generalized beta has an important power ridge when the upper shape is one. The escaping power and exponential log-distance representations require both lower shape and power free. On precisely those masks the rank guard excludes upper shape one. With one factor held the product identifies the other. Other gamma log-distances have an extra polynomial tail factor in log distance. Kumaraswamy escapes give atoms or pairs. For exponentiated and power generalized Weibull the extra limits have a distinctive support endpoint or tail order, as detailed in the chapter.
* **Counts.** At fixed nondegenerate design use positive mass ratios for binomial and CMB, and the first two normalized factorial moments for beta-binomial of size at least two. At size one a fixed design and a single free shape or probability need only the success mass. Geometric, negative binomial and CMP have explicitly invertible first ratios at regular truths. Beta-negative-binomial is treated below.

### Two exchange rows

For beta-negative-binomial write $(r,a,b)$ for size, alpha and beta. From the first four masses one knows three values of
$$
 R_k=(k+1)P(k+1)/P(k)=\frac{k^2+sk+v}{k+d},
 \quad s=r+b,\quad v=rb,\quad d=s+a.
$$
The three equations are linear in $(s,v,d)$. A homogeneous perturbation would give a degree-at-most-two polynomial
$(\Delta s\,k+\Delta v)(k+d)-\Delta d(k^2+sk+v)$
vanishing at three indices. At $-d$ the numerator is nonzero since $a>0$, forcing $\Delta d=0$, then both other coefficients vanish. Thus the solution depends continuously on the masses. Recover $a$ and the unordered roots. With either label held the other is determined. With both free (all free or alpha held), use the permutation placing the pair near the chosen truth. This preserves every nearby law and the holds. The diagonal is already excluded on those masks. Alternating the two labels gives a constant law with nonconvergent reported parameters.

### Three size-one rows

At an interior Bernoulli truth write $p_j=Q\{j\}$. Along a converging sequence of count laws $p_0,p_1$ stay positive and $p_2\to0$. Hence $p_2p_0/p_1^2\to0$. Size zero is impossible. For design $N\ge2$ this ratio is

* CMB with held finite dispersion $\nu$ and free probability: $((N-1)/(2N))^\nu$, bounded away from zero for that fixed $\nu$.
* Beta-binomial with one shape held and the other free: $(N-1)(a+1)(b+N-1)/(2Na(b+N-2))\ge1/4$.

Thus size one is eventually forced even with unbounded designs. Recover the probability, or the free shape from $a/(a+b)$. For random consistent fits the consequence is recovery in probability, or eventually almost surely under almost sure convergence. Free CMB dispersion would invalidate the uniform lower bound.

## Why rank alone cannot replace this audit

Take a fair three-cell law $p$ and independent zero-sum directions $u,v$. Near zero let $p_t=p+tu$. On a distant parameter component $t>2$ let $p_t=p+v/t$, scaling directions to keep positivity. The family is identifiable and the local derivative has full rank, yet $p_n\to p$ in Hellinger distance along the remote component. The local chart misses an entire direction. Conversely the exchange example above has remote labels but covers every nearby law. These are different questions.

The next reusable Lean step is the sequential cover implication followed by the existing strict inverse bound. Keep the common-version hypothesis for likelihoods. Equality of laws by itself cannot settle parameter-dependent null-set edits.
