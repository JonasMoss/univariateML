# Review of all-free beta-negative-binomial finiteness and search

Reviewed [finiteness](2026-12-13-bnbinom-finite.md) at `3f1859c73` and [scalar search](2026-12-13-bnbinom-search.md) at `30243f10c` for [#80](https://github.com/JonasMoss/univariateML/issues/80). I found no counterexample or proof gap that changes either theorem. This is a second pass by the author with a separately implemented local check. The global argument still relies on the universal trigamma inequality and the interval covers. The arithmetic checks use Arb through `python-flint==0.9.0`.

## Direct check of the stationary triples

The [new checker](2026-12-13-bnbinom-review-data/direct.py) uses the mass at zero and rising factorials for the four observed counts. It differentiates the mean log likelihood in the three original shapes by interval power series. It uses neither the eliminated scores nor the analytic Hessian from the earlier certificates. For each coordinate direction $e_i$ the linear and quadratic coefficients are $S_i$ and $H_{ii}/2$. Subtracting the two individual quadratic coefficients from the coefficient along $e_i+e_j$ gives $H_{ij}$.

The histogram has 87000 zeros, $k$ ones, 4000 eights and one count of 1000. Here are all the canonical triples in **size, beta, alpha** order. The code uses alpha first internally. Each coordinate is within $10^{-7}$ of the entry and the last column is rounded to the nearest $10^{-9}$ in mean log likelihood relative to the optimized NB face.

| $k$ | Type | Size | Beta | Alpha | Excess |
|---:|---|---:|---:|---:|---:|
| 8000 | Seam maximum | 0.35428664 | 0.35428664 | 1.07183950 | 0.000445422 |
| 8000 | Saddle | 0.09369907 | 3.81367128 | 1.72044806 | −0.000476598 |
| 8000 | Global maximum | 0.06519288 | 113.53214370 | 19.1012007 | 0.000784533 |
| 9000 | Global maximum | 0.38634201 | 0.38634201 | 1.15461393 | 0.002936207 |
| 9000 | Saddle | 0.08778652 | 9.26027285 | 2.88227732 | 0.000730471 |
| 9000 | Off-seam maximum | 0.07426676 | 69.64957061 | 13.48941237 | 0.000996379 |

For each proposed center $z$, let $B$ be the closed cube of radius $2^{-80}$ and $\mathcal H$ the interval Hessian throughout $B$. The leading minors have signs $-,+,-$ at the maxima and $-,+,+$ at the saddles. The determinant test excludes singularity for every enclosed matrix. The interval solve places $z-\mathcal H^{-1}S(z)$ strictly inside $B$. For existence, replace the matrix by the average Hessian along the segment from $z$ to a variable point in $B$. The resulting continuous self-map has a fixed point by Brouwer, necessarily a score zero by the segment identity. Two distinct zeros would give a singular average Hessian along their joining segment. Symmetry therefore certifies the exact seam in swap-invariant cubes.

The NB face check uses the derivative of the rising-factorial profile at both ends of a bracket of radius $2^{-92}$ and the [NB uniqueness theorem](../../../univariateML-cpp/include/cppunivariate/distributions/nbinom/README.md#existence-and-uniqueness-proof). Both histograms are overdispersed. All comparisons omit the same sample factorials. The 9000 saddle is above the best face, so a score root above every escape proves attainment but does not identify the maximizer. Exhaustiveness and the global labels in the table also use the [search cover](2026-12-13-bnbinom-search.md#two-complete-integer-examples).

## Checks on the finiteness proof

* **Projection.** Profiling alpha uses strict negative curvature at its conditional score zero. At an accumulation point of largest size, a vanishing profiled beta curvature forces the profiled Hessian determinant to be strictly negative. Otherwise the local graph and the analytic identity theorem continue stationary points past that size. This requires the full labeled quadrant. Restricting to the half-plane first could stop the continuation at the seam.
* **Compactness.** At the zero corner the first two scaled equations force equal positive limits $k=l$, with $w=k^2/(1+k)$. Substitution in the last equation leaves a discrepancy $k^2/((1+k)(1+2k))$. At the NB face, in the notation of the proof, the count-ratio contribution to $\ell_t$ at $\lambda=m$ is $(E[X(X-1)]/2-m^2)/(1+ms)$. Adding the zero-mass contribution gives exactly $(V-m-m^2s)/(2(1+ms))$. The irrationality step uses rational empirical moments and tail proportions. It need not hold for arbitrary real weights.
* **Equal dispersion.** At the Poisson corner one needs a Taylor bound on the derivative. The smooth integral formula supplies it uniformly in the direction, including both endpoints. With $V=m$, Cauchy–Schwarz applied to $\sqrt X$ and $\sqrt X(X-1)$ gives the required factorial-moment bound. The negative linear term in $\ell_h$ dominates both the quadratic remainder and the displacement term since $\lambda-m=O(h)$.
* **Trigamma bound.** The small-alpha comparison follows from the monotone ratio with a digamma increment. The bounded-shape Jensen step averages $(C+j)/(b+j)$ with weights proportional to $w_j/(C+j)$. The rectangle ratio in the interval bound is monotone by integrating in the varying length last. In the large-shape proof the comparison is at fixed digamma difference, followed by Jensen in the random digamma difference. Both expectations used for cancellation follow from the last two equations of (1). The unused first equation is what makes the stronger two-score statement available. I checked the removable limits, powers of the common denominator in the polynomial tests, and the unbounded tails separately.

## Checks on the search and the weighted tie

* On $E_1=0$, $(E_1)_a=P(a+r)-P(a)<0$. At $F=0$ the sign of the derivative of $F_b$ follows from the two-score inequality, even if the remaining residual is nonzero. Since $F_b$ starts negative, zeros can only cross upward. For the rescaled equation $G=CF-uE_1$ the derivative along $E_1=0$ is $\det Y_z/(E_1)_a$. The extra segment test in the checker is essential when the predicted root has $r>b$.
* For an implicit root on the seam the derivative signs are taken on the analytic extension. The canonical side follows from $F_b'(r_*)(1-r_*')>0$ at the seam. The first band then contains a positive residual immediately to the right of the seam, while the last band has a negative residual immediately to the left of its maximum. There must be a middle crossing, and the strict orientations preclude additional roots. The two independent saddle boxes above also supply existence directly.
* The arbitrary-sample search bounds yield finite covers and upper counts in the presence of multiple zeros. A nonzero higher derivative on an interval does not supply existence of a root there. The simple-root promise and strict height comparison in the search report matter.
* At the two endpoint weights the **same** seam witness beats all faces. For any fixed face the total difference minus $0.0004$ times total weight is affine, so the margin persists between endpoints. Local uniqueness near a sole seam winner and uniform confinement of all winners make sole victory persist nearby. The first winning weight therefore gives two or more distinct laws. This does not identify the other winner with a continuation of the off-seam endpoint mode, or determine the number of winners at the tie. Clearing denominators is valid for rational weights. The limiting statement for irrational weights uses one-sided convergents and the Lipschitz bound for the total optimum before replication.

## Reproduction

Run from the repository root with assertions enabled.

~~~sh
p=dev/research/evaluations/2026-12-13-bnbinom
nice -n 10 python3 "$p-finite-data/check.py"
nice -n 10 python3 "$p-swap-data/modes.py"
nice -n 10 python3 "$p-search-data/roots.py"
nice -n 10 python3 "$p-search-data/weights.py"
nice -n 10 python3 "$p-review-data/direct.py"
~~~

The original covers reproduced 5890, 7473 and 10406 boxes for the three trigamma bounds, 27 seam intervals per histogram, 659 and 637 main intervals, and 256 weight intervals. The direct check uses 192 bits.

Two sensitivity runs used temporary variants of the published checkers. Shifting the polygamma recurrence by five instead of four, splitting the recursive boxes at four ninths of each interval and using 192 bits gave 6808, 8498 and 10421 boxes. Using `arb(2).zeta(t)` for trigamma at 132 bits and initial right endpoints $2/3,1,3,6,11,20,36,71,148,273,563,1099,2048$ gave 658 and 631 main intervals with the same crossing signs. These variations reuse the original covering logic.
