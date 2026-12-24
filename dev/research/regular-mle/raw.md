# Which charts admit raw selectors?

[Settings](raw_summary.md) · [Row data](raw_table.csv) · [Filterable table](raw_table.html) · [Lean transfer](lean-plan.md#raw-kernels)

A row is a family, held mask and point stratum. This is a **written sufficient-condition audit for the two uniform bounds**. The generic transfer is Lean-checked. The o-minimal arguments and family assignments here are written mathematics. The audit does not promote any row to a verified Gaussian law.

Of the 422 regular or nonsmooth-DQM rows, 403 in 80 families admit the selector route below. These comprise all 375 continuous-observation rows and 28 of 47 count rows. Of the 403, 227 have at least two continuous coordinates. The increase from 287 by 116 measures reuse of a proof. The original local expansions already had other proofs.

| Sufficient argument | Rows | Cumulative |
|---|---:|---:|
| Real exponential field with fixed carriers | 351 | 351 |
| Finite observation cell | 13 | 364 |
| Restricted analytic Student CDF | 9 | 373 |
| Pfaffian functions | 30 | 403 |
| Smooth envelope without selectors | 19 | 422 |

If minimizing external theorems matters, stop after 364 and use existing smooth bounds for the other 58.

## Common proof

1. Work in the local ambient coordinates of [applications](applications.md). The [segment calculations](rays.md) and [energy test](strict.md#1-what-energy-detects) give strict differentiability and local pairwise Lipschitz control. For smooth and marginal cases use the common gradient envelope, bounding the derivative of the marginal root by the fiber norm of the joint gradient. Subtract the baseline and true derivative. Normalized roots themselves can serve as raw kernels.
2. Use continuous parameter sections on one common full-measure observation set. Use zero extension at moving thin edges and matching values at joins. A fixed positive observation factor cancels from maximization of absolute increments. Derivatives of definable formulas at truth are definable by limits, choosing zero where missing. Choose the lexicographically first maximizer of the absolute remainder increment on each compact translated ball. Its graph is definable including center and radius. Uniform finiteness bounds the number of intervals and points of each strict coordinate superlevel uniformly also in the level, as in [FewLevels](../../lean/Asymptotics/Intrinsic/Selector.lean). Restricting intervals to integer observations preserves the bound. On finite designs the number of observations suffices.
3. Span the baseline, raw derivative directions and fitted tangent in a fixed space. In an orthonormal basis the integrated squared evaluation norm equals the dimension. Choose consistent versions by removing one null set for the finitely many linear dependencies. Keep the raw identities on that common domain. Work in the larger raw chart before smooth reported-coordinate restrictions such as SGED mean and width conversions. This avoids requiring tame formulas for those conversions.
4. At full rank after [guards](rank.md), strict differentiability of the normalized chart gives a local inverse Lipschitz bound and flat secants. On a small open patch the projected map fills a neighborhood by the strict inverse theorem. Apply [cancellation](strict.md#normalization-and-projection-by-cancellation). Ambient bounds restrict to constraints even when filling fails. For a larger trial set one must separately exclude distant branches approaching in Hellinger distance or cover them too.

## Additional selectors

**Elementary and finite.** The 287 L, P, B, J, W and Q rows use powers, removable limits and unique monotone inverses in the exponential field. For E use the [statistics table](applications.md#e-natural-exponential-charts) after removing fixed carriers. In single-coordinate CMP use either $k$ or $\log(k!)$ as the sole statistic. The latter is nondecreasing on nonnegative integers. Pull the interval bound back through it, including the tie at zero and one. With fixed size, negative binomial similarly leaves only $k$. Fixed binomial, CMB and beta-binomial designs use finite cells. Ordinary Student roots (lst, std, ht) admit the power kernel with gamma ratio removed. Folded normal uses a finite sum and discrete Weibull uses adjacent survival differences, treating the zero bin separately.

**Skew Student.** On a small compact box with $\nu>0$ the absolute CDF argument is bounded by $|\alpha|\sqrt{\nu+1}$ over the entire observation line. On compact rectangles with $d>0$,
$$
 T_d(t)=\tfrac12+t\,c(d)\int_0^1(1+t^2v^2/d)^{-(d+1)/2}\,dv
$$
is jointly real analytic. The normalizing gamma ratio is analytic there. Locally the integrand has a common complex neighborhood by compactness in $v$ and positivity of the real base. Restrict to a slightly larger compact rectangle and rescale. The real field with restricted analytic functions and exponential thus suffices even for free degrees of freedom.

**Pfaffian cases.** Use Speissegger, *The Pfaffian closure of an o-minimal structure* (1999), over the real exponential field. A Gaussian CDF is a primitive of the definable Gaussian density. This covers sn, Gaussian bin differences in dnorm, Gaussian CDF differences for uniform smoothing in bhatt and an exponential times a shifted Gaussian CDF by completing the square in emg. Fixed-shape dgamma uses two values of a single primitive of $t^{a-1}e^{-t}/\Gamma(a)$ on $t>0$, with zero value at zero. For nig let $Y=K_1(t)>0$ on $t>0$. The modified Bessel equation gives
$$
 u=Y'/Y,\qquad u'=1+t^{-2}-u/t-u^2,\qquad Y'=uY.
$$
Adjoin $1/t$, then $u$, then $Y$ as a triangular Pfaffian chain. The NIG argument $\alpha\sqrt{\delta^2+(x-\mu)^2}$ stays positive. This uses fixed order only.

## The remaining nineteen

| Family and masks | Rows | Why retain the envelope |
|---|---:|---|
| CMP joint | 1 | Two statistics vary |
| Discrete gamma with free shape | 2 | A fixed primitive no longer suffices |
| Negative binomial with free size | 2 | Gamma ratios at unbounded counts |
| Beta-negative-binomial | 7 | Gamma ratios and separate label symmetries |
| Yule–Simon | 1 | Gamma ratios |
| Poisson–inverse Gaussian | 3 | Count-dependent Bessel order |
| Skellam | 3 | Count-dependent Bessel order |

Short selectors might still exist. Ten rows are scalar, leaving nine multidimensional. All nineteen have the same alternative. For a continuously differentiable root with gradient dominated by an $L^2$ envelope put
$$
 B_R(x)=\sup_{\|h\|\le R}\|\nabla w_h(x)-\nabla w_0(x)\|.
$$
Dominated convergence gives $\|B_R\|_2=o(1)$. The mean value inequality for the remainder gives a global envelope $R B_R$ and cell width $\delta B_R$ for centers in the ball. Double the width using a cell representative for external centers. The [E, D and M estimates](applications.md) give domination. The [shared Lean theorem](lean-plan.md#two-routes-to-raw-oscillation) now takes raw oscillation. In fact the smooth route only needs one fixed square-integrable Lipschitz envelope and pointwise differentiability at the truth. The 19 family-specific estimates are still written arguments.

## Estimator boundary

Of 403 selector rows the screen marks 347 interior candidates, 32 local only, 12 interior and bound, 9 bound only and 3 within cell. All 19 alternatives are interior candidates. Keep [law consistency](windows.md), comparison, existence, score assumptions, measurability and local coverage separate. The 627 X rows lie outside this regular pass. See [global verdicts](../asymptotics-coverage/global.csv) for their actual scope.

Run python3 raw_table.py --check here after python3 inventory.py --check. Omit the flag to regenerate. [Group names](raw_groups.txt) follow the initial table. The script checks keys and bookkeeping against the local, global, regular and window inventories.
