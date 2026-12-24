# Screening ordinary fits for PointwiseChart.gaussian

[All 1,049 settings](settings.csv) · [41 Lean modules by source span](sources.csv) · [Compiler-checked target](../../../lean/Asymptotics/Intrinsic/PointwiseChart.lean) · [Assumptions](README.md)

This is a **written applicability screen** at the truths and under the guards of the original ledger. Rows count fitting regimes and truth strata, including held coordinates. A row can include a continuum of truths. None of the counts certify a family application in Lean.

| Original setting | Rows | Use of the theorem |
|---|---:|---|
| Interior candidate | 366 | Open chart at the indicated truth |
| Interior and bound | 12 | Open branch only. Keep the cone at equality |
| Within cell | 3 | Recover the size-one cell, then fit the continuous block |
| Bound only | 9 | Constrained limit |
| Local only | 32 | Global likelihood unbounded |
| X1–X6 | 627 | Outside the original regular pool |

This gives **378 open branches across 84 families**, or 381 including cell recovery. The 12 mixed rows are five skew Student, three GEV, two Fréchet and two Tukey lambda. Preserve the branch restrictions in `scope`. In particular there are 21 boundary branches counting the nine pure bounds. Of the 378, 306 pass the local [dominated C1 envelope screen](../pair/coverage.md), 30 only partially pass, and 42 are blocked. Five of the 306 also miss the old dimension cutoff, leaving 301 eligible under that screen. The 72 partial or blocked rows are opportunities to use weaker local hypotheses. The pointwise theorem has no dimension cutoff beyond finiteness. GED and SGED account for 28 of them.

## Obligations and scope

* Use the [application charts](../applications.md) and [rank tests](../rank.md) under every mask-specific restriction. On positive pieces the doubled-root derivative equals the ordinary score times the true root. Off support it vanishes by nonnegativity and two-sided differentiability. Omit fixed null points and true joins from pointwise differentiation. Require actual common density versions, including continuous extensions across moving thin edges and matched joins. On a small ball the sections are continuous a.e. Check the whole ambient derivative before restricting to a smooth immersion. A fixed reported location need not freeze a physical knot.
* [Recovery](../recovery.md) supplies the written inverse argument for Hellinger cover. Require that recovered representatives reproduce the density as a function. Canonical formulas agreeing under parameter symmetries work. Arbitrary edits on parameter-dependent null sets need a separate argument. In the 378 open rows 376 use ordinary recovery. Two beta-negative-binomial masks use exchange of size and beta shape, away from the rank defect. The fitted law does not select a label. Three further rows require eventual recovery of size one (two beta-binomial, one CMB).
* [Window certificates](../windows.md) concern consistency in law for competitive fits. Keep the actual comparison over the specified model and the total log likelihood gap tending to zero in probability. No automatic existence or measurable choice follows. For a measurable parameter fit in a jointly Borel family the scaled chord is measurable on these standard observation spaces, by measurable scalar products against a countable dense set and separability. Require well-defined trials or a measurable fallback on failures. Check the IID law and normalization in each application. Obtain reported-coordinate limits and gain separately if the existing endpoint promises them.
* The CSV records radial and VC arguments for the ambient calculations even in local-only and bound-only rows. These do not authorize a global Gaussian conclusion. A blank argument on an X row means unscreened. The C1 column is historical evidence for a different constructor.

## The radial bound at fixed observations

The [energy calculations](../applications.md) alone would not prove the required integrable bound on squared differences divided by squared parameter distance. Here are the additional steps. Write $r=\|h\|$. Constants may depend on the truth. It suffices to bound the absolute root difference by $rB(x)$ for $B\in L^2$. Smooth coordinate restrictions preserve this. So does normalization of raw roots, since the reverse triangle inequality controls their norm change by $O(r)$ and the norms stay positive. A fixed observation transformation multiplies the bound by the square root Jacobian.

**Smooth pieces.** Use the common root gradient majorants in E, T, W and D, then integrate along segments. For M use the $L^2$ norm of the complete root on each fiber and the reverse triangle inequality. The fiber norm of the joint majorant is square integrable by Tonelli. Differentiability at positive marginal density follows by differentiation in the fiber using the same bound. For L use the displayed location and scale derivatives on a compact box. Cauchy and slash have root $O(1/|x|)$ and slope $O(1/x^2)$ in either tail (use the removable limit at the slash center). Logistic and Laplace have exponential tails, Gumbel has one exponential and one double exponential tail. The same bounds absorb the scale derivative. For W at a moving thin edge the negative exponential in inverse distance absorbs every inverse power, uniformly. The zero extension has bounded slopes there.

**Moving joins and powers.** For P, B and J, away from the moving features use the stated tail and fixed-edge bounds directly. Near one true feature let $d$ be absolute distance to it. A smooth displacement is at most $Cr$. After subtracting a smoothly varying height, suppose the local deviation is $O(d_h^a)$ and trial derivatives are $O(1+d_h^{a-1})$ on the smooth pieces, where $d_h$ is distance to the trial feature and $1/2<a<1$. Take $a$ strictly below the smallest local root exponent, absorbing any logs. On $d>2Cr$ integrate the derivative with distance at least $d/2$. On $0<d\le 2Cr$ bound both deviations by $O(r^a)$, so their difference divided by $r$ is $O(d^{a-1})$. Thus $B^2$ is locally integrable. A thin edge of density power $b-1$ requires $b>2$ when it moves. A GED knot needs exponent above $1/2$ when it moves. A fixed feature uses the original fixed-edge derivative bound. Ordinary bounded-slope joins use the segment bound directly, splitting at joins or using the matched locally Lipschitz pieces.

**Q at finite power edges.** Write $t=-\log u$ for the small Tukey probability or $t=-\log Y$ for small GEV/GPD latent $Y$. Set $b=\lambda$ or $b=-\xi$ respectively. When $0<b<1/2$ locally, the distance to the moving endpoint is comparable to $e^{-bt}$, and the root is $O(e^{-(1-b)t/2})$. For Tukey the opposite endpoint term adds $O(e^{-t})$ to the distance. The score bound in Q is $O((1+t^2)e^{bt})$ using the current exponent. Apply the preceding displacement estimate with $a<\inf(1-b)/(2b)$ and $1/2<a<1$.

**Q at infinite tails and transitions.** At $b_0\le0$ choose a small interval $[l,L]$ around it. On the same small-probability side,
$$
1+|x|\le C(1+t)e^{\max(0,-l)t},\qquad
|\nabla\sqrt f|^2\le C(1+t^4)e^{-(1-L-2\max(0,L))t}.
$$
The first estimate follows by integrating the exponential form of the quantile derivative, the second from Q. Shrink the interval so the decay exponent exceeds $\max(0,-l)$ strictly. This gives a common $C(1+|x|)^{-1-\epsilon}$ squared majorant at fixed observation. Any finite edge appearing near zero shape has root exponent above one after shrinking, so continuation by zero preserves the segment estimate. Reflect for Tukey. On the other GEV tail $e^{-Y}$ dominates all powers of $Y$, while the observation and score grow at most polynomially in $Y$ there. This includes continuation at the thin lower edge. The GPD lower edge is fixed.

## VC for the full local classes

Use [strict alternations](../../../lean/Asymptotics/Intrinsic/Crossing.lean) of pairs, ignoring ties. A shattered ordered list would give two functions realizing complementary alternating labels. Taking square roots preserves comparisons. A fixed bijective recoding preserves shattering, so work on signed integers for Skellam.

The [raw formulas](../raw.md) give 310 elementary, 9 restricted analytic, 30 Pfaffian and 10 finite routes among the 378. Use the actual definable kernel family with an extra arbitrary positive multiplier for normalizers. Fixed positive carriers cancel. Restrict to the actual observation set and to chart parameters after bounding VC. On a finite support include a common zero outside. These arguments use the formulas, not a general inference from short selectors to VC. For the remaining **19** count settings the following direct proofs suffice.

1. **CMP (1) and consecutive ratios (10).** For CMP the first difference of the pairwise log mass ratio is affine in $\log(k+1)$. For negative binomial, beta-negative-binomial and Yule–Simon compare consecutive mass ratios from [rank](../rank.md) and [D](../applications.md). They are respectively $(k+r)(1-p)/(k+1)$, $(k+r)(k+b)/((k+1)(k+a+b+r))$ and $k/(k+1+\rho)$ starting at one for Yule–Simon. Clearing positive denominators gives a polynomial of bounded degree, possibly identically zero. Hence finitely many monotone runs uniformly for the log ratio, bounding strict alternations.
2. **Discrete gamma (2).** Each strict bin comparison supplies an interior point of the same sign. The continuous log ratio is $A+B\log x+Cx$, with at most two roots unless identical.
3. **Poisson–inverse Gaussian (3).** The difference of mixing densities has at most two sign changes since the log ratio is $A+B/y+Cy$. Multiply the difference by $e^{-y}$ and take moments $m_k$. The mass differences are $m_k/k!$. For a sign change at $c>0$, multiplication by $y-c$ removes one change and gives moments $m_{k+1}-cm_k$. If $m_k$ has an alternating subsequence of length $s$, then so does $m_k/c^k$, and its first differences have one of length at least $s-1$ by telescoping between successive indices. The differences have the signs of the new moments. Induct from a constant-sign integrand. All moments exist by the mixing tails. Thus at most three strict alternating terms occur.
4. **Skellam (3).** Remove common positive and negative Poisson components using the smaller rate on each side. The remaining signed difference is either a distribution minus a point mass at zero (up to sign), or a positive-side Poisson minus a reflected Poisson. It has at most two sign changes. Restoring each common component cannot increase them. For convolution with a Bernoulli on $\{0,1\}$, each strict output sign has a witness of that sign at the same or previous index. Along alternating output indices the witnesses are ordered and cannot coincide. The reflected argument is identical. Iterate for binomials and pass to Poisson by pointwise convergence of the convolutions (binomial masses converge in total variation). Any finite strict alternation persists in sufficiently close approximations. Hence at most three alternating terms occur.

These count proofs address VC only. They make no claim about definability of special functions at unbounded orders.

## Where the Lean work sits

| Pilot | Base | Global and recovery | Local and rank | Moments and assembly | Endpoints | Total |
|---|---:|---:|---:|---:|---:|---:|
| Huber | 169 | 687 | 328 | 128 | 157 | 1,469 |
| Two-piece normal | 356 | 361 | 275 | 106 | 200 | 1,298 |
| Exponentiated Weibull | 0 | 1,016 | 670 | 102 | 123 | 1,911 |
| PGW | 0 | 568 | 771 | 104 | 114 | 1,557 |
| Beta-negative-binomial | 0 | 366 | 461 | 210 | 253 | 1,290 |
| Skellam | 164 | 161 | 371 | 208 | 166 | 1,070 |
| Total | 689 | 3,159 | 2,876 | 858 | 1,013 | 8,595 |

Reproduce both CSVs with `nice -n 10 python3 -B frame/audit.py --check` from regular-mle. The script checks the joined inputs and counts nonblank noncomment source lines using the compression audit's stripper. Starting from the held, Gaussian or regular module for each pilot, follow only same-family prefix imports in Families. This excludes shared and differently named dependencies even when essential. Zero base means no separately allocated base file. The sample is deliberately varied and small. Categories are by primary purpose of entire files or disjoint stretches between named declarations. For example BNBinomOrdered includes normalizing and moment estimates used for confinement. Endpoint work includes chart conversions, boundary exclusion and held fits. The audit counts existing work, not marginal costs, new VC proofs or removable lines.

Global work occupies 37% and local bounds plus rank 33%. Moments and assembly occupy 10%. Even the latter include facts needed downstream. A swap that retains consistency and replaces only the moment calculation could easily lose lines. For two count pilots the 418 lines in that column are worth closer inspection, especially if the mass-ratio and convolution arguments can be reused. For the 72 open branches lacking a full dominated C1 route, first try a moving join, where avoiding a derivative of the score matters.

## Parameter-consistent fits in Lean

[RootPatch.parameterLimit](parameter.md) separates local data from cover. Suppose the true chart parameter is zero and an existing measurable reported increment $m_n$ converges to zero in probability. Assume its fitted density compares globally with vanishing total gap. Keep the pointwise assumptions, full rank, and VC on one small **parameter** ball.

1. The derivative construction and DQM use only the local chart data. If $A$ is injective, finite dimension gives $\|Ah\|\ge c\|h\|$ for some $c>0$. Shrink the ball until $\|2(\sqrt{f_h}-\sqrt p)\|_2\ge c\|h\|/2$. This uses the expansion at zero alone.
2. Take $Q$ to be the image of this ball. For each $b>0$, any member with $H\le cb/4$ already has a representative of norm at most $b$. This is exactly cover for the restricted model, even with aliases in the original model. VC passes to its subclasses.
3. With probability tending to one the reported fit is in the ball. Global comparison implies restricted comparison on that event. DQM gives Hellinger consistency by continuity at zero. Use the measurable chord extension by truth outside the local patch. Apply the fitted-law theorem. The normalized derivative factorization $A=JB$ then gives the coordinate limit $B^{-1}Z$ by local linear inversion and tightness, as in [undoChart](../../../lean/Asymptotics/Intrinsic/ChartLimit.lean).

This reduction is checked in Lean for parameter-consistent estimators. It does not turn law consistency into label consistency. A law-only application still needs recovery or capture. Pilot on a held and free pair with common chart data. Stop a migration if it strengthens the fit hypothesis, loses a parameter or gain conclusion, or fails to save code after including new imports, VC, measurability and wrappers. Keep the count comparison lemmas independently if useful.
