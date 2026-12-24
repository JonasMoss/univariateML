# Stress tests for the ordinary MLE recipe

[Revised statements and proofs](ordinary.md) · [Earlier counterexamples](counterexamples.md) · [Intrinsic tests](intrinsic.md#independent-stress-tests)

The original corollary survives these tests. Its hypotheses overlapped. The revised interior version uses one compact patch, a global exclusion of competitive trials outside it, and one full-rank approximation with a scale-dependent oscillation bound (O). This is a sufficient recipe, with no claim of logical minimality. All examples concern the original likelihood over the specified model.

## 1. What really disappears?

| Earlier input | Decision and reason |
|---|---|
| Two-sided uniform strong law in Theorem 1 | Only the upper deviation enters. Convergence in probability suffices for probability conclusions. |
| Chart coverage at every small radius | Check one patch. Compactness, continuity and identification separate all smaller annuli. |
| Consistency of fitted coordinates in that patch | Derived by the uniform law for root ratios. External labels still require control. |
| Pointwise continuity | Upper semicontinuity suffices for attainment. For a given near-maximizer, cell envelopes alone supply the patch uniform law. |
| Separate raw norm derivative and pairwise Lipschitz hypotheses | The old central and cell bounds already imply both. The new (O) permits Hölder cell bounds. |
| Positive information and local inverse theorem | Keep rank for the coordinate conclusion. A first-order lower bound from truth suffices without a pairwise inverse. |
| Separate VC, empirical and normalization tests | The oscillation argument supplies all necessary uniform estimates. |
| Global gap as a prerequisite for the limit in Theorem 2 | Comparison with truth and one reaching sequence per direction suffices for a consistent fit. A claim about the ordinary MLE still needs an actual global fit. |
| Cone approximation in the interior | Automatic. Keep it for restricted domains. |

**Capture is substantive.** Let $K$ denote the patch. Suppose $Q_j$ outside its image satisfy $H(P,Q_j)\to0$. For each fixed $n$, $E_P(\sqrt{q_j/p}-1)^2\le H^2(P,Q_j)$, so the product likelihood ratio converges to one in probability as $j\to\infty$. The probability that some outside trial has gain at least $-1$ is therefore one for every $n$. Thus capture implies one-ball coverage. Under Theorem 1 the two are equivalent. Conversely if a compact patch covers one ball and identifies truth, its closed annulus away from zero maps to a compact set missing truth, hence is at positive distance. This gives coverage for every smaller radius. The direct capture assumption packages global control and coverage together. It cannot make remote competitors disappear.

**The threshold is arbitrary.** Any fixed negative threshold works for vanishing-gap estimators. For exact attainment and exact fits it suffices that no outside trial even ties truth. If one already knows that a particular global optimizer exists and its coordinates are consistent, one can omit capture for that choice. Apply the local argument on a small patch, where the fit lies with high probability. This proves nothing about the other maximizing choices.

## 2. Is the new oscillation test actually weaker?

Yes. For Bernoulli observations take $p_h=1/2+h+u(h)$ near zero, where $u(0)=0$ and
$$
 u(h)=h^2\sqrt{|\sin(\log |h|)|}\quad(h\ne0).
$$
Use normalized roots on the two-point space. Truth is identified locally since $|u(h)|\le h^2$ and the derivative of $p_h$ at zero is one. Yet there are square-root cusps at $h=e^{-k\pi}$, so there is no pairwise Lipschitz constant on any neighborhood of zero.

On $|h|,|k|\le r$ put $m=\max(|h|,|k|)$ and $s=|h-k|$. If $s\ge m/2$, use $2m^2\le 2\sqrt2 r^{3/2}\sqrt s$. Otherwise the log arguments differ by at most $2s/m$. The square-root sine factor changes by at most $\sqrt{2s/m}$ and the squared prefactor by at most $2ms$. Thus $|u(h)-u(k)|\lesssim r^{3/2}\sqrt s$. The smooth Bernoulli root map has Taylor remainder with Lipschitz constant $O(r)$ on probability displacements of order $r$. Consequently (O) holds with $\alpha=1/2$ and $\eta(r)=O(r)$. Both outcomes have positive mass, so the componentwise bound gives the required envelope. Multiple local representatives away from truth cause no problem for the first-order coordinate limit.

## 3. Central control alone fails even with one continuous parameter

Let truth be the product of a fair sign $Y$ and independent uniform $U$ on $[0,1]$. Use truth as dominating measure. On a small compact interval around zero define
$$
 q_t(y,u)=1+ty+|t|^{3/2}b_t(u).
$$
Here $|b_t|\le1$ and $\int b_t=0$. For each sufficiently large integer $j$ set $r_j=2^{-j}$ and $n_j=4^j$. On the disjoint intervals $[r_j,3r_j/2]$ enumerate the finite collection of functions taking $+1$ on any half of $2n_j$ equal bins and $-1$ on the rest. Visit each at an interior parameter value, interpolating linearly between successive functions and starting and ending at zero. Set $b_t=0$ elsewhere. Take half-open bins with the endpoint assigned to the last bin.

The densities are positive and normalized. Sections are continuous, including at zero after multiplication by $|t|^{3/2}$. Since $E_{Q_t}Y=t$, the model is identified. Roots have derivative $y/2$ at zero with central remainder $O(r^{3/2})$ even in sup norm. Information is one. The global maximum exists and is consistent by compactness and the uniform law for bounded continuous log sections (finite nets and dominated moduli).

At $n=n_j$ some choice of half the bins covers all observations. The associated $t$ yields
$$
 \ell_n(t)\ge t\sum_i Y_i+n t^{3/2}-C n t^2
 \ge n^{1/4}-O_P(1).
$$
The first inequality uses $\log(1+z)\ge z-C'z^2$ near zero. The signed term is tight uniformly over the chosen interval. Hence the ordinary maximized gain diverges along this subsequence. **Even a uniform pointwise Taylor error at truth plus consistency and attainment fails to give Wilks.** The missing ingredient is control over subcells. This example does not have pairwise norm Lipschitz control, which would supply the scalar traversal bound.

## 4. Cell control alone fails even with an ordinary norm derivative

Here the failure is the other half of the test. Let $Y$ have two independent fair sign coordinates and independently let $U$ be uniform on $(-1,1)^2$. Use their joint law as truth and reference. For $|h|\le1/8$ in two dimensions set
$$
 w_h=(1+h^\top Y)(1+M b_h(U)),\quad
 b_h(u)=(1-|u-h|/|h|^2)_+,\quad b_0=0,\qquad M=e^{10}.
$$
Use $q_h=w_h^2/\|w_h\|_2^2$. Sections are continuous even at zero, where for any fixed $u$ the bump eventually vanishes. The $Y$ marginal identifies $h$ since the positive root of its density is proportional to $1+h^\top Y$. The model is compact with uniformly bounded log ratios and has consistent attained global fits. The bump norm is $O(|h|^2)$ by its area, so $B h=h^\top Y$ and $I=4\,\mathrm{Id}_2$.

The residual $M(1+h^\top Y)b_h$ has cell width at most $C_M t$ in $L^2$ on every ball of radius $t$ centered at $c$. Write $m=|c|$. If $t\ge m^2/4$, all bump supports in the cell lie in a disk centered at $c$ of radius $t+(m+t)^2=O(t)$ and heights are bounded. Otherwise the supports lie in a disk of radius $O(m^2)$ and along the cell the bump slopes in $h$ are $O(m^{-2})$ by the formula and $|h|\asymp m$. Multiplying the maximum increment by the square root of the area gives $O_M(t)$ again. But choosing $h=u$ for $|u|\le r$ makes the central envelope norm at least a constant times $r$.

**This breaks the actual Wilks limit.** With limiting probability at least $(1-e^{-\pi/4})/2$, some $|U_i|\le1/\sqrt n$ and $|\sum_i Y_i|\le2\sqrt n$, by independence, the disk probability and Markov on the squared norm. Choose $h=U_i$. Almost surely $h\ne0$. The bump contributes at least $2\log(1+M)$ to the total log numerator. Its normalization costs $n\log E(1+M b_h)^2=O_M(1/n)$. For the sign part use $\log(1+z)\ge z-z^2$ for $|z|\le1/2$. Its total gain is at least
$$
 2h^\top\sum_iY_i-2\sum_i(h^\top Y_i)^2-n\log(1+|h|^2)\ge-4-4-1.
$$
Thus the doubled maximum exceeds 20 on this event for large $n$, whereas $\Pr(\chi^2_2>20)=e^{-10}$. The construction is on a standard Borel space as in the theorem. A uniform scalar can also generate the signs and both coordinates by splitting its independent binary digits. That encoding sacrifices tame observation geometry.

## 5. Compact examples separating the remaining assumptions

* **Missing branch.** At independent fair signs $(Y_1,Y_2)$ fit the union of $1+tY_1$ and $1+tY_2$ for $|t|\le1/2$. The first branch alone is a perfect one-dimensional patch. Both branches satisfy the global strong law. Maximizing over both gives a doubled gain tending to $\max(Z_1^2,Z_2^2)$ for independent standard normals by joint score convergence. The first patch misses arbitrarily close competitors. Hellinger consistency by itself cannot certify the chosen tangent space.
* **Singular coordinate.** Fit Bernoulli$(1/2+h^3)$ on a small symmetric compact interval. The sample proportion lies in the image with probability tending to one. Thus $n^{1/6}\widehat h$ converges to the real cube root of $N(0,1/4)$. Wilks survives in probability coordinates. Rank is indispensable for the stated inverse-information formula in $h$.
* **Missing maximizers.** Restrict Bernoulli probabilities to the irrationals in $[1/4,3/4]$, with irrational truth in its interior. The empirical proportion clipped to that interval is rational and uniquely optimal on the closure. The original supremum is finite and never attained. All local directions are reachable by irrational approximations. Compactness of a patch or another attainment argument matters for exact fits.
* **Duplicate labels.** Two disjoint copies of the same regular Bernoulli interval have identical likelihoods. Choosing the other copy keeps the law limit and destroys convergence to the original label. Require recovery of the reported branch or state the conclusion for representatives.
* **Scale gaps and stationary points.** The [dyadic coin](intrinsic.md#independent-stress-tests) shows why subsequential directions do not ensure reachability at every sample size. The [moving peak](counterexamples.md#1-a-consistent-strict-local-maximum-can-have-the-wrong-limit) has a consistent strict local maximum with the wrong limit even under regular local expansion.

These stress tests distinguish sufficient checks from necessary conclusions. Other complexity conditions can replace (O). The examples rule out particular shortcuts, without claiming uniqueness of this recipe.
