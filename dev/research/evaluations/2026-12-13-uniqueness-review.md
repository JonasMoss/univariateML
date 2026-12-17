# Independent review of the two uniqueness proofs

Three separate reviews covered the beta-binomial proof, the analytical gamma argument and the gamma interval certificate on local main through `e70a2d618`. The estimates below refer to the statements after the edits recorded here. The reviews found one incomplete estimate, repaired below, and no counterexample. These are written mathematical results. Gamma uses rigorous interval arithmetic on a compact rectangle. Neither review verifies a numerical fitter or supplies a Lean proof.

## Fixed-size beta-binomial

The [proof at 8693a5e4c](2026-12-13-bbinom-uniqueness.md) covers the Dirichlet–multinomial as well. The review traced the strict inequality through **both** Jensen steps, the rank-one Hessian test and the profile. It checked the pure rows, unused categories and the zero first-order correction at the multinomial face. For clarity the bracketing corollary now explicitly assumes $m\ge2$. At smaller sizes the maximizing set can have positive dimension.

Independent symbolic checks recovered the derivative and the positive scaling factors in the reduction to the scalar inequalities. In the final cases the relevant differences simplify to $v(1-4e+ev)/4$ and $(v+3)(4v+1)/[20(2-v)(1-v)]$. The last lower bound exceeds $5/4$ by $1247153/117187500$.

The [alternative finite argument](2026-12-13-latent-curvature.md#a-smaller-exact-test-for-beta-binomial-histograms) is independent of the general proof. The review checked the joint minimization over histogram and scalar, reduction to vertices, cubic sign argument and preservation of the included edges in both subdivision maps. A separate rational calculation compared the cleared polynomials to the original harmonic sums in 504 evaluations at sizes 2 through 7, and checked both subdivision maps in 64 evaluations. The size-eight replay recovered 10 triples, 58 infeasible leaves, 73 curvature leaves and depth 13. A separate full replay of sizes 8 through 16 reproduced every row of the [published counts](2026-12-13-latent-curvature.md#finite-cross-check).

## Discretized gamma

The analytical review checked the [interval reduction](2026-12-13-dgamma-curvature.md), including the removable singularity and exterior endpoints, then both displacement signs and the cutoff $21/4$ in the [large-shape proof](2026-12-13-dgamma-large-shape.md). In the [remaining range](2026-12-13-dgamma-uniqueness.md) it checked single crossing below shape one, the covariance bounds, segment averages, series remainders and transfer to interval data. The bounded interior observation and separation hypotheses in that transfer matter for strictness and escape. A uniform majorant now justifies differentiating the sums of $h_j$ explicitly.

**Repair to the right tail.** The former estimate $(1-e^{-t})^{-1}\le1+1/t$ alone leaves $\int_1^\infty e^{-at}\,dt/t$ unbounded as $a\downarrow0$. Retaining the exact remainder gives
$$
 \int_{1/c}^\infty\frac{dt}{e^t-1}=-\log(1-e^{-1/c})\le X+\log 2,\qquad X=\log c\ge24.
$$
This proves the claimed bound for $W$ with the same constants. The correction is outside the rectangle and requires no change to the certificate.

The independent [Arb replay](2026-12-13-curvature/gamma_certificate.py) at 200 bits reproduced **88,172 rectangles and 90,622 corners**. The reviewer checked monotone corner choices, both expansion tails and the passage from corners to full rectangles. As a separate numerical check, 210 values of the five corner quantities agreed with evaluations using differentiated upper incomplete gamma functions at 110 decimal digits of working precision. The grid used $a\in\{0,2^{-22},1/2,1,2,21/4\}$ and $X\in\{-6,0,4.25-2^{-22},4.25,5,12,24\}$. The [kernel comparison](2026-12-13-curvature/gamma_kernel.py) over 3,600 pairs gave a largest relative discrepancy of $4.785\cdot10^{-10}$. These sample checks supplement the interval proof.
