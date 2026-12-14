# Finite-sample protection for two beta endpoints

Written proof, 14 December 2026 · [Joint fit and statistics](2026-12-14-twobeta-fit.md) ·
[Hellinger geometry](2026-12-14-twobeta-metric.md)

**Result.** For both endpoints together we can have a finite-sample
lower bound on coverage, uniform convergence to nominal coverage and
the same diameter orders as the fitted-law bootstrap. The price is
calibrating at many shape pairs. Following Berger and Boos (1994,
*P Values Maximized Over a Confidence Set for the Nuisance Parameter*),
we account for nuisance uncertainty by taking the worst case over a
confidence set. The proof includes discretization and simulation errors.
There is no claim of computational efficiency.

## Procedure

Use the [model, shape box and statistics](2026-12-14-twobeta-fit.md#fit-and-statement)
with $S$ consisting of the **two endpoints**. Denote either statistic
by $T_n(\ell,r)$. It depends on the data and the candidate endpoints,
with no input of the true shapes. Fix the compact truth rectangle
$K\subset(L,U)^2$. The endpoints are arbitrary. Fix $0<\gamma<1$
and $n\ge2$.

1. Choose $e_n=\gamma/(4\log(en))$. Cover $K$ by a deterministic finite
   grid $G_n\subset K$ of Euclidean covering radius at most
   $2e_n/\sqrt{n\psi_1(L)}$, where $\psi_1$ is the trigamma function.
   Take a rectangular mesh including both ends in each coordinate, so
   $|G_n|=O(n\log^2(en))$.
2. For each $g\in G_n$ simulate $B_n$ independent samples at shapes $g$
   and support $[0,1]$, independently of the data. Use the same fitting
   procedure and evaluate each statistic at these generating endpoints.
   Let $c_g$ be the $k_n$th smallest statistic with
   $k_n=\lceil(B_n+1)(1-\gamma+2e_n)\rceil$. Choose $B_n$ with
   $k_n\le B_n$ and $B_n/\log(en)\to\infty$, for example
   $\lceil 2/\gamma+\log^2(en)\rceil$. Reuse the same table for
   every candidate. Coupling the simulations across grid points is fine.
3. For a proposed $(\ell,r)$ require $0<Y_i=(X_i-\ell)/(r-\ell)<1$
   for every observation. Keep the grid points satisfying
   $$
   \max_{j=1,2}|\overline{Y^j}-m_j(g)|
      \le b_n=\sqrt{\log(4/e_n)/(2n)},\qquad
   m_j(g)=\prod_{i=0}^{j-1}\frac{g_1+i}{g_1+g_2+i}.
   $$
   Accept the endpoint pair if at least one such point has
   $T_n(\ell,r)\le c_g$. Take zero diameter for an empty set.

The simulation can be deferred until a grid point is needed. For the
rectangle statistic the result can be a union of pieces of rectangles,
because the moment restrictions also depend on the candidate endpoints.

## Why this works

For any true pair $p\in K$ take a closest grid point $g$. At the same
endpoints, Taylor expansion of the log normalizer $\log B$ bounds
the one-observation relative entropy from $p$ to $g$ by
$\psi_1(L)\|p-g\|^2/2$. Indeed its Hessian is the diagonal matrix of
trigammas minus $\psi_1(p_1+p_2)$ times the all-ones matrix, and
trigamma decreases on the positive axis. Tensorization and Pinsker's
inequality bound the sample total variation distance by $e_n$.
Adding the independent simulation table preserves this bound.

Under $g$ the moment screen at the true endpoints drops $g$ with
probability at most $e_n$ by Hoeffding and a union bound. The rank
test using just $g$ rejects with probability at most $\gamma-2e_n$ by
exchangeability and affine equivariance, counting equality as acceptance.
The screen and test may depend on exactly the same sample. By addition
and transfer back to $p$, rejection has probability at most $\gamma$.
This holds for every $n$, unconditionally over simulation. It uses only
a common measurable equivariant statistic with consistent handling of
failures. For instance one can always standardize the data by the
candidate interval before computing the statistic.

Now use the mathematical fits. Along any sequence $p_n\to a\in K$
the two empirical moments at the true endpoints converge in probability
to $m(a)$. The moment map is continuous and injective with continuous
inverse on its image. Indeed if the mean is $m$ and variance is $v$,
the sum of the shapes is $m(1-m)/v-1$. Hence all retained grid points
are within $o_P(1)$ of $a$, allowing an empty screen.

Write $F_a$ for the continuous limiting CDF of the statistic at truth
in the [bootstrap proof](2026-12-14-twobeta-fit.md#profile-likelihood-and-calibration).
For any fixed $t$ with $F_a(t)>1-\gamma$, all grid points sufficiently
near $a$ have sampling CDF at $t$ above $1-\gamma$ by a fixed margin
for large $n$. Otherwise a sequence $g_n\to a$ contradicts that proof.
The simulated fractions below or equal to $t$ differ from their own
probabilities by $o_P(1)$ simultaneously over the grid by Hoeffding
and $\log |G_n|=o(B_n)$. Thus with probability tending to one all
retained cutoffs at the true endpoints are at most $t$. The limiting
upper coverage is at most $F_a(t)$. Take the infimum over such $t$
and use continuity to obtain $1-\gamma$. Compact subsequences give
uniformity over $K$ and equivariance removes the endpoints.

Finally all sampling distributions over $K$ are uniformly tight
asymptotically by the same subsequence theorem. Apply the simultaneous
bound once at a sufficiently large fixed $t$ to obtain
$\max_{g\in G_n}c_g=O_P(1)$. Every accepted candidate therefore obeys
the same tight cutoff bound, even on samples missing the truth.
The [likelihood localization and rectangle bounds](2026-12-14-twobeta-fit.md#from-likelihood-fields-to-global-fits)
give uniformly tight endpoint diameters in units $w/R_j(p)$.
Measurability also follows directly by taking the finite union over
grid points and exhausting the endpoint trials by compacts bounded
away from contact. On each compact the moment and statistic inequalities
are closed in the trial endpoints, with measurable dependence on the
sample and the simulation table.

This proof gives no small-sample upper bound close to nominal coverage.
A poor shape screen can leave a large set. The
[fitted-law simulation](2026-12-14-twobeta-fit.md#numerical-check-of-joint-endpoint-coverage)
does not measure this procedure.
