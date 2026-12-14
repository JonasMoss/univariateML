# Counting stationary points and finding the lowest barrier

13 December 2026 · Results for the [moving-edge profile theorem](2026-12-13-beta-edges.md#a-reusable-profile-result-and-the-heights-of-the-saddles).
The [drift calculation](2026-12-13-edge-drift.md) explains when to use
a shifted Gaussian.

**The main count.** In positive dimension the limiting number of nearby
stationary points is even. At the centered Gaussian law its mean is
exactly one, for every positive definite covariance in the theorem.
Thus at least half the limiting experiments have no nearby stationary
point. The count includes saddles.

## The sign matters

Let $A$ be real symmetric positive definite of order $d\ge1$.
Absorb the positive clearance losses $F_i(w_i)$ into $y_i$. Solve
$$
 z=Ax+y,\quad x,y\ge0,\quad x_i y_i=0.
$$
In standard linear complementarity notation this uses matrix $-A$
and vector $z$. The convex problem with matrix $A$ reverses the
residual sign.

For $S\subseteq[d]$, set $R=S^c$. The only candidate with positive
support $S$ is
$$
 x_S=A_{SS}^{-1}z_S,\quad x_R=0,\qquad
 y_R=z_R-A_{RS}x_S,\quad y_S=0. \tag{1}
$$
Call $z$ generic if for every $S$ all tested coordinates $x_S,y_R$
are nonzero. The exceptions form finitely many hyperplanes.
Retain $S$ if the tested coordinates are positive. Write $N_k$ for
the number retained at size $k$ and $N=\sum_k N_k$. Size $k$ counts
positive Hessian directions in the profile theorem. In particular
$N_0=1_{\{z>0\}}$.

Each candidate has depth
$$
 D_S=z_S^TA_{SS}^{-1}z_S=x^TAx,\qquad D_\varnothing=0.
$$
For a retained branch coexisting with a peak this is the limiting
**twice** log likelihood loss from the peak. Without a peak, differences
of depths still compare stationary heights by the same integration
argument. For $T\subset S$ the difference $D_S-D_T$ is the $A$-squared
distance between the two solutions for $x$, by orthogonality of
their difference to vectors supported in $T$. It is strictly positive
for generic $z$.

## A partition proves cancellation

For each $J\subseteq[d]$ maximize $2z^Ta-a^TAa$ over $a\ge0$
supported in $J$. The objective tends to minus infinity at infinity
and is strictly concave. At its unique maximum let $S$ be the positive
support. The one-sided derivative conditions, sufficient by concavity,
are (1) with $x_S>0$ and **negative** $y_i$ on $J\setminus S$ by
genericity. Coordinates outside $J$ are unrestricted in sign.
Thus each $S$ with $x_S>0$ accounts for the entire interval
$$
 S\subseteq J\subseteq S\cup M_S,\qquad
 M_S=\{i\notin S:y_i<0\}.
$$
These intervals partition the subsets. Their singletons are exactly
the retained candidates. Consequently
$$
 (1+t)^d=\sum_{S:x_S>0}t^{|S|}(1+t)^{|M_S|}.
$$
At $t=-1$ this gives $\sum_k(-1)^kN_k=0$. Even-index and odd-index
counts are equal for every generic realization, including shifted ones.

There is a stronger constraint. For integers $b_k$,
$$
 \sum_k N_k t^k=(1+t)\sum_{k=0}^{d-1} b_k t^k,
 \qquad 0\le b_k\le \binom{d-1}{k}. \tag{2}
$$
Pair the members of each nonsingleton interval by toggling one fixed
element of $M_S$. Let $p_k$ count pairs with smaller set of size $k$.
Subtraction gives $b_k=\binom{d-1}{k}-p_k$.
Over the field of two elements the incidence matrix from $(k+1)$-sets
to $k$-sets has rank $\binom{d-1}{k}$. Indeed columns containing
index one restrict to the identity on rows omitting one. Every other
column is the sum of the columns obtained by replacing one of its
elements by index one, by cancellation in pairs.

The matched rows and columns form a triangular minor of order $p_k$.
Order pairs by the maximum objective on their interval, which is
$D_S$. A row contained in a column has weakly smaller maximum, with
equality only in the same interval by uniqueness. Inside an interval
only deletion of its toggle produces a matched lower row. The minor
has unit diagonal and full rank. This proves (2), for example
$N_1\ge N_0$ and $N_2-N_1+N_0\ge0$ for $d\ge3$.

### Every even total is possible

Take a fixed equicorrelation matrix with $0<\rho<1$. At positive
$z$ put $m=\min z_i$. The test for $S$ reduces to
$$
 \rho\sum_{i\in S}(z_i-m)<(1-\rho)m.
$$
Indeed the active coordinates multiplied by $1-\rho$ and the inactive
residuals all equal their $z_i$ minus the common offset
$\rho\sum_{i\in S}z_i/(1-\rho+\rho |S|)$. A minimum index is optional.
Set $m=1$ and take the other differences from one equal to
$c,2c,4c,\ldots,2^{d-2}c$. The subset sums cover consecutive integer
multiples of $c$, each twice. Varying $c>0$ away from equalities realizes
each even count from two through $2^d$ on an open set. For $d=1$ take
$z=1$. A strictly negative vector gives zero since
$x^Tz=x^TAx>0$ for a nonzero solution and $x=0$ is impossible.

## The centered Gaussian count

Suppose $Z\sim N(0,A)$. For each support the two tested vectors in
(1) are independent Gaussians with covariance matrices
$A_{SS}^{-1}$ and $A_{RR}-A_{RS}A_{SS}^{-1}A_{SR}$ respectively.
The second vector is the regression residual from the first block.
Its entire sign can therefore be reversed without changing the joint
law. The probability of retaining $S$ equals the probability that $S$
is the positive support of the unique solution of
$$
 \min_{a\ge0}\ \tfrac12 a^TAa-Z^Ta .
$$
Sum over $S$ to get $E N=1$. By cancellation each parity contributes
$1/2$ in expectation. More generally the expected sum of any nonnegative
test of $(S,x_S,y_R)$ over retained candidates equals its expectation
at the unique convex solution using its nonnegative slack $Aa-Z$.
This identity holds after averaging. The two problems need not give
the same answers on one draw.

Conditional on retention of $S$, depth has law $\chi^2_{|S|}$, and
$Z^TA^{-1}Z-D_S$ is an independent $\chi^2_{d-|S|}$. Use the two
independently whitened blocks above, whose squared radii add to the
full quadratic form by block elimination. Conditioning on the cone
tests affects only their directions. Zero degrees of freedom denotes
a point mass at zero. If a peak is required in addition, check that
this extra conditioning preserves the law. For entrywise nonnegative
$A$ every retained branch implies a peak. This can fail for negative
correlations. For example $A_{11}=A_{22}=1$, $A_{12}=A_{21}=-1/2$
and $z=(1,-1/4)$ retain only the first singleton and full support.

In particular
$$
 2^{-d}\le \Pr(N>0)\le\tfrac12 .
$$
The lower bound is attained by diagonal $A$. Otherwise some open set
has a positive count below $2^d$. For a positive off-diagonal entry
take positive $z$ with the corresponding residual negative on a
singleton. For a negative entry take the corresponding singleton
with positive slack small enough that one coordinate of $z$ is negative.
For $d\ge2$ the upper bound is strict, since some open set has at least
four branches. Take $z_i=\sqrt{A_{ii}}$, $z_j=\sqrt{A_{jj}}$ for a pair
and all other coordinates large positive. The empty, both singleton
and pair supports pass by positive definiteness of the two-by-two
block. The supremum $1/2$ is approached by positive equicorrelation
tending to one since the peak probability alone tends to $1/2$.

The mean-one conclusion concerns the limiting count and the bounded
score predictor in the limit. The high-probability classification
does not by itself control expected counts of actual stationary points
on exceptional samples. Gaussian shifts preserve (2) but generally
change the mean.

## The easiest escape from a peak

Suppose $z>0$. Write $\sigma_i=\sqrt{A_{ii}}$ and
$m=\min_i z_i/\sigma_i$. Any minimizing index $i$ passes the
singleton test. For $j\ne i$,
$$
 z_j-A_{ji}z_i/A_{ii}
 \ge m\sigma_j(1-A_{ji}/(\sigma_j\sigma_i))>0 .
$$
By nested depth growth the smallest positive retained depth is exactly
$m^2$, attained by this singleton (up to ties). For a correlated
Gaussian $Z$ with any mean the limiting smallest twice-loss $B$ obeys
$$
 \Pr(B>s\mid\text{peak})
 =\frac{\Pr(Z_i>\sqrt{s}\,\sigma_i\ \text{for every }i)}
        {\Pr(Z_i>0\ \text{for every }i)},\qquad s\ge0 .
$$
This differs in general from the law of a prespecified saddle.

There is a path interpretation **within the local profile**. Its limiting
twice-loss from the peak in the logarithmic coordinates $x\ge0$ is
$q(x)=2z^Tx-x^TAx$. Put $r(x)=\sum_i\sigma_i x_i$.
Every continuous path from zero to $r>m$ crosses $r=m$, where
$q(x)\ge 2m r-r^2=m^2$ since $A_{ij}\le\sigma_i\sigma_j$.
Moving on the minimizing coordinate alone gives equality in the bound
for all $r$ and attains the minimax value $m^2$. This concerns escape
toward sample contact. There is no global assertion about paths outside
the local chart.

For the sample profiles satisfying the uniform expansions in the
[profile theorem](2026-12-13-beta-edges.md#a-reusable-profile-result-and-the-heights-of-the-saddles),
the same minimax calculation has $o_p(1)$ error on bounded rectangles
containing the crossing. In detail, truncate to a compact set of
positive $Z_n$ away from test hyperplanes and zero, take the rectangle
constants large, and use $m_n=\min_i Z_{ni}/\sigma_i$.
Integration from the sample peak gives $q_{Z_n}(x)+o_p(1)$ uniformly
on this rectangle. Each clearance loss integrates to $O(n^{-1/2})$
by the bounded endpoint difference of its primitive and the peak's
$x$ coordinates are $o_p(1)$. The lower bound applies to paths from
the peak to $r=m_n+\epsilon$ for fixed $\epsilon>0$. For the upper
bound keep all other coordinates at their peak values and increase
the minimizing coordinate until reaching that section. The difference
from the limiting axial path is uniformly $o_p(1)$. This proves the
profile claim after removing the truncation with the rectangle constants
allowed to grow in the outer limit.

## Structural tests

* Every retained label forces a peak for every generic $z$ exactly
  when $A$ is entrywise nonnegative, by the singleton construction above.
* Retained labels are closed under taking subsets for every generic
  $z$ exactly when $A^{-1}$ has nonpositive off-diagonal entries.
  To see sufficiency, every Schur complement after conditioning on
  a subset $T$ is entrywise nonnegative, since its inverse is a
  principal submatrix of $A^{-1}$. A positive definite matrix $B$
  with nonpositive off-diagonal entries has nonnegative inverse by
  expanding $(\lambda\,\mathrm{Id}-(\lambda\,\mathrm{Id}-B))^{-1}$
  as a geometric series for $\lambda$ above the largest eigenvalue.
  Now drop $i$ from $T\cup\{i\}$. The new coefficients on $T$ are
  $x_T+A_{TT}^{-1}A_{Ti}x_i$. Each component of the multiplier is a
  conditional covariance divided by a positive conditional variance
  (eliminate the other coordinates of $T$). The new residual on
  $j\notin T$ adds $A_{ji\mid T}x_i$, using the Schur complement,
  strictly positive for $j=i$. Conversely if $(A^{-1})_{ij}>0$
  for $i\ne j$, take $T$ to omit just $i,j$. Then $A_{ji\mid T}<0$.
  A positive candidate on $T\cup\{i\}$ with sufficiently small positive
  slack on $j$ fails after deleting $i$. This persists on an open set.
* Exchanging $x,y$ and replacing $(A,z)$ by $(A^{-1},A^{-1}z)$
  complements every support. In particular every even total below
  $2^d$ is also possible without a peak, by dualizing the
  equicorrelation construction (full support fails whenever the
  positive count is below the maximum).

## Evidence and scope

The two [Pareto](2026-12-13-pareto-unit.md) and [beta](2026-12-13-beta-edges.md)
proofs were checked separately before applying these counts. The review
clarified the finite-likelihood convention at contact, the fixed opposite
endpoint, exclusion of moving subunit shapes from the beta count,
derivative control for changing powers, and conditioning on joint
retention. None of those clarifications changes the uniform or Pareto
probabilities. The counting and drift arguments also received a separate
mathematical review.

[Complementarity.lean](../../lean/Asymptotics/Endpoint/Complementarity.lean)
uses finite coordinates over an ordered field. It proves principal
existence and uniqueness, linear nonzero tests, exact branch and
empty-support criteria, strict classification of weak solutions off the
test kernels, and the nested barrier identity and inequality.
[BranchParity.lean](../../lean/Asymptotics/Endpoint/BranchParity.lean)
proves the Boolean interval cancellation given a partition. Constructing
that partition from the constrained optimizers, connecting it to the
matrix representation, the rank bound, the Gaussian averaging and the
sample profile limits remain written mathematics. No family status
changes follow from these formal results.

Both modules compiled with Lean 4.36.0, using its core and standard
library. A separate file imported the two compiled modules together.
The twelve main statements checked with `#print axioms` used only
`propext`, `Classical.choice` and `Quot.sound`. The full Asymptotics
library was not built in this check. To check the individual modules
from `dev/lean` with the pinned toolchain, run

```sh
export LEAN_NUM_THREADS=1
for module in Complementarity BranchParity; do
  nice -n 10 lean -DrelaxedAutoImplicit=false -DmaxSynthPendingDepth=3 \
    "Asymptotics/Endpoint/$module.lean"
done
```

Run the [support enumeration check](2026-12-13-edge-counts-check.py)
from the repository root.

```sh
OPENBLAS_NUM_THREADS=1 OMP_NUM_THREADS=1 nice -n 10 python3 dev/research/evaluations/2026-12-13-edge-counts-check.py
```

The deterministic examples realize all 33 even totals from zero to
64 in dimension six and verify the dual counts. The script also checks
(2), the unique reversed-sign support and the smallest depth. For 40,000
centered Gaussian draws per matrix the following are Monte Carlo summaries
of the limiting problem. Each dimension uses its own seeded matrix.

| Dimension | Mean count | Standard error | Probability of any branch | Peak probability |
|---:|---:|---:|---:|---:|
| 2 | 0.99350 | 0.00836 | 0.27242 | 0.22432 |
| 4 | 1.02115 | 0.01652 | 0.10665 | 0.05835 |
| 6 | 0.95505 | 0.02251 | 0.07112 | 0.00515 |
