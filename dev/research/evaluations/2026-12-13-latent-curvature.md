# Stationary curvature after grouping observations

The [fixed-size beta-binomial proof](2026-12-13-bbinom-uniqueness.md) and the [open discretized gamma inequality](2026-12-13-dgamma-curvature.md) use different ways to control a common obstruction. Grouping hides information. Even when observed scores average to zero, the mean conditional variance of a score can exceed its original variance. The examples below show this can produce multiple global maxima.

## What transfers

Let a regular natural exponential family have statistic $T\in\mathbb R^d$, log normalizer $A$ and carrier $\nu$. Observe a label $k$ with probabilities $h_k(y)$ conditional on the latent draw $y$, independent of the parameter given $y$. For cells of positive probability,
$$
 p_k(\theta)=\int h_k(y)e^{\theta\cdot T(y)-A(\theta)}\,\nu(dy),\quad
 \nabla\log p_k=\mu_k-\mu,\quad
 \nabla^2\log p_k=\Sigma_k-\Sigma,
$$
where $\mu,\Sigma$ are the unconditional mean and covariance of $T$, and subscripts condition on the label. These identities follow by differentiating in the interior of the natural domain.

For fixed parameters, a finite cell list and a direction $v$, maximize $\sum_k w_k v^\top\Sigma_k v$ over normalized nonnegative weights satisfying $\sum_k w_k\mu_k=\mu$. If feasible, this linear program has an optimal vertex on at most $d+1$ cells by the rank bound. Its dual minimizes $b+\lambda\cdot\mu$ subject to $b+\lambda\cdot\mu_k\ge v^\top\Sigma_k v$. Thus an affine upper bound on conditional variances can certify negative curvature. A strict bound at one occupied cell suffices if the dual value equals $v^\top\Sigma v$. This relaxation includes real histograms. A violating vertex need not be a rational sample, and an indefinite stationary Hessian alone does not imply a global tie.

For a smooth one-dimensional profile with unique interior conditional optimizers, only the tangent direction at each stationary point is needed. The gradient term in the second derivative along the profile then vanishes. Strictly negative profile curvature at every zero of its derivative implies at most one stationary point. Existence still requires a boundary analysis. An arbitrary multiparameter model need not have such a profile.

For the beta-binomial the latent draw is a Beta variable $Y$, the statistic is $(\log Y,\log(1-Y))$ and the observation is binomial given $Y$. For discretized gamma the statistic is $(\log Y,Y)$ and the observation specifies a unit interval. The gamma reduction constructs a candidate affine upper bound simultaneously for all intervals. The beta-binomial proof instead interpolates the count and uses two Jensen inequalities.

## A smaller exact test for beta-binomial histograms

The following alternative illustrates how dual constraints restrict supports. It is independent of the interpolation argument. Use [TASK-275 notation](2026-11-25-bbinom3-math-report.md#setup) at size $m\ge2$. The two stationary moment constraints are $E H_a(X)=E H_b(m-X)=H_{a+b}(m)$. Put $U=E J_a(X)$, $W=E J_b(m-X)$. To minimize
$$
 \frac{UW}{U+W}=\min_{0\le\lambda\le1}\{\lambda^2U+(1-\lambda)^2W\}
$$
over feasible histograms, choose a joint minimum, then a vertex minimizing the linear expression at that $\lambda$. Both $U,W$ are positive by stationarity so $0<\lambda<1$. Linear programming duality gives a slack
$$
 r_k=\lambda^2J_a(k)+(1-\lambda)^2J_b(m-k)-\rho H_a(k)-\sigma H_b(m-k)-\delta\ge0
$$
vanishing at all occupied cells. Set $T=a+b+m-1$, $z_k=(a+k)/(b+m-1-k)$ for $0\le k<m$. At $z=z_k$,
$$
 T z_k(a+k)(r_{k+1}-r_k)
 =\lambda^2(1+z)-(1-\lambda)^2 z^2(1+z)-T\rho z+T\sigma z^2 .
$$
Two nonadjacent interior contacts $i<j$ would force the cubic to have weak signs $-,+,-,+$ at the four increasing points indexed by $i-1,i,j-1,j$. Its third divided difference would be nonnegative, since each value is divided by the product of its three signed distances to the other points. Its leading coefficient is strictly negative, a contradiction.

Thus up to padding with zero weights it suffices to check $\{0,i,m\}$ with $1\le i<m$ and $\{0,i,i+1\},\{i,i+1,m\}$ with $1\le i<m-1$. This gives $3m-5$ triples before reflection, down from $\binom{m+1}3$.

### Finite cross-check

[bbinom_triples.py](2026-12-13-curvature/bbinom_triples.py) uses Python with `python-flint==0.9.0`. Pass sizes as arguments, for example `python3 bbinom_triples.py 8 9 10`. It uses the [cleared polynomial formulas](2026-11-25-bbinom3-math-report.md#exact-proof-for-sizes-four-through-eight) in coordinates $r=a/b$, $s=1/(a+b)$. Multiplying each rising-factorial factor by $(1+r)s$ gives bases $r,1,1+r$ and step $(1+r)s$. The omitted powers of the common scale are positive.

On each rectangle a strict positive sign for a negative weight numerator excludes feasibility, and a strict positive curvature numerator $N$ proves the desired inequality. Strip common monomials on the original open quadrant only. Alternate axes and replace the selected coordinate by $x/(2+x)$ or $1+2x$, clearing the first denominator to the polynomial degree in that coordinate. The first branch inherits the old lower edge and the second includes zero, so the seam is covered. Nonnegative coefficients with at least one positive surviving all included lower edges suffice. An unresolved branch raises an exception. The output gives size, triples after reflection, infeasible leaves, curvature leaves and maximum depth. Exact runs gave the following counts.

~~~text
8 10 58 73 13
9 11 59 72 13
10 13 73 95 15
11 14 82 105 12
12 16 94 126 14
13 17 97 121 17
14 19 111 148 16
15 20 128 166 18
16 22 136 181 17
~~~

## Why matching moments needs extra structure

Neither of the following examples concerns the actual beta-binomial or discretized gamma. They test possible assumptions for a general theorem. Every decimal here is exact.

### One parameter, even with strict total positivity

On the ordered latent space $(-3,-1,0,1,3)$ use masses proportional to $h(t)e^{\theta t}$ with carrier $(1,1,220,1,1)$. Observe the sign. This is deterministic interval grouping. The outer probabilities have ratio $p_+/p_-=e^{4\theta}$, so the observed parameter is identifiable. Even the matrix of cell probabilities at increasing parameter values is strictly totally positive. Expanding each selected cell column gives a sum of ordered minors of the strictly totally positive exponential kernel, all with positive weights, followed by positive row normalization.

Take one observation in each cell. At zero the score vanishes by symmetry and the per-observation curvature is $2/3-20/224>0$, the empirical average conditional variance minus the full variance. Set $x=\cosh\theta\ge1$. The ordinary sample likelihood is
$$
 880 x^2/(220+8x^3-4x)^3.
$$
Its log derivative with respect to $x$ has numerator $440-56x^3+4x$ over a positive denominator. This numerator decreases strictly on the ray and vanishes at 2. There are exactly two global fits, $\theta=\pm\operatorname{arcosh}(2)$.

### Two parameters and strictly curved cell centroids

On nine ordered latent atoms assign mass proportional to
$h(t)\exp(\theta t+\eta\phi(t))$, with $(\theta,\eta)\in\mathbb R^2$. Use the following totals at each magnitude, split equally between signs when nonzero.

| Magnitude | 0 | 1 | 2 | 12 | 13 |
|---|---:|---:|---:|---:|---:|
| $\phi(t)$ | 0 | 2 | 5 | 36 | 10000 |
| Carrier mass | .5988 | .4 | .0005 | .0005 | .0002 |

Observe seven ordered cells. Merge 2 and 12, merge −2 and −12, and keep the other atoms separate. The observed law identifies both parameters from the probability ratios of the singletons $\pm1$ to zero. The latent graph has strictly increasing successive slopes. Every ordered triple of conditional centroids has the same strict orientation as three latent graph points, by expanding the determinant as an expectation over independent draws from the three cells.

Take counts 18,266 at zero, 515 at each of $\pm1$, 350 in each merged cell and 2 at each of $\pm13$. The sample size is 20,000. At $(0,0)$, the first statistic matches by symmetry, and for the second
$$
 .0515(2)+.035(20.5)+.0002(10000)
 =.4(2)+.001(20.5)+.0002(10000).
$$
The per-observation log likelihood has strictly positive $\theta$ curvature there,
$$
 .035(25)-(.4+.001(74)+.0002(169))=.3672.
$$

To exclude *all* maximizers on the symmetry axis $\theta=0$, let $Z(\eta)$ be the normalizer on that axis. The $\eta$ score there equals
$$
 2+.103+.035\,E_{\eta}[\phi\mid t\in\{2,12\}]- Z'(\eta)/Z(\eta).
$$
The full mean $Z'/Z$ increases strictly. At $\eta=-10^{-4}$, $Z'<.8+.0205+2/e$ and $Z>.99$, hence the full mean is below 2. At $\eta=10^{-4}$, $Z'>2e$ and $Z<1.01$, hence the full mean exceeds $2+.103+.035(36)$. On the intervening interval the derivative of the first three terms is at most $.035(31)^2/4$. The derivative of the full mean is at least
$$
 \Pr_{\eta}(t=0)\Pr_{\eta}(|t|=13)10^8
 \ge .5988(.0002)e^{-1}10^8/(1.01)^2>3000
$$
by the independent-copies variance formula. Thus the score has its only zero at the origin, the strict maximum on that axis.

A maximum exists. Any positive likelihood superlevel bounds each singleton probability below since all cells occur, and the two log ratios identify and bound both parameters. Hence the superlevel is compact. The origin has positive transverse curvature, so no maximum lies on the axis. Reflection in $\theta$ now gives at least two distinct global maximizers. This example also has a locally unique smooth inner maximum in $\eta$ near the origin by the strict second derivative, with zero mixed derivative there by symmetry.
