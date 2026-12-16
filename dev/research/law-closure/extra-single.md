# Three additional one-coordinate fits

Written pointwise laws for three [extra masks](slices.csv). Work with
iid observations, compatible holds and exact global likelihood. The
scope comprises every non-atomic truth on the two continuous slices
and every law on the count slice, including the degenerate one.

| Family | Held | Free | Result |
|---|---|---|---|
| bbinom | alpha, beta | size | Exact recovery eventually almost surely |
| genbeta | scale, shape1, shape2 | shape3 | Unique finite fit and root-$n$ Gaussian limit |
| tlambda | mu, sigma | lambda | Gaussian, compensated Poisson or exact uniform fit |

## Beta-binomial size

Fix $\alpha,\beta>0$. Write $p_D$ for the law of a binomial count
with integer size $D\ge0$ and success probability mixed by
$V\sim\mathrm{Beta}(\alpha,\beta)$. All cells $0,\ldots,D$ have
positive mass. As $D\to\infty$, the count divided by $D$ converges
to $V$ in probability on this mixture construction, by the conditional
variance bound $1/(4D)$. Thus the probability of any fixed finite
prefix tends to zero. This proves the [closure claim](counts.md#beta-binomial)
and guarantees attainment on any nonempty sample of nonnegative
counts. Take the least winning integer for a measurable choice.

At true size $D_0$, let $m=\min_{j\le D_0}p_{D_0}(j)>0$ over
nonnegative cells. All sufficiently large sizes put less than $m$
on the entire prefix, so lose strictly for every sample from truth.
All smaller sizes than $D_0$ eventually lose by observation of
$D_0$. Each of the finitely many remaining wrong sizes larger than
$D_0$ has strictly negative expected log ratio by relative entropy.
The strong law excludes them simultaneously. Thus every maximizer
equals $D_0$ eventually almost surely, even at size one. At the only
compatible atom $D_0=0$ the unique winner is zero at every positive
sample size.

## Generalized beta power

Write the fixed scale and first two shapes as $b,p,q>0$ and the free
power as $a>0$. By the [closure](beta.md#generalized-beta),
$X=bV^{1/a}$ with $V\sim\mathrm{Beta}(p,q)$ gives every non-atomic
truth. The two power ends yield only $\delta_0$ and $\delta_b$.
For $y=\log(b/x)>0$ the log density up to a constant is
$$
 \log a-pay+(q-1)\log(1-e^{-ay}).
$$
Its second derivative in $a$ is
$$
 -a^{-2}+(1-q)\frac{y^2}{4\sinh^2(ay/2)}
 \le -\min(1,q)a^{-2}.
$$
The log density tends to $-\infty$ at both power ends. Thus any
nonempty interior sample has a unique finite maximum, the score
zero. With $U=-\log V$, let
$$
 I=E\left[\left(1-pU+(q-1)U/(e^U-1)\right)^2\right].
$$
The
[scale-family proof](beta.md#generalized-beta-with-only-the-power-free)
gives strong consistency and
$\sqrt n(\hat a-a_0)\Rightarrow N(0,a_0^2/I)$.
Indeed $I$ is the positive information in $\log a$. The proof also
applies at $q=1$ since $p$ is fixed, so the product $pa$ identifies
the power.

## Tukey lambda shape

The [compatible shapes](shapes.md#tukey-lambda) are exactly
$-\infty<\lambda_0\le1$. Holding $\mu$ removes the lower fitting
bound. Standardize by the known $\mu,\sigma$ and use the quantile
$Q_l(u)=(u^l-(1-u)^l)/l$ with its logit continuation at zero.
For $l<1$ the maximum standardized density is $2^{l-2}$ by
minimizing $Q_l'(u)=u^{l-1}+(1-u)^{l-1}$ at $1/2$.
This excludes escape to $-\infty$ on any finite sample by comparison
with the positive logistic likelihood. Upper semicontinuity including
the full uniform density at contact gives attainment. Use any
measurable maximizing choice. The following global results give
uniqueness with probability tending to one.

* **$\lambda_0<1/2$.** In the [regular theorem](../evaluations/2026-12-13-tukey-regular.md#statement)
  retain just the shape score
  $S=-\partial_l Q_l'/Q_l'+Q_l''\partial_l Q_l/(Q_l')^2$
  at $l=\lambda_0$ and a uniform quantile index. With $I=E[S^2]$,
  $\sqrt n(\hat\lambda-\lambda_0)\Rightarrow N(0,I^{-1})$.
  Both zero and $-1$ are ordinary interior values here.
* **$1/2\le\lambda_0<1$.** Let $h$ be the relative outward change of
  radius from $\sigma/\lambda_0$. Both endpoint displacements in
  radius units equal $h$, and the fitted shape is exactly
  $\lambda_0/(1+h)$ locally. The [shape-only theorem](../evaluations/2026-12-13-tukey-joint.md#additional-corollary-for-shape-only)
  restricts the fixed-scale likelihood to this diagonal, including
  global localization and strict local concavity. At $1/2$ the two
  unit-information Gaussian edge scores add, so
  $\sqrt{n\log n}(\hat\lambda-\lambda_0)\Rightarrow N(0,1/8)$.
  Above $1/2$, superpose the independent processes in the
  [edge theorem](../evaluations/2026-12-13-tukey-joint.md#limit-experiment-and-theorem).
  For $\gamma=1/\lambda_0$, their union $\Pi$ has intensity
  $\rho(dy)=2\gamma y^{\gamma-1}dy$ on $(0,\infty)$.
  Then $n^{\lambda_0}(\hat\lambda-\lambda_0)\Rightarrow-\lambda_0 Z$,
  where $Z>-\min\Pi$ is the unique root of
  $$
   \int y^{-1}(\Pi-\rho)(dy)
      +\sum_{y\in\Pi}\{(y+Z)^{-1}-y^{-1}\}=0 .
  $$
  Compensate in $L^1$ at zero and in mean square at infinity.
  This is the sum of the two edge scores divided by $\gamma-1$.
* **$\lambda_0=1$.** The uniform density $1/2$ beats the strict
  peak bound at every smaller shape on every nonempty compatible
  sample. Thus $\hat\lambda=1$ exactly. Shape two at the same
  supplied scale has half the radius and is outside this fitted
  closure. It still gives samples on which one wins, under
  [misspecification](../evaluations/2026-12-13-tukey-guide.md#two-uniform-representations).
