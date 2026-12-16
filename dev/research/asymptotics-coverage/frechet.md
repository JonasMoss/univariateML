# Fréchet fits at and beyond the free shape bound

[Pointwise map](README.md) · [Fréchet dossier](../../../univariateML-cpp/include/cppunivariate/distributions/frechet/README.md) · [GEV proof](gev.md)

Take iid data with finite true Fréchet coefficients $(\lambda,\mu,\sigma)$,
$\lambda,\sigma>0$. Fix any proper subset of the coefficients at truth.
The fitted bound $\lambda\ge1$ applies **only when both shape and
threshold are free**. Assume the truth belongs to this fitted domain.
In particular, holding $\lambda$ at any positive value allows a free
threshold. Holding $\mu$ allows fitting all positive shapes.

## Result

A finite global maximum exists eventually almost surely. Every measurable
global selection is consistent, and the maximizer is unique with
probability tending to one. For $\theta$ the free coordinates in the
reported parametrization, let $I$ be their one-observation score
covariance at truth and $Z\sim N(0,I^{-1})$. Then
$$
 \sqrt n(\hat\theta-\theta_0)\ \Rightarrow\
 \operatorname*{argmin}_{h\in C}(h-Z)^T I(h-Z).
$$
Use the whole space for $C$ except at $\lambda_0=1$ with both shape
and threshold free, where $C=\{h:h_\lambda\ge0\}$. In this latter case
the indicator of **exact** selection of one converges jointly to
$1_{\{Z_\lambda<0\}}$, with limiting probability $1/2$.

This covers all seven finite interior masks in the map, with the
one-sided law also given at the active end of the two free-shape,
free-threshold masks. Gumbel truth is a separate row.

## Lean scope for moving thresholds

[Global selection](../../lean/Asymptotics/Families/FrechetBoundSelection.lean)
and [slice uniqueness](../../lean/Asymptotics/Families/FrechetBoundLimit.lean)
hold with probability tending to one for $\lambda\ge1$. The
[coordinate laws](../../lean/Asymptotics/Families/FrechetBoundLaw.lean)
at $\lambda=1$ include the all-free and scale-held masks. See the
[common comparison proof](pointwise-tools.md#one-bound-with-moving-support).

With shape held, [`fixed_joint_law` and `fixed_threshold_law`](../../lean/Asymptotics/Families/FrechetFixedLaw.lean)
give the ordinary Gaussian law for **every** $\lambda>0$. A feasible
local maximum strictly dominates all other trials. The
[window proof](pointwise-tools.md#fixed-positive-shape) produces such a
maximum with probability tending to one. The formal conclusions cover
all measurable exact global fits with vanishing failure probability.
Eventual almost sure attainment in the written result is stronger.

## Proof for moving thresholds

In [GEV coordinates](gev.md#global-attainment-and-consistency) write
$$
 (m,s,\xi)=(\mu+\sigma,\sigma/\lambda,1/\lambda).
$$
This is a diffeomorphism onto the positive-shape GEV region. Indeed
$1+\xi(x-m)/s=(x-\mu)/\sigma$ and the density at lower contact is zero.
The score calculation in the [GEV proof](gev.md#score-and-support) uses
$(e,\log a,\alpha)=(\mu,\log\sigma,\lambda)$, so the information here
is obtained by multiplying the log-scale score by $1/\sigma$, reordering
and retaining the free entries.

If shape is free, first enlarge the competitors to the whole GEV domain
$-1\le\xi\le1$. The global compactness and relative entropy argument
there applies to every sequence competitive with truth. In particular,
eventually even the superlevel set at truth lies in a compact box with
$\xi\ge\xi_0/2>0$. Otherwise a subsequence in the larger compact box
would have a limit law distinct from truth. This rules out the Gumbel
escape. Intersect the smaller box with the actual restrictions, including
$s/\xi=\sigma_0$ if scale is held. These are closed in the box, hence
the restricted maximum is attained and all choices are consistent.
If $\lambda$ is held, the same argument works on the fixed $\xi$ slice,
using the [held-shape bounds](gev.md#held-shapes-outside-the-free-interval)
when $0<\lambda<1$. In particular this also proves the Gaussian result
for GEV with fixed $\xi>1$ and both location and scale free.

Apply the [localization and Hessian argument](gev.md#localization-and-exact-bound-selection)
in the **free Fréchet coordinates**. For any finite $\lambda_0>0$ take
a compact neighborhood with $\lambda\ge c>0$ in the smooth extension.
The square root derivative envelope at infinity is then
$O(x^{-(1+c)/2}(1+\log x))$, which is square integrable. At the threshold
the exponential cutoff still dominates every inverse power. With
probability tending to one the minimum true excess exceeds
$\sigma_0/(2\log n)^{1/\lambda_0}$, since the inverse powered excesses
$(\sigma_0/(X_i-\mu_0))^{\lambda_0}$ are standard exponential.
Thus the $A\sqrt{\log n/n}$ neighborhood used in that proof clears
the data. The local negative Hessian, score CLT and projection argument
apply unchanged. The sign of the bound is reversed because it is a
lower bound in $\lambda$. The compact selection argument there also
applies on each restricted slice.

## Proof for a fixed threshold

For $y_i=\log(X_i-\mu)$ and $b=\log\sigma$ the mean log likelihood,
up to a data term, is
$$
 \log\lambda+\lambda(b-\bar y)
       -n^{-1}\sum_i \exp(\lambda(b-y_i)).
$$
With both coefficients free it is strictly concave in
$(\lambda,\lambda b)$, and maximizing in $b$ gives the profile
$\log\lambda-\log(n^{-1}\sum_i e^{\lambda(\bar y-y_i)})-1$.
This tends to $-\infty$ at both ends for nonconstant samples.
With $b$ fixed, strict concavity in $\lambda$ and the same profile
upper bound suffice. With $\lambda$ fixed, strict concavity in $b$
and attainment follow directly. Hence every such fit is unique and
finite almost surely for $n\ge2$. Consistency and the Gaussian law
are the inverse-Weibull transfer on positive excesses in
[Frechet.lean](../../lean/Asymptotics/Families/Frechet.lean)
and [FrechetHeld.lean](../../lean/Asymptotics/Families/FrechetHeld.lean).

The moving-threshold extensions at $\lambda=1$ and at fixed
$0<\lambda<1$ are written proofs. The earlier
[moving-threshold Lean theorem](../../lean/Asymptotics/Families/FrechetLimit.lean)
assumes the [strict interior](../../lean/Asymptotics/Families/FrechetMajorantVector.lean)
$\lambda>1$.
