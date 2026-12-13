# Half-t and Pareto IV, six boundary and interior cases

13 December 2026 · [Coverage map](../asymptotics-coverage/README.md)

The sample minimum enters the likelihood in different ways. A free
half-t endpoint is always the minimum. In the Pareto IV problem here
the fitted distribution has a **held** minimum parameter $\mu$. It
can approach a Pareto law starting at a larger value $\mu+\sigma$.
With scale free this new endpoint is at the sample minimum if that
limiting family wins. Sometimes a finite Pareto IV wins instead.

The linked arguments concern global mathematical maximizers, allowing
the accessible boundary distributions. The new proofs are written
and have not been formalized in Lean. They do not certify decisions
made by the numerical fitters.

## Half-t

[Global proof](2026-12-13-ht-global.md) ·
[Estimator and likelihood laws](2026-12-13-ht-fit.md) ·
[Subunit truth and exact held-scale criterion](2026-12-13-ht-subunit.md)

Write $X=\mu_0+\sigma_0|T_{\nu_0}|$, including the half-normal
at $\nu_0=\infty$. Estimate both the endpoint and the degrees of
freedom. The scale can be held at truth or estimated. The
[dossier](../../../univariateML-cpp/include/cppunivariate/distributions/ht/README.md)
restricts the fitted $\nu$ to $[1,\infty)$ in both cases. Dropping
that bound with all coefficients free makes the likelihood unbounded.

| True $\nu_0$ | Fitted shape and scale |
|---|---|
| $0<\nu_0<1$ | The restriction excludes truth. Eventually $\hat\nu=1$ almost surely. A free scale converges to a strictly larger value than $\sigma_0$, with a root-$n$ Gaussian fluctuation. |
| $1$ | Limiting probability $1/2$ of exact selection of the floor. The joint root-$n$ limit is a Gaussian projected onto the permitted half-space in information distance. |
| $1<\nu_0<\infty$ | Root-$n$ Gaussian with inverse information for the estimated shape and any free scale. |
| $\infty$ | Limiting probability $1/2$ of a half-normal supremum with no finite maximizing shape. The joint limit uses $1/\hat\nu$ and any free scale, with the same projection rule. |

In every row $\hat\mu=X_{(1)}$ and
$$
 n(\hat\mu-\mu_0)\Rightarrow \mathrm{Exp}\big(2 f_{\nu_0}(0)/\sigma_0\big)
$$
in rate convention, where $f_{\nu_0}$ is the ordinary standard Student
or normal density. The limiting endpoint is independent of the other
limits. Holding $\mu$ at truth instead removes the fitting floor, so
one is an interior shape and all positive finite shapes are compatible.
The three previously open rows are the free-endpoint interior with and
without scale fitted, and the all-free half-normal face. The results also
give the half-normal limit with scale held.

**Exact decision at held scale.** Use $m=X_{(1)}$ or the held endpoint
and $z_i=(X_i-m)/\sigma$. The log likelihood is strictly concave in
$\nu/(\nu+1)$ after this endpoint choice. The half-normal strictly
beats every finite shape exactly when
$$
                \sum_i(1+2z_i^2-z_i^4)\ge0.
$$
If the sum is negative, there is a unique finite maximizing shape.
The [score proof](2026-12-13-ht-subunit.md#2-exact-shape-decision-at-a-fixed-scale)
also distinguishes a floor fit from an interior one. These statements
hold on every nonempty feasible sample, including ties. With scale
free the analogous sign at the fitted half-normal scale is justified
at half-normal truth with probability tending to one.

## Pareto IV

[Global proof and Burr transfer](2026-12-13-pareto4-global.md) ·
[Estimator and likelihood laws](2026-12-13-pareto4-fit.md)

For true log excesses
$Y=\log(X-\mu)=\log\sigma_0+\mathrm{Exp}(\lambda_0)$, fit both shapes
$\alpha,\gamma$. Write $\lambda=\alpha\gamma$, the tail exponent,
and $\tau=1/\gamma$, the width of the transition in the log density.

| Held | Limit in the atlas | Selection |
|---|---|---|
| $\mu$ | 4 | Shifted Pareto with limiting probability about 97.17%, finite Pareto IV about 2.83%. |
| $\mu,\sigma_0$ | 4 and 5 | Same experiment under two names. Shifted Pareto almost surely at every sample size. |

The probability in the first row is a numerical estimate of a
[Poisson expectation](2026-12-13-pareto4-fit.md#exact-limiting-selection-probability).
In both rows $\sqrt n(\hat\lambda/\lambda_0-1)$ tends to a standard
normal. With scale held the width is exactly zero on the winning
face and the endpoint is fixed. The earlier Burr held-scale
description in the map has been corrected to match its
[existing theorem](../../lean/Asymptotics/Families/InverseBurrPowerSupport.lean).
With scale free, scale and width have a joint rate-$n$ limit
independent of the first-order exponent estimate. Conditional on a
finite fit, $\hat\gamma$ grows at order $n$ and $\hat\alpha$ shrinks
at order $1/n$.

The endpoint convention matters. An observation exactly at a held
Pareto endpoint costs $\log 2$ in the limiting log likelihood.
A movable endpoint can approach contact from below and avoid that
penalty. Under continuous Pareto sampling a tie at a held endpoint
has probability zero.

## Numerical checks

Run from the repository root with NumPy and SciPy.

```sh
nice -n 10 python3 dev/research/evaluations/2026-12-13-ht-check.py
nice -n 10 python3 dev/research/evaluations/2026-12-13-pareto4-check.py
nice -n 10 python3 dev/research/evaluations/2026-12-13-pareto4-probability.py
```

### Half-t scores and projection

The [half-t script](2026-12-13-ht-check.py) uses seed 20261213,
512 samples per row and paired hold patterns. It checks information
by integration and scores by finite differences. For a free endpoint
and scale the median absolute errors in total log gain at trials given
by the quadratic maximizer were

| Truth | $n=1{,}024$ | $n=16{,}384$ |
|---|---:|---:|
| Half-normal | 0.02988 | 0.00736 |
| $\nu_0=1$ | 0.02497 | 0.00623 |
| $\nu_0=4$ | 0.04091 | 0.00995 |

At the larger size, for each active shape the first-order score sign
and the actual derivative sign at the fitted boundary disagreed in
5 of 512 draws with scale free, and zero with scale held.
These comparisons evaluate trial likelihoods and boundary scores.

The additional subunit check uses seed 20261214, true $\nu_0=1/2$
and unit scale. Quadrature in the beta variable
$Y^2/(\nu_0+Y^2)$, here $Y=X-\mu_0$, gives projected scale
1.651605 and scale curvature 0.387782. The median scale fitted at
the floor was 1.64267 and 1.65393 at the two sizes. The median
absolute error of the linear approximation to the root-$n$ log-scale
fluctuation fell from 0.04762 to 0.01161. All 512 floor derivatives
favored the floor at each size in both masks.

### Pareto IV profiles and selection probability

The [paired likelihood check](2026-12-13-pareto4-check.py) uses
seed 20261213 and 2,048 draws. It profiles the rate, solves for a
local maximum in log scale, and compares 25 widths from 1 to 12
in units of $n\lambda_0\tau$ with coupled Poisson trials. The
median absolute peak gain error fell from 0.007732 at $n=1{,}024$
to 0.001916 at $n=16{,}384$, and selection disagreements from
8 to 1. Every positive-width held-scale trial lost. The finite grid
can miss alternative stationary points and off-grid winners.

The [independent calculation of the limiting probability](2026-12-13-pareto4-probability.py)
uses 2,097,152 Poisson paths at seed 20261213. There were 59,324
finite-fit witnesses, giving 0.028288 with Monte Carlo standard
error 0.0001145. The finest two grids agreed on the count. There
were three additional unresolved paths over $1<t\le128$.

To explain the search, take the marks $U_0=0,U_1,\ldots$ of the
Pareto IV proof. Set $z=d/t$. For any finite set of weights $w_i\ge0$
summing to one, provided $t w_i\le1$,
$$
 tz-\sum_{i\ge0}\log(1+e^{z-U_i/t})
 \le \sum_i w_i U_i-\sum_i H(t w_i)
$$
by the binary entropy bound $\log(1+e^x)\ge px+H(p)$,
$H(p)=-p\log p-(1-p)\log(1-p)$. The right side is convex in $t$
for fixed weights. Negative values at both ends therefore eliminate
a whole width interval for all $z$. The script refines the remaining
intervals and checks positive trials with a geometric bound on the
unseen marks. At 384 marks the probability of violating this last bound
is below $4.35\cdot10^{-13}$ per path. A separate exponential moment
bound in the script puts the probability of a win beyond width 128
below $4.37\cdot10^{-6}$. These analytical allowances do not cover
floating-point errors or Monte Carlo variability. The reported
probability is an estimate, without interval certification.
