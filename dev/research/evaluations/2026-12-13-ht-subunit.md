# Half-t below the fitted shape floor

13 December 2026 · [Global argument](2026-12-13-ht-global.md) ·
[Half-t dossier](../../../univariateML-cpp/include/cppunivariate/distributions/ht/README.md)

This written proof covers the two fits with a free endpoint and free
shape, with the scale either free or held at its true value. The true
degrees of freedom satisfy $0<\nu_0<1$. This is **misspecified fitting**
under the declared shape restriction. Section 2 also gives an exact
sample criterion for any held scale. The new results here have not
been formalized in Lean.

## 1. Domain and result

The dossier's fit domain exempts a free shape from the lower bound
only when $\mu$ is held. The Details section explicitly includes
the held-scale case in the restriction. In
[mle.hpp](../../../univariateML-cpp/include/cppunivariate/distributions/ht/mle.hpp),
when both $\mu$ and $\nu$ are free, `ht_accuracy_search` uses
`free_threshold_search` starting at $\log\nu=0$ with scale held.
In [cert.hpp](../../../univariateML-cpp/include/cppunivariate/distributions/ht/cert.hpp)
the certified search also starts at zero in this case and flags that
edge as restricted. The free-scale half-tie exception to evaluating
the floor requires exactly half the sample at the minimum. It is
absent almost surely for continuous sampling and $n\ge3$.
The [existence atlas](../existence-atlas/atlas.csv) row for ht with
$\sigma$ held uses the same fitted interval $1\le\nu<\infty$.
All results concern exact likelihood optimization.

Write $Y=X-\mu_0\sim \sigma_0|T_{\nu_0}|$ for the true excess, with
$T_\nu$ a standard Student variable. Let $f_\nu$ denote its Student
density, and put $c=2f_{\nu_0}(0)/\sigma_0$.
With scale held put $\sigma_*=\sigma_0$. With scale free take the
unique $\sigma_*>0$ solving
$$
 E W=1/2,\qquad W=\frac{Y^2}{\sigma_*^2+Y^2}.                 \tag{1}
$$
In the latter case $\sigma_*>\sigma_0$. Expectations are under the
true law unless marked otherwise.

**Theorem.** The unique population log-likelihood maximum is at
$(\mu,\nu,\sigma)=(\mu_0,1,\sigma_*)$. Almost surely for all
sufficiently large $n$ the exact global MLE is finite and unique,
with $\widehat\mu=X_{(1)}$ and
$\widehat\nu=1$ **exactly**. With free scale,
$$
 \left(n(\widehat\mu-\mu_0),
       \sqrt n\log(\widehat\sigma/\sigma_*)\right)
 \ \Rightarrow\ (E_1/c,G/H),\qquad
 H=4E[W(1-W)],\qquad G\sim N(0,1-H),                        \tag{2}
$$
where $E_1$ is standard exponential independent of $G$, and
$0<H<1/2$. With scale held only the first coordinate remains.
The same convention of dropping the scale coordinate applies below.
Assign arbitrary estimates on any exceptional failure event.

## 2. Exact shape decision at a fixed scale

With $z=(x-\mu)/\sigma\ge0$ and $r=z^2$ write
$$
 A(\nu)=\log f_\nu(0),\qquad
 S_\nu(r)=\partial_\nu\{A(\nu)-(\nu+1)\log(1+r/\nu)/2\}.
$$
For each $r\ge0$, $(\nu+1)^2S_\nu(r)$ is strictly decreasing on
$(0,\infty)$. First, the digamma difference formula gives
$$
 A'(\nu)=\tfrac12\int_0^\infty e^{-\nu x}\tanh(x/2)\,dx>0.
$$
Indeed use
$\psi(b)-\psi(a)=\int_0^\infty(e^{-at}-e^{-bt})/(1-e^{-t})\,dt$
for $b>a>0$ (integrate the geometric series and use the digamma
series), take $a=\nu/2$, $b=(\nu+1)/2$, substitute $t=2x$ and
subtract $1/(2\nu)$ from the halved difference.
Consequently
$$
 (\nu+1)^2 A'(\nu)
  =\tfrac12\int_0^\infty t e^{-t} g(t/(\nu+1))\,dt,\qquad
 g(x)=\frac{e^x\tanh(x/2)}{x}
     =\frac{e^x-1}{x}\frac{1}{1+e^{-x}} .
$$
Both factors are positive and strictly increasing for $x>0$.
This normalizer term strictly decreases to $1/4$ by dominated
convergence, using any fixed positive starting shape. Second,
$\partial_r S_\nu(r)=(1-r)/(2(\nu+r)^2)$, whence
$$
 (\nu+1)^2 S_\nu(r)=(\nu+1)^2 A'(\nu)
  +\tfrac12\int_0^r(1-u)\left(\frac{\nu+1}{\nu+u}\right)^2du . \tag{3}
$$
The integrand including the factor $1/2$ has $\nu$ derivative
$-(\nu+1)(u-1)^2/(\nu+u)^3\le0$, proving the claim.

Thus **the log likelihood is strictly concave in
$\xi=\nu/(\nu+1)$** with scale and residuals fixed, since (3)
is the derivative in that coordinate. If the endpoint is free
it is profiled exactly at the minimum for every shape, including
the half-normal face, by strict decrease of the density with distance.
This fixes all the residuals independently of shape. The following
criterion applies to every nonempty feasible sample, including ties
and any number of distinct positive residuals. Put
$$
 B=\sum_{i=1}^n(1+2z_i^2-z_i^4).
$$
The derivative at $\xi=1$ from the left equals $B/4$ by (3),
and the value there is the half-normal log likelihood by the
Student limit.

* If $B\ge0$, the half-normal strictly beats every finite shape,
  including at $B=0$.
* If $B<0$, the finite maximizer is unique and strictly beats
  the half-normal. With a free endpoint it is the floor exactly
  when $\sum_i S_1(z_i^2)\le0$. Otherwise solve the single score
  root above the floor. With a held endpoint the unique root is
  sought on $(0,\infty)$, since at fixed scale the log likelihood
  tends to $-\infty$ as $\nu\downarrow0$ by $f_\nu(0)=O(\sqrt\nu)$.

This strengthens the [one-magnitude and generic results](2026-11-27-uniq-locscale-math-report.md#ht-held-sigma)
for both held-scale masks. It does not imply concavity after
profiling a free scale.

For subunit truth with $\sigma=\sigma_0$ and $\mu=\mu_0$, the
true mean shape score at $\nu_0$ is zero by differentiating the
normalization. This is justified locally by a density bound of order
$(1+y)^{-1-\nu_0/2}$ and a score bound of order $1+\log(1+y)$.
By (3) the expected score is strictly negative at every $\nu>\nu_0$.
In particular the constrained population maximizer has $\nu=1$.
A smaller endpoint strictly reduces the log density everywhere
on the true support, and a larger one loses positive true mass.
The half-normal has expected log likelihood $-\infty$ because
$E Y^2=\infty$.

## 3. Projection with scale free

The population endpoint comparison remains the same. For fixed
finite $\nu>0$ write $t=\nu\sigma^2$, $t_0=\nu_0\sigma_0^2$ and
$w=Y^2/(t+Y^2)$. At the true endpoint the log density is
$$
 \log 2-\tfrac12\log t-\log B(1/2,\nu/2)
       +\tfrac{\nu+1}2\log(1-w),                              \tag{4}
$$
using the beta function. The log-$t$ score is
$((\nu+1)w-1)/2$. Its expectation is strictly decreasing from
$\nu/2$ to $-1/2$, giving a unique optimizing $t=t(\nu)$.
The root is smooth by implicit differentiation, since
$\partial_{\log t}w=-w(1-w)$ and $0<w<1$ almost surely.
All differentiations on compact positive parameter boxes are
dominated by a constant times $1+\log(1+Y)$, which is integrable.

For each $\nu>\nu_0$, at this root the true and fitted laws of
$w$ have the same mean $1/(\nu+1)$, since under the fitted law
$w\sim\operatorname{Beta}(1/2,\nu/2)$ by substitution. We claim
that the true law has **strictly larger expectation for every
strictly convex function** with both expectations finite.
Indeed the density ratio of truth to fit is unchanged by the
common monotone transformation to $w$. Its log derivative in
$u=Y^2$ is
$$
 \frac12\left\{\frac{\nu+1}{t+u}
              -\frac{\nu_0+1}{t_0+u}\right\}.
$$
The numerator over a positive common denominator is affine with
strictly positive slope, and the ratio tends to infinity as
$u\to\infty$. Thus the density difference has at most two sign
changes. Equal mass and equal mean require at least two. With one
change at $w_1$, integration against $w-w_1$ would be nonzero,
and the laws differ by their tail powers. Hence the signs are
$+,-,+$ in order. Subtract from any strictly convex test function
its secant line through the two crossings. This leaves its
expectation difference unchanged and makes its signs match the
density difference, proving the claim.

Since the expected log-$t$ score vanishes, differentiation of
the profiled expected log likelihood in (4) gives
$$
 \frac12\{E\log(1-w)-E_{\rm fit}\log(1-w)\}<0
 \qquad(\nu>\nu_0).
$$
Here the fitted score has zero mean by normalization, and the
inequality follows by strict concavity. This proves strict decrease
of the population profile throughout $[1,\infty)$, while the
half-normal has expected log likelihood $-\infty$ at any positive
finite scale. At $\nu=1$ the scale root is precisely (1). Applying
the convex comparison to $w^2$ yields $E W^2>3/8$ by the fitted
beta second moment, giving $0<H<1/2$.

Finally, compare the truth with $\nu=1$ at the original scale
$\sigma_0$. The same density ratio is below one at zero by
$A'>0$. It first decreases, then increases to infinity, so the
true law puts strictly more mass above every positive threshold.
The mean of $Y^2/(\sigma_0^2+Y^2)$ is therefore strictly larger
than the fitted $1/2$. This proves $\sigma_*>\sigma_0$.

## 4. Exact branch and joint limit

In either fit the preceding arguments give the strict inward loss
$$
 D=-E S_1(Y^2/\sigma_*^2)>0 .                                  \tag{5}
$$
For free scale the derivative in section 3 equals the fixed-scale
partial derivative at the maximizing scale, by its zero expected
scale score. By the [global confinement argument](2026-12-13-ht-global.md)
and uniqueness of the population projection, almost surely all
extended maximizers eventually lie in any prescribed neighborhood
of $(\mu_0,1,\sigma_*)$, hence are finite. For a held scale
one may also use (3) directly with the law of large numbers at
the floor.

On compact boxes with scale and shape bounded away from zero the
smooth log-density formula in the residual extends across zero
by evenness. Keep feasibility $\mu\le X_{(1)}$ separate. Each
derivative through order three in endpoint, shape and log scale
is bounded locally uniformly by $C(1+\log(1+Y))$, by the explicit
log-density formula. This envelope has every finite moment
because of the power tail. The strong law on finite nets and the
integrable derivative envelope give almost sure uniform convergence
of the averaged first and second derivatives to their expectations.
By (5) the sample shape derivative is strictly negative throughout
a sufficiently small fixed neighborhood eventually almost surely.
Every maximizer must then have $\widehat\nu=1$. The endpoint
is the minimum, and the free log-scale score at that minimum is
strictly decreasing since some residual is positive. With one
zero residual and $n\ge3$ it changes sign, proving uniqueness.

Write $h_n=n(X_{(1)}-\mu_0)$ and for free scale let
$G_n=n^{-1/2}\sum_i(2W_i-1)$ with $W_i$ defined as in (1).
Then
$$
 (h_n,G_n)\ \Rightarrow\ (E_1/c,G)
$$
with independence. In fact $P(Y\le x/n)=cx/n+o(1/n)$ for fixed
$x\ge0$, and $2W-1$ is bounded and centered with variance $1-H$.
Consequently for real $v$,
$$
 E[\mathbf 1_{\{h_n>x\}}e^{ivG_n}]
   =\left(E[\mathbf 1_{\{Y>x/n\}}e^{iv(2W-1)/\sqrt n}]\right)^n
   \longrightarrow \exp\{-cx-v^2(1-H)/2\}.
$$
The excluded small interval contributes $cx/n+o(1/n)$ in the
single-observation expectation. This proves the joint assertion,
including the ordinary marginal endpoint limit for held scale.

At the floor, shifting the endpoint to the minimum changes the
log-scale score divided by $\sqrt n$ by $o_p(1)$ by the derivative
bound and tightness of $h_n$. Its averaged derivative in log scale
converges to $-H$ locally along consistent sequences, since the
score at the projected parameters is $2W-1$ with derivative
$-4W(1-W)$. Expanding the score equation proves (2).

One can also read off the local likelihood gain. Write $\ell_n$
for total log likelihood, $\ell_n^*$ for its value at the
population projection and $d=E[2Y/(\sigma_*^2+Y^2)]>0$.
At
$$
 \mu=\mu_0+h/n,\qquad \nu=1+r/n,\qquad
 \sigma=\sigma_*\exp(v/\sqrt n),
$$
uniformly on bounded sets with $h\le h_n$, $r\ge0$, the same
derivative bounds and Taylor expansion give
$$
 \ell_n-\ell_n^*
    =d h-D r+v G_n-Hv^2/2+o_p(1).
$$
The endpoint coefficient follows by differentiating the half-Cauchy
log density at the projected parameters. At the MLE this gain
converges jointly with (2) to $d E_1/c+G^2/(2H)$, with the entire
scale term omitted when held.
