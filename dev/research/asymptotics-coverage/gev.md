# GEV global selection and the upper shape bound

Written proof for the [pointwise map](README.md). Use the
[GEV dossier](../../../univariateML-cpp/include/cppunivariate/distributions/gev/README.md)
with $\mu\in\mathbb R$, $\sigma>0$ and $-1\le\xi\le1$.
Hold any subset of the reported coefficients at truth, leaving at least
one free. Data are iid. Results concern exact likelihood maximizers
with the closed contact convention. The compactness argument applies
at **both** shape bounds. The Gaussian limit below applies at $+1$.
For $-1$ see the [joint contact law](jump.md).

**Lean scope.** The [measurable product selector](../../lean/Asymptotics/Endpoint/GEVSelection.lean)
works whenever the supremum is attained. The [corrected GEV laws](qualifications.md#correction-to-the-gev-fit-hypotheses)
for $-1<\xi\le-1/2$ use exact fits almost surely at each sample
size from two onwards. This is proved for
[held shape](pointwise-tools.md#unit-negative-shape) throughout $[-1,0)$
and [held scale](pointwise-tools.md#gev-with-scale-held) for every sample.
The fractional and critical laws with location or scale held allow
arbitrary true endpoints. [Held location](pointwise-tools.md#gev-with-location-held)
gives attainment on every sample avoiding the held value, almost
surely at each sample size. The [full GEV fit](pointwise-tools.md#gev-with-all-coefficients-free)
attains its maximum on every distinct sample of size at least two.
This gives measurable exact fits under any atomless IID law. All four
critical and fractional fits now have existence and translated laws at
arbitrary true endpoints.

For $-1/2<\xi\le1$ the Lean results now supply measurable fitting
sequences that maximize with probability tending to one, via the
[negative](../../lean/Asymptotics/Families/GEVNegativeBoundSelection.lean),
[Gumbel](../../lean/Asymptotics/Families/GEVSeamBoundSelection.lean) and
[positive](../../lean/Asymptotics/Families/FrechetBoundSelection.lean)
representations. For $0<\xi\le1$ the
[uniqueness theorem](../../lean/Asymptotics/Families/GEVPositiveUnique.lean)
uses the simultaneous gap against nonpositive shapes. At $\xi=1$ the
[reported joint law](../../lean/Asymptotics/Families/GEVBoundLaw.lean)
applies to the all-free, location-held and scale-held fits. The formal
expression uses the derivative of the reporting map applied to the
Fréchet projection. With shape held at **any** $\xi>0$,
[`gev_fixed_shape_law`](../../lean/Asymptotics/Families/GEVFixedPositive.lean)
gives the ordinary efficient Gaussian limit in location and scale.
It also gives measurable attainment and uniqueness with probability
tending to one. This includes $\xi>1$, outside the free-shape range.
The [transfer](pointwise-tools.md#fixed-positive-shape) uses the equivalent
shifted inverse Weibull sample law and the extended GEV criterion.

## Global attainment and consistency

The following argument expands the compactness proof in the
[Smith report](../evaluations/2026-12-02-smith-write-report.md).
Uniformly over the stated domain the density satisfies
$$
 f_\theta(x)\le C/\sigma,\qquad
 (x-\mu)^2 f_\theta(x)\le C\sigma.
$$
Indeed on the support write
$z=(x-\mu)/\sigma=(t^{-\xi}-1)/\xi$ with the continuous extension at
zero shape. Then $\sigma f_\theta=t^{1+\xi}e^{-t}$.
For $t\ge1$, $|z|\le t\log t$. For $0<t<1$, use $|z|\le2$
if $\xi<-1/2$, $|z|\le |\log t|t^{-\max(\xi,0)}$ if $|\xi|\le1/2$,
and $|z|\le2t^{-\xi}$ otherwise. The bounds persist at contact.

Choose $\epsilon>0$ so that every interval of length $2\epsilon$ has
true probability below $1/4$. Almost surely, eventually every such
interval contains fewer than a third of the data by uniform empirical
CDF convergence. For $\sigma<1$ the mean log likelihood is then at
most $C_1+(\log\sigma)/3$ by applying the second estimate outside
$|x-\mu|\le\epsilon$ and the first inside. Large scale is excluded
by the first estimate alone. With scale in a compact positive interval,
a bounded interval of positive true mass gives a fixed positive
fraction of observations whose log densities tend uniformly to
$-\infty$ as $|\mu|\to\infty$, while the rest are bounded above.
The log density at truth has finite absolute expectation since $t$ at
truth is standard exponential. Thus a deterministic compact set
eventually contains all candidates within $o(n)$ total log likelihood
of truth or better, almost surely.

The log density, taking $\log0=-\infty$, is jointly upper
semicontinuous on this compact set times the observation line.
In particular at upper contact for $\xi=-1$ the value $-\log\sigma$
dominates every approach because $t^{1+\xi}\le1$ for $t\le1$.
Intersect the compact set with the held slice. The maximum exists
eventually almost surely. Measurable selections on the compact set
follow from the measurable maximum theorem for upper semicontinuous
objectives, or by compact-section selection on the argmax graph.
For the latter, compact superlevel sections give Borel projections for
every rational level and hence a Borel maximum value. One can exhaust
the full domain by compact boxes and select on the first box attaining
the supremum, with an arbitrary fallback if none exists.

For any convergent subsequence of competitive parameters, apply
Portmanteau to the empirical distribution times the point mass at the
parameter. The log density is bounded above, so the expected log
density at the limit must be at least the value at truth. Equality
of laws follows by relative entropy. The quantile function
$\mu+\sigma(\exp(\xi u)-1)/\xi$, with $u=-\log(-\log p)$, identifies
all three parameters by its value and first two derivatives at $u=0$.
This proves consistency for all global choices.

## Limit at positive unit shape

Write $\theta$ for the free reported coordinates, $I$ for their
one-observation score covariance at truth, and $Z\sim N(0,I^{-1})$.
Let $C=\{h:h_\xi\le0\}$ if shape is free, and take the whole
coordinate space otherwise. At $\xi_0=1$, every global selection obeys
$$
 \sqrt n(\hat\theta-\theta_0)\ \Rightarrow \operatorname*{argmin}_{h\in C}(h-Z)^T I(h-Z).
$$
If shape is free, the exact upper bound is selected with probability
tending to $1/2$. Jointly, its indicator tends to $1_{\{Z_\xi>0\}}$.
The result covers the all-free, held-location, held-scale and
held-shape regular entries at this truth.

### Score and support

Work first in a small open extension through the bound. Set
$\alpha=1/\xi$, $a=\sigma/\xi$, $e=\mu-a$,
$d=x-e$, $T=(a/d)^\alpha$. For $d>0$ the log density is
$$
 \log\alpha+\alpha\log a-(1+\alpha)\log d-T.
$$
The scores in $(e,\log a,\alpha)$ are
$$
 (1+\alpha-\alpha T)/d,\qquad \alpha(1-T),\qquad
 1/\alpha+(1-T)\log(a/d).
$$
In any vanishing linear combination the last coefficient must vanish
by growth as $d\to\infty$, then the middle coefficient by its nonzero
limit. This proves positive information also in each reported slice
by the invertible change of coordinates.

For precision, work on a small closed parameter box in this extension
with $1/2<\alpha<2$ and scale bounded away from zero. The square root
density extended by zero is smooth through $d=0$. Its first
derivatives have a common $L^2(dx)$ envelope $B$. On bounded $x$ the
exponential cutoff beats every inverse power of $d$ uniformly,
while at positive infinity one can use $C x^{-3/4}(1+\log x)$.
At negative infinity the density vanishes. The same argument for
the first two derivatives of the density gives an integrable envelope
with tail $C x^{-3/2}(1+\log^2 x)$. Thus the score is centered and
the expected log Hessian is $-I$. Dominated differentiation in $L^2$
gives, for $\theta$ near truth,
$$
 \int\sqrt{f_\theta f_0}\,dx
 =1-\tfrac18(\theta-\theta_0)^T I(\theta-\theta_0)
      +o(\|\theta-\theta_0\|^2)
 \le1-c\|\theta-\theta_0\|^2
$$
for some $c>0$.

### Localization and exact bound selection

Here is a useful general localization argument when the preceding
square root envelope and affinity bound hold. For $k$ free
coefficients, cover a small fixed neighborhood outside the ball of
radius $r_n=A\sqrt{\log n/n}$ by $O(n^{2k})$ balls of radius $n^{-2}$
centered in that outer set. On each ball with center $v$,
$\sqrt{f_\theta}\le\sqrt{f_v}+n^{-2}B$ after absorbing a dimension
constant in $B$. By independence and Markov's inequality applied to
the product of these envelopes divided by the true square root densities,
the probability of any trial in that ball beating or tying truth is at most
$$
 (1-c r_n^2+n^{-2}\|B\|_2)^n.
$$
For large fixed $A$ the sum tends to zero. Global consistency removes
the exterior of the fixed neighborhood. Thus all maximizers are in
the $r_n$ ball with probability tending to one.

At truth $T=a_0/(X-e_0)$ is standard exponential, so with probability
tending to one all observed $d_0$ exceed $a_0/(2\log n)$. In the
$r_n$ ball, $d$ then lies between $d_0/2$ and $2d_0$ for all data.
Third derivatives of the log density there are bounded by a fixed
polynomial in $1+d_0^{-1}+|\log d_0|$, integrable at truth.
Consequently the mean log Hessian tends uniformly in probability
to $-I$ in the ball by the LLN and the mean value theorem.

On this event the log likelihood is strictly concave locally. The
same Hessian estimate on the extended ball gives an unconstrained
interior optimum there, since the score at truth is $O_p(\sqrt n)$
and the quadratic loss dominates on the sphere. Its root-$n$ error
is $Z_n+o_p(1)$, where $Z_n=I^{-1}\nabla\ell_n(\theta_0)/\sqrt n$
and $\ell_n$ is total log likelihood. The constrained optimum also has
root-$n$ bounded error by the same quadratic upper bound. Taylor
expansion on bounded root-$n$ sets gives its scaled error as the
$I$-projection of $Z_n$ plus $o_p(1)$ by strict quadratic separation.
When shape is free, strict concavity forces equality at the bound
exactly when the extended optimum has shape at least one, except on
events of vanishing probability. The score CLT and absence of a
Gaussian tie give both conclusions.

## Held shapes outside the free interval

The dossier also admits fixed $\xi>1$ on suitable samples. In this
case the preceding unconstrained Gaussian conclusion for the remaining
coordinates continues to hold. To see global confinement, replace the
second density bound by
$$
 |x-\mu|^{1+\alpha} f_\theta(x)\le C_\xi\sigma^\alpha,
 \qquad \alpha=1/\xi>0.
$$
This follows directly from the expression for $z$ above. In the interval
argument choose the upper empirical fraction inside the interval to be
$\delta<\alpha/(1+\alpha)$. The coefficient of $\log\sigma$ becomes
$\alpha(1-\delta)-\delta>0$. The other global bounds are unchanged.
For the local argument take $\alpha$ fixed. Replace the power $3/2$ in
the density tail bound by $1+\alpha$ and $3/4$ by $(1+\alpha)/2$
in the square root bound. The minimal true distance now exceeds
$a_0/(2\log n)^{1/\alpha}$ with probability tending to one,
still much larger than $r_n$. The Hessian proof then applies verbatim.

If $\xi<-1$ is held with location and scale free, the upper contact
has infinite density. Moving the upper endpoint down to the sample
maximum at fixed positive scale gives an unbounded likelihood. There
is no finite global estimator law on that slice.
