# Classical hyperbolic sampling theory under holds

For [#151](https://github.com/JonasMoss/univariateML/issues/151).
Use the [classical likelihood](2026-12-28-hyperbolic-theory.md) and write
$(a,b,d,\mu)=(\alpha,\beta,\delta,\mu)$, $a>|b|,\ d>0$.
All statements about selection concern the exact supremum, allowing
proper limiting laws with the prescribed holds. Finite computation
uses the [global search](2026-12-28-hyperbolic-global.md) or the
[conditional routines](2026-12-28-hyperbolic-holds.md).

**Two different ways to be close to a boundary.** At an asymmetric
Laplace truth the smoothing scale is visible at $n^{-1/3}$ and the
limiting experiment is a Gaussian process. At a normal truth two
shape coordinates can be visible at $n^{-1/2}$. With all coefficients
free a boundary winner there is typically a one-sided GIG with its
endpoint far out in a tail. Imposing a hold can turn that choice into
an exact normal, or eliminate boundary selection asymptotically.

## What carries over from GH

At $\lambda=1$, the [GH closure rules](2026-12-29-gh-geometry.md#closure-under-arbitrary-holds)
give the following exhaustive list in addition to the interior.
The same density limits appear in the [classical chart](2026-12-28-hyperbolic-theory.md#which-holds-permit-these-escapes).
Use any admissible values of remaining free parameters.

| Hellinger limit | Necessary and sufficient freedom |
| --- | --- |
| Asymmetric Laplace, including symmetric | $d$ free |
| Translated or reflected GIG of index one, including exponential | $a,b,d$ free, with threshold $\mu$ |
| Normal $N(m,H^2)$ | $a,d$ free, with $m=\mu+bH^2$ if both $b,\mu$ held, or $a,b,\mu$ free with $d$ held |

Weak closure adds only atoms. They are possible exactly with free $a$,
at $\mu$ or anywhere if $b$ or $\mu$ is also free. For fixed samples the
[endpoint convention](2026-12-28-hyperbolic-theory.md#escape-classification)
matters for exponential limits. There are no negative-index critical
products. Constant samples and direct exclusions are covered in the
[classical analysis](2026-12-28-hyperbolic-theory.md#attainment-and-direct-exclusions).

For **all 15 subsets** the [interior result](2026-12-29-gh-geometry.md#fixed-interior-truth)
gives a unique, strongly consistent exact MLE eventually almost surely
and the inverse free-block Fisher covariance at root $n$. Every
fixed subset with $j$ free coefficients has at most one finite maximizer
for almost every sample with $n>2j$ by
[analyticity and identifiability](2026-12-29-gh-geometry.md#uniqueness-and-regularity).
In particular $n\ge9$ suffices simultaneously for the 15 problems
with any preassigned holds. This assertion does not quantify over
holds chosen after seeing the sample. The stronger direct uniqueness
results still apply for their stated samples.

### Localization at the two full-support limits

At either truth below, positive fractions in separated bounded intervals
and the [classical envelope](2026-12-28-hyperbolic-theory.md#a-compact-shape-chart)
confine competitive sequences to bounded modes and scales bounded above
and away from zero, almost surely eventually. Indeed the average
log likelihood has upper bound $\log(C/h)-c/h$ for small $h$,
$\log(C/h)$ for large $h$, and goes to minus infinity for diverging
mode at bounded positive scale. The average true log likelihood
converges to its finite expectation and is approachable from the
interior. On these remaining sets the densities are uniformly bounded.
Along convergent chart subsequences they converge uniformly on compact
observation sets away from a possible support endpoint. Truncate logs
below, discard a shrinking neighborhood of the endpoint and the two
tails, and use empirical weak convergence. The limsup is bounded by
the expected log of the limit. The information inequality leaves only
the true law. The two one-sided limits have zero density on an open
half-line. Among the other limits, normal tails and the unique kink
and slopes of an asymmetric Laplace law identify the relevant chart
and all its identifiable coordinates. Consequently every maximizing
sequence is localized, including sequences approaching excluded faces.

## Smoothing an asymmetric Laplace law

Suppose $d$ is free and the true law has $d=0$. Write
$\eta=(a,b,\mu)$ restricted to the free coordinates,
$y=x-\mu$, $c=(a^2-b^2)/(2a)$ and $f_0(x)=c e^{-a|y|+by}$.
Put
$$
 k_u(v)=\sqrt{v^2+u^2}-|v|,\qquad
 \log\frac{f_d}{f_0}(x)=-a k_d(y)-\log E_0 e^{-a k_d(Y)} .
$$
Then $0\le k_d(y)\le\min(d,d^2/(2|y|))$ off zero, so its expectation
is $O(d^2\log(1/d))$. Under $y=dv$ dominated convergence gives
$$
 E_0 k_d^2\sim c d^3\int_{\mathbb R} k_1^2
 =4c d^3/3.
$$
For the integral use $v=\sinh w$ on the positive half. The squared
Hellinger distance $H^2=1-\int\sqrt{fg}$ is therefore asymptotic to
$a^2 c d^3/6$. The nuisance scores are the free components of
$$
 (2a/(a^2-b^2)-1/a-|Y|,\quad -2b/(a^2-b^2)+Y,\quad
 a\,\mathrm{sign}(Y)-b).
$$
These are centered with positive definite covariance $J$ by
independence of the piecewise linear functions modulo constants.
The square-root derivatives exist in mean square by domination,
including for translation. The localized change $k_d/d^{3/2}$
goes weakly to zero in $L^2(f_0)$ by boundedness and pointwise
convergence off zero. Thus no first-order nuisance projection can
erase the smoothing direction.

More precisely for $t\to0$, comparing $(\eta+t^{3/2}h,tu)$ to
$(\eta+t^{3/2}h',tu')$ gives
$$
 \frac{8H^2}{t^3}\ \longrightarrow\
 (h-h')^\top J(h-h')+a^2 c\int_{\mathbb R}(k_u-k_{u'})^2
$$
for bounded converging offsets (the right side uses their limits).
Translation of the kernel in $v$ by $O(\sqrt t)$ is continuous in
$L^2(dv)$ and the normalizing terms are $o(t^{3/2})$, proving the
joint expansion. Moreover $\|k_u-k_v\|_2$ is comparable to
$|u^{3/2}-v^{3/2}|$ on the whole nonnegative axis. By homogeneity
divide by the larger scale, use continuity and strict monotonicity,
and at ratio one use the nonzero $L^2$ derivative
$1/\sqrt{1+x^2}$. The local metric on the smoothing axis thus has
one-dimensional packing, in the coordinate $d^{3/2}$.

### The likelihood process

Set $t=n^{-1/3}$. On compact local sets the limiting log likelihood
relative to truth is
$$
 h^\top Z-\tfrac12 h^\top J h+G(u)
 -\tfrac12 a^2c\int k_u^2,\qquad
 E G(u)G(v)=a^2c\int k_u k_v .
$$
Here $G$ is centered Gaussian and independent of $Z\sim N(0,J)$.
Indeed the random smoothing term is the centered sum of $-a k_{tu}$,
whose largest summand bound tends to zero. The nuisance terms are
ordinary sums of scores plus a centered remainder negligible in
mean square, by the same translation argument. Their joint triangular
central limit theorem gives these covariances. For the deterministic
term let $l$ be the one-observation log ratio. The identity $E e^l=1$
gives $E l=-E l^2/2+o(1/n)$ since $|l|$ is bounded by
$C(t+t^{3/2}|Y|)$ and the smoothing part has second moment $O(t^3)$.
This also gives the corresponding uniform quadratic loss bounds in
a small neighborhood, proportional to $\|\eta'-\eta\|^2+d^3$,
by rescaling to the compact unit sphere in $(\eta'-\eta,d^{3/2})$.

Here are details for uniformity and maximization. On
$\|\eta'-\eta\|\le R,\ 0\le d\le R^{2/3}$ use the unit coordinates
$(\eta'-\eta)/R,d/R^{2/3}$. A log density increment at unit-coordinate
distance $\epsilon$ has $L^2(P_0)$ norm at most $CR\epsilon$
and pointwise bound $C\epsilon(R^{2/3}+R|Y|)$. For the scale part
use $\partial_d\sqrt{d^2+y^2}=d/\sqrt{d^2+y^2}$ with squared integral
against the bounded truth density at most $C d$, uniformly over the
shift. The log normalizer obeys the same derivative bound by averaging.
The other derivatives are bounded by $C(1+|Y|)$, using Lipschitz
continuity at a kink. The Bernstein moment bound for orders $k\ge2$
is $k!(CR\epsilon)^2(C R^{2/3}\epsilon)^{k-2}$: split off the scale
increment, bounded by $C R^{2/3}\epsilon$, and use exponential tails
for the ordinary increments. Apply the exponential inequality to
centered sums over neighboring points of dyadic grids of mesh $2^{-j}$.
There are at most $C 2^{Cj}$ pairs at level $j$, so integrating the
union bound gives expected maximum at most
$$
 C2^{-j}\big(\sqrt{n(j+1)}R+(j+1)R^{2/3}\big).
$$
Summing from a fine grid to infinity gives equicontinuity at
$R=O(n^{-1/2})$. Summing from level zero and applying Markov on
shells $R=2^j M/\sqrt n$ against loss at least $c_1 nR^2$ gives
total escape probability $O(1/M)+o(1)$ after global localization.
These arguments treat a face with no nuisance coordinates as well.

### Selection and rate

Almost surely $G(u)-2a^2cu^3/3$ has a unique positive, finite
maximizer $U$. On dyadic annuli the supremum of $|G|$ scales as
$u^{3/2}$ times a common integrable random variable in distribution
by the metric bound and Gaussian chaining. The cubic penalty wins at
infinity. For positivity, $2^{3j/2}G(2^{-j})$ is a stationary Gaussian
sequence with correlations tending to zero, since normalized kernels
concentrate at zero and tend weakly to zero. The fraction exceeding
any fixed positive threshold converges in mean square to its positive
expectation by averaging the vanishing covariances of indicators.
Hence there are almost surely infinitely many exceedances (take an
almost surely convergent subsequence of averages). The penalty is
smaller there eventually. For uniqueness on each compact interval,
project the process onto $G(1)$. Its coefficient $\int k_u k_1/\int k_1^2$
increases strictly. Conditional on the independent residual process
the maximum is a convex function of this scalar Gaussian, differentiable
almost surely, and all maximizing coefficients must agree. Exhaust
by compact intervals.

It follows that the exact optimum is interior with probability tending
to one and any global maximizer obeys
$$
 \big(\sqrt n(\hat\eta-\eta),\ n^{1/3}\hat d\big)
 \ \Rightarrow\ (J^{-1} Z,U).
$$
Indeed the localized closed maximizer exists by continuity, and a
limit with no mass at zero excludes exact face selection. For bounded
moving local alternatives tilt the process law by its likelihood
ratio, which has mean one. The same positivity and uniqueness hold
by absolute continuity. The distance calculation bounds the best
possible two-point rate for the smoothing target by $n^{-1/3}$,
attained locally here. This explains why a sample with a knot at its
best Laplace location can still select a positive smoothing scale.

## Normal truth

Suppose the holds permit a given $N(m,H^2)$ truth, $H>0$.
Use the [mode chart](2026-12-28-hyperbolic-theory.md#a-compact-shape-chart)
with $z=d\sqrt{a^2-b^2}$, $\rho=b/a$, $v=a(1-\rho^2)$, and use
$H=\sqrt z/v$ in place of the earlier $h=\sqrt{1+z}/v$ near this face.
Write
$$
 q=1/z,\qquad r=\rho/\sqrt z,\qquad u=(x-m)/H .
$$
The interior has $q>r^2$, and the boundary $q=r^2>0$ represents
the one-sided GIG. Its endpoint in standardized units is $-1/r$.
The normal occupies $(r,q)=(0,0)$. In a neighborhood the density is
$$
 \frac{1}{\sqrt{2\pi}H A(q)}
 \exp\left(-\frac{u^2}{\sqrt{1+2ru+qu^2}+1+ru}\right),\qquad
 A(q)=J(1/q)\sqrt{2q/\pi}.
$$
Here $J(z)=ze^zK_1(z)$ as in the mode chart, $A(0)=1$. At a vanishing
denominator use density zero. The inverse relations are
$$
 d=H\frac{\sqrt{q-r^2}}{q},\quad a=\frac{\sqrt q}{H(q-r^2)},\quad
 b=\frac r{H(q-r^2)},\quad \mu=m-Hr/q .
$$

### Scores in the closed chart

Use offsets in $m$ measured in units of true $H$, in $\log H$, and
in $r,q$. At the origin the scores are
$$
 S=(u,\quad u^2-1,\quad u^3/2,\quad (u^4-3)/8).
$$
Indeed $A(q)=1+3q/8+O(q^2)$ by the gamma integral in the mode chart,
and the denominator is $2+2ru+qu^2/2$ to first order. Let
$I=E SS^\top$ under the standard normal. It is positive definite.
For free mean and variance, projecting out their scores leaves
$(u^3-3u)/2$ and $(u^4-6u^2+3)/8$ with information $3/2$ and $3/8$
and zero covariance.

In these coordinates squared Hellinger distance between bounded
root-$n$ alternatives with offsets $h,k$ satisfies
$nH^2\to(h-k)^\top I(h-k)/8$ for converging offsets. The limiting
log likelihood on these sets is $h^\top Z-h^\top I h/2$ with
$Z\sim N(0,I)$. We give the tail details since support can actually
change in these comparisons.

Let $R$ be the norm of the chart offset from truth. On
$|u_0|\le c/\sqrt R$ for small fixed $c$, using true standardized
$u_0$, the denominator stays bounded away from zero and is bounded
above. Derivatives of the log density through third order have a
common polynomial bound there. For the normalizer this follows by
differentiating the integral of $e^{-p}\sqrt{2p+qp^2}$ times the
constant $1/\sqrt{\pi/2}$ from the mode chart. Outside this interval
the classical density envelope is exponentially small in $|u_0|$.
Thus density and square-root expansions have integrable remainders
in $L^1$ and $L^2$ respectively, of smaller order than the leading
terms. Integrating the second-order density expansion gives expected
log Hessian $-I$, first on an open cone of directions into $q>0$
and hence as a polynomial identity in every direction.

For localization there is also a **one-sided** Taylor bound on the
whole line. Outside the interval the log density is bounded above by
a constant, including where it is minus infinity. Thus the error above
its quadratic polynomial is at most $C R^3(1+|u_0|^K)$ there by taking
$K$ larger than the polynomial degree plus six. The same bound holds
inside by Taylor. Summing and using the laws of large numbers for
these polynomials and the root-$n$ score bound confines a competitive
fit to $R=O_P(1/\sqrt n)$ by positive information. On bounded
root-$n$ sets the largest $|u_0|$ is $O_P(\sqrt{\log n})$. With
probability tending to one every observation is in the smooth region
for every parameter there. Taylor expansion gives the claimed process
convergence and uniform convergence of average Hessians to $-I$.
This avoids differentiating through an observed support endpoint.

### Holds decide which boundary wins

The results below concern a **fixed normal truth**, with the
corresponding location and variance satisfying any restrictions. In
each case the limiting estimate in local coordinates is the metric
projection of the unrestricted Gaussian shift estimate onto the
tangent set with the indicated score substitution. Orthogonal
projection onto the nuisance span gives the efficient information.
For bounded moving local truths use the same projection with the
normal shift having mean equal to the information times the offset.
This follows by joint convergence of the likelihood ratios with
limits of mean one.

**All four coefficients free.** The tangent set is the half-space
$h_q\ge0$, with no restriction on $h_r$. In fact at finite $n$
$h_q\ge h_r^2/\sqrt n$. The limiting $r$ coordinate is normal with
variance $2/3$. Independently the $q$ estimate is the positive part
of a centered normal of variance $8/3$. With probability tending to
one half the **one-sided GIG** wins, and with the remaining limiting
probability one half a finite hyperbolic law wins. Exact normal
selection has probability tending to zero.

To see the assertion at the atom of the limiting projection, maximize
on $q=r^2$ in the localized ball. After eliminating $m,H,r$ the
inward derivative divided by $\sqrt n$ tends to the efficient quartic
score, with variance $3/8$. Indeed the derivative of $r^2$ in the
scaled coordinates is $O_P(1/\sqrt n)$ and the face maximizer obeys
the ordinary three-dimensional score expansion. Negative sign
selects the face, positive sign improves into the interior, by strict
local concavity on the convex epigraph. The sign has no limiting atom
and the fitted $r$ is nonzero with probability tending to one.
On this face the endpoint recedes on the $\sqrt n$ scale in observation
units. Thus a fit can consistently estimate a two-sided law using a
one-sided limit.

**Scale held.** Here $a,b,\mu$ must be free. The small solution of
$q=r^2+(d/H)^2 q^2$ is smooth with $q=r^2+O(r^4)$ and either sign
of $r$ is allowed. The only shape direction left is the cubic score,
with efficient information $3/2$. The fitted scaled $r$ has a continuous
normal limit. The normal point $r=0$ is the only excluded point
near this truth. Thus the finite fit wins with probability tending
to one.

**Scale free with tilt or location held.** The coefficient $a$ must
be free. The remaining possibilities are smooth one-sided charts.

* With only $\mu$ held among $b,\mu$, put $\kappa=(m-\mu)/H$.
  Then $r=\kappa q$.
* With only $b$ held among $b,\mu$, put $\kappa=bH$. The equation
  $r=\kappa(q-r^2)$ gives $r=\kappa q-\kappa^3 q^2+O(q^3)$.
* In both cases $m,H$ are free, so the gap direction is the quartic
  score plus $\kappa$ times the cubic score. Its efficient information
  is $3/8+3\kappa^2/2$.
* With both held the expansion of the preceding equation gives
  $m=\mu+bH^2-H\kappa^3 q+O(q^2)$.
  The nuisance score is $S_2+2\kappa S_1$ and the gap score is
  $S_4+\kappa S_3-\kappa^3 S_1$ with one-based subscripts in $S$.
  Subtract its projection on that nuisance score. The remaining
  information is strictly positive by the quartic term.

The proper boundary locally is $q=0$ alone in these charts. The same
normal derivative argument now selects the **normal** with limiting
probability one half. Otherwise the finite optimum wins. The implicit
functions above are smooth at zero with nonzero derivative in the
solved variable. Their Jacobians in the remaining coordinates have
full rank, so the negative definite limiting Hessians and local
strict concavity used for the sign tests persist after restriction.

## One-sided GIG truth

The two remaining limits require $a,b,d$ free. Reflect to the right.
For $y=x-\mu$, put $c=a-b$, $w=ad^2/2$ and $t=1/a$.
Here $c>0,\ 0<ct<2,\ w,t>0$. The unnormalized density is exactly
$$
 e^{-cy-F_{w,t}(y)},\qquad
 F_{w,t}(y)=\frac{\sqrt{y^2+2wt}-y}{t}.
$$
At $t=0$ take $F=w/y$ on $y>0$ and infinity on $y<0$.
For fixed $w>0$ this is the translated GIG limit, with threshold held
or free. On its support the scores for $(c,w,\mu,t)$ at the face are
the centered versions of
$$
 -y,\quad -1/y,\quad c-w/y^2,\quad w^2/(2y^3).
$$
Delete the location score if held. All moments exist and no nonzero
combination is constant. Thus the gap has strictly positive information
even after nuisance projection.

In a small neighborhood with $c,w$ bounded away from zero the
probability of $y<\epsilon$ for small $\epsilon>0$ is bounded by
$C\exp[-C_1/(\epsilon+\sqrt t)]$. For $0<y<\epsilon$ rationalize
$F$, and for $y\le0$ use $F\ge\sqrt{2w/t}+|y|/t$.
At positive infinity the bound is exponential in $y$. At distance
$R$ from truth split off $y_0\le C_2\sqrt R$, in true coordinates.
Outside this small region derivatives of log kernels to order three
are bounded by polynomials in $y_0,1/y_0$, by rationalization, and
the density has envelope $C\exp[-C_3(y_0+1/y_0)]$. Inside, both
densities have superpolynomially small mass. This proves integrated
Taylor expansions for the normalizer, density and square root at the
face, with the same score and Hessian identities as for the normal.
In particular the local Hellinger metric and Gaussian shift hold at
root $n$, with tangent set $t\ge0$. The squared distance to the
nuisance-optimized face is asymptotic to the efficient information
times $t^2/8$ locally.

To apply this to the global fit use the compactness and truncated-log
argument above. The support endpoint and the coefficients of $y,1/y$
identify this density. In the classical chart it has finite positive
$z$ and limiting $\rho=1$. Indeed $c=v/(1+\rho)$ and
$w=z^2/(2v)$, so the coordinates used here localize too. For the
**upper** Taylor bound on the small region, the log density is bounded
above and every term of the true Taylor polynomial grows at most
polynomially in $1/y_0$. Multiply the polynomial bound by a constant
times $R^3/y_0^6$ there. The resulting envelope has finite expectation.
This gives root-$n$ localization by the same argument as before.
On bounded root-$n$ sets the smallest true displacement is larger
than $C_2 n^{-1/4}$ with probability tending to one for every fixed
$C_2$. Hence the local Hessian converges uniformly. The closed fit
projects the normal shift onto a half-space and the exact face wins
with limiting probability one half by the efficient score sign.

## Exponential corner

At $w=t=0$ take the translated exponential, with the full inside
value for a likelihood at its endpoint. Densities for distances
may ignore a single point. Here neither inverse moments nor the smooth
one-sided analysis above apply. A joint experiment can nevertheless
be specified. At fixed base rate $c$ use
$$
 \mu_n=\mu+m/n,\quad w_n=u/n,\quad t_n=v/n,
 \quad c_n=c+h/\sqrt n,\quad u,v\ge0 .
$$
Require $m=0$ if held. For the additional edge $u=0,v>0$ use the
asymmetric Laplace limit $F_{0,v}(y)=2(-y)_+/v$. Write
$g_s(z)=\exp[-F_{u,v}(z-m)]$ for $s=(m,u,v)$.

For two bounded converging lists of offsets the squared Hellinger
distance satisfies
$$
 n H^2\ \longrightarrow\ \frac{(h-h')^2}{8c^2}
   +\frac c2\int_{\mathbb R}(\sqrt{g_s}-\sqrt{g_{s'}})^2\,dz .
$$
Indeed in $z=n(x-\mu)$ the penalty becomes exactly $F_{u,v}(z-m)$.
Uniformly over compact offsets $1-g_s(z)=O(1/z)$ at positive
infinity and $g_s$ decays at least exponentially at negative infinity.
Thus the change in the normalizing integral at common rate is
$O((1+\log n)/n)$, negligible in square-root norm at this scale.
The squared change is integrable after rescaling by $n$ and converges
by domination. It concentrates about the threshold and pairs to zero
with the ordinary rate derivative. Rate differentiation converges in
square-root norm by the common tail bounds. The formula also holds
with continuous scale $1/n$ replaced by $\epsilon\downarrow0$.
For example, for the $v$ direction alone the squared distance from
the exponential is equivalent to $c\,t/4$. For $u$ alone it is
$c\,w\log(2)/2$ by integrating $(1-e^{-1/(2z)})^2$ on $z>0$.
Location alone gives $c|\Delta\mu|/2$. These directions each have
two-point lower bounds on the $1/n$ scale even with rate free.

For finite lists the limiting experiment consists of an independent
Gaussian rate shift of information $1/c^2$ and a Poisson point process
on the real line with intensity $c\,g_s(z)\,dz$. To justify the
likelihood statement in the presence of changing support, first
retain the offsets in the penalty only for $|z|\le M$, using the
base step function outside and renormalizing. The squared product
Hellinger error is at most $C/M+C e^{-C_1 M}$ in the limit by
the same tail bounds and the product affinity identity. For fixed
$M$ the count in the window is binomial with probability
$(c\int_{-M}^M g_s+o(1))/n$. The conditional rescaled locations
converge in total variation to the normalized intensity by domination,
with zero count in the limit if its integral is zero. Outside the
window the remaining observations are shifted exponentials with
the common threshold $\mu+M/n$ and rate $c_n$. The conditional
rate experiment has the same Gaussian limit for every bounded count
because its sample size differs by only that count. Truncate the count
at a large fixed value, then remove the truncation. Finally send
$M$ to infinity. The analogous Poisson tail approximation follows
from its affinity $\exp(-\frac12\int(\sqrt{\lambda_1}-
\sqrt{\lambda_2})^2)$, first on bounded windows and then by limits.
This reasoning allows singular events on the newly exposed side of
a held threshold. It gives no probability of exact selection at this
corner.

## Checks and limits

Run `python3 -W error dev/research/evaluations/2026-12-29-hyperbolic-geometry.py`
with NumPy, SciPy and mpmath. The [script](2026-12-29-hyperbolic-geometry.py)
checks the following local calculations.

| Quantity | Numerical value | Limit |
| --- | ---: | ---: |
| $H^2/d^3$ at $a=2,b=1/2,d=10^{-6}$ | 0.62491 | 0.625 |
| Projected normal skew information | 1.50000 | 1.5 |
| Projected normal quartic information | 0.37500 | 0.375 |
| Projected normal direction $(-1,1)$ | 1.87500 | 1.875 |
| GIG raw gap information, $c=w=1$ | 16.03316 | 16.03438 |
| Exponential to GIG $H^2/w$ at $c=1$ | 0.346574 | $(\log 2)/2$ |
| Exponential to Laplace $H^2/t$ at $c=1$ | 0.250000 | $1/4$ |

For the normal directions the script evaluates the original Bessel
density with 60 decimal digits at Gauss–Hermite nodes and compares
squared changes of square roots. The finite set of quadrature nodes
does not certify the tail bounds. The R and WebAssembly regression
tests also compare the classical fitter and GH at held index one
for all 16 configurations, including full evaluation, on a sample
giving both interior and limiting outcomes.

These are written arguments and selected numerical checks. Exact
selection at the exponential corner, uniform inference through
intersections, exhaustive small-sample uniqueness and transfer to
the numerical stopping rules are outside these conclusions for
[#151](https://github.com/JonasMoss/univariateML/issues/151).
No change to the public inference routines follows from these results.
