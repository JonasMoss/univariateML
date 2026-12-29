# When a fit can report one maximizer

29 December 2026 · [#159](https://github.com/JonasMoss/univariateML/issues/159) ·
[Proof inventory](../../validation/singleton-proof-sites.csv)

The 16 expressions below concern the sample actually supplied, including
ties and held coefficients. A fully specified feasible vector has only
one candidate. An existence result alone, an isolated local solution or
an almost-everywhere theorem cannot settle a comparison for this sample.
The numerical certificates assume the stated floating-point signs,
enclosures and special function evaluations. The source inventory checks
coverage, leaving the mathematics to the references and arguments below.

## Ferguson

In `ferguson/mle.hpp`, `done` publishes `singleton(true)` only for held
$\theta$, endpoint-only data or a separated spike. At $|x|=1$ the
density is $\theta/2$, hence endpoint-only data select one.

For the [tent](2026-12-29-ferguson-uniqueness.md#slopes-of-a-single-tent)
write $k=1-\theta$, $B=k^{-4}-1$, $w=k e^{-B}$. Below the cutoff
$0.6$ each log density is less than 39. Above it, for $\theta<1$,
$w<1.2\,10^{-17}$, so at most one distinct binary64 datum is active.
Inside that tent the density is $\theta/2+e^B(1-|x-\theta|/w)$.
Since $w(B'+1/k)=(4k^{-4}+1)e^{-B}<5\,10^{-15}$, differentiation
gives a log slope of magnitude at least $0.9/w$ towards the datum.
This dominates the total background slope $n/\theta$ under the sample
size guard. Between tents the likelihood increases. Thus the fitter
compares each distinct high center and the endpoint one, requiring the
winner to clear both the runner-up and $39n$ by its rounding margin.
The remaining numerical search calls `done` with a false flag.

## GH

The direct `gh/mle.hpp` decision covers fully held parameters and two
one-coordinate fits. For [tilt alone](2026-12-29-gh-geometry.md#tilt-alone)
the score decreases by the positive variance of the tilted law. A mean
outside the open mean range leads to a limit. For
[location alone](2026-12-29-gh-geometry.md#location-alone) at
$\lambda\ge1$, the decreasing log-concave radial density composed with
$\sqrt{\delta^2+y^2}$ gives strict log concavity and the tails vanish.
The two delegated subfamilies propagate their own decisions. Other
direct numerical estimates leave uniqueness open.

## GIG

In `gig/mle.hpp` the natural coordinates are
$(\lambda,-\chi/2,-\psi/2)$ for statistics $(\log x,1/x,x)$.
No nonzero linear combination is constant on the positive half-line,
as differentiation shows. The covariance is positive definite, so the
log likelihood is strictly concave on every affine slice given by holds.
[Concentration and both gamma limits](2026-12-28-gig.md#escape-classification)
are handled before a finite solution can reach `Ok`.

## Hyperbolic

`hyperbolic/conditional.hpp` requires `Ok` and certification.
With $\delta$ held the [direct solves](2026-12-28-hyperbolic-theory.md#conditional-fits-at-fixed-scale)
use strict shape concavity at fixed location or the strictly decreasing
location score at fixed shapes. For $\beta=0$ the location root is
independent of $\alpha$, allowing sequential optimization.
The [special cases](2026-12-28-hyperbolic-theory.md#additional-conditional-decisions)
include constant data at fixed $\alpha,\delta$ with free tilt and
location, and scale alone at equal positive radii. In the latter case
every scale score zero crosses downwards. Other numerical held fits
keep `certified=false`.

The [unrestricted search](2026-12-28-hyperbolic-global.md) accepts an
interior improvement only with a positive isolation radius. Every
remaining cell must be inside the isolated region, lose by a bound or
boundary comparison, or exclude a stationary point. Failed subdivision
and budget exhaustion override the estimate.

## LST

`joint_fallback` in `lst/accuracy.hpp` explicitly clears
`fit.singleton_proved` and certification. Beating the normal limit and
retaining the nominated gain justifies keeping a candidate. A competing
Student maximum can still tie it. The same guard serves the standardized
Student fit.

## PGW

In `pgw/conditional.hpp` only certified `Ok` results reach the singleton
constructor. At fixed exponent the [conditional Hessian](2026-12-28-pgw-fit.md#conditional-problems)
has positive loss weights in the affine log-data coordinates plus
$n/b^2$ for shape $b$. Holds restrict these coordinates to affine slices.
This includes the Weibull reduction. For exponent $c$ alone the score
in $\log c$ is $n-\sum u_i(e^{u_i}-1)$, with
$u_i=c\log(1+(x_i/a)^b)>0$. It decreases from $n$ to negative infinity.

When another coordinate varies with $c$, `Search::finish` requires both
complete coverage and strict separation from the boundary fits. The
[profile bounds](2026-12-28-pgw-fit.md) exclude losing values, nonzero
scores and local minima. A strictly concave interval reaching the refined
winner contains at most one maximum. Incomplete comparisons leave the
estimate uncertified.

## Q-Gaussian

Six expressions participate. In `result.hpp` the `Ok` case checks a
typed maximizer set first, then `singleton_proved`. Only the remaining
path calls `singleton(r.certified)`. The default true flag matters on
the [fixed-shape paths](2026-11-12-qgauss-theory-report.md#fixed-shape-nuisance-likelihood).

* Singular shapes below $-1$ with a free coefficient yield no finite
  fit. At $-1$ the shortest covering interval fixes any free scale.
  A held scale leaves exactly the feasible center interval. For
  $-1<\eta<0$ strict concavity in inverse half-width and offset
  survives either hold. At zero the usual normal solution applies.
* For $\eta>0$ and held location, the log-scale score strictly decreases
  if any residual is nonzero. A nonpositive lower-end score gives no
  finite root. At held scale, constant data select their common value.
  Two equally frequent levels have the explicit solution below.
  Otherwise use a decreasing score on the data range or isolate and
  compare the stationary roots. Reflection can establish a pair.
  In `fixed.hpp`, `best.singleton_proved = false` clears the default
  for a candidate retained after an incomplete root comparison.
* With both nuisance coordinates free, let $k$ be the largest count
  at an atom and $D=n-k-\eta k$. Negative $D$ gives divergence.
  At $D=0$ and $0<\eta\le1$ there is only a scale-zero limit except
  for the balanced Cauchy semicircle, returned as a relation. With
  two levels and strict mass the two score equations fix the residual
  product and ratio. Otherwise `r.singleton_proved = eta <= 1` uses
  [Student geodesic convexity](2026-11-04-t-cert-data/derivation.md)
  at $D>0$ and $\nu=1/\eta\ge1$. This determines the cardinality
  even when the representative lacks a numerical global certificate.
* For $\eta>1$ the assignment `r.singleton_proved = true` in
  `certify_subunit` requires $D>0$. After profiling scale, the loss
  score crosses zero with positive slope throughout the local bracket.
  Each other interval must exclude a zero, have negative loss curvature
  or lose against the candidate by a value bound. A half-range search
  under verified symmetry returns both reflected locations. A spent
  budget or unresolved equality leaves the flag false.

For free shape, `refine.hpp` clears `r.singleton_proved`, certification
and the previous set when it moves a candidate. In `mle.hpp` the
assignment `r.singleton_proved = r.certified && !r.maximizers.size`
requires a completed [shape comparison](2026-12-27-qgauss-fit.md).
The [uniform shortcuts](2026-11-12-qgauss-theory-report.md#exact-uniform-solutions-and-a-useful-mode-bound)
precede this search and preserve any center interval.

With scale free, panel bounds exclude losing shapes. Score exclusions
and positive loss curvature on the hull with the incumbent separate
nearby stationary points. With both nuisance coordinates free the
positive side uses the all-free Student certificate, including the
[Cauchy endpoint](2026-12-29-wide-student.md). The fallback discussed
[above](#lst) cannot complete that comparison. The fitter also checks
the collapse envelope and keeps unresolved uniform or Student branch
comparisons open. With scale held, joint location and shape boxes cover
the finite search after tail exclusion. Reflection restores both
maxima unless positive curvature on a symmetric neighborhood forces
the two roots to coincide.

### Two levels at held scale

With $a<b$ and fixed $\sigma$, the uniform location interval is
$[b-\sigma,a+\sigma]$. TwoSum gives each endpoint as a rounded value
and its exact residual. If the rounded values agree, comparing residuals
distinguishes an empty interval, one point and a plateau. Rounded bounds
on the returned box retain the distinction.

For equal counts at positive shape, put $h=(b-a)/2$ and measure location
$u$ from the midpoint. Minimizing
$((u-h)^2+\sigma^2/\eta)((u+h)^2+\sigma^2/\eta)$ gives the unique
midpoint if $\eta h^2\le\sigma^2$. Otherwise the two maxima are at
$u=\pm\sqrt{h^2-\sigma^2/\eta}$. Rounding $h$ or $\sqrt\eta$ first
can reverse this decision.

Write $h=2^k(d+t)$ with $d$ a normalized binary64 significand and $t$
the scaled subtraction residual, and $\sigma=2^e s$. With
$w=2^{2(k-e)}\eta$, the sign needed is that of $w(d+t)^2-s^2$.
For $w<1/8$ it is negative and for $w>8$ positive. In between, FMA
splits each product into two terms and error-free additions accumulate
the expansion. Here $w$ is a multiple of $2^{-55}$ and $d,s$ are
multiples of $2^{-53}$. Thus a nonzero $wd^2-s^2$ has magnitude at
least $2^{-161}$. A tail below $2^{-200}$ matters only at equality.
There its original sign decides the split. A positive tail that small
comes from data of very different magnitudes, so the midpoint is near
the larger datum divided by two and the two roots round together.
The fitter stops if it cannot publish distinct locations.

At unit scale the former comparisons collapsed $[1,1+2^{-80}]$ for
$(2^{-80},2)$ and missed the Cauchy pair for $(-2^{-80},2)$.
The [family tests](../../../univariateML-cpp/include/cppunivariate/distributions/qgauss/test.cpp)
exercise both sides and equality at three scales. The
[independent replay](2026-12-29-singleton-review.py) uses exact rational
arithmetic on the input doubles, including the rounding cell around the
midpoint. Run `python3 dev/research/evaluations/2026-12-29-singleton-review.py`
with a C++17 compiler and Boost headers. Of 10,800 fits, 3,905 have a
single winner, 5,041 have a set, 1,691 violate uniform support and 163
have two modes rounding to one location.

## SAS

`sas/mle.hpp` delegates the normal subfamily. At fixed location and
scale, the [shape likelihood](2026-12-29-sas.md#shape-parameters) has
a strictly concave kernel in $\delta a_i-\epsilon$ and the term
$n\log\delta$. The [constant cases](2026-12-29-sas-geometry.md#constants)
first remove divergence and unattained limits. For example, free
asymmetry at fixed scale and tail weight sets the common kernel argument
to zero. If location is free too, the Jacobian selects the observation.

With both shapes held and $\epsilon=0$, the
[scale-only fit](2026-12-29-sas-geometry.md#uniqueness-and-actual-ties)
has strict concavity in log scale when any residual is nonzero. A free
location requires $\delta\ge1$ for this nonconstant-sample certificate,
by strict concavity in inverse scale and standardized negative location.
For small $\delta$ two separated observations can give a pair of maxima,
so the symmetric guard matters.

## Sinexp

For `sinexp/mle.hpp` only a held frequency can reach `Ok` without a
maximizer set. At free frequency the
[phase argument](../2026-11-14-pathological-families.md#12-the-sine-family-in-the-exponential-coordinate-sinexp)
gives an unattained supremum for two or more distinct input values.
A constant sample gives an infinite arithmetic progression, which must
be added successfully before publishing a nonunique estimate.

## SSQnorm

`ssqnorm/mle.hpp` first removes a free location or any exact hit, since
either permits a density pole. With location held away from the data
and $S=\sum|x_i-\mu|>0$, the
[scale objective](../2026-11-14-pathological-families.md#42-ssqnorm-signed-squared-normal)
in inverse scale $t$ is proportional, up to an additive constant, to
$n\log t-St$. Its unique maximum is $t=n/S$.

## VG

In `vg/mle.hpp`, `estimate(true,unique)` is guarded by certification.
Besides a fully held fit, [the tilt score](2026-12-28-vg.md#conditional-curvature)
has one zero when tilt alone varies. For $1/2<\lambda<1$ strict log
convexity between data values and monotonicity outside the range leave
only knots for location. Constant data have one knot. With
[equal counts at two knots](2026-12-29-vg-location.md#ties-at-two-levels)
a held nonzero tilt selects one, including when the common rate score
is solved. Zero or free tilt gives two reflected optima, stored as points.

At $\lambda=1$ with fixed rates the location set is the empirical
quantile interval at $(\alpha-\beta)/(2\alpha)$. For fixed zero tilt
and free rate the median interval persists, with the same mean absolute
deviation throughout and thus one fitted rate. A held location already
fixes both ends. Only coincident bounds give a singleton. Otherwise
the fitter returns a box. Other numerical fits leave uniqueness open.
