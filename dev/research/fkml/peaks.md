# Certifying an interior FKML maximum

The [standalone fitter](certified.md) can certify that exactly one
parameter vector maximizes likelihood over the entire shape square
$[-1,1]^2$, all locations and all positive scales. Run from the root.

```r
source("dev/research/fkml/fkml.R")
set.seed(114)
fit <- mlfkml_certified(rnorm(30), nodes=150000L, shape_only=FALSE)
stopifnot(fit$certified, fit$peaks$excluded)
print(fit$bounds, digits=14)
fit$logLik_supremum
fit$exclusion
```

The coefficient intervals enclose the unique MLE. Smaller local peaks
may still exist. A partial search leaves the strict local certificate
intact and reports the global fit as uncertified.

The [shape-only search](affine_profile.md) uses a continuous
polygon and a single competitive enclosure. The subdivision schedule
below describes the hybrid search selected by `shape_only=FALSE`.

## Coverage

The [local and boundary proofs](local_fit.md) establish a strict local
maximizer, attainment, exclusion of all four shape edges and a compact
region containing every possible rival. Normalize observations $y$ to
span $[0,1]$. The [search](peaks.hpp) starts over the **whole** square,
$m\in[-1,2]$ and 23 dyadic scale intervals covering $[2^{-24},1/2]$.
It compares upper bounds to a verified lower bound at the returned
representative, both on this normalized scale.

Closed bisections cover the parent. Reject infeasible support, boxes
strictly below the threshold and boxes wholly inside the verified
concavity region described below. In the coarse probability table a
bin $[u,v]$ now covers
$[Q(u,a_l,b_h), Q(v,a_h,b_l)]$ with
$D\ge v^{a_h-1}+(1-u)^{b_h-1}$ by monotonicity. Subscripts $l,h$
denote interval ends. As the boxes shrink, use the following sharper
bound to keep the observations tied to the same parameters.

## A tangent bound including heavy tails

Write $z=(y-m)/s=Q(p,a,b)$ and $h(z)=-\log D$ with
$D=p^{a-1}+(1-p)^{b-1}$. Set
$L=\log p$, $R=\log(1-p)$, $w=p^{a-1}/D$, $v=1-w$,
$X=p^{-a}$, $Y=(1-p)^{-b}$, $c=1-a$, $d=1-b$,
$P=cw^2X$, $N=dv^2Y$ and $f=P/w+N/v$. Differentiating gives

$$
g=h'=P-N,\qquad
h''=-acw^3X^2-bdv^3Y^2-2wv f^2.
$$

For $j=\max(0,-a_l,-b_l)$ and $k=j/(1+j)$,

$$
h''\le k(P^2/w+N^2/v)-2wv f^2
     = k g^2-(2-k)wv f^2\le k g^2.
$$

Thus $e^{-kh}$ is convex for $k>0$. At any fixed trial probability,
write $Q,g$ for the anchor values and $u=g(z-Q)$. Its supporting line
gives, for $ku<1$,

$$
h(z)\le h(Q)-\log(1-ku)/k
\le h(Q)+u+\frac{k u^2}{2(1-\max(ku,0))}.
$$

The implementation uses a sharper factor. Put $t=\max(ku,0)$.
For $ku\le0$ integrate the derivative of the log remainder to
bound it by $ku^2/2$. For $0<ku<1$ retain the quadratic term
and bound every subsequent series coefficient $1/j$ by $1/3$.
Together these give

$$
h(z)\le h(Q)+u+\frac{k u^2}{2}\left(1+\frac{2t}{3(1-t)}\right).
$$

**Choose the power on the anchor's side.** If the anchor slope
is nonnegative throughout the shape rectangle, use
$k=\max(0,-a_l)/(1+\max(0,-a_l))$. In the region $P\ge N$, the
right shape can add at most $N^2/(2v)$ to the preceding curvature
estimate. Since $f\ge N/(wv)$ this costs at most $wv f^2/2$,
absorbed by the negative term $-(2-k)wv f^2$. Thus $h''\le k g^2$
there. Convexity of $D$ in probability implies the density has
only one increasing region followed by a decreasing region, allowing
a flat maximum. Beyond the mode the power tangent bound is
nondecreasing while the density decreases. Reflect for nonpositive
anchor slope. With uncertain sign retain the two-sided power.
At $k=0$ use the ordinary tangent. Supported endpoints follow by limits.

## Summing before taking ranges

The logit mesh chooses anchors heuristically. At fixed $p$, $h(Q)$
is concave in shapes with gradient $(-wL,-vR)$. The derivatives of the
anchor slope at fixed $p$ are

$$
g_a=-w^2X(1+cL)+2wv fL,\qquad
g_b=v^2Y(1+dR)-2wv fR.
$$

For each derivative use the smaller absolute upper bound from this
form and the expansion obtained by substituting $f=cwX+dvY$ and
collecting the $w^2X$ and $v^2Y$ terms. This reduces interval
overestimation without relying on a sign test.

Expand at the shape midpoint (subscript 0), with deviations $A,B$
and radii $r_a,r_b$. Bound the slope change by
$G=\sup|g_a|r_a+\sup|g_b|r_b$. Let $E_a,E_b$ be half the corresponding
supremum absolute second shape derivatives of $Q$ times the squared
radii. The primitive has second derivative
$L^3\int_0^1 u^2\exp(aLu)\,du\le0$, largest in magnitude at the lower
shape. When $|a_l L|\le1/8$ the exponential chord gives an inexpensive
upper bound $1/12+\exp(a_l L)/4$ for the integral. Apply the reflected
calculation to the subtracted primitive. Their opposite signs imply

$$
Q=Q_0+Q_{a,0}A+Q_{b,0}B+R_Q,\qquad R_Q\in[-E_a,E_b].
$$

Thus

$$
u\le g_0(z-Q_0-Q_{a,0}A-Q_{b,0}B)-g_0 R_Q+G|z-Q|.
$$

Cache the shape coefficients, the constant including $-g_0 R_Q$,
the linearized quantile range and the directional power at each
mesh point. The logit spacing is 1.6 times the larger shape radius.
It affects cost and tightness only.

Use intervals for the errors and quadratic correction. When the line
is too loose or $ku$ may reach 0.75, the universal bound
$h(z)\le-\log\max(2,1+z^2)$ is available independently.
At depths 3 through 5 with at least six inherited boxes, also take
the tighter of this cap and a [probability table](local_fit.md) bound.
Its 256 bins have knots $2(i/256)^2$ for $0\le i\le128$ and their
reflections. These dyadic knots are exact and cover the whole unit
interval, with narrower bins near the tails. An empty set of compatible
bins proves infeasibility. The same table applies on the heavy-tail edges.

Sum the affine terms before ranging over $A,B,m$. With $r=1/s$
the remaining scale terms have form
$r(\sum g_i y_i-m\sum g_i)+n\log r$.
A tangent to $\log r$ at any positive trial value gives an upper bound.

## Curvature near a fitted extreme

Near contact, varying the shape can move an endpoint almost as much
as varying the location or scale. Bounding Hessian entries independently
then loses the cancellation in a direction that keeps the endpoint fixed.

If symmetric elimination fails, write the midpoint Hessian in blocks
$H_{xx},H_{xs},H_{ss}$ for the affine coordinates $x$ and shapes $s$.
Choose a numerical $B$ near $-H_{xx}^{-1}H_{xs}$ and take increments
$(dx+B\,ds,ds)$. This triangular map is invertible for any finite $B$.
On a single-contact face use just the free rate and opposite shape.

In each observation's Hessian, replace the shape components of the
quantile residual gradient by $u_s+(1,y)B$. The shape-only terms stay
unchanged. Replace the curvature of $n\log r$ by
$-n vv^T/r^2$ where $v$ is the new rate gradient, counting the contact
observation as well. These interval operations enclose the transformed
Hessian throughout the original rectangle. Negative definiteness in
either basis suffices. The [point challenges](peaks_test.cpp) transform
an independent implicit-derivative Hessian after summation.

## Profile bounds and interruption

The [worker](peaks.hpp) maintains a max-heap of shape rectangles.
Each rectangle carries a cover of the location and scale pairs still
capable of matching the witness outside the verified neighborhood.
The cover need not be connected. Keeping all surviving boxes allows
multiple competing modes, including when a shape is negative.

1. Use probability bins at shape depths 0 through 2. Once both shapes
   are nonnegative, pass the cover unchanged through depth 2. The heap
   key starts at $+\infty$. The separate global spacing bound remains
   available.
2. From depth 3 in the nonnegative quadrant, try the
   [conditional bound](conditional.md) on the entire rectangle. Charge
   one node for this check, including any alternate anchors. For positive
   lower shapes the unit data span implies $r\le 1/a_l+1/b_l$, so
   $n\log((1/a_l+1/b_l)/2)$ is an immediate upper bound.
   Reject the rectangle, pass a single competitive enclosure, or retain
   the whole cover. A finite dual bound permits shape subdivision alone.
   Through depth 8 even an inconclusive trial can pass the cover unchanged.
   From depth 9 an inconclusive trial triggers the box search below.
   For cells extending into negative shapes, try the dual from depth 5
   down to −1 when either five or more boxes
   survive or the depth is at least 7. These cells retain the box search
   whenever the dual or [joint quadratic](conditional.md#a-joint-bound-for-negative-shapes)
   cannot reject the cell or give a sufficiently narrow enclosure.
3. Otherwise, at depth 3 and beyond, bound each inherited location-scale box
   before splitting it. For the affine part in $r=1/s$ above, take
   the upper slope $H$ and evaluate the tangent to $n\log r$ at
   $-n/H$ clipped to the reciprocal-scale range when $H<0$, or at
   its upper endpoint otherwise. The implementation floors the
   magnitude of a negative trial slope at $10^{-60}$ to avoid
   overflow. Any positive tangent point is valid.
4. At depths 3 through 5 bisect location when its width exceeds
   twice the scale width, and scale otherwise. From depth 6 bisect
   both coordinates of each surviving physical box and bound all four
   children. Charge each bound to the common node budget. Each
   child inherits the smaller of its own and its parent's upper
   bounds. The largest remaining bound, capped by the previous
   shape key, bounds the profile over the new shape rectangle.
5. Process the largest key first. Keep that key until **all four**
   new shape rectangles have been covered. An interrupted split
   therefore still covers its unfinished children and every other
   queued rectangle. This works even when the highest competitor
   lies in a child that has not yet been visited.

Let $U$ be that key on interruption, $W$ the original sample span and
$L_{\rm local}$ the tangent upper bound at the verified local maximum,
in original units. Then the global supremum is at most

$$
\max\{L_{\rm local}, U-n\log W\}.
$$

Indeed, the local term covers the verified neighborhood and dominates
the feasible witness. Compactness and the rejection tests dispose of
all other points except the pending cover. Only an empty heap proves
global uniqueness. This procedure bounds the profile over nuisance
parameters by intervals. It can still subdivide all four coordinates
and does not assume an exact conditional optimizer.

## Finishing near the solution

Use affine coordinates $t=(c-m)/s,r=1/s$ with the
[profile pivot](conditional.md#eliminating-the-two-common-coordinates) $c$
and $dz=dt+(y-c)dr$. Enlarge the verified root enclosure and shrink the
added margins until the interval Hessian has strictly negative pivots
under symmetric elimination. When either fitted shape is below −0.5,
hybrid bisects the block once in each coordinate and checks all 16 closed
pieces. The shape-only route bisects just the shapes for four pieces.
Every point of the original convex block then has a negative definite
Hessian, even when one interval evaluation on that block was inconclusive.
The number of pieces affects the local verification cost and is separate
from the exclusion node count. Corner inversions enclose $p$ and verify
support throughout this rectangle by monotonicity. With
$T=dz-Q_a\,da-Q_b\,db$, the second differential of each $h$ is

$$
h''T^2+2T(g_a\,da+g_b\,db)-wv(L\,da-R\,db)^2
-g(Q_{aa}\,da^2+Q_{bb}\,db^2).
$$

This follows by differentiating along the quantile surface and using
the fixed-probability shape Hessian of $-\log D$. Add
$-n\,dr^2/r^2$ for scale. Strict concavity makes the verified score
zero the sole maximum in this region. A tangent at the representative
bounds the remaining likelihood gain over the root enclosure, using
the equivalent affine coordinates of the local worker.

The [arithmetic assumptions](exclusion.md) apply throughout.
The fast primitive series uses degree 12 for $|aL|\le1/8$, with
$e^{1/8}(1/8)^{13}/13!<10^{-20}$, and the integral recurrence elsewhere.
Use the more accurate local series for the original span logarithm
and from depth 19 in both interior and contact searches. Near the root
the fast arithmetic error can exceed the likelihood gap even as box
widths shrink. Arithmetic failure, an unresolved box at the depth limit
or an exhausted node budget prevents promotion. The limit is 31 for
shape-only and smooth lower-face searches, 26 for other contacts and
22 for the remaining hybrid searches.

## Library implementation

The [bounded search](../../../univariateML-cpp/include/cppunivariate/distributions/fkml/global_certificate.hpp)
starts with the [local verification](local_fit.md#core-verification-with-held-coefficients).
Its global profile comparison covers the all-free square. The
[heap](../../../univariateML-cpp/include/cppunivariate/distributions/fkml/profile_search.hpp)
implements the same shape subdivision, conditional bounds and competing
nuisance covers as the research worker. It uses the space between sample
ranks to bound small scale. The separate rank tree, optional mode sweeps
and preliminary edge passes of the standalone interface are omitted.
The joint cover includes the closed edges and corners. A strictly
positive improvement over the span uniform is required for an ordinary
nonuniform proof. The uniform comparison uses threshold zero.

The [arithmetic](../../../univariateML-cpp/include/cppunivariate/distributions/fkml/profile_arithmetic.hpp)
records invalid operations within a scoped attempt. For instance an
invalid dual bound cannot prune the current rectangle. If no independent
fallback verifies it, the search cannot claim a unique global solution.
Failed curvature attempts may retry on smaller neighborhoods. Each
attempt restores the calling thread's arithmetic settings on exit.

The same budget covers proposals, local refinement, the first global
search and any hybrid retry. The local coefficient enclosure belongs
to a global optimum only on successful exclusion. On interruption the
surviving heap key gives an upper bound for rival likelihoods, possibly
infinite. Include the local optimum's upper bound, convert the competitor
bound back to sample units and retain the smaller valid upper bound
across attempts. The local lower bound remains a feasible likelihood
level. The log likelihood at the rounded coefficients has its own
enclosure, which can differ from the interval at the exact stationary
point.

Run `Rscript dev/research/fkml/core_profile.R` for the normal example
at the full and one-short budgets. The optional arguments `2 oracle`
replay fourteen difficult cases with two workers and independent score
checks. Use `2 all` for all 120 samples. The
[case definitions](shape_cases.R) are shared with the
[research replay](shape_stress.md).

## Reproduction

Run `Rscript dev/research/fkml/peaks_sweep.R` from the root.
These are the normal and logistic draws from [the earlier sweep](local_fit.md),
with seed 114 restarted at each size. All six gave a unique global
maximum within 150,000 nodes at coefficient tolerance $10^{-10}$.

| Size | Draws | Total nodes | Shape depth | Maximum log likelihood (rounded) | Enclosure width (approx.) |
|---:|:---|---:|---:|---:|---:|
| 30 | Normal | 94,060 | 16 | −44.52380 | 2.43e−12 |
| 30 | Logistic | 46,197 | 17 | −61.73499 | 2.31e−12 |
| 50 | Normal | 78,519 | 16 | −71.14890 | 5.02e−12 |
| 50 | Logistic | 62,847 | 17 | −106.61990 | 5.00e−12 |
| 100 | Normal | 51,447 | 17 | −143.63010 | 1.20e−11 |
| 100 | Logistic | 62,353 | 16 | −183.17860 | 1.25e−11 |

The [independent replay](local_check.py) solves the four scores at
55-digit working precision and checks the root and its likelihood
against the returned intervals. Across these six fits and the three
contact fits, total nodes fell from 6,638,860 at
[the previous implementation](https://github.com/JonasMoss/univariateML/commit/33ad9a177)
to 2,253,939 with the priority queue and 1,810,305 with the
conditional bound. The coarse splits, sharper slope bounds and revised
boundary search brought this to 754,176. Adding the endpoint dual,
slope brackets and shape-only refinement brought it to 542,122
(28% fewer than 754,176). Profiling across negative shapes reduced
the total to 520,039. Extending the joint calculation to the full
shape range brought it to 519,083. Directional powers, signed
quantile remainders and the revised mesh reduced this to 477,467.
These counts measure search size. A conditional
node includes a numerical solve and can cost more than a box check.

The default 100,000 nodes suffice for all nine fits. The three half-shape draws at these sizes are certified by the separate
[contact procedure](contact_fit.md). These selected samples give no success-rate estimate.

The [bound tests](peaks_test.cpp) check the signed quantile enclosure
at 1,350 anchor and shape combinations, including 24 of the 150 anchors
where the directional power is strictly smaller. They compare 5,956
tangent bounds with long-double log densities, including trials across
the mode. The summed checks cover 64,000 long-double quantile
points in 8,000 likelihood sums and compare 512 Hessians with the
implicit derivatives. Another 144 sums test the heavy-tail edge
with one fixed shape. The conditional challenges check 640 likelihood
bounds at shape corners and 615 resulting location and scale enclosures,
including 155 with one negative shape. A wide heavy-tail case checks
that the shortcut declines to certify. The [R regression](test.R) checks both budget
exhaustion and successful certification on the same logistic sample.

## Paired fit timings

The [benchmark](profile_benchmark.R) times full calls to
`mlfkml_certified` including candidate fitting, boundary checks and
global exclusion. Workers are precompiled and Rcpp is loaded before
timing. The script uses the same observations for each pair, checks
both certificate intervals for exact agreement and reports median
elapsed seconds over three runs per version in ABBAAB order.
Here are the seed-114 results at size 30, compared with `b0fef1ebd`.
Splits count inherited location-scale boxes sent to subdivision on
negative-shape cells. The optional event sweep stays off.

| Sample | Previous seconds | Current seconds | Previous splits | Current splits |
|---|---:|---:|---:|---:|
| Normal | 3.163 | 2.114 | 15,463 | 13,798 |
| Half-shape contact | 0.705 | 0.666 | 3,136 | 2,837 |
| Logistic | 1.192 | 1.015 | 5,936 | 5,409 |
| Both shapes −0.125 | 4.507 | 3.217 | 27,654 | 22,154 |

These are machine-specific measurements on four samples. Reproduce
from the repository root with a temporary directory for the workers.

```sh
dir=dev/research/fkml
tmp=$(mktemp -d)
git archive b0fef1ebd "$dir" | tar -x -C "$tmp"
c++ -std=c++17 -O3 -ffp-contract=off "$tmp/$dir/local_fit.cpp" -o "$tmp/before"
c++ -std=c++17 -O3 -ffp-contract=off "$dir/local_fit.cpp" -o "$tmp/after"
OPENBLAS_NUM_THREADS=1 OMP_NUM_THREADS=1 Rscript "$dir/profile_benchmark.R" "$tmp/before" "$tmp/after"
```
