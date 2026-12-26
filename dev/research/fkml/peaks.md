# Certifying an interior FKML maximum

The [standalone fitter](certified.md) can certify that exactly one
parameter vector maximizes likelihood over the entire shape square
$[-1,1]^2$, all locations and all positive scales. Run from the root.

```r
source("dev/research/fkml/fkml.R")
set.seed(114)
fit <- mlfkml_certified(rnorm(30), nodes=150000L)
stopifnot(fit$certified, fit$peaks$excluded)
print(fit$bounds, digits=14)
fit$logLik_supremum
fit$exclusion
```

The coefficient intervals enclose the unique MLE. Smaller local peaks
may still exist. A partial search leaves the strict local certificate
intact and reports the global fit as uncertified.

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

The second inequality follows by integrating the derivative of the
logarithmic remainder. At $k=0$ use concavity directly. Bounds extend
to supported endpoints by limits.

An ordinary tangent also suffices when $a\ge0$ and the anchor has
$g\ge0$. Wherever $P\ge N$, the only possible positive term of
$h''$ is at most $N^2/(2v)\le wv f^2/2$, since $f\ge N/(wv)$.
The sign of $g$ changes at most once from positive to negative because
$D$ is convex in $p$. Past the mode the tangent is nondecreasing and
the density nonincreasing. Reflect for $b\ge0$ and $g\le0$.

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
$G=\sup|g_a|r_a+\sup|g_b|r_b$ and the quantile remainder by
$E=(\sup|Q_{aa}|r_a^2+\sup|Q_{bb}|r_b^2)/2$.
The quantile is separable. The primitive integral in the
[local proof](local_fit.md) shows the largest second derivative
magnitudes occur at the lower shapes. Hence

$$
u\le g_0(z-Q_0-Q_{a,0}A-Q_{b,0}B)+G|z-Q|+|g_0|E.
$$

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

Use affine coordinates $t=(1/2-m)/s,r=1/s$ and
$dz=dt+(y-1/2)dr$. Enlarge the verified root enclosure and shrink the
added margins until the interval Hessian has strictly negative pivots
under symmetric elimination. When either fitted shape is below −0.5,
bisect the block once in each coordinate and check all 16 closed pieces.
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
From depth 19 the interior search uses the more accurate series
from the local proof. Near the root the fast arithmetic error can
exceed the likelihood gap even as box widths shrink.
Arithmetic failure, an unresolved box at shape depth 22 or an exhausted
node budget prevents promotion.

## Reproduction

Run `Rscript dev/research/fkml/peaks_sweep.R` from the root.
These are the normal and logistic draws from [the earlier sweep](local_fit.md),
with seed 114 restarted at each size. All six gave a unique global
maximum within 150,000 nodes at coefficient tolerance $10^{-10}$.

| Size | Draws | Total nodes | Shape depth | Maximum log likelihood (rounded) | Enclosure width (approx.) |
|---:|:---|---:|---:|---:|---:|
| 30 | Normal | 106,393 | 16 | −44.52380 | 2.43e−12 |
| 30 | Logistic | 48,732 | 17 | −61.73499 | 2.31e−12 |
| 50 | Normal | 87,008 | 16 | −71.14890 | 5.02e−12 |
| 50 | Logistic | 67,208 | 17 | −106.61990 | 5.00e−12 |
| 100 | Normal | 55,555 | 17 | −143.63010 | 1.20e−11 |
| 100 | Logistic | 68,549 | 16 | −183.17860 | 1.25e−11 |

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
shape range brought it to 519,083.
These counts measure search size. A conditional
node includes a numerical solve and can cost more than a box check.

The default 100,000 nodes suffice for all except the size-30 normal
draw. The three half-shape draws at these sizes are certified by the separate
[contact procedure](contact_fit.md). These selected samples give no success-rate estimate.

The [bound tests](peaks_test.cpp) check 64,000 long-double quantile
points in 8,000 likelihood sums and compare 512 Hessians with the
implicit derivatives. Another 144 sums test the heavy-tail edge
with one fixed shape. The conditional challenges check 640 likelihood
bounds at shape corners and 615 resulting location and scale enclosures,
including 155 with one negative shape. A wide heavy-tail case checks
that the shortcut declines to certify. The [R regression](test.R) checks both budget
exhaustion and successful certification on the same logistic sample.
