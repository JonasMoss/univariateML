# Global FKML maxima at a sample endpoint

The [standalone fitter](certified.md) can now certify free fits at a
contact even on small samples. With all four parameters free, the shape
square is $[-1,1]^2$. At a left contact the MLE satisfies
$a=1,\ \mu=x_{\min}+\sigma$. At a right contact it satisfies
$b=1,\ \mu=x_{\max}-\sigma$. Reflection exchanges the two cases.
The [lower shape proof](lower_face.md) also handles an opposite shape of −1.

```r
source("dev/research/fkml/fkml.R")
set.seed(114)
invisible(rnorm(50))  # Reproduce the stream in local_sweep.R
x <- rfkml(50, a=.5, b=.5)
fit <- mlfkml_certified(x, nodes=100000L, shape_only=FALSE)
stopifnot(fit$certified, fit$contact=="maximum")
print(fit$bounds, digits=14)
fit$logLik_supremum
```

## Verifying the edge solution

Orient the contact left. Let $W$ be the sample span, $y=(x-x_{\min})/W$,
$m=(\mu-x_{\min})/W$, $s=\sigma/W$ and $r=1/s$. For $a>0$ the
standardized distance of the minimum from the endpoint is
$l=1/a-mr\ge0$. Each observation has standardized position
$z=ry+l-1/a$. On the face $a=1,l=0$, the minimum contributes
$\log r-\log 2$ on the normalized scale. The remaining observations
are strictly inside the support in the verified neighborhood.

The [worker](local_fit.cpp) requires a single minimum. It solves the
two score equations in $(r,b)$ using the [interval contraction](local_fit.md)
with the minimum handled analytically. The two unused coordinates are
padded with independent negative quadratic terms. The root enclosure
gives $\sigma=W/r$ and $\mu=x_{\min}+\sigma$. Check the requested
tolerance after rounding the location toward the feasible side.
For the numerical representative a small gap may result. Bound the
minimum's probability by $0\le p\le l/2$ using $Q_p\ge2$ and
reevaluate all other terms at the actual rounded location.

## Excluding approaches from the interior

The density at contact has a singular limit as both shape and gap
vary. Separate the minimum from the smooth part $S$ of the log
likelihood, keeping all $n$ copies of $\log r$ in $S$. For
$0\le l\le h$ and $1-h\le a\le1$, AM–GM gives

$$
-\log D_{\min}\le -\log 2 + (1-a)\log(h/2)/2.
$$

Indeed $D\ge p^{a-1}+1$ and $p\le h/2$. At zero gap and $a<1$
the likelihood vanishes. At contact the bound is exact.

Use the [interior derivative notation](peaks.md) and sum over the
other observations. Verify on a rectangle around the root that

$$
S_l=\sum g_i<0,\qquad
S_a=\sum\left[-w_i L_i+g_i(1/a^2-Q_{a,i})\right]>\log(h/2)/2.
$$

Reducing the gap to zero in $S$ and then increasing $a$ to one
gains strictly more than the minimum could lose whenever either
coordinate changes. Thus **every** off-face point in the rectangle is
dominated at the same $(r,b)$. Corner inversions verify the smooth
terms along the entire path. A cover by at most 64 closed rectangles
verifies negative definiteness of the two-dimensional face Hessian
by interval Schur complements. Hence the verified root is the unique
maximum throughout the neighborhood. A tangent there at the feasible
exact-contact witness bounds the supremum over the root enclosure.

## Both endpoints in contact

For $a=b=1$ the best uniform is the sample span. Its log likelihood
after normalizing the sample to $[0,1]$ is exactly zero. The following
argument proves it is always a **strict local maximum** for nonconstant
data, and gives a computable exclusion near the corner. The other
shapes must still be checked for global optimality.

Let $c=1-a$, $d=1-b$, and consider a shape rectangle with lower
endpoints $A,B\ge 1/2$. Any supported competitor has standardized gaps
$l=1/a-mr$ and $u=1/b-(1-m)r$, both nonnegative. Then
$r=1/a+1/b-l-u$. As $D\ge2$, a rival must have $r\ge2$.
The tangent to $\log r$ at 2 and AM–GM on $D$ give

$$
2\ell\le n(c/a+d/b-l-u)+c\sum_i\log p_i+d\sum_i\log(1-p_i).
$$

Terms with zero coefficient contribute zero, including at contact.
For the minimum $p_1\le l/2$. Maximize $c\log(l/2)-nl$ over the
nonnegative gap to obtain $c[\log(c/(2n))-1]$, with limit zero at
$c=0$. For the other observations,
$2p_i\le l+r y_i\le 2(y_i+E)$ where
$E=(1/A+1/B)/2-1$. Thus the contribution from the left is at most
$cU$, with

$$
U=n/A+\log((1-A)/(2n))-1+
  \sum_{i=2}^n\log\min(1,y_i+E).
$$

Reflect the data and exchange $A,B$ to obtain $V$ for the right.
The worker uses nondegenerate dyadic cells and rejects nonuniform
rivals if both coefficients are negative or the interval upper bound
on $cU+dV$ is negative. In a sufficiently small corner square both
coefficients are negative since each sum is nonpositive and the
logarithms diverge to minus infinity. For $c=d=0$, equality requires
$l=u=0$, fixing both location and scale. This proves local strictness
without differentiating a density at the support boundary.

The worker uses the [same compact cover](local_fit.md#excluding-the-entire-boundary)
at threshold zero. The small-scale exclusion is already strict below
zero. It retains the equality case $r=2$. The rounded midpoint and
scale are checked against the coefficient tolerance, expanding the
scale outward to cover both extremes. The likelihood interval encloses
both the exact optimum on this face and the rounded representative.
A partial search leaves the global decision open.

## Global coverage

Use the [compactness checks](local_fit.md) and the [full search](peaks.md)
with the contact witness as lower bound. This includes every edge.
Only infeasibility, a strict likelihood separation or containment
in the preceding verified neighborhood permits rejection. The contact
tree allows shape depth 26. It uses the same arithmetic assumptions
and node budget as the interior tree.

The [conditional bound](conditional.md#balancing-at-a-support-endpoint)
can bound both gap and rate for an entire shape cell. This lets the
search prove containment in the contact neighborhood directly or
refine just the shapes. The following box bound also remains available.

Near the endpoint, remove the minimum from the sum of supporting
planes. Its gap satisfies $l\ge p+p^a/a$. Take
$P\ge l_{hi}/2$ with $0<P<1$, and set
$J=1+P^{a_{hi}-1}/a_{hi}$. Then $p\le l/J$. For any trial
weight $0<w<1$, weighted AM–GM gives

$$
-\log D_{\min}\le w\log w+(1-w)\log(1-w)+w(1-a)\log(l/J).
$$

For the other observations substitute $z=ry+l-1/a$ into the
summed planes. Expand $-1/a=-1/a_0+(a-a_0)/(a_0a)$ at the
shape midpoint and enclose the slope by an interval. At each
fixed gap the bound is affine in $a$ for every enclosed slope.
It suffices to check both ends of the shape interval. At each end
bound $G l+w(1-a)\log l$ by a tangent in $l$, where $G$ is the
summed position slope. This preserves the effect of the gap even
in a box touching zero. The case $a=1$ has zero log coefficient.
The grid, weight and tangent point are heuristic choices. All
inequalities hold for any valid choices.

## Reproduction and results

Run `Rscript dev/research/fkml/contact_sweep.R` from the root with the
[usual dependencies](certified.md) and mpmath. Restart seed 114 at each
size, draw the normal sample, then draw the symmetric FKML sample with
both shapes 0.5. Each fit certified a **unique global MLE** at coefficient
tolerance $10^{-10}$ within the default 100,000-node budget.

| Size | Contact | $a$ | $b$ | Max log likelihood | Nodes | Depth |
|---:|:---|---:|---:|---:|---:|---:|
| 30 | Minimum | 1 | 0.5294198341 | −31.640879143627 | 24,964 | 15 |
| 50 | Maximum | 0.6827109042 | 1 | −63.071023346863 | 32,119 | 21 |
| 100 | Minimum | 1 | 0.6177896414 | −120.004406973092 | 24,961 | 20 |

Values are rounded except for the exact contact shapes. The widest
log likelihood enclosure was under $7.3\cdot10^{-12}$. The
[independent replay](contact_check.py) solves the two contact scores
using numerical derivatives at 50 decimal digits. All four coefficients
and the log likelihood must lie in the reported intervals. This
cross-check is separate from the interval proof of global uniqueness.
The [bound tests](peaks_test.cpp) also exercise 2,000 cases at and near
contact. The [R regression](test.R) checks reflection and a one-node
budget.

These examples exhaust the earlier three pending half-shape cases.
The single-contact proof allows any opposite shape strictly between
−1 and 1. The gap estimate uses $Q_p\ge2$ throughout this range and
the Hessian test verifies the sign on each actual box. The replay also
checks five negative opposite shapes from the [stress test](shape_stress.md).
The double-contact proof handles the remaining uniform corner.

## Local contacts with holds

The [core contact check](../../../univariateML-cpp/include/cppunivariate/distributions/fkml/endpoint_certificate.hpp)
uses a local version of the one-sided dominance argument. Allow $k$
minima, provided some observations are strictly larger. Reflect a right
contact first. Write $s_0>0$ for a reference scale, $y=(x-x_{\min})/s_0$,
$r=s_0/\sigma$ and $t=(x_{\min}-\mu)/\sigma$. At contact $t=-1$,
$a=1$. The nonminimal observations must be strictly interior.
The [held-coordinate contraction](local_fit.md#core-verification-with-held-coefficients)
on the face includes $k(\log r-\log 2)$ for the minima before subtracting
$n\log s_0$. If either location or scale is held, choose $s_0$ as the
required contact scale and fix $r=1$. With both held, check the exact
contact identity first.

Let $S$ be the smooth terms, including all $n$ copies of $\log r$,
and let $l=t+1/a$. The derivatives below are evaluated at the face
solution. They include no derivatives of the singular minimum penalty.

* With free location, $\partial_l S=S_t$. Require $S_t<0$.
* With held location and free scale, $s_0=\mu-x_{\min}$ and $t=-r$.
  Hence $r=1/a-l$. Require $S_r-S_t>0$.
* With both held, $l=1/a-1$ and no separate gap adjustment is available.

Strict signs persist on some neighborhood by continuity. Thus in the
first two cases setting the gap to zero can only increase $S$. Changing
$a$ to one costs at most $C(1-a)$ in smooth terms for some finite $C$.
The same cost bound holds with both held along $l=1/a-1$. For
$0<l\le h$, the minimum penalty relative to contact is at most
$k(1-a)\log(h/2)/2$. For sufficiently small $h$ this dominates the
smooth cost whenever $a<1$. At $l=0,a<1$ the likelihood is zero.
This proves strict local maximality together with the contraction on
the face. It supplies no explicit neighborhood for global exclusion.

After rounding, the actual gap is bounded again with $a=1$. Each tied
minimum has probability between zero and half the gap. Enclose its
density with this interval, check all remaining observations by inversion
and require agreement with the optimum and the reported likelihood.
For two contacts use the span-uniform result above, checking any held
center against the exact midpoint. A global claim needs a separate
sufficient test.
