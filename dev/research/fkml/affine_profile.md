# A certified FKML search that branches only on shape

[Issue #114](https://github.com/JonasMoss/univariateML/issues/114) ·
[Polygon and event sweep](affine_profile.hpp) · [Shape search](peaks.hpp) ·
[Paired checks](shape_only_sweep.R)

Run from the repository root.

~~~r
source("dev/research/fkml/fkml.R")
set.seed(114)
fit <- mlfkml_certified(rnorm(30), shape_only=TRUE)
stopifnot(fit$certified, fit$peaks$shape_only,
          fit$boundary$nodes==0, fit$peaks$tails["splits"]==0)
fit$bounds
fit$peaks$sweep
~~~

The algorithm still estimates all four parameters. The global proof
branches only on $(a,b)$. Each shape cell carries **one** enclosure
of the location and scale of all possible competitors. The enclosure
can include valleys between modes. The proof never assumes that the
conditional MLE is unique.

The switch bypasses the rank and edge trees. After the
[local certificate](local_fit.md), use the same spacing and density
bounds to start with $m\in[-1,2]$, $s\in[2^{-24},1/2]$ on data
$y_i$ normalized to span $[0,1]$. The threshold $T$ is the verified
normalized log likelihood lower bound, required to be positive.
The closed shape square includes the edges. An interior fit reports
boundary exclusion only on completion. A [contact fit](contact_fit.md)
can certify a global maximum on an edge. Local Hessian covers in this
mode split only shapes, including on the contact face.

The [conditional dual](conditional.md) can exclude a shape cell or
contract the entire enclosure. A bound on the whole inherited box
can also exclude it. When these checks are insufficient, the polygon
below can reject or contract a negative-shape cell. With a fitted shape
below $-1/2$, the same check is available from depth 9 for nonnegative
cells where the dual fails. Otherwise retain
the enclosure and bisect the shapes. The solver can stop inconclusively
on arithmetic failure, depth 31 or budget exhaustion. It cannot fall
back to a nuisance tree. The [heap interruption argument](peaks.md#profile-bounds-and-interruption)
still applies. The node budget includes whole-box,
dual and polygon checks. A polygon check can involve many events.
This is the [default first attempt](certified.md) below 1,000 observations
unless the caller requests the stepped sweep or hybrid mode.
Automatic mode can retry with hybrid if nodes remain. The explicit
strict mode shown above never does.

## One continuous upper envelope

Write $r=1/s$, $z_i=(y_i-m)r$ and $h(z)=-\log Q'(Q^{-1}(z))$.
For each shape cell construct a continuous polygon $P$ above $h$
on the whole relevant range. Knots are trial quantiles at a logit
mesh evaluated at the shape midpoint. Their exact placement affects
only efficiency. The worker checks ordering and encloses all slopes.

On each segment, anchor at an intermediate trial probability and
use the [directional power bound](peaks.md#a-tangent-bound-including-heavy-tails).
For every fixed shape the exact bound
$h(q)-\log(1-kg(z-q))/k$ is convex in $z$ wherever the denominator
is positive. At $k=0$ use its affine limit. Verify positivity and
bound both endpoint heights outward using the same anchor. Their
chord dominates the bound throughout the segment. This works even
when an endpoint of the segment is outside support. One can replace
the entire chord by the constant $-\log 2$ or, for $|z|\ge1$ on one
side, the chord of the convex cap $-\log(1+z^2)$. Take the larger of
the two incident heights at a shared knot so neither segment loses
coverage.

On a bounded side extend to the outer support endpoint with a
verified ordinary tangent or the constant cap. Drop to a low constant
outside the support. Raise the terminal vertex to at least the
exterior constant $-512$. This keeps the last segment nonincreasing
outward even when a small positive shape places the endpoint far
beyond the last anchor. Raising a vertex preserves the upper bound.
On an unbounded side use successive doubled
distances and the power or density chord through at least $2^{26}$,
beyond all required $|z_i|\le2^{25}$. Extend the polygon constantly
outside its outer knots. Those extensions need only dominate on
the required domain. The worker checks that the limiting objective
at either infinite shift is below threshold.

## Grouping observations safely

The uniform curvature bound $h''\le1/4$ lets a single polygon term
represent several neighboring observations. In the
[derivative notation](conditional.md#where-the-log-density-is-concave),
drop the negative cross term to get
$$
 h''\le w l^2(k_a-2v)+v s^2(k_b-2w),
 \qquad k_a=\max(0,-a)/(1+\max(0,-a))
$$
with $k_b$ defined symmetrically. Here $s$ inside the formula denotes
the right score component. At most one term is positive. For the
left term put $k=k_a$ and $x=p^{1-a}$. Since $v/w\ge x$,
$2v\ge2x/(1+x)$. Positivity requires $x<k/(2-k)\le1/3$, so
$2v\ge3x/2$. Using $w\le1$ bounds the positive part by
$$
 x^{2k}(k-3x/2)_+/(1-k)^2.
$$
For $k\le1/6$ this is at most $6/25$. On each remaining interval
$[L,U]$ with successive endpoints $1/6,1/4,3/8,7/16,1/2$,
replace the exponent by $2L$ and the other occurrences of $k$ by
$U$. The resulting maximum occurs at $x=4LU/(3(1+2L))$.
Substitution gives upper bounds $0.116,0.185,0.167,0.210$ respectively
(check by raising to the denominator of $2L$). Reflect on the right.

For a group with mean $\bar y$, apply Jensen to $h(z)-z^2/8$.
The mean is supported whenever all observations are supported.
Replacing the mean by an interval midpoint $u$ costs at most
$r\,\mathrm{Lip}(P)|u-\bar y|$ per observation. Summing over groups
of size $w_j$ gives the majorant
$$
 F(m,r)=n\log r+\sum_j w_j P((u_j-m)r)+E r+V r^2,
 \qquad V=\tfrac18\sum_j\sum_{i\in j}(y_i-\bar y_j)^2.
$$
Here $E$ sums the Lipschitz errors with multiplicity. Keep the first
and last observation in separate singleton groups. Replacing an
extreme by an interior mean weakens the support constraint, which
can stall exclusion near a contact. See the [stress test](shape_stress.md).
For the remaining observations the worker uses
wider groups on coarse shape cells and limits group width by the
inherited rate ceiling. For samples up to 30 the target width tends
to zero as the shape cells shrink. Larger samples keep a floor on
the target before the rate cap. On wide heavy-tail searches, remove
that floor once the target falls below 0.0002. Below a target of 0.01,
also limit the standardized group width to 0.5 at the rate ceiling.
The logit grid spacing decreases to 0.25 from depth 10 and 0.125 from
depth 14 in those searches. These choices affect cost and tightness.

## Finite maximization and retaining every mode

First tighten the rate ceiling. The $(k+1)$st nearest observation to
any location is at distance at least half the minimum $k$-rank
spacing, say $d_k$. Thus the corresponding density factor is at most
$r/\max(2,r^2d_k^2)$. If the product bound falls below the witness
and more than half the factors use the quadratic denominator, it
continues decreasing forever. Each such check tightens a single
rate ceiling.

At fixed rate $F$ is convex between successive downward slope changes
of the translated polygons. Mark every possibly downward bend,
including uncertain signs. The exterior constants are below threshold.
A competitive point therefore has a competitive endpoint of its
interval. The endpoints are on finitely many rays
$m=u_i-c/r$, one per group and marked knot $c$.

Along each ray the polygon sum starts at $nP(c)$ with a known
one-sided slope. A group at distance $d=|u_j-u_i|>0$ changes slope
at a crossed knot $c'$ at rate $|c'-c|/d$. Its contribution to the
change is $w_jd$ times the jump in polygon slope in either direction.
Equal positions stay at the anchor. At the inherited lower rate, skip
knots proved strictly behind the group and initialize directly on the
resulting segment. If its starting knot is $c_0$ and slope is $g$,
the contribution is
$w_j[P(c_0)+g(c-c_0)+g(u_j-u_i)r]$ up to the next crossing.
For a constant exterior use the outermost knot and zero slope.
Retain uncertain crossings. Each hinge $J(r-r_*)_+$ is
bounded above by increasing $J$ to its upper endpoint, then rounding
$r_*$ down for positive jumps and up for negative jumps. Sort these
events, updating the affine intercept and slope outward. Ties are
continuous. Between consecutive events bound $Vr^2$ at the right
endpoint and use a tangent to $n\log r$ at the clipped maximizer
of the remaining log-plus-affine expression. All intervals cover
their endpoints. There is no recursive rate search.

A competitive ray alone need not enclose the true optimizer. Retain
both neighboring intervals as well. The next marked knot for the
same pivot and the adjacent distinct group for the same knot each
give an outer bound on the nearest bend on that side. Use the tighter
available bound, or the original location limit when neither exists.
Test the same neighbor bounds over the full inherited rate range
before sorting events. Skip a ray only if neither adjacent interval
can meet the inherited location range. For each surviving event
intersect with the inherited enclosure and take **one interval hull**
over all surviving events. This step protects separated modes even
when one mode has a higher likelihood. An empty hull excludes the cell.
With $G$ groups and $K$ knots the sweep takes
$O((GK)^2\log(GK))$ time and $O(GK)$ event storage.

## Curvature along an entire path

The [joint quadratic](conditional.md#a-joint-bound-for-negative-shapes)
needs a lower bound on the weighted average of $-h''$ from each
anchor to any covered trial. Enclose $-h''$ and $Q'$ on probability
bands. A probability width times the lower bound on $Q'$ is a
guaranteed length in standardized position. Moving away from the
anchor in either direction, use the running minimum of the curvature
bounds and shorten each band to its guaranteed length. This can only
move a decrease earlier. Use the conservative lower bound $-1/4$ proved above on
the outer bands and any remainder. Cache the probability bands and
their interval logarithms across shape cells.

The resulting step function $C$ is nonincreasing. For displacement
at most $D$ in that direction the Taylor coefficient is at least
$\int_0^1 2(1-u)C(uD)\,du$. A band from normalized distance $l$ to
$r$ has weight $(r-l)(2-l-r)$. Take the smaller bound across directions
and the larger of this and any valid earlier bound. This calculation
can succeed when the single power tangent loses its positive
denominator. The probability bands are shared by all observations.

## Reproduction

Run `Rscript dev/research/fkml/shape_only_sweep.R` from the repository
root. The script checks the same 15 [ordinary samples](local_fit.md)
and five [heavy-tail samples](conditional.md#heavy-tail-examples).
It compares the coefficient and log likelihood intervals exactly
with the hybrid fitter at a budget of 225,000. All 20 pairs agreed.
The strict mode used the default 100,000 budget per fit, with zero
nuisance subdivisions. The counts below are charged checks.

| Size | Normal | Half-shape | Logistic |
|---:|---:|---:|---:|
| 30 | 5,324 | 1,172 | 1,820 |
| 50 | 4,332 | 2,960 | 2,788 |
| 100 | 2,088 | 2,824 | 2,994 |
| 250 | 1,990 | 1,740 | 2,228 |
| 500 | 1,920 | 1,708 | 3,980 |

| Size | Generating shapes | Checks | Maximum shape depth |
|---:|---|---:|---:|
| 30 | −0.125, −0.125 | 11,828 | 14 |
| 50 | −0.125, 0.2 | 5,660 | 16 |
| 100 | −0.125, −0.125 | 5,950 | 13 |
| 30 | −0.25, 0.2 | 10,396 | 19 |
| 30 | −0.375, 0.2 | 14,060 | 23 |

Across these searches the polygon excluded 12,731 cells in 22,271
attempts. One check short of the normal size-30 proof, the search
retained an upper bound and left the global fit uncertified. The
[C++ challenges](affine_profile_test.cpp) cover 74,153 polygon values and pointwise curvature bounds,
6,750 integrated curvature inequalities, 100 competitive hulls, exact
uniform contact and the two off-center witnesses from the
[multiple-mode example](mode_profile.md). These checks complement
the proof under the [interval assumptions](exclusion.md).

## Timing the two searches

On this machine the shape-only search was faster in 17 of 20 pairs.
Elapsed times summed to 71.7 s for shape-only and 105.2 s for hybrid.
Hybrid won on the half-shape sample of size 50 and the size-30
negative-shape samples generated with $(−0.125,−0.125)$ and $(−0.25,0.2)$.
These are single paired measurements with the worker already compiled.
We ran three batches concurrently, using arguments `30 50 100`,
`250 500` and `tails`, with one thread per numerical library.
The sums measure elapsed time per fit added across batches.

These selected samples use a larger hybrid budget. The
[equal-budget stress test](shape_stress.md) includes failed proofs
and measures the automatic retry policy. Neither set of measurements
guarantees speed or successful certification on other samples.
