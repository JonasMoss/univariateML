# Removing location and scale from FKML likelihood bounds

[Issue #114](https://github.com/JonasMoss/univariateML/issues/114) ·
[Search](peaks.md) · [Interval implementation](conditional.hpp)

At a fixed shape pair, the conditional parameters are the affine
intercept and reciprocal scale. The bound below eliminates both at once
for a whole rectangle of shapes. It gives an upper bound on the profiled
log likelihood. It does not require an exact conditional fit.

## Where the log density is concave

Use the [spatial derivatives](peaks.md#a-tangent-bound-including-heavy-tails)
of the standardized log density $h(z)$, $z=Q(p,a,b)$. Write
$l=(1-a)wp^{-a}$ and $s=(1-b)v(1-p)^{-b}$, where $w,v$ are the
left and right shares of $Q'$ and $w+v=1$. Then

$$
-h''=a w^2 l p^{-a}+b v^2 s (1-p)^{-b}+2wv(l+s)^2.
$$

Both shapes nonnegative suffice over the entire support. A negative
left shape contributes $-|a|wl^2/(1-a)$. The term $2wvl^2$ covers this
if $v\ge |a|/(2(1-a))$. Since $v/w\ge p^{1-a}$, a sufficient check
for a cell with $a\ge a_l$ and $a_l<0$ is

$$
p\ge u,\qquad (2-a_l)u^{1-a_l}\ge -a_l.
$$

Verify the second inequality by intervals. Check the first for the
anchors and for all competitors by bounding $Q(u,a_h,b_l)$ above by
the lower bound for that observation over the inherited location and
scale boxes. This check applies separately to each observation. Reflect for a negative right shape. The two
checks can hold together since the remaining cross term is nonnegative.
The interval joining any anchor and any covered trial then has concave
log density. Unsupported trials have zero likelihood.

## Canceling the intercept

Write $y_i$ for observations normalized to span $[0,1]$ and
$z_i=t+r y_i$, $r>0$. A numerical Newton solve at the shape midpoint
proposes anchor probabilities $p_i$. No proof depends on convergence
of that solve. Choose fixed slopes $k_i$ near the spatial scores there.
Set the last processed slope to the **exact negative sum** of the others, enclosing
it by interval addition. For every shape in the rectangle let
$q_i=Q(p_i,a,b)$ and bound $|h'(q_i)-k_i|\le M_i$ using the
[anchor slope derivatives](peaks.md#summing-before-taking-ranges).

For each observation verify $-h''\ge K_i>0$ within distance $R_i$
of $q_i$, with $K_i R_i\ge M_i$. The worker uses a probability interval
of radius $d$ and a lower bound on $Q'$ throughout it to take
$R_i=d\inf Q'$ rounded down. Taylor's inequality bounds the increase of
$h(z)-k_i z$ at distance $u$ by $M_i u-K_i u^2/2$. Beyond the radius
the function cannot increase along either ray by concavity. Thus

$$
 h(z_i)\le h(q_i)+k_i(z_i-q_i)+M_i^2/(2K_i).
$$

Sum before ranging over the shared shapes. At fixed probability use
the concave shape tangent for $h(q_i)$ and the primitive Taylor remainder
for $q_i$. Denote the resulting upper bound on the sum of the intercepts
$h(q_i)-k_i q_i+M_i^2/(2K_i)$ by $C$. Since $\sum k_i=0$, the entire
conditional likelihood satisfies

$$
 \ell\le C+n\log r+Hr\le C+n(\log r_* -1)=U,
 \qquad H=\sum k_i y_i<0,\quad r_*=-n/H.
$$

Both $t$ and $r$ are gone. At contact the same inequality holds by limits.

## When the curvature test is too weak

For nonnegative shapes, $h$ is concave on its whole support. For a
slope $k$, bracket the maximum of $h(z)-kz$ by trial probabilities
on either side of $p$ where $h'$ is respectively at least and at most
$k$. A finite support endpoint also works. All slope comparisons
use intervals. If a bracket cannot be proved, the trial fails.

The maximum distances $D_-,D_+$ from the anchor to those two
positions occur at the lower shape corner. Indeed, each distance
integrates $Q'$ over a fixed probability interval and $Q'$ decreases
in both shapes. This also holds for an improper integral to a finite
endpoint. A tangent at the anchor therefore bounds the residual by
the upper endpoint of

$$
 (h'(q)-k)[-D_-,D_+].
$$

This replaces $M^2/(2K)$ for that observation. Its bound contributes
to the likelihood and rate checks. Only observations with a verified
curvature bound enter the quadratic shift check. On rectangles touching
a zero shape, the exponential tail can limit the feasible slope to
magnitude one. The worker can clip trial slopes and balance their sum
at a central observation so both extremes can be adjusted. All changed
slopes get a fresh residual bound.

## Balancing at a support endpoint

For $a>0$ let $u=z_{\min}+1/a$ be the gap at the minimum. Choose
slopes for all other observations and let $k$ be their negative sum.
Require $k>0$. Since $u\ge p+p^a/a\ge 2p$ and
$D\ge 1+p^{a-1}\ge 2p^{(a-1)/2}$, put $d=(1-a)/2$ to obtain

$$
 h(z_{\min})-k z_{\min}
 \le -\log 2+k/a+d\log(u/2)-ku
 \le -\log 2+k/a+d\{\log(8d/(15k))-1\}-ku/16.
$$

The second inequality maximizes the log term against $15ku/16$.
At $d=0$ use the continuous value zero for the correction. This
includes exact contact. The correction is convex in $d$, so its
endpoint secant bounds it above. Expand $k/a=k/a_0-k(a-a_0)/(a_0a)$
with an interval coefficient. This keeps the linear dependence on
the common shape until after summation. The factor $1/16$ is a
choice that retains a gap bound while using most of the slope to
control the likelihood.

The contact search uses this trial on cells within one cell width of
$a=1$. It fixes the minimum at the endpoint only to generate trial
probabilities. The inequality covers **every** feasible gap. If an
interior solve fails near either edge in the nonnegative quadrant,
an endpoint trial can also reject a cell, reflecting the data for
the right edge. The reflected trial supplies no nuisance enclosure
to the original search.

## A joint bound for negative shapes

A failure of the central cutoff can involve just one observation.
Keep the curvature from the others and bound the **sum** by a
quadratic in centered shift and rate. This step uses the ordinary
interior anchor solve, including when checking a rival of a contact fit.
It needs the inherited cover. For each box enclose the standardized
values at $y=0,1$ and take the hull at each end over all boxes.
Interpolation encloses the path of every competitor, even if the
cover is disconnected.

### Curvature along a covered path

For each observation seek a signed constant $c_i$ such that, with
$D_i=z_i-q_i$ and $g_i=h'(q_i)$,

$$
 h(z_i)\le h(q_i)+g_iD_i-c_iD_i^2/2.
$$

* If both the anchor and all covered positions satisfy the central
  cutoff and the local curvature test succeeds, take $c_i=K_i f_i(2-f_i)$,
  where $f_i=\min(1,R_i/\sup|D_i|)$, taking one at zero distance.
  Integrate the lower curvature bound to $R_i$, then continue with
  the tangent there by concavity. This gives the stated coefficient
  at the largest distance and at least as much curvature at shorter
  distances.
* Otherwise use the [inverse density power inequality](peaks.md#a-tangent-bound-including-heavy-tails).
  Write $j=\max(0,-a_l,-b_l)$ and $k=j/(1+j)>0$. For an interval upper
  bound $v_i$ on $kg_iD_i$ below $7/8$, take
  $c_i=-k\sup |g_i|^2/(1-\max(0,v_i))$, rounded down.
  Increasing $k$ by outward rounding preserves the differential
  inequality. A failed denominator check gives no joint bound.

### Eliminating the two common coordinates

Use the same fixed slopes $k_i$ summing to zero. At the numerical trial
$(t_0,r_0)$ write $z_{i0}=t_0+r_0 y_i$, $e_i=z_{i0}-q_i$,
$m_i=g_i-k_i$, and $w_i=(1,y_i-1/2)^T$. Let $d$ be the displacement
in centered shift and rate, so $D_i=e_i+w_i^T d$. The residual after
subtracting the fixed slope is bounded above by

$$
 m_i e_i-c_i e_i^2/2+(m_i-c_i e_i)w_i^T d-c_i(w_i^T d)^2/2.
$$

Keep the shape deviations common until summing the linear terms.
For example the coefficient of the left shape deviation in
$m_i-c_i e_i$ is enclosed by $g_{i,a}+c_i Q_{i,a,0}$ with the
[shape remainder](peaks.md#summing-before-taking-ranges) for $Q$
included in the constant part of that score.

Let $r_{\max}$ bound all rates in the cover. The log inequality below
gives a curvature contribution $n/(r_0\max(r_0,r_{\max}))$ for the
rate. The resulting upper bound is $B+s^Td-d^TMd/2$, where

$$
 M=\sum_i c_i w_iw_i^T+
 \operatorname{diag}(0,n/(r_0\max(r_0,r_{\max}))).
$$

Check the leading entry and determinant strictly positive by intervals.
Completing the square gives $d_*=M^{-1}s$ and
$U=B+s^Td_*/2$. For any competitor at threshold $T$, projection
of the ellipsoid gives
$|d_j-d_{*,j}|\le\sqrt{2(U-T)(M^{-1})_{jj}}$.
All claims apply to competitors in the inherited cover. The quadratic
can be maximized over the entire plane because it dominates the
likelihood on that cover. No global concavity of the likelihood is
required.

The worker tries this extension on selected cells with shapes at least
$-1/2$. It skips standardized endpoint hulls extending past magnitude 50.
A positive rate enclosure is passed to the shape split only when its
radius is less than its lower endpoint times the smaller of 0.1 and
eight times the shape radius. These scheduling choices affect cost.
Inconclusive checks retain the box search. A valid upper bound remains
available even if the enclosure is too wide.

## Keeping only the shape dimensions

Let $T$ be the normalized witness threshold. If $U<T$, reject the cell.
Otherwise each nonnegative loss against the upper bound is at most
$G=U-T$ for a competitor. The reciprocal scale loss is
$n(v-1-\log v)$ with $v=r/r_*$. Integrating $1-1/v$ bounds it below by
$n(v-1)^2/(2\max(1,v))$. Hence for $e=G/n$,

$$
 |v-1|\le e+\sqrt{e^2+2e}.
$$

Each observation gives another restriction. Completing the square
in the Taylor inequality gives
$|z_i-q_i|\le M_i/K_i+\sqrt{2G/K_i}$ whenever this bound is strictly
less than $R_i$. Points farther than $R_i$ would already lose more
than $G$ at the radius. Square root proposals are checked by squaring
with outward rounding. Intersect all usable bounds on the centered
shift $z_i-r(y_i-1/2)$.

For the endpoint trial the reserved loss also gives $0\le u\le 16G/k$.
Intersect the resulting centered shift interval with the others.
A contact fit can check containment directly in gap and rate coordinates.
The worker can now check containment in the
verified local region or pass one new nuisance enclosure to the next
shape split. Enlarging the old cover is harmless because the new one
contains every surviving competitor. The inherited cap is only claimed
for those competitors. When either enclosure is unavailable the
[search](peaks.md#profile-bounds-and-interruption) can keep the inherited
cover and subdivide only shapes. The same [arithmetic assumptions](exclusion.md) apply.

## Checks on the selected samples

Run [the interior sweep](peaks_sweep.R) and [the contact sweep](contact_sweep.R)
from the repository root with Rscript. The nine fits made 17,260 profile
attempts. They settled 11,693 shape cells directly and passed 2,254 more
to a shape split with a single nuisance enclosure. Other cells retained the
inherited cover or used box subdivision. None of these nine searches
needed the box fallback inside the nonnegative shape quadrant.
The [bound tests](peaks_test.cpp) include 3,780 direct comparisons
for the slope brackets and 156 endpoint likelihood and gap checks.

For a paired enclosure check, compile `local_fit.cpp` here and at
`e32220c4d` with `c++ -std=c++17 -O3 -ffp-contract=off`. Use the same
seeded draws as the sweeps, in the same order within each sample size.
For each sample write the native binary64 vector
`c(length(x), 1e-10, mlfkml(x, iterlim=5000L)$coefficients, 2000000, x)`.
Run each worker with the input and output paths. Compare the first 14
doubles and double 20, and check double 17 equals one in both outputs.
Those coefficient and likelihood enclosures agreed byte for byte.

In one run the nine workers used 25.4 user CPU seconds in total,
compared with 25.7 before the change. This excludes compilation,
candidate search and R. The node count fell by 4.1% with little
change in total time. The joint bound succeeded on 935 cells, settled
811 directly and passed 78 to the next shape split with one enclosure.

### Heavy-tail examples

Run `Rscript dev/research/fkml/tail_sweep.R` from the root. Restart
seed 114 for each sample. The [independent replay](local_check.py)
checks the stationary point and likelihood at 55-digit working precision.
The final columns count only the joint bounds that rejected a cell or
passed a single enclosure to the next shape split.

| Size | Generating shapes | Fitted shapes (rounded) | Nodes | Pruned | Contracted |
|---:|:---|:---|---:|---:|---:|
| 30 | −0.125, −0.125 | −0.450, −0.074 | 179,292 | 1,319 | 207 |
| 50 | −0.125, 0.2 | −0.210, 0.224 | 136,683 | 2,635 | 377 |
| 100 | −0.125, −0.125 | −0.123, −0.110 | 116,077 | 885 | 157 |
| 30 | −0.25, 0.2 | −0.676, 0.180 | 319,542 | 386 | 0 |

The earlier worker reached the 250,000-node limit on both size-30
samples and certified the other two in 223,355 and 155,347 nodes.
The last fit lies outside the region where the worker attempts a joint
bound. The bound helps exclude rivals elsewhere, while ordinary
subdivision finishes the proof. These selected samples share random
streams and give no success-rate estimate.

The C++ tests independently evaluate 720 likelihood and enclosure
checks on disconnected covers, including 432 with both shapes negative.
They also exercise a cover too wide for the shortcut.
