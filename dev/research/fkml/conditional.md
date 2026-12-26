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
the smallest possible standardized observation over the inherited
location and scale boxes. Reflect for a negative right shape. The two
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
from the repository root with Rscript. The nine fits made 16,676 profile
attempts. They settled 10,910 shape cells directly and passed 2,176 more
to a shape split with a single nuisance enclosure. Other cells retained the
inherited cover or used box subdivision. None of these nine searches
needed the box fallback inside the nonnegative shape quadrant.
The [bound tests](peaks_test.cpp) include 3,780 direct comparisons
for the slope brackets and 156 endpoint likelihood and gap checks.

For a paired enclosure check, compile `local_fit.cpp` here and at
`c2942752d` with `c++ -std=c++17 -O3 -ffp-contract=off`. Use the same
seeded draws as the sweeps, in the same order within each sample size.
For each sample write the native binary64 vector
`c(length(x), 1e-10, mlfkml(x, iterlim=5000L)$coefficients, 2000000, x)`.
Run each worker with the input and output paths. Compare the first 14
doubles and double 20, and check double 17 equals one in both outputs.
Those coefficient and likelihood enclosures agreed byte for byte.

In one run the nine workers used 25.7 user CPU seconds in total,
down from 36.9. This excludes compilation, candidate search and R.
The size-100 logistic case rose from 5.4 to 5.9 seconds. These timings
apply to the selected samples on this machine.
