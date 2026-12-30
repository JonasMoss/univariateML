# Removing location and scale from FKML likelihood bounds

[Issue #114](https://github.com/JonasMoss/univariateML/issues/114) ·
[Search](peaks.md) · [Interval implementation](conditional.hpp)

At a fixed shape pair, the conditional parameters are the affine
intercept and reciprocal scale. The bound below eliminates both at once
for a whole rectangle of shapes. It gives an upper bound on the profiled
log likelihood. It does not require an exact conditional fit.

## Multiple conditional maximizers

Even with four distinct observations and both shapes fixed, the
location and scale MLE can be nonunique. Take $a=b=-1$ and
$x=(-1.01,-1,1,1.01)$. The same conclusion holds for equal shapes
sufficiently close to $-1$ inside the square.

At the corner $Q(p)=1/(1-p)-1/p$. Write $s=\sqrt{4+z^2}$. Then
$2p-1=z/(s+2)$ and the standardized density is $1/[s(s+2)]$.
For its log density $h$ put

$$
 E(z)=-zh'(z)=2-2/s-4/s^2,\qquad zE'(z)=2z^2(s+4)/s^4.
$$

At location zero, with rate $r=1/\sigma$, the log likelihood derivative
in $\log r$ is $\sum_i(1-E(rx_i))$. It decreases strictly from 4 to
$-4$. The unique positive solution of $E(z_*)=1$ satisfies
$z_*^2=2+2\sqrt5$. Thus the best centered fit has
$z_*/1.01\le r\le z_*$, putting every $|rx_i|$ between 2.5 and 2.6
and every $s$ between 3.2 and 3.3. On these intervals,

$$
 z^2 h''(z)=E(z)-zE'(z)
 \ge 2-2/3.2-4/3.2^2-2(2.6)^2(3.3+4)/3.2^4
 =2827/65536>0.
$$

Symmetry makes the location score zero. Its derivative is
$r^2\sum_i h''(rx_i)>0$, so this best centered fit is a strict local
minimum in location at its own scale. Moving off center beats every
centered fit. A global maximizer exists by the
[collapse bounds](subsets.md) since each multiplicity is one.
Reflection gives a second maximizer at the opposite nonzero location.

The strict improvement persists on the diagonal near the corner.
Indeed the centered likelihood tends to zero uniformly as scale goes
to zero or infinity by the [density cap](peaks.md#summing-before-taking-ranges)
since no observation is zero. On a compact scale interval the centered
maximum is continuous in the common negative shape. Compare it with a
fixed improving pair and use reflection again.

This rules out assuming that one conditional stationary point or even
one conditional mode suffices. A [finite sweep](mode_profile.md) covers all modes
and verifies two separated local maxima throughout $[-1,-15/16]^2$. The [rational check](local_check.py)
verifies the numerical inequalities above.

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
of that solve. When both shape midpoints exceed $3/4$, try support
gaps $(1-a)/n$ and $(1-b)/n$, with the first gap zero on a contact
trial. This puts both extreme observations near the corresponding
endpoints even when the support is almost uniform. Choose fixed slopes $k_i$ near the spatial scores there.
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
  Choose the directional power $k$ using the verified sign of the
  anchor slope. For an interval upper
  bound $v_i$ on $kg_iD_i$ below $7/8$, put $t_i=\max(0,v_i)$ and take
  $c_i=-k\sup |g_i|^2(1+2t_i/(3(1-t_i)))$, rounded down.
  Increasing $k$ by outward rounding preserves the differential
  inequality. A failed denominator check gives no joint bound.

### Eliminating the two common coordinates

Use the same fixed slopes $k_i$ summing to zero. At the numerical trial
$(t_0,r_0)$ write $z_{i0}=t_0+r_0 y_i$, $e_i=z_{i0}-q_i$,
$m_i=g_i-k_i$, and $w_i=(1,y_i-c)^T$ for a fixed pivot $c$. Let $d$
be the displacement in shift $t+cr$ and rate, so $D_i=e_i+w_i^T d$.
The slope sum vanishes, so this change leaves the summed linear term
unchanged. The residual after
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

The worker keeps both shape deviations $A,B$ symbolic through the
two completed squares. In particular, write
$e_i=e_{i0}-Q_{i,a,0}A-Q_{i,b,0}B$, with the interval for $e_{i0}$
including the Taylor remainder, and
$m_i=m_{i0}+g_{i,a}A+g_{i,b}B$ with interval derivatives.
Then the constant part of the quadratic in $d$ has degree at most
two in $A,B$, and the two scores $s_0,s_1$ are affine. Set
$\rho=M_{01}/M_{00}$ and $S=\det(M)/M_{00}$. The profile gain is

$$
 \frac{s_0^2}{2M_{00}}+\frac{(s_1-\rho s_0)^2}{2S}.
$$

Accumulate coefficients for $1,A,B,A^2,AB,B^2$ before taking ranges,
using nonnegative intervals for both squares. This preserves cancellation
across observations and between the residual and the profile gain.
The intervals need only enclose the coefficients for each shape pair.
The mean-value derivatives need not be constant across the rectangle.

The worker tries this extension on selected cells down to $-1$.
The usual pivot is $1/2$. On a smooth lower face, or in shape-only
mode with a fitted shape below $-1/2$ and fitted rate above 32, it uses
the fitted location in units of the sample span. This reduces interval
cancellation when converting shift and rate back to location as
$m=c-(t+cr)/r$. The [local block](peaks.md#finishing-near-the-solution)
uses the same pivot.

The usual work cutoff for the standardized endpoint hulls is 50.
Smooth lower faces and shape-only fits below $-1/2$ allow 1,024.
On those wide shape-only searches the numerical anchor solve starts
from matching the sample quartiles to the current shape pair. The
verified bounds still cover the entire inherited box.

The hybrid search retains a positive rate enclosure if its radius is
less than its lower endpoint times the smaller of 0.1 and eight times
the shape radius. The shape-only search also accepts wider enclosures
from depth 11. In wide shape-only searches it intersects the resulting
location and scale intervals with the inherited box. Every competitive
point belongs to both, so an empty intersection excludes the cell.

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
from the repository root with Rscript. The nine fits made 17,856 profile
attempts. They settled 11,617 shape cells directly and passed 2,227 more
to a shape split with a single nuisance enclosure. Other cells retained the
inherited cover or used box subdivision. None of these nine searches
needed the box fallback inside the nonnegative shape quadrant.
The [bound tests](peaks_test.cpp) include 3,780 direct comparisons
for the slope brackets and 156 endpoint likelihood and gap checks.

The joint quadratic gave 853 bounds, settled 765 cells and passed
53 to a shape split with one enclosure. On negative-shape cells the
nine fits sent 63,973 inherited nuisance boxes to subdivision, down
from 70,889 at `b0fef1ebd`. For a direct worker replay, write the
native binary64 vector
`c(length(x), 1e-10, mlfkml(x, iterlim=5000L)$coefficients, 2000000, x, 0)`
for each of the nine samples. Pass the input and output paths to each
compiled worker. The first 14 doubles and double 20 agreed byte for
byte and double 17 was one throughout. Doubles 25 through 27 report
joint bounds, exclusions and contractions. Double 30 counts splits.

For a paired comparison with the previous bounds, run the
[full fit benchmark](peaks.md#paired-fit-timings). It checks both
coefficient and log likelihood enclosures for identical endpoints.

### Heavy-tail examples

Run `Rscript dev/research/fkml/tail_sweep.R` from the root. Restart
seed 114 for each sample. The [independent replay](local_check.py)
checks the stationary point and likelihood at 55-digit working precision.
The final columns count only the joint bounds that rejected a cell or
passed a single enclosure to the next shape split.

| Size | Generating shapes | Fitted shapes (rounded) | Nodes | Pruned | Contracted |
|---:|:---|:---|---:|---:|---:|
| 30 | −0.125, −0.125 | −0.450, −0.074 | 144,443 | 958 | 87 |
| 50 | −0.125, 0.2 | −0.210, 0.224 | 107,099 | 989 | 166 |
| 100 | −0.125, −0.125 | −0.123, −0.110 | 102,829 | 739 | 79 |
| 30 | −0.25, 0.2 | −0.676, 0.180 | 152,986 | 1,803 | 150 |
| 30 | −0.375, 0.2 | −0.883, 0.146 | 187,185 | 2,892 | 200 |

Before the directional bound the five counts were 176,972, 117,500,
141,059, 165,296 and 202,259.
In the last two cases, 1,579 and 2,598 bounds and all 150 and 200
contractions respectively involved cells below the old −0.5 cutoff.
The worker still split 23,566 and 29,018 physical boxes in those
negative-shape searches. The final case also needed a
[local Hessian cover](peaks.md#finishing-near-the-solution). These selected samples share random streams and give no
success-rate estimate.

The C++ tests independently evaluate 2,808 likelihood and enclosure
checks on disconnected covers. Of these, 1,512 have two negative
shapes, 1,188 have a shape below −0.5 and 72 include −1. The tests
also exercise a cover too wide for the shortcut.
