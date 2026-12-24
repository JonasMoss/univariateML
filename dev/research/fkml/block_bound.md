# FKML likelihood bounds with irregular spacings

[Issue #114](https://github.com/JonasMoss/univariateML/issues/114).
For distinct data the [fitter](certified.md) keeps the stronger of two
global likelihood upper bounds. The [adjacent bound](global_uniform.md)
pays for every short spacing separately. The [block calculation](block_bound.py)
can absorb several short and long spacings into one bound with no statistical
assumption on the observations.

## A block with a fractional linear change of variable

Consider $m+1$ consecutive ordered observations from $x_i$ through $x_j$,
with $m=j-i$, width $w=x_j-x_i$ and probability mass
$q=F(x_j)-F(x_i)$. Give each interior observation weight one and each
endpoint weight one half. Write $t=(x-x_i)/w$ and set

$$
y(t)=\frac{ct}{1-t+ct},\qquad
J(t)=\frac{c}{(1-t+ct)^2},\qquad c>0.
$$

For $s<t$ the exact identity
$y(t)-y(s)=(t-s)\sqrt{J(s)J(t)}$ transports the FKML chord inequality
to the transformed knots with normalized values $g=wf/(qJ)$.
For any partition of the block by those knots,
$\sum \Delta y\sqrt{g_Lg_R}\le 1$ by telescoping probability masses.
The [trapezoidal mixture proof](global_uniform.md#a-convex-order-test)
therefore applies directly. It only needs that inequality.

Choose $c$ to give weighted mean $1/2$ in the new coordinates.
For $m>1$ the sum of interior transformed knots increases continuously
from zero to $m-1$, giving a unique solution. At each interior knot
$y_k$ in block-local indexing starting at zero, check

$$
(2k-1)y_k-2\sum_{r=1}^{k-1}y_r\ \ge\ m y_k^2.
$$

This is exactly the convex order put test for the normalized weights.
If all tests pass, the weighted sum of $\log g$ is at most zero.
The two endpoint derivatives multiply to one, so the block contributes

$$
\sqrt{f_i f_j}\prod_{i<r<j} f_r
\ \le\ (q/w)^m\prod_{i<r<j} J(t_r).
$$

For a singleton spacing use the chord directly. Any failed check leads
to subdivision, with a depth limit that falls back to individual chords.

## Combining the blocks

Let $N=n-1$ and $W$ be the full span. Consecutive blocks share a
half-weight endpoint each. Supply the two missing outer half weights
using $W\sqrt{f_{\min}f_{\max}}\le H$, initially $H=1$.
For any positive likelihood $L$,

$$
P = W\prod_b\left[ (Nw_b/m_b)^{m_b}
  \prod_{r\text{ interior to }b} J_b(t_r)^{-1}\right],
\qquad
LP/H\ \le\ \prod_b (Nq_b/m_b)^{m_b}\ \le\ 1.
$$

The second inequality follows by weighted AM–GM since the block masses
sum to at most one. With singleton spacings this recovers the original
bound. With a feasible likelihood $L_0$ the KL divergence from masses
$m_b/N$ to $q_b$ (including both tails with reference mass zero) is at
most $-\log(L_0 P/H)/N$ for every winner. The [rank calculation](rank_box.py)
uses a separate partition for each requested rank, including reflected
endpoint constraints. The KL argument controls only block boundaries.
Start with the scalar partition and split just the block containing the
requested rank. Reuse all unaffected factors. For each replacement divide
its rounded product by the *same rounded factor* in the original product.
Multiplying the lower bound for the original product by the smallest
of one and these ratios (rounded down) gives a common lower bound.
The mantissas lie in $[2^{127},2^{129})$, so an exponent increase of at
least two cannot lower the product. The resulting common rank radius
holds simultaneously because each inequality is deterministic.
If the adjacent rank check already succeeds, its proof stays unchanged.

## Rounding and checks

Floating point suggests a split or tilt. Integer arithmetic verifies a
bracket for the centering root using monotonicity and checks puts over
the entire bracket with outward fixed-point coordinates. In each reciprocal
derivative use the lower tilt in the squared numerator and the upper tilt
in the denominator. Truncate positive products downward, retaining at
least 128 significant bits. Use the same tick units for the witness
densities and the reciprocal likelihood.

For a separate lower bound on the supremum take the logistic subfamily
with location the upper sample median and scale $5/11$ times the distance
between the order statistics at zero-based indices $\lfloor n/4\rfloor$
and $\lfloor 3n/4\rfloor$. For standardized absolute distance $z$,
bound $t=\exp(-z)$ below by $(1-z/2^{24})^{2^{24}}$ when the base is
positive. Round downward on a 96-bit fractional grid at each squaring.
The standardized density $t/(1+t)^2$ is increasing on $[0,1]$.
Compare this lower bound to both the span uniform and the affine
benchmark used in the rank calculation, keeping the largest valid bound.

Run `python3 -B dev/research/fkml/block_check.py` from the root.
It solves the centering equations independently at 80 digits and compares
the resulting product to the integer certificate. For standard normal
draws from Python's `Random(114).gauss`, restarted at each size, the
following are bounds on the **FKML** log likelihood supremum, rounded
outward for display.

| Observations | Previous interval | New interval |
|---:|---:|---:|
| 100 | [−165.16, −86.29] | [−141.12, −130.19] |
| 1,200 | [−2194.70, −1043.69] | [−1760.42, −1730.28] |
| 16,384 | [−35614.95, −13954.51] | [−23633.20, −23371.18] |

The upper and lower bounds do not imply coefficient accuracy or uniqueness.

## An iid example

Use consecutive uniform draws $u$ from Python's `Random(5).random()`
and compute the binary64 observations `1 + u - 2*sqrt(1-u)`.
These are draws from the left-contact FKML benchmark with true shapes
$(1,1/2)$. Seed 5 was selected after exploratory score checks.
The sample sizes below reuse the same stream, so the examples provide
no estimate of certification frequency.

For 393,216 observations the grouped rank calculation bounds the two
gaps by .000581 and .042058. Exclusion visited 11,579 nodes and certified
a unique global fit with $a=1$,
$0.5000124912488 < b < 0.5000124912492$ and
$1.0002756303435 < \sigma < 1.0002756303441$.
The location is the minimum plus the scale. A separate trial using
524,288 draws from seed 114 passed the grouped rank test but the solver
could not exclude an interior competitor. The fitter must retain an
inconclusive outcome when exclusion fails.

The first 196,608 observations also certified a unique left-contact
fit, using 17,953 nodes. The global log likelihood bounds are
[−196682.09, −196653.25], with a fitted log likelihood of about
−196681.76. Here $0.4999154264358 < b < 0.4999154264362$.
To replay either case through R, run from the repository root. Allow
several minutes per run. These slow regressions are separate from
`verify.sh`.

```sh
nice -n 10 python3 -B dev/research/fkml/iid_check.py
FKML_IID_N=393216 nice -n 10 python3 -B dev/research/fkml/iid_check.py
```
