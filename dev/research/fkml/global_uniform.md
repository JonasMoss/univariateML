# Global FKML certificates with both shapes free

The [double-contact interval proof](contact_fit.md#both-endpoints-in-contact)
also covers asymmetric samples outside these analytic tests. It verifies
local strictness and uses the global search to exclude competitors.

For a nonconstant sample with span $W$, the uniform on that span has
likelihood $W^{-n}$. Each test below is sufficient for this to be the
**unique** maximum over all locations, positive scales and $[-1,1]^2$.
The result survives any restrictions that keep this uniform feasible.

Normalize positions to $t_i=(x_i-\min x)/W$ and write $g_i=Wf(x_i)$.
Consider a competitor with positive likelihood. Write $c=1-a,d=1-b$
and $D(u)=u^{-c}+(1-u)^{-d}$. For any two distinct levels with
probabilities $p<r$, write $L(u)=u^{-c}, R(u)=(1-u)^{-d}$ and
$h(u)=(\sqrt{L(u)},\sqrt{R(u)})/\sqrt{D(u)}$. Then

$$
(t_j-t_i)\sqrt{g_i g_j}
=\frac{\int_p^r D}{\sqrt{D(p)D(r)}}
\le (r-p)\,h(p)\cdot h(r)\le r-p.
$$

Indeed the average of $u^{-2}$ is $1/(pr)$, so Jensen with exponent
$c/2$ proves the first component bound. Reflect for the other one.
At a contact with positive density the touching exponent is zero,
with constant term one. For $c+d>0$ the component ratio is strictly
decreasing, making the last inequality strict. This refines the
[spacing argument](../evaluations/2026-11-25-gld2-math-report.md).

## A convex order test

Check that the normalized empirical mean is $1/2$ and at every observed
level $z$,

$$
P(z)=n^{-1}\sum_i(z-t_i)_+\ \ge z^2/2.
$$

This says the empirical distribution dominates the uniform in convex
order. Between knots the left side is affine and the right side convex.
Here is a finite proof of the required representation.

On the ordered distinct knots including 0 and 1, consider the polytope of
convex piecewise linear functions with endpoint values 0 and $1/2$ and
knot values at least $z^2/2$. It is bounded by the endpoint chord.
At each interior knot there are two inequalities, the lower bound and
convexity. Both cannot be tight together by strict convexity of the
quadratic. A vertex needs at least as many independent active inequalities
as interior knots, so every knot either touches or lies on a straight
segment. Thus every vertex interpolates the quadratic on some subset
including the endpoints. Its slope jumps, extending with slopes 0 and 1,
are precisely the trapezoidal weights for that partition. Since slope
jumps are affine, the empirical masses are a convex mixture of these
trapezoidal rules.

For each partition, summing the chord inequality gives
$\sum \Delta t\sqrt{g_i g_j}\le1$ over consecutive retained knots.
Taking logs by weighted AM–GM bounds the trapezoidal mean of $\log g$
by zero, strictly for any nonuniform shape. Mixing proves the result.
At the uniform corner equality forces exactly the sample span. Examples
include equally spaced observations and the irregular sample
$(0,1,1,1,3,3)$ with trapezoidal masses $1/6,1/2,1/3$.

## Two tight clusters without exact centering

For even $n$, pair the lower half with the upper half. Require
$\sum(1-\Delta t)\le1/64$ across the pairs. The product of the normalized
pair lengths is then at least $63/64$. If $\prod g_i\ge1$, the product
of the left sides of the chord inequalities is at least $63/64$.
Every factor is at most one, hence **each** pair has $p\le1/64$,
$r\ge63/64$ and $h(p)\cdot h(r)\ge63/64$.

In particular $\|h(p)-h(r)\|\le\sqrt{1/32}<0.177$.
The first coordinate of $h(r)$ is at most
$1/\sqrt{1+(63/64)^2}<0.713$. Thus the first coordinate of $h(p)$
is below $0.89$, forcing
$L(p)<(64/63)^2(0.89)^2/(1-0.89^2)<4$.
Consequently $c<1/3$, and reflection gives $d<1/3$.

Put $s=c+d$. The full standardized sample span satisfies
$W/\sigma\le 1/(1-c)+1/(1-d)\le 2+3s/2$.
Yet $D(p)\ge 2+4c$ and $D(r)\ge 2+4d$ since $\log 64>4$.
If $0<s<2/3$, then
$(2+3s/2)^2<4+8s\le D(p)D(r)$.
Hence $g_i g_j<1$ for every pair, a contradiction. Only the span
uniform remains. This covers the four-point secondary maximum example
from TASK-276 even when rounding breaks exact symmetry.

## Likelihood bounds when the tests fail

For distinct data multiply the adjacent chord bounds, include the
outermost chord once more, and apply AM–GM to the adjacent probability
gaps, which sum to at most one. Every observation enters twice under
square roots. Thus

$$
\frac{L_{\rm fit}}{W^{-n}}\le
\prod_{i=1}^{n-1}\frac{1}{(n-1)(t_{i+1}-t_i)}.
$$

For ties up to half, pair each sorted index with its cyclic shift by
$\lfloor n/2\rfloor$. The paired levels are distinct. Multiplying the
individual bounds with probability gaps at most one bounds the ratio
by the product of reciprocal normalized pair lengths.
[Exact rational code](global_bound.py) returns the first bound or the
square of the second. For $(0,1,2,3+2^{-20})$ the first bound is less
than $1+10^{-12}$. These bounds control likelihood alone.

## Computation

[The C++ tests](../../../univariateML-cpp/include/cppunivariate/distributions/fkml/global_uniform.hpp) use the integer representation of
binary64 in units of $2^{-1074}$ from [holds.hpp](../../../univariateML-cpp/include/cppunivariate/distributions/fkml/holds.hpp).
For raw distance $T$ from the minimum the put comparison is
$2W\sum_i(T-T_i)_+\ge nT^2$, with equality required at the maximum.
The sum advances by prefix count times gap. Distances are below
$2^{2099}$ in integer units and counts below $2^{64}$, so all products
are below $2^{4263}$ and fit 67 limbs. The cluster comparison uses only
a sum of distances multiplied by 64. The fitter still requires exact
representability of both reconstructed endpoints to return
`exact_uniform`. A failed sufficient condition makes no exclusion.

Run `python3 dev/research/fkml/global_check.py` to compare both tests with
direct rational calculations. The full verification script also checks
the secondary peak, one-ulp threshold changes, held shapes and R results.
