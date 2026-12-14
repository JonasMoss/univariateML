# Confidence intervals from four order statistics

[Programme](README.md) · [Uniform inference theorem](transfer.md) ·
[Python procedures](endpoint_examples.py) · [Checks](check_endpoint_examples.py) · 14 December 2026

Two cases where a likelihood maximizer is a poor starting point
for calibration. Both procedures use the data extremes and one
additional order statistic from each end. Both have finite-sample
coverage **at least** $1-\alpha$ under their stated models and
coverage tending uniformly to $1-\alpha$ on the stated asymptotic
ranges (both beta shapes bounded away from two below it).
The proofs are for exact arithmetic. The code is a research
implementation in floating point.

* [Tukey lambda](#tukey-location-with-unknown-scale-and-shape).
  The center can be estimated optimally without fitting either
  nuisance parameter. Learning the support length has a very
  different price for fixed and expected confidence length.
* [Two beta endpoints](beta-through-one.md).
  Both unknown shapes may cross one, where the unrestricted
  likelihood can diverge. There is a direct finite calibration
  and a sharp local comparison for shapes at or below one.
  Small-sample conservatism is substantial in some cells.

## Try the two procedures

Run in this directory with NumPy and SciPy. The evenly spaced
values make it easy to check the arithmetic. They are an
illustration only. Each guarantee assumes iid data from its own
specified model.

~~~python
import numpy as np
from endpoint_examples import BetaEndpointTable, tukey_location

x = np.linspace(0, 1, 1001)[1:]
center = tukey_location(x, upper=3, alpha=.05)
table = BetaEndpointTable(len(x), box=((.5, 1.5), (.5, 1.5)), alpha=.05)
left, right = table.interval(x)
~~~

* Under the Tukey model the interval for $\mu$ is approximately
  $[0.498762,0.502238]$.
* Under the beta model the joint rectangle for $(\ell,r)$ is
  approximately $[-0.007290,0.001]\times[1,1.008290]$.

Choose the model and shape bounds in advance. At the shared
uniform law the two questions still concern different targets.
The examples do not justify switching procedures after inspecting
the sample. Neither routine changes the package fitter.

## Tukey location with unknown scale and shape

Take $n\ge2$ iid draws with quantile
$$
 \mu+\sigma\{u^\lambda-(1-u)^\lambda\}/\lambda,
 \qquad \mu\in\mathbb R,\quad\sigma>0,\quad 1\le\lambda\le L<\infty.
$$
Only $L$ is specified. Define $p=\lambda-1$,
$m=n/(1+n^{-p})$ and the physical unit $s_n=\sigma/m$.
It appears in the analysis only. At the two uniform representations
the units agree asymptotically after converting the scale.
Write $X_{(i)}$ for the $i$th order statistic.

**Result.** For the midrange $T=(X_{(1)}+X_{(n)})/2$ the error
$(T-\mu)/s_n$ tends to centered Laplace noise of scale $1/2$.
Its squared risk tends to the local minimax value $1/2$. The
interval below has length divided by $s_n$ converging in $L^1$
to $\log(1/\alpha)$. Both limits hold uniformly over the model,
including $\lambda=1+c/\log n$. This length is optimal both as
an asymptotic cap in probability and in local worst-case expectation
when scale is unknown. For known scale **and** shape the same cap
is optimal, but smaller expected length is possible.

### The interval

Choose $k,t$ before observing data. Write
$$
 S_k=(X_{(k)}-X_{(1)})+(X_{(n)}-X_{(n-k+1)}),\qquad
 C_n=[T-tS_k/2,T+tS_k/2].
$$
For each $2\le k\le\min(\lfloor n/2\rfloor,\lceil\log^2(n+1)\rceil)$
use $d=2(k-1)$ and set
$$
 \delta=\max\{2^{1-k},\ \mathbf1_{\{L>2\}}\alpha/(2+\log n)\}.
$$
Skip $k$ if $\delta\ge\alpha$. For $L\le2$ set $b=1$.
For $L>2$ take $\eta$ to be the smaller of $1/2$ and the
$1-\delta/2$ quantile of $\mathrm{Beta}(k,n+1-k)$ and put
$b=(1-\eta)^{L-1}+\eta^{L-1}$. Use
$$
 t=\frac{(\alpha-\delta)^{-1/d}-1}{b}.
$$
Include a range alternative $k=0$, $S_0=X_{(n)}-X_{(1)}$,
$d=n-1$, $t=2^{\max(1,L-2)}(\alpha^{-1/d}-1)$.
Minimize $dt$ over this deterministic list, breaking ties by
smaller $k$. This criterion compares the bounds in uniform
spacing units. Minimizing the *observed* lengths would require
another coverage argument.

For instance at $n=1000$, $L=3$ and 95 percent confidence,
$k=18$ and $t\approx0.10222147$. Report the midrange plus or
minus about $0.05111$ times the sum of the two observed spacings.
The [implementation](endpoint_examples.py) uses unrounded constants.

### Why finite-sample coverage holds

Generate the data from uniform order statistics. Write
$A=U_{(1)}, B=1-U_{(n)}, A'=U_{(k)}, B'=1-U_{(n-k+1)}$.
The distance from either support end in scale units at probability
$u$ is
$$
 Q(u)=\{1+u^\lambda-(1-u)^\lambda\}/\lambda,\qquad
 D(u)=Q'(u)=u^p+(1-u)^p .
$$
Thus $2|T-\mu|/\sigma=|Q(A)-Q(B)|$.
Let $S_k^U$ be the same spacing statistic on uniform data.
For any candidate, including the range alternative,
$$
 \Pr\{|A-B|>z S_k^U\}=(1+z)^{-d}\quad(z\ge0).                    \tag{1}
$$
Indeed uniform spacings are independent unit exponentials divided
by their sum. The absolute difference of the two outer exponential
variables is unit exponential, independent of the sum of the $d$
inner variables. The common denominator cancels.

For $0\le p\le1$ the derivative is symmetric and nondecreasing
up to $1/2$. Exclude $A>B'$ or $B>A'$, of total probability
at most $2^{1-k}$ by the same exponential representation.
Suppose $A\ge B$. Then $B'\ge A$ and $A'+B'\le1$, so
$A\le1/2$, and $[A,A']$ and $[A,B']$ lie in $[A,1-A]$.
The average derivative on $[B,A]$ is at most $D(A)$. Hence
each spacing, including the one over $[B,B']$, has average
derivative at least this large. Interchange the ends for $B>A$.
Consequently
$$
 \frac{|Q(A)-Q(B)|}{S_k/\sigma}\le\frac{|A-B|}{S_k^U}.
$$
For $1<p\le L-1$, $D\le1$. On the two spacing intervals $D\ge b$
except on an event of probability at most $\delta$. Indeed if
$\eta<1/2$ require $A',B'\le\eta$ by their beta marginals, and
if $\eta=1/2$ the bound holds everywhere. The displayed ratio
therefore costs at most an additional factor $1/b$. The two cases
are disjoint parameter ranges, so the larger exception probability
suffices. Apply (1) with $z=bt$ and add $\delta$.

For the range alternative the ratio of maximum to minimum of
$D$ is $2^{|p-1|}$, at most $2^{\max(1,L-2)}$. Use (1) directly.
This completes the finite-sample proof. It uses no shape estimate,
likelihood maximizer or asymptotic approximation.

### Uniform efficiency

The [known-nuisance Tukey calculation](../evaluations/2026-12-14-geometry-tukey.md#2-trading-the-sample-for-an-interval-in-total-variation)
gives independent unit exponential limits for $mQ(A),mQ(B)$ in
total variation with uniform exponential tail bounds. This
proves the midrange statement and the squared-risk lower bound
by restriction to the known-nuisance location problem.

The largest admissible $k$ tends to infinity and is $O(\log^2 n)$,
so its $\delta\to0$ and $b\to1$ by the beta mean and Markov's
inequality if $L>2$. Its $dt$ tends to $\log(1/\alpha)$.
Every candidate has $dt\ge\log(1/\alpha)$, with a fixed strict
gap for bounded $k$ or the range alternative. Thus the selected
$k\to\infty$ and $dt\to\log(1/\alpha)$.

For this $k$, $nA'/k\to1$ in mean square by the beta moments.
On $k/(2n)\le u\le2k/n$,
$$
 Q(u)/u=\frac{u^p}{1+p}+1+O_L(u)
        =1+n^{-p}+o(1)
$$
uniformly. For the last equality, put $v=-\log u$ and use
$|e^{-pv}-e^{-p\log n}|\le p|v-\log n|e^{-p\min(v,\log n)}$
and $\sup_{p\ge0}p e^{-pv}=1/(ev)$. The factor $1/(1+p)$
costs another $O(1/v)$. Since $D\le2$, the beta second moments
control the complement. Therefore $mQ(A')/k\to1$ in $L^1$,
and similarly at the other end. The outer terms divided by $k$
vanish. This gives $S_k/(d s_n)\to1$ in $L^1$. The continuous
Laplace limit now gives uniform asymptotic coverage $1-\alpha$.

### What estimating the scale costs

Fix any sequence of known shapes in $[1,L]$ for the lower bound.
Let the baseline endpoints be $\ell_0,r_0$ and perturb them to
$\ell_0+s_n u,r_0+s_n v$ on each fixed box $[-M,M]^2$, with
$s_n$ evaluated at baseline. This varies location and scale.
The scale ratio is $1+O_{L,M}(1/n)$ and the target in baseline
units is $(u+v)/2$ after subtracting the baseline midpoint.

**Limit experiment.** In baseline units the extremes relative
to their own baseline ends converge in total variation uniformly
on the box to
$$
 Y_1=u+E_1,\qquad Y_2=v-E_2,\qquad E_1,E_2\text{ iid Exp}(1).     \tag{2}
$$
This follows from the gap calculation above and continuity of
scaling an exponential density in $L^1$. The reverse simulation
must also work with unknown scale. Given the extremes, fill in
the interior from the Tukey law on the *observed* range at the
fixed shape, then randomly permute. For impossible ranges return
a fixed sample. Here is the error bound.

In true scale units let the full support be $[0,W]$, $W=2/\lambda$,
and the extreme gaps be $a,b$. Conditional on these extremes the
interior draws, before ordering, are iid from the true law
restricted to $[a,W-b]$. Map that interval affinely to $[0,W]$.
The resulting density is proportional to
$f(a+(1-(a+b)/W)y)$, where $f$ is the standardized Tukey density.
The simulated density is $f(y)$. For $a+b\le C/m$ their arguments
differ by at most $C/m$. The [uniform oscillation bound](../evaluations/2026-12-14-geometry-tukey.md#1-endpoint-mass-and-the-cost-of-translating-the-overlap)
gives squared $L^2$ error $o(1/n)$. To apply it on the left
half, integrate the squared oscillation on a forward window of
length $C/m$ starting at the **smaller** of the two arguments.
This minimum is increasing with slopes at least $1/2$ eventually,
so the change of variables costs at most two. On the right half
reflect both arguments about the midpoint and repeat. This avoids
using a supremum over a whole strip touching the support boundary.
Uniform positivity
and boundedness transfer the bound to the normalized root densities.
Tensorization gives $o(1)$ total variation error for the interior
sample. Finally let $C$ increase by the exponential gap tails.
This proves comparison both ways, sufficient for local minimax
bounds even if the actual procedure knows no shape.

**Unknown scale.** In (2) the midpoint noise is Laplace of scale
$1/2$. A uniform prior on $[-M,M]^2$ gives posterior coordinates
$Y_1-E'_1,Y_2+E'_2$ with fresh unit exponentials, truncated to
the box. The mean posterior variation error from ignoring the
truncation tends to zero as $M\to\infty$. Exclude a strip of
width $\sqrt M$ near the boundary and bound the original and
fresh exponential tails. An interval of length $d$ covers at
most $1-e^{-d}$ of the untruncated midpoint posterior. By
concavity, even random length with mean $D$ covers at most
$1-e^{-D}+o_M(1)$ on average. Thus expected length at least
$\log(1/\alpha)$ is necessary in the local worst case. The
same bound holds for a cap in probability by charging one on
exceedance. Transfer to samples first at fixed $M$, intersecting
reports with the target range $[-M,M]$ in local units so that
losses are bounded, then let $M$ grow. This proves the claims
for uniformly asymptotically honest reports, including randomized
ones. Allowing unknown shape preserves these lower bounds and
our upper rule already handles it.

**Known scale and shape.** The [earlier limit](../evaluations/2026-12-14-geometry-tukey.md#4-optimal-risk-and-fixed-length-inference)
is a random interval $[h-E_2,h+E_1]$ of observed length
$S=E_1+E_2\sim\mathrm{Gamma}(2,1)$. The optimal cap is again
$\log(1/\alpha)$. Expected length has a different answer. Choose
$g$ by $(1+g)e^{-g}=\alpha$. Report the whole feasible interval
for $S\le g$ and its midpoint alone otherwise. Coverage is
$1-\alpha$ and expected length is
$$
 E[S\mathbf1\{S\le g\}]=2-(g^2+2g+2)e^{-g}.                     \tag{3}
$$
For optimality use a diffuse uniform location prior. Apart from
boundary truncation the posterior is uniform on the feasible
interval. For any reported length $d$,
$\min(1,d/S)-d/g\le(1-S/g)_+$. Average and use the coverage
constraint to recover (3), with the same bounded-box transfer
as above. In the sample use the known-parameter quantile of
$m(Q(A)+Q(B))$ at level $1-\alpha$ and the observable feasible
interval. Its normalized length has this continuous law. Thus
the procedure is exactly honest and its expected length converges
to (3) by total variation convergence and bounded truncation.

| 95 percent criterion in $s_n$ units | Known scale and shape | Unknown scale, shape known or unknown |
|---|---:|---:|
| Sharp cap in probability | 2.995732 | 2.995732 |
| Sharp expected length | 1.704102 | 2.995732 |
| Minimax squared error in squared units | 0.5 | 0.5 |

The expected-length ratio is about **1.758**. Knowledge of the
support length lets us recognize when the sample leaves a wide
range of locations possible and spend the error allowance there.
The known-scale optimum deliberately gives up conditional coverage
on those samples. This is a marginal uniform coverage comparison.
For the [held-shape likelihood](../evaluations/2026-12-13-tukey-guide.md#nonuniform-shapes-above-one),
free scale selects the midrange exactly for $1<\lambda<2$, and
with probability tending to one for fixed $\lambda>2$. Thus the
previous factor-four squared-error loss for a known-scale contact
cannot simply be carried over to the free-scale problem.

## Numerical check

Run the [seeded replay](check_endpoint_examples.py) from the repository root
with Python 3, NumPy and SciPy.

~~~sh
python3 -B dev/research/geometry/check_endpoint_examples.py
~~~

The replay generates the exact joint distribution of the four
order statistics using five gamma variables for the grouped
uniform spacings. No large synthetic dataset is needed. With
$L=3$, nominal 95 percent and 100,000 draws per cell, results
are as follows. The two uniform shapes use the same uniforms.
Mean lengths are divided by $s_n$.

| $n$ | $k$ | Coverage at 1 | Length at 1 | Coverage at $1+1/\log n$ | Length there | Coverage at 3 | Length at 3 |
|---:|---:|---:|---:|---:|---:|---:|---:|
| 100 | 8 | .98448 | 4.866 | .98713 | 5.302 | .98090 | 4.420 |
| 1,000 | 18 | .96374 | 3.473 | .97069 | 3.802 | .96174 | 3.405 |
| 10,000 | 58 | .95616 | 3.184 | .96704 | 3.535 | .95539 | 3.165 |

At either uniform shape (1) gives exact coverage $1-(1+t)^{-d}$.
The replay checks this and the exact expected spacing, as well
as affine equivariance. The largest binomial standard error in
the displayed Tukey cells is below 0.0007. Convergence near one
is slow. The spacing interval sacrifices finite-sample efficiency
for protection across the full specified shape box. No claim is
made for $\lambda<1$, or for finite-sample minimaxity.
