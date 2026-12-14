# Exact endpoint calibration across the power-beta transition

Written proof, 14 December 2026 · [Geometry programme](../geometry/README.md) ·
[Gaussian transition](2026-12-14-geometry-transition.md) ·
[Metric lower bound](2026-12-14-geometry-testing.md#power-beta-with-both-parameters-unknown)

Suppose $X/b\sim\mathrm{Beta}(1,a)$ with **both** $b>0$ and $a>1$
unknown. Fix any $1<L<2<U<\infty$. We give a single confidence interval
for $b$, with finite-sample coverage control on $[L,U]$ and adaptive
log width. The unrestricted version has exact coverage even outside
that box but can be unbounded. The construction uses no likelihood
optimizer and requires no decision about which side of two contains
the shape. The same guarantees hold with randomized calibration by a finite
number of simulated ranks in exact arithmetic. No Lean verification or claim
of novelty is made.

## Procedure

Use $n\ge2$ iid observations for calibration and $k=\lceil\sqrt n\rceil$
further iid observations for tuning, with the split fixed in advance.
Thus $n$ is asymptotically the full sample size. Let $q\in[L,U]$ be
the pilot shape below. For any candidate $B>M=\max_{1\le i\le n}X_i$
calculate
$$
 Y_i(B)=-\log(1-X_i/B),\qquad W_i(B)=Y_i(B)/\overline Y(B),\qquad
 T(B)=\sum_{i=1}^n\exp(W_i(B)/q).
$$
For a unit simplex vector $R\sim\mathrm{Dirichlet}(1,\ldots,1)$ let
$c_p(q)$ be the $p$ quantile of $\sum_i\exp(nR_i/q)$.
At error level $\eta\in(0,1)$ retain
$$
 C_\eta=\{B>M:c_{\eta/2}(q)\le T(B)\le c_{1-\eta/2}(q)\}.        \tag{1}
$$

**Exact pivot.** At truth $aY_i(b)$ are iid standard exponentials.
Their proportions are uniform on the simplex, independently of their
sum by the change to sum and proportions. The pivot distribution is
continuous and strictly increasing between its extreme values. The
simplex interior is connected with positive density, and fixing all
but two components leaves a strictly convex function of one variable
with level sets of length zero. Hence conditional on both the pilot
and $\sum_iY_i(b)$, (1) covers with probability exactly $1-\eta$.
Any independent positive tuning value works for this identity.

The function $T$ decreases strictly in $B$ almost surely. Set
$t=\log(B/b)$, abbreviate $Y_i=Y_i(be^t)$, $m=\overline Y$,
$\lambda=1/(mq)$, $g(y)=(e^y-1)/y$ with $g(0)=1$, and
$T_t=T(be^t)$. Then $Y_i'=-Y_i g(Y_i)$, and
$$
 -T_t'=\frac{1}{nm^2 q}\sum_{i<j}
 Y_iY_j(e^{\lambda Y_i}-e^{\lambda Y_j})(g(Y_i)-g(Y_j)).       \tag{2}
$$
Both functions in the differences increase strictly, and the observations
are almost surely distinct. As $B\downarrow M$
the statistic tends to its simplex maximum, and as $B\to\infty$ it
tends to the statistic with $W_i=X_i/\overline X$. Thus the set is an
interval, possibly empty or unbounded. Its finite ends are measurable
by monotonicity, for example using rational trials.

**Bounded version.** Fix target error $0<\gamma<1$. Set
$$
 \beta_n=\min\{\gamma/2,(1-2^{-U})^n\},\qquad
 d_n=1-(1-\beta_n^{1/n})^{1/U}.
$$
Use $C_{\gamma-\beta_n}\cap [M,M/d_n]$, returning $\{M\}$ if empty.
Call this interval $C$. Since
$P\{M<bd_n\}=[1-(1-d_n)^a]^n\le\beta_n$,
and $M<b$ almost surely, **for every sample size**
$$
 1-\gamma\le P_{b,a}\{b\in C\}\le1-\gamma+\beta_n
 \qquad(b>0,\ L\le a\le U).                                 \tag{3}
$$
In particular $d_n=1/2$ eventually. The cap trades exact equality for
a one-sided guarantee with exponentially small error. These guarantees
also hold conditional on the pilot alone.

**Pilot.** The ratio $E X^2/(E X)^2=2(a+1)/(a+2)$ is strictly increasing.
Use the empirical ratio on the pilot, clip to the image of $[L,U]$
and invert. Scaling by $b$ cancels. On this compact range the inverse
is Lipschitz and the mean of $X/b$ is bounded below. Hoeffding's
inequality for the first two bounded sample moments gives
$P\{|q-a|>v\}\le C_0\exp(-c_0 k v^2)$ for $0<v<1$, uniformly.

## Size and limiting calibration

With the notation of the [transition proof](2026-12-14-geometry-transition.md#the-model-and-the-interval)
write
$$
 s=n^{-1/a},\qquad J=J_n(a)=a\int_s^1 x^{a-3}\,dx,\qquad
 r=r_n(a)=\sqrt{nJ}.
$$

1. For any $0<\kappa<\min(L,2)$ there are $c,C_0>0$ depending
   only on the box, $\gamma$ and $\kappa$ such that for $u\ge1$,
   $$
   P_{b,a}\{r\,\operatorname{diam}(\log C)>C_0u\}
          \le C_0 e^{-c u^\kappa}
               +C_0 e^{-c\sqrt n/(\log n)^2}.                \tag{4}
   $$
   In particular all fixed positive moments of the normalized width
   are uniformly bounded. The same rate holds with $r_{n+k}$ since
   the ratio to $r_n$ tends to one uniformly. Indeed
   $\partial_{\log n}J=s^{a-2}$ and $s^{a-2}/J=R^{-2}$
   is uniformly bounded as shown below.
   The bound concerns **diameter even on noncoverage**, without
   conditioning on a favorable test outcome.
2. Along any sequence $a\to a_*\ge2$ in the box, write
   $H_\pm=r\log(B_\pm/b)$ for the lower and upper ends of $C$.
   With $Z$ standard normal and $z=\Phi^{-1}(1-\gamma/2)$,
   $$
         (H_-,H_+)\Rightarrow (a_*-1)(Z-z,Z+z).               \tag{5}
   $$
   This is the same first-order width as the efficient joint fit in
   the Gaussian experiment, including every approach to two.
3. For $a\to a_*\in(1,2)$ the two ends have the joint Poisson
   score inversion law given below. In particular the normalized width
   has a finite strictly positive limit in distribution. Quantile
   inversion here has no asserted shortest-length property.

Together these results give asymptotically exact coverage on the
**fixed** box and the endpoint orders of the Hellinger lower bound
(for the lower bound take $\gamma<1/2$). In this comparison
$r^{-2}$ is the squared scale in endpoint coordinates. The
one-observation squared Hellinger distance at a displacement $1/r$
is of order $1/n$ by the calculation below.

## Uniform diameter proof

Use constants uniform in $b,a$ and large $n$. Write
$K(t)=1+\int_t^1 x^{a-3}dx$ for $0<t<1$. Then
$$
 K(1/r)\asymp J,\qquad
 n t^2 K(t)\gtrsim (rt)^\kappa,\quad
 r t K(t)/J\gtrsim (rt)^{\kappa-1}
 \quad(1/r\le t\le t_0).                                    \tag{6}
$$
We may increase $\kappa$ to satisfy $1<\kappa<\min(L,2)$.
To check the first comparison put $R=rs$.
Then $R^2=J s^{2-a}$ is bounded below uniformly, by integration
over $[s,2s]$. The absolute difference of the two integrals with
cutoffs $s$ and $1/r$, divided by $J$, is
$R^{-2}|\int_{1/R}^1 x^{a-3}dx|$. This tends uniformly to zero
as $R$ grows, and bounded changes in cutoff by a bounded factor
preserve comparability by rescaling. The remaining inequalities
follow by splitting the integral at $t$ as in the
[packing calculation](2026-12-14-geometry-testing.md#endpoint-packing-bound).
Also $r\ge c\sqrt n$, $r\le C n^{1/L}$ and $r/n\to0$ uniformly.

### Quantiles under the null

For all $q\in[L,U]$ and $p\in[\gamma/4,1-\gamma/4]$,
$$
               c_p(q)=n q/(q-1)+O(r_n(q)).                   \tag{7}
$$
Indeed represent $nR_i=E_i/\overline E$ for standard exponentials.
Replacing $\overline E$ by one costs $O_P(\sqrt n)$ uniformly by the
mean value theorem and a common integrable envelope
$C E_i\exp(c E_i)$ with $1/L<c<1$. With $D_i=e^{-E_i/q}$ the
unadjusted statistic is $\sum_iD_i^{-1}$. Terms $D_i<s_n(q)$
have total expectation $O(1/s_n(q))=O(r_n(q))$ and the sum of
the retained terms has variance at most $r_n(q)^2$. This proves
uniform tightness about the displayed centering and hence (7).
By the pilot bound we may restrict to $|q-a|\le1/\log n$, at
the expense of the last term of (4). Then $r_n(q)\asymp r$
by the log-derivative bound in the transition proof.

### Upper trials

Choose a sufficiently small fixed $t_0>0$. We show that for
$u_0/r\le t\le t_0$ and sufficiently large fixed $u_0$,
$$
 P\{T_t\ge c_{(\gamma-\beta_n)/2}(q)\mid q\}
                \le C e^{-c n t^2 K(t)}                     \tag{8}
$$
on the allowed pilot event. Write $D=1-X/b$, $Y(t)=-\log(1-(1-D)e^{-t})$,
$m_t=E Y(t)$, $\lambda_t=1/(q m_t)$ and $f_t=E\exp(\lambda_t Y(t))$.
Now $m_0=1/a$ and $|m_t-m_0|\le Ct$ since $E D^{-1}$ is bounded.
Thus $|\lambda_t-1|\le C(t+1/\log n)$. For $t\ge1/r$ we have
$e^{\lambda_t Y(t)}\asymp(D+t)^{-1}$ uniformly since
$1-(1-D)e^{-t}\asymp D+t$ and $|\log t|\le C\log n$.

In particular $f_0=q/(q-1)$ and
$$
             f_0-f_t\ge c t K(t).
$$
For this last assertion apply the population analogue of (2) with
independent copies and a factor $1/2$ to $-f_v'$ for $t/2\le v\le t$.
Differentiation is valid away from zero by boundedness. Restrict one
$D$ to $[1/2,2/3]$ and the other to $[t,d_0]$ for small fixed $d_0$.
The first transformed value stays in a compact positive interval.
The other is large, so the product in (2) is bounded below by a
constant times $e^{(\lambda_v+1)Y(v)}\gtrsim D^{-2}$ on that
interval. Its integral is comparable to $K(t)$ when $t_0<d_0/2$.
Monotonicity for all $v>0$ and continuity at zero by dominated
convergence complete the bound. For continuity the exponent at zero
is $a/q<a$, with a uniform positive gap.

To control replacement of $m_t$ by the empirical mean, require
$|m-m_t|\le\delta t K(t)$ with small fixed $\delta$.
The complement has probability at most $C e^{-c_\delta n t^2 K(t)^2}$
by exponential concentration since $0\le Y(t)\le Y(0)$, whose
exponential moments are uniformly bounded near zero. Here $tK(t)$
tends uniformly to zero since $L>1$. On this event bound $T_t$
above by the sum with deterministic exponent
$\lambda'=1/[q(m_t-\delta t K(t))]$. Its expectation per term
exceeds $f_t$ by at most $C\delta t K(t)$ using the integrable
envelope $Y(0)e^{c'Y(0)}$ with $1<c'<L$ for large $n$ and small
$t_0$. The terms are bounded by $C/(D+t)$ since
$tK(t)|\log t|$ is bounded. Their second moments are at most
$C K(t)$ by splitting at $D=t$. Bernstein's inequality with
bound $C/t$ gives (8), using (6) and (7) to absorb the quantile
error in $ntK(t)$.

### Width on the accepted interval

For fixed $t$ as in (8), with failure probability at most
$C\exp(-c n t^2 K(t))+C\exp(-c\sqrt n)$, **all accepted** $v\le t$
satisfy
$$
                        -T_v'\ge c n K(t).                   \tag{9}
$$
Here and below probabilities are conditional on a permitted pilot.
First ensure $|\overline Y(b)-1/a|\le1/\log n$ at truth, at least
$cn$ observations in $D\in[1/2,2/3]$, at most $C n/(\log n)^2$
in $D<(\log n)^{-2}$ and $\min D_i\le(\log n)^{-5}$.
These claims fail with probability $O(e^{-c\sqrt n})$ by the
exponential and binomial bounds and $P(D<x)=x^a$.

For $0\le v\le t$, the empirical mean at $v$ is bounded above by
the one at zero. For negative feasible $v$,
$|v|\le 2(\log n)^{-5}$ by the bound on the minimum. The terms
with $D_i\ge(\log n)^{-2}$ change by at most $C(\log n)^{-3}$.
The others each have $Y_i(be^v)\le C m\log n$ since acceptance
implies $T_v\le Cn$ by (7). Moving their total contribution to
the left yields $m\le1/a+C/\log n$ in both cases. Also $m$ is
bounded below by the central observations. Thus the empirical
$\lambda$ in (2) is at least $1-C/\log n$. Comparing central
observations with those in $[t,d_0]$ as before, each such pair
contributes at least $cD_i^{-2}$ to the sum in (2), because
$Y_i(be^v)\ge Y_i(be^t)$ and $D_i\ge t$. Finally
$$
       \sum_i D_i^{-2}\mathbf1_{[t,d_0]}(D_i)\ge c n K(t)
$$
except with probability $C\exp(-c n t^2 K(t))$ by the lower
Bernstein bound using summand bound $1/t^2$ and mean comparable
to $K(t)$. This proves (9).

Outside (8)'s exceptional event no value $v\ge t$ is accepted.
Combining (7) and (9) bounds the diameter by $Cr/(nK(t))\le Ct$
by (6). Take $t=u/r$ to obtain (4) for $u_0\le u\le rt_0$.
For larger $u$ use the fixed cap $\log 2$ and enlarge $C_0$.
For smaller $u$ and the finitely many small sample sizes enlarge
the constants. For moments, integrate (4) only up to the deterministic
bound $r\log(1/d_n)$, which grows at most polynomially.

## Sharp interval laws

We give details because the same pivot passes from a Poisson score
to a normal score without a shape switch. Restrict now to the pilot
event $|q-a|\le(\log n)^{-2}$, of probability tending uniformly to one.
Condition on deterministic such $q$, so $r_n(q)/r\to1$. Set
$$
             B_n(h)=\frac{q-1}{r}\{T_{h/r}-nq/(q-1)\},
$$
taking $+\infty$ at infeasible trials. The quantile cutoffs in this
coordinate are those of $B_n(0)$ itself. The cap has no effect on
bounded feasible local trials with probability tending to one since
$M/b\to1$ and $d_n=1/2$ eventually.

### Gaussian side and every sequence tending to two

At truth use the Dirichlet representation with $D_i'=e^{-E_i/q}$.
Taylor expansion in $\overline E$ gives
$$
 B_n(0)
 =\Delta_1+\frac{q^2}{(q-1)\sqrt{J_n(q)}}\Delta_2+o_P(1),
$$
where $\Delta$ is the [transition score](2026-12-14-geometry-transition.md#local-experiment-and-metric)
at shape $q$ using $D_i'$. Indeed the first-order coefficient uses
$E[E_i e^{E_i/q}]=q^2/(q-1)^2$ and the second derivatives have
an integrable envelope $C(1+E_i^2)e^{cE_i}$ for some $c<1$.
Replacing $r$ with $r_n(q)$ costs $o_P(1)$ by tightness. The
transition CLT therefore gives
$B_n(0)\Rightarrow N(0,V)$, $V=1/(a_*-1)^2$.

For actual data put $Y_i=Y_i(be^{h/r})$, $m=\overline Y$,
$\lambda=1/(qm)$. On bounded $h$ sets the clearance result of
the transition proof gives $e^{Y_i}=(1+o_P(1))/D_i$ simultaneously,
with $\max_iY_i=O_P(\log n)$. Also $m=1/a+O_P(n^{-1/2})$
uniformly by the shape score bound and the tight average of
$e^{Y_i}-1$. Thus $e^{\lambda Y_i}=(1+o_P(1))e^{Y_i}$ uniformly.
Differentiating the statistic gives
$$
 -\frac{dB_n(h)}{dh}
 =\frac{(q-1)\lambda}{J}
 \left\{\overline{e^{\lambda Y}(e^Y-1)}
      -\overline{e^Y-1}\ \overline{Y e^{\lambda Y}}/m\right\}.
$$
By the curvature calculation in the transition proof the first
average divided by $J$ tends to $1/(a_*-1)$. The other averages
tend to $1/(a_*-1)$ and $a_* /(a_*-1)^2$ by uniform integrability
of $D^{-1}(1+|\log D|)$ and the same relative estimates.
Since $J\to a_* /(a_*-2)$ above two and $J\to\infty$ at two,
the derivative on the left tends uniformly to $V$. Hence
$B_n(h)=B_n(0)-Vh+o_P(1)$ on compacts. The two cutoffs converge
to $\pm z\sqrt V$ by strict continuity of the normal law.
Bracketing both roots on large compacts gives (5).

### Fixed fractional limits

Let $a\to a_*\in(1,2)$, $c_*=\sqrt{a_* /(2-a_*)}$,
so $rs\to c_*$. Let $\Pi$ be a Poisson process on $(0,\infty)$
with intensity $\rho(dx)=a_*x^{a_*-1}dx$ and minimum $A$. Define
$$
 B(h)=\frac{a_*-1}{c_*}
 \left\{\int x^{-1}(d\Pi-d\rho)
 +\sum_{x\in\Pi}\left(\frac{1}{x+h/c_*}-\frac1x\right)\right\}
 \quad (h>-c_* A),
$$
and take $+\infty$ otherwise. The first integral is compensated in
$L^2$ at infinity and in $L^1$ near zero. The second series converges
absolutely and locally uniformly in its domain by integration of
$x^{-2}$ at infinity. It is strictly decreasing and continuous,
diverges positively at the left end and tends to $-\infty$ on
the right by monotone convergence since $\sum 1/x=\infty$ almost
surely (use Poisson counts on dyadic intervals). Write $b_p$ for
the $p$ quantile of $B(0)$. Then
$$
             (H_-,H_+)\Rightarrow
       (B^{-1}(b_{1-\gamma/2}),B^{-1}(b_{\gamma/2})).           \tag{10}
$$
The inverse is the random score crossing. Indeed the modulus of
the characteristic function of $B(0)$ is $\exp(-C|t|^{a_*})$
for $C>0$ by the compensated Poisson formula and substitution in
$\int(1-\cos(t/x))d\rho$. Fourier inversion gives a real analytic
density, hence positive probability on every open interval.

Here are the convergence details. For each fixed finite list of $h$,
discard the event that any $D_i/s$ lies within $\delta$ of zero or a
positive feasibility threshold $-h/c_*$, at probability cost tending
to zero with $\delta$. At feasible trials the ratios
$e^{Y_i(be^{h/r})}D_i$ are then bounded above and below uniformly
for fixed $\delta$, and $\max_i Y_i=O(\log n)$. The empirical mean
is $1/a+O_P(n^{-1/2})$ by integrating the tight mean of $e^Y-1$
along the trial segment. Replacing $1/(mq)$ in the exponent by
$a/q$ costs $O_P(\sqrt n/r)=o_P(1)$ in $B_n$ by the same
integrable first-derivative envelope used for (7).

The point process of $x_i=D_i/s$ converges on bounded intervals
to $\Pi$ by multinomial rare counts, since its mean measure has
density $a x^{a-1}$ up to $1/s$. On bounded windows away from
the excluded points, a single term
$e^{(a/q)Y_i(be^{h/r})}/r$ converges uniformly to
$1/(c_* x+h)$, since $(a/q-1)\log n\to0$.
At zero trial subtract the expectation exactly, since
$E D^{-a/q}=q/(q-1)$. For $x_i<\delta$ the scaled expected sum
is bounded by $C\int_0^\delta x^{a-1-a/q}dx$, vanishing uniformly.
For $x_i>K$ the centered zero-trial variance is bounded by
$C\int_K^\infty x^{a-1-2a/q}dx$, vanishing uniformly for large $n$.
There the absolute expectation of the scaled trial increment is
bounded by $C_h\int_K^\infty x^{a-2-a/q}dx$ by the mean value
theorem, again vanishing. These bounds give joint finite-dimensional
convergence including feasibility and $+\infty$.

For each fixed $h$ the finite values of $B(h)$ have no atoms.
Condition on counts in successive unit intervals above
$\max(1,-h/c_*+1)$ and expose all points but one in the first
occupied interval, using random labels. That point has a density,
and its contribution is strictly monotone. Thus the crossing events
at any fixed list of trials converge, since the deterministic
cutoffs converge by the law of $B(0)$. Monotonicity and the endpoint
limits of $B$ imply tight crossings and (10), with vanishing chance
of empty or clipped intervals. This proves the asserted limits also
for random independent pilots by the deterministic sequence criterion.

## Finite simulation with exact rank calibration

The integrals defining $c_p$ can be bypassed. Choose
$N=n+\lceil 8/\eta\rceil$ and generate $N-1$ independent copies
of the Dirichlet statistic, independent of the data given $q$.
Use the same simulations for every trial endpoint. Independently
round $N\eta/2$ to one of its two neighboring integers $j$,
with probabilities giving mean $N\eta/2$. If needed increase $N$
to ensure $N(1-\eta)>2$ before rounding. Use order statistics
$j$ and $N-j$ among the simulated values in place of the two
quantiles in (1). At truth the rank among all $N$ values is
uniform conditional on the pilot and sum of transformed observations.
Ranks $j+1,\ldots,N-j$ are accepted almost surely, so averaging
over the rounding gives coverage exactly $1-\eta$. This argument
includes the simulation randomness. Applying the cap and error
allocation as before gives (3).

For bounded calibration $\eta=\gamma-\beta_n$, the simulated
cutoffs lie between the population quantiles at $\gamma/8$ and
$1-\gamma/8$ except with probability $C e^{-c_\gamma N}$, by
binomial concentration. Apply (7) with $\gamma$ replaced by
$\gamma/2$ to get the same proof of (4). In either limiting
regime, the normalized simulated cutoffs converge to the same
constants as the theoretical ones by binomial concentration
at either side of each strictly increasing limiting quantile.
Thus (5) and (10) also hold for these simulated intervals.
Rounding and ties caused by floating-point arithmetic still require
separate control.

**Scope.** Exact conditional coverage comes from the Dirichlet pivot.
Choice of statistic and pilot produce the width guarantees. The
profile likelihood ratio and the numerical methods in the package
need their own calibrations. The extension to two moving endpoints
would require a new argument because this sum-and-proportions
factorization uses the fixed lower endpoint.

## Reproducible check

With nominal 90% coverage, $b=1$, $[L,U]=[1.2,3.5]$ and 384
independent replicates per cell, the rank procedure gave these
counts and median values of $r\,\operatorname{diam}(\log C)$.
The binomial standard error near 90% is about 1.5 percentage points.
At shape two the convergence to the Gaussian width $2z\simeq3.29$
is slow. These are simulation checks of the mathematical procedure.
The bisections use ordinary floating point, without certified errors.

| Shape | $n=64$ covered | Median | $n=512$ covered | Median |
|---|---:|---:|---:|---:|
| $1.3$ | 336 | 5.48 | 343 | 3.65 |
| $2-1/\log n$ | 337 | 6.73 | 336 | 4.53 |
| $2$ | 348 | 8.06 | 337 | 4.99 |
| $2+1/\log n$ | 350 | 8.58 | 354 | 5.54 |
| $3.25$ | 353 | 7.27 | 344 | 8.66 |

Run the following with Python 3 and NumPy, with one BLAS thread.
The two columns find the two crossings, clipped at the cap. In this
width and coverage check an empty intersection collapses to the cap
instead of $M$, with the same zero width and almost sure noncoverage.

```python
from math import ceil
import numpy as np

rng = np.random.default_rng(20261214)
for n in (64, 512):
    k = ceil(np.sqrt(n))
    beta = min(.05, (1 - 2**(-3.5))**n)
    d = 1 - (1 - beta**(1/n))**(1/3.5)
    eta = .1 - beta
    N = n + ceil(8/eta)
    for a in (1.3, 2-1/np.log(n), 2, 2+1/np.log(n), 3.25):
        batches = []
        for _ in range(3):
            x = -np.expm1(-rng.exponential(size=(128, n+k))/a)
            pilot, x = x[:, n:], x[:, :n]
            w = (pilot**2).mean(1) / pilot.mean(1)**2
            w = np.clip(w, 2*2.2/3.2, 2*4.5/5.5)
            q = (2*(w-1)/(2-w))[:, None, None]
            def stat(y):
                return np.exp(y/y.mean(2, keepdims=True)/q).sum(2)
            sims = np.hstack([
                stat(rng.exponential(size=(128, min(32, N-1-j), n)))
                for j in range(0, N-1, 32)])
            j = (N*eta/2 + rng.uniform(size=(128, 1))).astype(int)
            cuts = np.take_along_axis(np.sort(sims), np.hstack([N-j-1, j-1]), 1)
            lo = np.repeat(x.max(1, keepdims=True), 2, 1)
            hi = lo/d
            for _ in range(44):
                b = (lo+hi)/2
                move = stat(-np.log1p(-x[:, None, :]/b[:, :, None])) > cuts
                lo, hi = np.where(move, b, lo), np.where(move, hi, b)
            batches.append(hi)
        B = np.vstack(batches)
        J = np.log(n) if a == 2 else a/(a-2)*(1-n**(-(a-2)/a))
        print(n, a, np.sum((B[:, 0] <= 1) & (B[:, 1] >= 1)),
              np.median(np.log(B[:, 1]/B[:, 0])) * np.sqrt(n*J))
```
