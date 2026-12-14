# Tukey location, the limiting experiment and the price of contact

Written proof, 14 December 2026. See the [programme](../../roadmap/2026-12-14-intrinsic-geometry.md),
[fixed-shape contact laws](2026-12-13-tukey-contact.md) and
[Tukey dossier](../../../univariateML-cpp/include/cppunivariate/distributions/tlambda/README.md).
Only location is estimated. All statements below allow the **known**
shape and scale to change with sample size. No formal verification
or numerical fitter guarantee is claimed.

**Result.** The limiting observation is a random interval covering
the true location. Given that interval the likelihood in the limit
is flat. Its midpoint attains the local asymptotic minimax squared
risk $1/2$. Every exact global MLE at nonuniform shapes has asymptotic
risk $2$ in the same units. Its choice of end is decided by variation
in the sample that can be simulated from the interval alone, up to
vanishing total variation error. We also obtain a uniformly calibrated
interval of shortest asymptotic fixed length.

## Statements and normalization

Take iid observations with quantile
$$
 \mu+\sigma\{u^\lambda-(1-u)^\lambda\}/\lambda,
 \qquad 1\le\lambda\le L<\infty,\qquad \sigma>0 .
$$
Write $p=\lambda-1$, $W=2/\lambda$, and use
$$
 r_n=(1+n^{-p})^{-1},\qquad m=n r_n,\qquad
 \mu=\mu_0+\sigma h/m,\qquad h\in\mathbb R .
$$
The reference location $\mu_0$ is arbitrary. For each fixed
$\lambda>1$ one can replace $m$ by $n$ in the limits. When
$p\log n\to c\in[0,\infty]$, $r_n\to(1+e^{-c})^{-1}$.
In particular at shape one $m=n/2$. The extra factor accounts for
the varying density seen at distances of order $1/n$ inside the
support, even when the density exactly at the endpoint stays constant.

For known $\lambda,\sigma$ the experiment indexed by $h$ converges
in Le Cam distance to observation of
$$
 [U,V]=[h-B,h+A],\qquad A,B\ \text{independent}\ \mathrm{Exp}(1).
 \tag{1}
$$
Convergence is uniform over the stated known parameter range and
holds on the entire location line, hence on each compact local set.
The kernels may use $\lambda,\sigma,\mu_0$ but never $h$.
For a single observation of law $P_h$ in this parametrization,
$nH^2(P_h,P_k)=|h-k|+o(1)$ uniformly for bounded $|h-k|$, with
$H^2=1-\int\sqrt{dP\,dQ}$.

Let $D_n=m(\widehat\mu-\mu)/\sigma$. Write $\operatorname{Lap}(s)$
for the centered Laplace distribution of scale $s$. The conclusions
hold along **every** sequence of parameters in the indicated sets.

| Estimate | Known shapes | Law of $D_n$ in the limit | Limit of $E D_n^2$ |
|---|---|---|---:|
| Midrange $(X_{(1)}+X_{(n)})/2$ | $[1,L]$ | $\operatorname{Lap}(1/2)$ | $1/2$ |
| Any measurable exact global likelihood maximizer | $(1,L]\setminus\{2\}$ | $\operatorname{Lap}(1)$ | $2$ |

The risk convergence is uniform. At the two exact uniform shapes
$1,2$ every point of the feasible interval is an MLE, so an MLE
risk needs a selection rule. Both shapes may be approached arbitrarily
closely in the second row. We only claim closeness at scale $1/m$ to
the selected end along such sequences. Exact contact probabilities
near the aliases need additional control.

## 1. Endpoint mass and the cost of translating the overlap

The standardized $Y=(X-\mu)/\sigma+1/\lambda$ has support $[0,W]$
and quantile, quantile derivative and density given by
$$
 Q(u)=\frac{1+u^\lambda-(1-u)^\lambda}{\lambda},\qquad
 D(u)=u^p+(1-u)^p,\qquad f(Q(u))=1/D(u).
$$
Use $D=2$ at $p=0$. Both $D$ and $f$ are bounded above and away
from zero uniformly, by bounding the term with base at least $1/2$.
Write $F$ for the CDF. By symmetry both endpoints have the same
small-gap law.

For any $0<\eta<M$, as $n\to\infty$,
$$
 \sup_{\eta\le z\le M}|f(z/m)-r_n|\to0,\qquad
 \sup_{0\le z\le M}|n F(z/m)-z|\to0.                         \tag{2}
$$
Indeed $u=F(z/m)$ has $nu$ bounded between two fixed positive
constants on $[\eta,M]$. Hence
$|u^p-n^{-p}|\le C_{\eta,M,L}p n^{-p}=O(1/\log n)$
there, and $(1-u)^p=1+O(1/n)$. Integration and then $\eta\downarrow0$
give the second assertion. All bounds are uniform in the known shape.

On the common part of two shifted supports we have, as $d\downarrow0$,
$$
 J_p(d)=\int_0^{W-d}\operatorname{osc}^2_{[z,z+d]} f\,dz=o(d)
 \quad\text{uniformly in }p.                               \tag{3}
$$
Here $\operatorname{osc}$ is maximum minus minimum. To prove (3)
use reflection to work on the left half. The derivative
$f'(Q(u))=-D'(u)/D(u)^3$ has magnitude at most
$Cp(1+z^{p-1})$ at distance $z$ from the left endpoint on this half
and slightly beyond the middle. This follows from $u\asymp z$ and
$1-u$ bounded below there. For $0<p\le\epsilon<1/4$ the bound
$Cp/z$ suffices. Integrating gives
$$
 J_p(d)\le C p^2 d\int_0^\infty\log^2(1+1/v)\,dv\le C'\epsilon^2 d .
$$
The integral is finite at zero and infinity. At $p=0$ the cost
is zero. For $p\ge\epsilon$ use $C z^{\epsilon-1}$ instead and
split at $z=d$. The two parts are each $O_\epsilon(d^{1+2\epsilon})$,
using oscillation $O_\epsilon(d^\epsilon)$ in the first and
$O(dz^{\epsilon-1})$ in the second. Now send $\epsilon$ to zero.

Uniform positivity of $f$ allows the same estimate for $\sqrt f$.
The two nonoverlap strips together contribute exactly $F(d)$ to
$H^2$, using the half squared root-density norm. Taking $d=|h-k|/m$
proves the asserted metric formula. The product affinity therefore
tends to $e^{-|h-k|}$ for fixed $h,k$, in agreement with (1).

## 2. Trading the sample for an interval in total variation

The feasible interval for $h$ is observable,
$$
 U_n=m\{(X_{(n)}-\mu_0)/\sigma-1/\lambda\}=h-B_n,\qquad
 V_n=m\{(X_{(1)}-\mu_0)/\sigma+1/\lambda\}=h+A_n,
$$
where $A_n=mY_{(1)}$ and $B_n=m(W-Y_{(n)})$. For $n\ge2$ the
density of $(A_n,B_n)$ on $a,b>0$, $a+b<mW$, is
$$
 \frac{n(n-1)}{m^2}f(a/m)f(b/m)
       \{1-F(a/m)-F(b/m)\}^{n-2}.
$$
By (2) this converges to $e^{-a-b}$ at every positive pair along
every allowed shape sequence. Scheffé's lemma gives convergence in
total variation, necessarily uniform by the sequence criterion.
Moreover
$$
 P(A_n>x)\vee P(B_n>x)\le e^{-c_0 x}\qquad(x\ge0)              \tag{4}
$$
for a common $c_0>0$, by the lower density bound and $m\le n$.

For the reverse kernel, recover the two sample extremes from the
given interval by the displayed affine equations. Put $d=(V_n-U_n)/m$.
For impossible intervals or $d\notin(0,W)$ output a fixed sample.
For valid intervals simulate $n-2$ independent distances above
the minimum in units of $\sigma$, from the density proportional to
$$
 f(z+d/2),\qquad 0<z<W-d .
$$
Reconstruct physical observations and uniformly permute all $n$
values. This is a measurable kernel by integration and sampling
from the conditional CDF. In the actual sample, conditional on
the two extremes, the same recipe holds with $f(z+A_n/m)$ in
place of $f(z+d/2)$ by the joint order-statistic density.

On $A_n+B_n\le M$ the two single-draw densities have squared
Hellinger distance bounded by $C J_p(d)$ for large $n$. Indeed the
unnormalized square roots differ in squared norm by at most that
amount and their norms are bounded below, so normalization is
Lipschitz. The conditional product distance squared is at most
$Cn J_p(d)=o(1)$ by (3). This implies vanishing total variation.
Integrate over the extremes and then use (4) to let $M\to\infty$.
Thus the kernel applied to the observed interval recovers the full
sample law up to $o(1)$ in total variation. Replacing the input by
(1) costs another $o(1)$ by contraction. Together with the forward
statistic this proves the claimed experiment convergence. It avoids
any domination assumption between different locations.

## 3. What exact likelihood maximization does

The midrange has normalized error $(A_n-B_n)/2$, giving the first
law immediately. To study any measurable global MLE, use the
closed-support density convention. A measurable choice exists by
maximizing the continuous criterion over the feasible interval, for
example choosing its leftmost maximizer. The shape-dependent
constant in the likelihood does not affect this maximization.
Write $\ell=\log f$ on $[0,W]$. The objective in normalized error
coordinate $v\in[-B_n,A_n]$ is
$$
 L_n(v)=\sum_i\ell(Y_i-v/m).
$$

For $0<p<1$ this function is strictly convex since
$\ell''(Q(u))=-D''(u)/D(u)^3+2D'(u)^2/D(u)^4>0$ in the interior.
Only the two ends compete. The extremes cancel in the difference
$L_n(A_n)-L_n(-B_n)$ by symmetry. Under the reconstruction kernel
of section 2 each interior summand is
$\ell(z)-\ell(z+d)$, strictly decreasing in $z$ and antisymmetric
under $z\mapsto W-d-z$. Thus for $n\ge3$ the sum is atomless,
and its sign is exactly fair conditionally on the extremes.
The total variation estimate transfers the joint law of the gaps
and the sign to the actual sample with vanishing error.

For $p>1$ a score normalized by $p-1$ allows $p\downarrow1$.
Set $s_p=-\ell'/(p-1)$, extended by zero off $[0,W]$.
Use the continuous one-sided values on the interval. In its interior,
$$
 s_p(Q(u))=\frac{p}{D(u)^2}
         \frac{u^{p-1}-(1-u)^{p-1}}{p-1}.
$$
At $p=1$ take the interior extension $\log(u/(1-u))$.
The mean value theorem in the exponent bounds the absolute value
by $C(1+|\log u|+|\log(1-u)|)$ for all $p>1$ in range. On writing
$z=\min(y,W-y)$, differentiation in $y$ gives
$$
 |s_p(y)|\le C(1+|\log z|),\qquad |s_p'(y)|\le C(1+1/z).
$$
Indeed the derivative of the difference quotient in $u$ is
$u^{p-2}+(1-u)^{p-2}$, and $D'$ is uniformly bounded for $p>1$.
Integrating within $2|t|$ of the ends and using the derivative
bound elsewhere yields, for small $|t|$,
$$
 \int_{\mathbb R}|s_p(y-t)-s_p(y)|\,dy
    \le C|t|\log(e/|t|).
$$

Let $Z_n=n^{-1/2}\sum_i s_p(Y_i)$. Along any subsequence with
$p\to p_*\ge1$ the scores are centered by symmetry and have uniformly
bounded third absolute moments. Their variances converge by the
quantile bound to a finite positive $I_*=E[s_{p_*}(Q_{p_*}(U'))^2]$
with $U'$ uniform on $(0,1)$ and $Q_{p_*}$ the corresponding
quantile. The score is nonconstant even at the extension $p_*=1$.
Furthermore $Z_n$ converges to $N(0,I_*)$ independently of the
limiting gaps. To see the joint assertion, condition on $A_n>a$,
$B_n>b$ for fixed positive $a,b$. This truncates the iid law at
both ends. The removed first absolute score moment per observation
is $O((\log n)/n)$ and the removed second moment is
$O((\log n)^2/n)$, by the log bound. Thus the same triangular-array
CLT holds conditionally with vanishing mean shift. These upper
rectangles determine the joint limit.

On $A_n+B_n\le M$, integrate the derivative on feasible segments
from zero to obtain
$$
 \sup_{-B_n\le v\le A_n}
 \left|\frac{m\{L_n(v)-L_n(0)\}}{(p-1)\sqrt n}-vZ_n\right|
 \le \int_{-M}^M
   \frac{\sum_i|s_p(Y_i-w/m)-s_p(Y_i)|}{\sqrt n}\,dw.
$$
The expectation on the right is $O_M((\log n)/\sqrt n)$ by the
translation bound. Equation (4) removes the restriction on the
gaps. The maximizing point differs in probability by $o(1)$ from
$A_n$ for positive $Z_n$ and from $-B_n$ for negative $Z_n$.
Indeed its distance to that end times $|Z_n|$ is bounded by twice
the approximation error, and the limiting normal has no atom at
zero. This argument allows arbitrarily small positive $p-1$.

Consequently in both ranges $D_n$ tends to an independent fair
choice of $A$ or $-B$. Compactness and the subsequence argument
give uniformity over the union of the two ranges. Every feasible
estimate has $|D_n|\le A_n+B_n$, so (4) implies uniform integrability
of every fixed positive power, proving the two risk limits. The
strictly uniform laws at $p=0,1$ have constant density inside the
support. There the midrange and a fixed end both maximize exactly,
with limiting squared risks $1/2$ and $2$ respectively.

## 4. Optimal risk and fixed-length inference

In (1) the joint density for $u<v$ is
$$
 e^{-(v-u)}\mathbf1_{\{u\le h\le v\}} .
$$
The midpoint has constant squared risk $1/2$. For a proper uniform
prior on $[-R,R]$ the posterior is uniform on
$[U,V]\cap[-R,R]$. Its variance is the square of the intersection
length divided by 12. Conditional on gaps $A,B$, the full interval
lies inside the prior range with probability
$(1-(A+B)/(2R))_+$. The optimal Bayes risk is therefore at least
$$
 E\left[\frac{(A+B)^2}{12}
        \left(1-\frac{A+B}{2R}\right)_+\right]
 \longrightarrow \frac12,
$$
since $A+B$ has the gamma law of shape two and rate one. This
proves minimaxity on the limit line.

For the sample define
$$
 \mathcal R_n(R)=\inf_{\widehat h}
    \sup_{|h|\le R} E_h(\widehat h-h)^2 .
$$
For fixed $R$ clip decisions to $[-R,R]$, so the loss is bounded
by $4R^2$. Any sample rule can then be simulated from (1) by the
reverse kernel with risk error $o_R(1)$ uniformly in known parameters
and $h$. This transfers the prior lower bound, allowing randomized
rules. The midrange upper bound uses the uncapped risk already
proved. Hence along every allowed sequence of known parameters,
$$
 \lim_{R\to\infty}\liminf_{n\to\infty}\mathcal R_n(R)
 =\lim_{R\to\infty}\limsup_{n\to\infty}\mathcal R_n(R)=\frac12 .
$$
The exact MLE pays a factor four at all nonuniform shapes. This
comparison concerns squared loss on location with known scale and
shape. It gives no such ratio for a joint fit.

For $0<\gamma<1$ take the midrange interval
$$
 \frac{X_{(1)}+X_{(n)}}2
 \ \pm\ \frac{\sigma}{2m}\log(1/\gamma).
$$
Its coverage tends to $1-\gamma$ uniformly over all locations and
known parameters above. More generally a normalized diameter $d$
gives $1-e^{-d}$ for the symmetric interval about the midrange.
This is sharp for a deterministic diameter bound. Under the same
prior in the limit experiment, on the event that the observed
interval lies in $[-R,R]$ a set of diameter at most $d$ has posterior
mass at most $\min(1,d/(A+B))$. The complementary event has
probability tending to zero as $R\to\infty$. Integrating the gamma
density gives
$$
 E\min(1,d/(A+B))=1-e^{-d}.
$$
The reverse kernel transfers this upper bound on average coverage
to any sequence of sample rules of normalized diameter at most $d$
for fixed $R$, with error tending to zero. Then let $R\to\infty$.
Worst-case coverage is at most average coverage, proving optimality
for uniform coverage over the location line. This does not compare
intervals constrained only in **expected** length.

## Reproducing the normalization at the lower alias

For a finite-sample check choose $\lambda=1+c/\log n$. Compute
$P(A_n>1)$ directly from the quantile, with no random draws.
At all $c$ shown the predicted limit is $e^{-1}=0.3678794\ldots$.
The slow convergence for positive $c$ illustrates the importance of
retaining $r_n$.

| $n$ | $c=0$ | $c=0.25$ | $c=1$ | $c=3$ |
|---:|---:|---:|---:|---:|
| $10^3$ | 0.3676954 | 0.3621067 | 0.3553759 | 0.3623713 |
| $10^6$ | 0.3678793 | 0.3650277 | 0.3612626 | 0.3647798 |
| $10^{12}$ | 0.3678794 | 0.3664381 | 0.3644402 | 0.3661747 |

```python
from math import log, log1p, exp, expm1
from scipy.optimize import brentq

for n in (10**3, 10**6, 10**12):
    for c in (0., .25, 1., 3.):
        p = c/log(n)
        r = 1/(1+exp(-c))
        def mQ(v):
            x = v/n
            return r*(v*x**p-n*expm1((1+p)*log1p(-x)))/(1+p)
        a = brentq(lambda v: mQ(v)-1, 0, 4)
        print(n, c, round(exp(n*log1p(-a/n)), 7))
```
