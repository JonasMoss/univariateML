# Generalized beta at the exponential ridge, the sparse end

Written proof, 13 December 2026. This bounds the total log likelihood gain
when the power is so large that few observations inform the second shape.
Lean proves a [smaller range sufficient for the reduction](../asymptotics-coverage/ridge.md)
for ordinary fits. It gives a one-sided $o_p(\ell)$ improvement over the
fitted exponential whenever $n/b_n=o(\ell)$ and $a\ge b_n\to\infty$.
The wider $K=12$ range, sharper order and shifted face below remain written.

## Result

In the [generalized beta model](../../../univariateML-cpp/include/cppunivariate/distributions/genbeta/README.md)
hold the upper endpoint $b$ at truth and let the three shapes be free.
At true second shape $q_0=1$, write $r_0=p_0a_0$ and
$Y_i=-r_0\log(X_i/b)$. The $Y_i$ are iid rate-one exponentials.
Use $a$ for the fitted third shape **divided by** $r_0$,
$p,q$ for the first and second shapes, and $\lambda=pa$.
The fitted density in these coordinates is
$$
 f(y)=\frac{a}{\operatorname{Beta}(p,q)}
       e^{-\lambda y}(1-e^{-ay})^{q-1},\qquad y>0 .
$$
This transformation leaves likelihood ratios unchanged.

Let $L=\log n$, $\ell=\log L$, $H=\log \ell$ and $K=12$, considering
$n$ sufficiently large. For every fixed $C>0$,
$$
 \sup_{\substack{a\ge n/(C \ell^K)\\ \lambda,q>0}}
 \sum_{i=1}^n\log\frac{f(Y_i)}{e^{-Y_i}}
 =O_p(H)=o_p(\ell).
 \tag{1}
$$
The same bound holds including every shifted exponential
$\lambda e^{-\lambda(y-c)}1_{\{y\ge c\}}$ with $c\ge0$ and $\lambda>0$.
The result is uniform over **all** values of the other shapes using the
[global consistency argument](2026-12-13-genbeta-global.md) for the
rate. The same proof works for any fixed $K>0$. The constant $C$ absorbs
the fixed change of units in $a$.

## Proof

Put $r=n/a$, $m=\min_iY_i$, $\bar Y=n^{-1}\sum_iY_i$, and define
$$
 \begin{aligned}
 g(x)&=-\log(1-e^{-x}),\qquad T(r)=\sum_i g(nY_i/r),\\
 A(p,q)&=\log\Gamma(p+q)-\log\Gamma(q)-\log\Gamma(1+p),\\
 B(\lambda)&=n\{\log\lambda-(\lambda-1)\bar Y\}.
 \end{aligned}
$$
The exact gain is
$$
 B(\lambda)+D(\lambda,q,r),\qquad
 D=n A(\lambda r/n,q)-(q-1)T(r).                             \tag{2}
$$
In particular $A(p,1)=0$. We will repeatedly use monotonicity of
$T$ and the bound
$$
 E T(r)\le r\int_0^\infty g(x)\,dx= r\pi^2/6 ,
 \tag{3}
$$
by substitution and the positive series for $g$.

### 1. Restricting the rate

By [global consistency](2026-12-13-genbeta-global.md), since this
range has $a\to\infty$, every contender with nonnegative gain satisfies
$|\lambda-1|\le\epsilon$ with probability tending to one, for any
fixed $\epsilon>0$. The trial $\lambda=q=1$ gives zero. Thus take
$1/2\le\lambda\le2$ below, narrowing further when required.
Uniformly on this interval,
$$
 B(\lambda)\le O_p(\sqrt n)|\lambda-1|-c_1 n(\lambda-1)^2        \tag{4}
$$
for a constant $c_1>0$ by Taylor expansion and the CLT.

### 2. Small effective counts

For any sufficiently large **fixed** $R$, with failure probability
at most $C_2/R$ for large $n$,
$$
 T(r)\ge c_2 r\quad (R\le r\le C \ell^K) .                       \tag{5}
$$
Indeed for $s=2^jR$ up to $C \ell^K$, $T(s)$ is at least $g(1)$
times the count of $Y_i\le s/n$. Its binomial mean is at least
$s/2$, so the chance the count is below $s/4$ is $O(1/s)$ by
Chebyshev. Sum over $j\ge0$ and use monotonicity between grid points.

For any fixed $D_0>0$ we claim
$$
 \sup_{0<r\le D_0 H,\ 1/2\le\lambda\le2,\ q>0} D=O_p(H).
 \tag{6}
$$
Write $\psi$ for the digamma. Since $A_q=\psi(q+p)-\psi(q)>0$,
for $q\le1$ we have $D\le T(D_0H)$ and use (3). For $q>1$,
$\psi'$ is decreasing, so
$$
 A(p,q)\le p(\psi(q)-\psi(1))\le 2p\log q ,
$$
using $\psi'(x)\le 1/x^2+1/x$ for $x\ge1$. Therefore
$D\le 4r\log q-(q-1)T(r)$. If $R\le r\le D_0H$, use (5) to
bound this by a constant times $r$. For $r<R$ optimize over
$q\ge1$ to get the upper bound
$$
 4r\log_+(4r/T(r))\le4R\log_+(4R)+4nm,
$$
where $\log_+ x=\max(\log x,0)$ and $T(r)\ge e^{-nm/r}$.
Since $nm$ has the exact rate-one exponential law, taking $R$ large
for the requested probability proves (6).

### 3. The rest of the sparse range

Across $1\le r\le C \ell^K$ we have
$$
 \sup_r \frac{|T(r)-ET(r)|}{\sqrt r}=O_p(\sqrt H).              \tag{7}
$$
Here only a second moment is required. Both $g$ and
$h(x)=-xg'(x)=x/(e^x-1)$ are square integrable on $(0,\infty)$.
The derivative in $\log r$ of each summand of $T$ is $h(nY_i/r)$,
bounded by one. Independence and substitution bound the variances
of both the sum and this derivative by a constant times $r$.
On each $[s,2s]$ the supremum of the absolute centered sum is at
most its absolute value at $s$ plus the integral of the absolute
centered derivative in log coordinates. By Cauchy–Schwarz the
expected square of this bound is $O(s)$. Divide by $s$ and sum
over $O(H)$ dyadic intervals to obtain (7) by Markov's inequality.

At $q=1,\lambda=1$ differentiation of the normalizing integral gives
$n A_q(r/n,1)=E T(r)$ (equivalently differentiate the beta integral).
As $\psi'$ is bounded on $[1,\infty)$, (7) yields simultaneously
$$
 |D_q(\lambda,1,r)|\le M\sqrt{rH}+C_3r|\lambda-1|
 \quad (1\le r\le C \ell^K) ,                                    \tag{8}
$$
with probability arbitrarily close to one for a large deterministic
$M$. First restrict to $|\lambda-1|\le\epsilon$ with $\epsilon>0$
a small fixed constant. By step 1 this retains every nonnegative
contender with high probability.

The function $D$ is strictly concave in $q>0$ by the decreasing
trigamma. For $1/2\le q\le2$ we have
$$
 -D_{qq}=n\{\psi'(q)-\psi'(q+p)\}\ge c_3 r                     \tag{9}
$$
uniformly for $1/2\le\lambda\le2$ and $r\le C \ell^K$, since $p=o(1)$
and $-\psi''$ has a positive minimum on $[1/2,3]$. Choose $\epsilon$
small and then $D_0$ large so that $C_3\epsilon+M/\sqrt{D_0}<c_3/4$.
For $r\ge D_0 H$ in this range the derivative at one has magnitude
below $c_3r/4$. By (9) the derivatives at $1/2$ and $2$ have
strictly opposite signs. Global concavity confines the maximum
over **all** $q>0$ to this interval. Since $D(\lambda,1,r)=0$,
Taylor's inequality followed by (8) gives
$$
 \sup_q D(\lambda,q,r)
 \le\frac{D_q(\lambda,1,r)^2}{2c_3r}
 \le C_4 M^2 H+C_5 r(\lambda-1)^2 .
$$
The last term is absorbed into (4) since $C \ell^K=o(n)$. Maximizing
the remaining quadratic in $\lambda-1$ gives only $O_p(1)$ more.
Together with (6) and (4), taking the probability loss arbitrarily
small proves (1).

Finally a shifted exponential of rate $\lambda$ requires $0\le c\le m$
and gains $B(\lambda)+n\lambda c$. It is optimized at $c=m$ and
$\lambda=1/(\bar Y-m)$ almost surely for $n\ge2$. The gain is
$n\{\bar Y-1-\log(\bar Y-m)\}=O_p(1)$ by the CLT, $nm=O_p(1)$ and
Taylor expansion at one. This uses full density at contact, hence
also bounds any smaller contact convention. $\square$
