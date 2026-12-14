# A rising cusp changes the probability of a local maximum

Written proof, 13 December 2026. This example tests the role of the
smooth part of the density in the [Pareto unit-edge proof](2026-12-13-pareto-unit.md).
It has not been formalized in Lean.

At a free unit edge the true density can rise as one moves into the
support. If it rises fast enough, a nearby strict local maximum and a
saddle occur together with probability tending to **one**. The saddle
can then have polynomial clearance, and twice the log likelihood
difference can tend to zero on a branch of positive limiting probability.

## Model and conventions

Fix $K>0$ and $0<g<1$. The free parameters are a real lower threshold
$\mu$ and an exponent increment $\delta>-1$. At distance $y=x-\mu>0$
the density is
$$
 f_\delta(y)=\exp(A(\delta))\,y^\delta\exp(Ky^g-y),\qquad
 A(\delta)=-\log\int_0^\infty y^\delta\exp(Ky^g-y)\,dy .
$$
The integral is finite since $g<1$. At truth $\delta_0=0$ the density
has a finite positive limit $c=\exp(A(0))$ and rises from that limit.
Write $a=Kg$. Take iid observations at $(\mu_0,0)$ and put
$$
 Y_i=X_i-\mu_0,\quad m=\min_i Y_i,\quad d_i=Y_i-m,\quad
 t=X_{(1)}-\mu,\quad u=\log t .
$$
Count stationary points of the finite log likelihood
$$
 L(\delta,u)=nA(\delta)+\sum_i
 \left[\delta\log(d_i+t)+K(d_i+t)^g-(d_i+t)\right]
$$
on $t>0$ in any sufficiently small fixed open ball about truth in
$(\mu,\delta)$. A subunit
exponent $1+\delta<1$ gives unbounded likelihood as $t\downarrow0$
at fixed $\delta$. Thus no finite global MLE exists. Even if equality
is allowed at the threshold, a finite contact value at $\delta=0$
cannot be a local maximum, as every neighborhood contains these spikes.
The counts below concern the interior.

Define
$$
 I=\operatorname{Var}_0(\log Y),\qquad v=1/I,\qquad
 Z_n=\frac{v}{\sqrt n}\sum_i(\log Y_i-E_0\log Y).
$$
Then $(Z_n,nm)\Rightarrow(Z,E)$ with $Z\sim N(0,v)$ and independent
$E$ exponential of rate $c$.

## Theorem

Use $Z_n$ for the sign and cutoff tests below. With probability tending
to one, each indicated pair consists of exactly one strict local maximum
(hats) and one nondegenerate saddle (tildes), with $\hat t>\tilde t$.
There are no other nearby stationary points. The displayed limits use
$Z$ and hold jointly conditional on the corresponding strict tests.

* **$g>1/3$.** A pair occurs for $Z_n>0$ only. The limits are
  $n^{3/2}\hat t\Rightarrow Z/c$ and
  $-\log\tilde t/\sqrt n\Rightarrow Z/v$.
* **$g=1/3$.** Put
  $$
    F(w)=cw-aw^g,\qquad w_*=(ga/c)^{1/(1-g)},\qquad
    z_*=F(w_*)=-(1-g)aw_*^g<0 .
  $$
  A pair occurs for $Z_n>z_*$ only. The limit of $n^{3/2}\hat t$
  is the solution of $F(w)=Z$ above $w_*$. For $Z_n>0$ the saddle
  has $-\log\tilde t/\sqrt n\Rightarrow Z/v$. For $z_*<Z_n<0$,
  $n^{3/2}\tilde t$ tends in law to the solution below $w_*$.
* **$g<1/3$.** A pair occurs for either sign. Put $r=1/(1-g)$ and
  $w_0=(a/c)^r$. Then $n^r\hat t\to_p w_0$.
  For $Z_n>0$ the saddle again has
  $-\log\tilde t/\sqrt n\Rightarrow Z/v$. For $Z_n<0$,
  $n^{1/(2g)}\tilde t\Rightarrow(-Z/a)^{1/g}$.

In particular the limiting probability of a nearby maximum is $1/2$,
$\Phi(-z_*/\sqrt v)$ and $1$, respectively, where $\Phi$ is the
standard normal CDF. In every case, conditional on a pair,
$$
 \left(n(\hat\mu-\mu_0),n(\tilde\mu-\mu_0),
 \sqrt n\,\hat\delta,\sqrt n\,\tilde\delta,
 2(L_{\rm peak}-L_{\rm saddle})\right)
 \Rightarrow
 (E,E,Z,\min(Z,0),(\max(Z,0))^2/v)
$$
with the same conditioning on $Z$ as for pair existence. For $g<1/3$
and $Z_n<0$ the peak itself therefore has a subunit exponent with high
conditional probability. The limiting height difference after doubling
is a mixture of a point mass at zero and $\chi^2_1$. The atom has mass
$0$ above the transition, $1-1/(2\Phi(-z_*/\sqrt v))$ at the transition
and $1/2$ below it.

## Proof

### 1. Sample bounds and localization

Differentiation of the normalizer on a small compact interval around
zero is justified to every fixed order by integrable power-log bounds
at zero and exponential decay at infinity. In particular
$A'(0)=-E_0\log Y$ and $A''(\delta)=-\operatorname{Var}_\delta(\log Y)$
is bounded away from zero on the negative side. The joint CLT and
minimum limit follow as in [step 1 of the Pareto proof](2026-12-13-pareto-unit.md#1-fixed-threshold-information-and-sample-bounds).
Indeed restricting the one-observation characteristic function of the
scaled centered score to $Y>x/n$ subtracts $cx/n+o(1/n)$ by square
integrability, and taking the $n$th power yields independence.

Use a prime to omit the unique minimum from sums. For every $0<b<1$,
$n^{-1}\sum' d_i^{-b}\to_p E_0Y^{-b}$. Given $m$, the unordered
remaining spacings have iid density $f_0(m+d)/P_0(Y>m)$, bounded
near zero uniformly for small $m$. A truncation at $\epsilon$ costs
$O(\epsilon^{1-b})$ in conditional mean, and the bounded part follows
by conditional variance and convergence of the translated law. In
particular, for $H(y)=y-Ky^g$,
$$
 \frac1n\sum' H'(d_i)\to_p E_0 H'(Y)=c
$$
by integrating $-f'_0$. Since $H'(y)=1-a y^{g-1}$ increases, the
retained average at $d_i+t$ is at least $c/2$ uniformly for $t>0$
with high probability.

Set $r=\min(3/2,1/(1-g))$ throughout the proof. Fix
$\max(3/4,1-g)<b<1$, so $1/b<r$. We have
$$
 \sum' d_i^{-1}=O_p(n^{1/b}),\qquad
 \sum'|\log(d_i+t)-\log Y_i|
 \le C(m^b+t^b)\sum' d_i^{-b}.
 \tag{1}
$$
These follow by subadditivity of the power $b$ and
$\log(1+x)\le C x^b$.

At a stationary point,
$$
 \delta\left(1/t+\sum'(d_i+t)^{-1}\right)
 =1-a t^{g-1}+\sum'H'(d_i+t).
 \tag{2}
$$
This gives $\delta\ge -a t^g$ with high probability. For $0<t<1$,
$\delta u\le a t^g|\log t|$ is bounded above, even when $\delta<0$.
The shape score at zero is $u+O_p(\sqrt n)+O(n t^b)$ uniformly by
(1), $m=O_p(1/n)$ and $|\log m|=O_p(\log n)$. Multiplying the shape
score equation by $\delta$ and using $L_{\delta\delta}=nA''(\delta)$
gives, for some $c_1>0$,
$$
 c_1 n\delta^2\le O(1)+|\delta|(O_p(\sqrt n)+O(nt^b)),\qquad
 |\delta|\le O_p(n^{-1/2})+O(t^b).
 \tag{3}
$$
The constants in the $O(t^b)$ bound can be fixed on events of
probability tending to one.

For $1/n\le t\le\epsilon<1$, the right side of (2) divided by $n$
is at least $c/2-a n^{-g}$. On the left the parenthesis divided by
$n$ is bounded by $1+C t^{b-1}$ using
$(d+t)^{-1}\le d^{-b}t^{b-1}$. By (3) the resulting upper bound
$O_p(n^{1/2-b})+C'\epsilon^{2b-1}$ is too small for sufficiently
small fixed $\epsilon$. Thus every nearby root has $t<1/n$ with high
probability. Now $\delta=O_p(n^{-1/2})$ and the retained inverse
sum times $\delta$ is $o_p(n)$. Equation (2) gives
$$
 (c/3)nt\le O_p(n^{-1/2})+a t^g .
$$
One of the two terms on the right must account for at least half
the left side, so $t=O_p(n^{-r})$. The shape equation also gives
$|u|=O_p(\sqrt n)$. All bounds hold simultaneously over the nearby
stationary points since $t=m+\mu_0-\mu$ is uniformly small in the ball.

### 2. Profile and the exponential range

For fixed large $D,T$ work on
$$
 -D\sqrt n\le u\le\log(T n^{-r}).
 \tag{4}
$$
Increasing $D,T$ makes the probability of missing any nearby root
arbitrarily small. At each $u$ the shape score at zero is
$\sqrt n Z_n/v+u+o_p(\sqrt n)$ uniformly by (1). Strict concavity
and the curvature bound therefore give a unique interior shape fit
$\delta(u)$ in a small fixed shape interval with high probability,
smooth by the implicit function theorem. Taylor expansion gives
$$
 \sqrt n\,\delta(u)=Z_n+vu/\sqrt n+o_p(1)
 \tag{5}
$$
uniformly on (4).

Write $G(u)=L_u(\delta(u),u)$ and $J=\sum't/(d_i+t)$. Then
$J=O_p(t n^{1/b})=o_p(1)$ uniformly and $0\le J'\le J$, where the
prime on $J$ denotes differentiation in $u$. For $y_i=d_i+t$,
$$
 G=\delta(u)(1+J)+a t^g-t-t\sum'H'(y_i),
 \qquad
 \delta'(u)=-\frac{1+J}{nA''(\delta(u))}.
$$
Uniformly on (4), $n^{-1}\sum'H'(y_i)=c+o_p(1)$ and
$n^{-1}\sum't H''(y_i)=o_p(1)$. Indeed the singular parts are
dominated by a constant times $d_i^{g-1}$, allowing truncation as
in step 1, with uniform convergence away from zero. Since
$|\delta(u)|J=o_p(nt)$ this proves
$$
 \begin{aligned}
 G &= \delta(u)+a t^g-(c+o_p(1))nt,\\
 G'&= (v+o_p(1))/n+ga t^g-(c+o_p(1))nt .
 \end{aligned}
 \tag{6}
$$
The profile derivative $G'$ is the Schur complement of the negative
shape Hessian. A positive sign at a root gives a saddle and a negative
sign gives a strict maximum.

Restrict $Z_n$ to a fixed compact set away from zero and, if relevant,
$z_*$. The probability lost can be made arbitrarily small. Take $Dv$
larger than the maximum of $|Z_n|$ there plus one. Choose
$B>\max(2,1/g,r)$ and split (4) at $-B\log n$. To the left, (6)
gives $G'=(v+o_p(1))/n>0$ with high probability. The endpoint values
of $\sqrt n G$ are $Z_n-vD+o_p(1)$ and $Z_n+o_p(1)$. Thus precisely
the positive sign gives a saddle there, with
$-\tilde u/\sqrt n=Z_n/v+o_p(1)$ by (5)–(6).

### 3. Polynomial roots

On the rest of (4), $\sqrt n\,\delta(u)=Z_n+o_p(1)$. For $g\ge1/3$
put $w=n^{3/2}t$. Uniformly up to $w=T$,
$$
 \sqrt n G=Z_n-F(w)+o_p(1),\qquad
 \sqrt n G'=-wF'(w)+o_p(1),
$$
where $F(w)=cw$ for $g>1/3$ and $F(w)=cw-aw^g$ at equality.
For sufficiently large $T$ all positive roots of $F(w)=Z_n$ lie
strictly inside $(0,T)$ with uniform margins by the compact restriction.
The critical function first decreases to $z_*$ and then increases
to infinity. Away from small neighborhoods of the indicated roots
the limiting score is bounded away from zero by compactness. Within
each neighborhood the derivative has strict constant sign and the
scores at the two ends have opposite signs, uniformly with high
probability. This proves the count, types and locations in both cases.

For $g<1/3$, $r=1/(1-g)$ and $\lambda=rg=r-1<1/2$. With $w=n^r t$,
uniformly on the polynomial range,
$$
 n^\lambda G=a w^g-cw+o_p(1),\qquad
 n^\lambda G'=ga w^g-cw+o_p(1).
$$
On $\epsilon\le w\le T$ with $0<\epsilon<w_0<T$ the same simple-root
argument gives exactly one maximum near $w_0$. Near zero these absolute
errors alone would not suffice. Choose $\epsilon$ so small that
$2c\epsilon^{1-g}<ga/2$. Since $nt/t^g=w^{1-g}$, equation (6) gives
$G'>0$ throughout $w\le\epsilon$ with high probability. The score is
positive at $\epsilon$ and its sign at $-B\log n$ agrees with $Z_n$.
Hence just the negative sign gives a saddle here. On compact intervals
of $s=n^{1/(2g)}t>0$, which lie in this smaller range eventually,
$\sqrt n G=Z_n+a s^g+o_p(1)$ since $1/(2g)>3/2$. Bracketing its
unique positive crossing gives the stated saddle scale.

All constructed points approach truth. The compact restrictions can
now be removed by the continuous normal limit and the localization
bounds. Roots on the pair event can be selected measurably by ordering
by clearance, using the rational box argument in the Pareto proof.
As $r>1$, $nt=o_p(1)$ at every root. This proves both threshold limits
from $\mu-\mu_0=m-t$. The shape limits follow from (5).

### 4. Heights

Integrate $G$ in $u$ from saddle to maximum. Over the polynomial range
(5)–(6) bound its absolute value by
$O_p(n^{-1/2}+n^{-rg}+n^{1-r})$. Even over length $O(\log n)$ this
contributes $o_p(1)$. A positive $Z_n$ also gives the exponential
part, where $G=Z_n/\sqrt n+v u/n+o_p(n^{-1/2})$ uniformly. Integrating
from $\tilde u$ to $-B\log n$ yields $Z_n^2/(2v)+o_p(1)$. The same
compact restrictions justify both estimates on the corresponding
branches. Since the square of a centered Gaussian is independent of
its sign, the positive branch contributes the stated $\chi^2_1$ law
after doubling, and the negative branch contributes the atom. $\square$

## What the example tests

The term $+a t^g$ in $G$ comes from the closest observation alone.
Its sign opposes the retained loss $cnt$. At $g=1/3$ their difference
creates a turning point, and below it their balance fixes the leading
peak clearance independently of the Gaussian shape score. Thus the
unit exponent and a nonsingular fixed-threshold information matrix
alone do not imply the half-probability rule. Extending this proof to
a less explicit density would also require derivative estimates like
(6) to justify the exact root count.
