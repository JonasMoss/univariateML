# Upper bounds and the first possible tie in the paralogistic family

For [#80](https://github.com/JonasMoss/univariateML/issues/80). Both shape and scale are free. Count distinct positive levels in increasing order and write $w_i$ for their relative frequencies. For the inverse family do this **after reciprocation**. Throughout $k\ge2$. Constants have unbounded likelihood.

* **Two levels.** At most two local maxima, hence at most two global fits. Two global fits occur.
* **Every level count.** If $w_1\ge1/7$ the fit is unique. In particular the smallest sample that can tie has **eight** observations. One low value and seven copies of a high value suffice. Eight distinct values also suffice. These are statements about real observations.
* **A sharp bound for a class of counts.** Suppose the last level has mass at least $.953$ and every level has mass at least $10(1-w_k)^2$. There are at most $k$ local maxima, for **all** spacings. For each $k$ the [construction of $k$ global maxima](2026-12-16-paralogistic.md#constructing-exactly-k-joint-winners) meets these inequalities for sufficiently small $\epsilon$. Below we give a more general test using individual gaps.

The [two-level classification](2026-12-16-paralogistic-folds.md) and [general reduction](2026-12-16-paralogistic-counts.md) sharpen the $1/7$ test to an exact threshold for the possibility of a tie. The [spread theorem](2026-12-16-paralogistic-clusters.md) gives the sharp bound for arbitrary counts at sufficiently large log spread for each fixed $k$. The unrestricted bound remains open for $k\ge3$. The written proofs are analytic. Two independent integer interval checks are included.

## The intercept and the shape profile

Use the [log coordinates and profile](2026-12-16-paralogistic.md#log-coordinates) at power one. Thus $E$ averages with weights $w_i$, $z_i=a\log x_i+b$, $h(z)=\log(1+e^z)$, $p=h'$, $q=p(1-p)$ and
$$
 F(a)=\max_b\{2\log a+E[z-(1+a)h(z)]\}.
$$
At the unique intercept put
$$
 \mu=Ep=1/(1+a),\quad u=1-\mu,\quad C=Eq,\quad
 \rho=C/(\mu u),\quad D=1/\rho .
$$
Use subscripts $P,R,Q$ for averaging with respective densities $p/\mu,(1-p)/u,q/C$ relative to $E$. Put $s=E_P z$, $r=E_R z$, $m=E_Q z$, $T=m+D$. Differentiating the intercept equation gives $az_i'=z_i-T$. In particular
$$
\begin{aligned}
 aF'&=2-aEh-u(s-r),\\
 a^2 F''&=-2+uD-2u(s-m)-E[q(z-m)^2]/\mu\\
 &=\max_t\{-2+2u(t-s)-E[q(t-z)^2]/\mu\}.
\end{aligned}
$$
Indeed the second directional derivative along the tangent to the optimizing intercept curve gives the last expression at $t=T$, its quadratic maximum. Also $s\ge m$ by the increasing tilt $p/q$, and $s\ge r$ by the increasing tilt $p/(1-p)$.

Call a point with $F'=0$ and $F''\ge0$ a valley candidate, including degenerate stationary points. The analytic profile tends to $-\infty$ at both ends. Between any two consecutive local maxima there is a valley candidate. We bound these candidates.

## All candidates have small shape

At a candidate $\rho\le u/2$. Jensen gives
$$
 s\ge\log\mu-\log(u\rho),\qquad
 r\le\log(\mu\rho)-\log u,\qquad
 aEh\ge u E_P h\ge-u\log(u\rho).
$$
For example $E_P(1/p)=1/\mu$ and $E_P(1-p)=u\rho$. Use the corresponding identities under $R$ for $r$. Thus
$$
 2\ge u\log(1/(u\rho^3))\ge u\log(8/u^4).
$$
The last function is concave and exceeds two at $.28$ and at one. Hence $u<.28$. This elementary bound suffices for the two-level proof.

### Sharpening to $u<.138$

The [analytic proof](2026-12-16-paralogistic-shape.md) uses the first part of the two-level reduction at the weaker bound $u<.22$. It covers even $F'\ge0$ with $F''\ge0$. Here is an independent interval argument.

Suppose $.138\le u\le .28$. We have $T\ge s+1/u>6$ by the curvature inequality and $s\ge\log(2\mu/u^2)$. Also $aEh\ge u s$ since $h(z)\ge pz$, so
$$
 T\le s+D\le 2/u+(u e^{2/u})^{1/3}<85.
$$
For fixed $T$ in this range choose
$$
 \lambda=\begin{cases}
 .775 & T\le10,\\
 1.55/\max(T-13.4,3.1)& T>10,
 \end{cases}
 \qquad B=\min(6.32,5.635+1.83\lambda,.35T+1.4).
$$
The following pointwise inequality holds for every real $z$ with $p,q,h$ evaluated there.
$$
 f=u h+(p-\mu)(z+B)-2\lambda u(T-z)p+
 \lambda q(T-z)^2-(2-2\lambda)p>0.
$$
To see its purpose, average and divide by $\mu$. The result is
$aEh+u(s-r)-2-\lambda a^2F''$, which must be nonpositive at a candidate.

Here are the details of the sign check. We have $2\lambda T\le16.5$ and $3.5\le B\le6.32$. For $z\ge16$, use $p\ge.999$ to lower bound $f$ by
$uz+(u-.001)(z+3.5)-16.5u-2>0$. For $z\le-16$, $p\le.001$, $|z|p\le.016$ and $(p-\mu)(z+B)\ge .719(16-6.32)$, more than enough to dominate the negative terms. On the remaining rectangle use the two endpoints in $u$ by affinity. [threshold.cpp](2026-12-16-paralogistic/threshold.cpp) verifies the strict inequality by subdivision, using
$$
 e=e^{-|z|},\qquad h(z)\ge \max(z,0)+2e/(2+e)
$$
by differentiation of the logarithm bound. The two formulas for $\lambda$ can both be used at ten. The check includes the full continuum of $T,z$.

### The smallest level

Let $x=p(z_1)$ and $w=w_1$. Then $x\le E_R p=\mu\rho\le\mu u/2<.06$, and $s-z_1\ge\log[(2\mu/u^2)(1-x)/x]>7.2$. Keep only the first atom in the quadratic penalty in the curvature maximum and maximize again. This gives
$$
 0\le -2-2u(s-z_1)+\frac{\mu u^2}{w x(1-x)}.
$$
Since $w(1-x)\le u$,
$$
 w\le u+wx\le u+\frac{(1-u)u^2}{1.88(1+7.2u)}<1/7.
$$
The right side increases up to $.138$. Thus $w\ge1/7$ forces uniqueness, independently of all spacings and the other weights.

## Counting gaps for any number of levels

At a candidate split the levels at $z=0$, putting zeros on the right. There is a negative logit by $p(z_1)\le\mu u/2$, and a positive one by $Ep=\mu$. If the left mass is $c$, then
$$
 |c-u|\le E\min(p,1-p)\le2C\le\mu u^2.
$$
In particular $c<.155$. Call a gap eligible if its cumulative mass $c$ is less than $.155$.

**Gap test.** At most one candidate per gap can have $q(z_i)\le .1$ at every level. It suffices to check the two adjacent levels since $q$ decreases with $|z|$. The two extreme observations always pass, since $\min p\le C/u<.06$ and $\min(1-p)\le C/\mu<.01$.

Consequently, if at each eligible gap every adjacent **nonextreme** level has mass at least $\min(.083,6.5c^2)$ there are at most one plus the number of eligible gaps local maxima, hence at most $k$. Indeed $C\le\mu u^2/2$, $u<.138$, $c\ge u(1-\mu u)>.88u$, so $10C<\min(.083,6.5c^2)$. This includes three-level samples whenever the middle mass is at least $.083$, regardless of spacings. It also includes the class of counts in the introduction. The [central mass and height bounds](2026-12-16-paralogistic-three.md) further show that interior masses at least $1/44$ imply at most $k$ local maxima and at most two global fits.

We prove the first assertion. Suppose two such candidates occur at the same gap with $u_1<U$. Below, subscripts on averages $E_Q$ refer to the probability law with density $q/C$, while $E$ uses the original frequencies.

### The logits stay away from the center

Keep the split fixed. Put $S=\mu u^2$, $\ell=E[1_{\rm left}p]$, $v=E[1_{\rm right}(1-p)]$. Then $u=c-\ell+v$. At the endpoints $\min(p,1-p)<.113$, so
$$
 \ell+v\le C/.887<.565S,\qquad
 u_1/U\ge(1-.565\cdot .138)/(1+.565\cdot .138)>.85.
$$
As $T$ is the $Q$-average of $z+\mu/p(z)$ it is at least $1+\mu+\log\mu>0$. Thus $az'=z-T$ keeps all left logits decreasing, so $\ell\le\ell_1$. Also $v\le v_2+\ell_1$ by the mass identity. Throughout the interval
$$
 C\le\ell+v\le1.695 S(U),\qquad D=\mu u/C\ge .85/(1.695 U)>3.63 .
$$
Jensen gives $m\ge E_Q\log p\ge\log(C/u)=\log(\mu/D)$, whence $T\ge D+\log(\mu/D)>2.1$. The right logits therefore stay at least the smaller of $2.1$ and their final value, since $(z-2.1)/a$ decreases. This proves $q\le.1$ everywhere on the interval.

### Convexity of the two leakage terms

Let $d=T-z$, $g=1-2p$, so $E_Q d=D$. Twice differentiating $Ep=\mu$ gives the same second derivative for every logit,
$$
 a^2 z''=2uD-E_Q[g d^2].
$$
Write $\lambda,\eta$ for the left and right probabilities under $Q$ and use subscripts $l,r$ for the conditional averages under $Q$ on these two sets. Then
$$
 \frac{a^2(u')^2}{C}\frac{d^2\ell}{du^2}
 =\lambda\eta\left(E_l[g d^2-2u d]-E_r[g d^2-2u d]\right).
$$
Indeed $a\ell'=-C\lambda E_l d$, $a^2\ell''=C\lambda(E_l[g d^2]+2uD-E_Q[g d^2])$ and $a^2u''=-2u(au')$. On the left $d>2.1$ and $g\ge\sqrt{.6}>.77$, so $g d^2-2ud>2$. On the right $g<-.77$ so the same expression is at most $u^2/.77$. Thus $\ell$ and $v=u-c+\ell$ are convex in $u$. Now $C\le\ell+v\le .565 S(U)$ by the endpoint bounds, giving $D\ge1.5/U$.

For $V=\operatorname{Var}_Q z$ we will use
$$
 \sqrt V\le\log\frac{2D}{\sqrt{\mu u}} .
$$
Indeed $E_Q e^z\le\mu/C$ and $E_Q e^{-z}\le u/C$. Center $z$ at the number $b$ that equalizes the two exponential moments of $z-b$. Then $\cosh\sqrt V\le E_Q\cosh(z-b)\le\sqrt{\mu u}/C$ by Jensen for $\cosh\sqrt{x}$. In particular $\sqrt V/D<.39$ using $D\ge1.5/U$, $\mu u\ge.862\cdot.85U$, $U\le.138$. The ratio decreases in $D$ and the resulting upper bound increases in $U$.

### The curvature bound on the whole interval

We claim $C/S\le1/2$. If this fails, take an interior maximum of $C/S$ above $1/2$. There $l=E_Q[g d]=-aC'/C=-(2-3u)$. Put $h=E_Q g$ and $j=E_Q[g d^2]$. Then
$$
 h j-l^2=\tfrac12 E_{Q\times Q}[g_i g_j(d_i-d_j)^2]\le V.
$$
Twice differentiating $C=Eq$ gives
$$
 a^2 C''/C=E_Q[(1-6q)d^2]+h(2uD-j)
 \ge .4D^2-.6V-4-2uD>2,
$$
using $D\ge1.5/.138$ and $\sqrt V/D<.39$. But at this maximum $a^2 C''/C\le a^2 S''/S=(2-3u)(1-3u)-3\mu u\le2$. This proves the claim.

Thus $D\ge2/u$. The variance bound now gives $\sqrt V/D<.306$ and $\sqrt{V/(D^2+V)}<.293$.

### The fourth derivative at a turn of the curvature

Write $M_j=E_Q d^j$, $A=C/\mu=u/D$. At each point in the interval,
$$
\begin{aligned}
 a^3 F'''&=4+A E_Q[g d^3-3u d^2],\\
 a^4 F''''&=-12+A E_Q[4u g d^3-(1-6q)d^4]
       +3A(2uD-E_Q[g d^2])^2.
\end{aligned}
$$
To check the profile correction use local coordinates $a(1+t)$, $z_i-d_i t+b_*$ in the unprofiled likelihood $L$. The optimizing $b_*$ has derivative zero at zero and $L_{tb_*}=0$ there. The third derivative is $L_{ttt}$ and the fourth is $L_{tttt}-3L_{ttb_*}^2/L_{b_*b_*}$ by implicit differentiation. Here $L_{b_*b_*}=-A$ and $L_{ttb_*}=A E_Q[2u d-g d^2]$.

The following calculation also applies at a single candidate with $q\le .1$ throughout the sample, since $D\ge2/u$ holds there directly.

At $F'''=0$ use $E_Q[g d^3]=3uM_2-4D/u$ and $M_2=D^2+V$. Project the constant one onto $d$ to obtain
$$
 E_Q[g d^2]-2uD
 =E_Q[g d^2(1-Dd/M_2)]+uD-\frac{4D^2}{uM_2}.
$$
Put $W=E_Q[(1-6q)d^4]\ge.4M_2^2$. The first term has absolute value at most $\sqrt{1.5 W}\sqrt{V/M_2}$ by Cauchy–Schwarz and $g^2=1-4q\le1.5(1-6q)$. For the remaining difference,
$$
 \frac{|uD-4D^2/(uM_2)|}{D^2}
 \le\max\left(\frac uD,\frac4{uD^2}-\frac uD\right)<.129.
$$
For the second entry use convexity in $1/D\in[0,u/2]$ and $u-u^2/2<.129$. Therefore
$$
 |E_Q[g d^2]-2uD|/\sqrt W
 \le\sqrt{1.5}\cdot.293+.129/\sqrt{.4}<.564 .
$$
Substitution gives
$$
 a^4F''''\le -12-16u+
 A W[12u^2/(.4D^2)-1+3(.564)^2]<0 .
$$
Thus $F''$ has no interior minimum. With nonnegative endpoints it must be strictly positive inside, contradicting $F'=0$ at both ends. This proves the gap test.

The difficulty with extending this argument is an intermediate level of very small mass. The bound on $C$ alone allows that level to have $p$ near $1/2$, where $1-6q$ is negative. Indeed [two minima can occur in one gap](2026-12-16-paralogistic-clusters.md#two-minima-in-one-gap).

## Two levels with arbitrary counts

Let $w,v=1-w$ be the two masses, $\Delta>0$ the log spacing. Use
$$
 x=p(z_1),\quad y=1-p(z_2),\quad \ell=wx,\quad r=vy,\quad
 u=w-\ell+r,\qquad Z=a\Delta=\log\frac{(1-x)(1-y)}{xy}.
$$
Here $r$ now denotes upper leakage. Put
$$
 S=\mu u^2,\quad L=\ell/S,\quad R=r/S,\quad
 z=uZ,\quad Q=L(1-x),\quad N=R(1-y).
$$
In this section $z$ is a scalar and $Q$ denotes the lower contribution to $C/S=Q+N$. The two identities for the score and curvature become
$$
\begin{aligned}
 aF'&=2-aEh-z(1-u^2 L-\mu uR),\\
 a^2F''&=\frac{1-P}{Q+N},\\
 P&=2(Q+N)+2zL(1-u^2L)(1-x-y)+z^2 QN .
\end{aligned}
$$
For example $\mu(s-m)=\ell(\mu-\ell)(1-x-y)Z/C$, and the unnormalized $q$-weighted sum of squared deviations from $m$ is $S QN Z^2/(Q+N)$.

The [gap test](#counting-gaps-for-any-number-of-levels) applies automatically since there are no interior levels. Thus there is at most one candidate and at most two local maxima. Two maxima must both have negative curvature, since a degenerate maximum would be another candidate. The following alternative proof uses the elementary $.28$ bound and an interval calculation.

At a candidate $P\le1$, $x\le C/u\le\mu u/2\le.1008$ and $y\le C/\mu\le u^2/2\le.0392$. Hence $L<.56$ and $R<.525$. The middle term in $P$ gives $zL<.61$, and the score gives $z\le2/(1-.56u)<2.4$.

Suppose two candidates occur at $u_1<u_2$. Since $w=u[1+\mu u(L-R)]$,
$$
 u_2/u_1\le(1+.2016\cdot .56)/(1-.2016\cdot .525)<1.246,
 \qquad \mu_1/\mu_2<1.08 .
$$
For the latter use $u_2-u_1\le .28(1-1/1.246)$. Differentiating the log spacing and mass identities at fixed $w,\Delta$ gives
$$
 \ell'=-Q A,\qquad r'=N B,\qquad
 A=\frac{1+zN}{Q+N},\qquad B=\frac{1-zQ}{Q+N},
$$
with primes in $u$. Thus $\ell,L$ decrease, $z$ increases, and $zL=\Delta\ell/\mu^2\le .61(1.08)^2<.8$. In particular $r$ increases and $R\le R_2 S_2/S_1\le.525(1.246)^2<.82$. This places the entire interval in the box
$$
 0\le(u,L,R,z)\le(.28,.56,.82,2.4),\qquad zL\le .8.
$$

### Curvature sign check

On this box along the fixed-count, fixed-spacing curve, [valleys.cpp](2026-12-16-paralogistic/valleys.cpp) proves
$$
 P\ge1,\ P'=0\quad\Longrightarrow\quad P''>0 .
$$
As both endpoint values are at most one, any interior value at least one would give an interior maximum at height at least one. Hence $F''>0$ inside, again impossible. There is at most one candidate and at most two local maxima. If there are two maxima both have strictly negative curvature, since a degenerate maximum would be an additional candidate.

Here is the derivative specification for reproducing the check. Freeze $S$ at the point of evaluation, write $u_t=u+St$, $\mu_t=1-u_t$, and denote quantities at $u_t$ by subscripts $t$. Set
$$
 W=S/w=\frac{\mu u}{1+\mu u(L-R)},\qquad
 V=S/v=\frac{u^2}{1+u^2(R-L)} .
$$
Then $x=WL,y=VR$. For $\ell_t/S,r_t/S$ the first derivatives in $t$ at zero are $-\alpha=-QA,\ \beta=NB$ and the common second derivative is
$$
 j=\frac{QN}{Q+N}\left[(1-2x)A^2+(1-2y)B^2-2u^2z\right].
$$
Indeed $Z_t$ has derivatives $z,2u^2 z$ and $\operatorname{logit}x_t+\operatorname{logit}y_t=-Z_t$. With $q_t=\ell_t(1-x_t)/S$, $n_t=r_t(1-y_t)/S$, the expression differentiated is
$$
 P_t=2(q_t+n_t)S/S_t+
 2z\frac{\ell_t}{S}\frac{\mu_t-\ell_t}{\mu}(1-x_t-y_t)
 (\mu/\mu_t)^3 + z^2 q_t n_t(\mu/\mu_t)^4 .
$$
Here $S_t=\mu_t u_t^2$. The code calls $N$ and $n_t$ respectively T and t, and propagates value and both derivatives by the product rule. A box with a small lower bound for $Q+N$ is subdivided before dividing, unless already excluded.

## A tie at eight observations

Take $w=1/8$, $u=.128$, $x\in[.0062,.0065]$. Define $y=(u-w+wx)/v$ and $\Delta=Z/a$. These choices enforce the intercept equation. Throughout this interval $z<1.347,L<.057,R<.267$, giving
$$
 P\le2(L+R)+2zL+z^2 LR<.84.
$$
The cost $2-aF'$ is between $2.005$ and $2.006$ at the left endpoint and between $1.996$ and $1.997$ at the right. To reproduce the bounds use $Eh=-w\log(1-x)-v\log y$ and the displayed two-level score. For example reduce log arguments by powers of two to $[1,2]$ and sum $2\sum_{j=0}^9 t^{2j+1}/(2j+1)$ at $t=(x_{\rm arg}-1)/(x_{\rm arg}+1)$, including for $\log 2$. The remainder is bounded by $2t^{21}/(21(1-t^2))$.

Thus at this fixed shape some spacing has a stationary **strict minimum**. By [strict decrease of the shape score in the common power](2026-12-16-paralogistic.md#free-scale-and-the-order-of-all-winning-shapes), this is the only spacing where that shape can be stationary. It can never win. Yet for small enough spacing all winners lie above this shape, and for large enough spacing all lie below. Indeed the stationary spacing curve is continuous with limits infinity and zero at the respective shape ends. If the winner were always unique, it would be continuous by the locally uniform profile tails and compact maximization. It would have to pass through the forbidden shape. Hence some spacing gives two global fits.

Both peaks at the tie are nondegenerate by the two-level theorem. They continue under small perturbations and remain the only possible winners by compactness and the uniform tails. Their height difference has strictly nonzero spacing derivative by the strict mixed derivative of the profile. Give the seven upper observations distinct small log offsets and adjust their common center by the implicit function theorem to restore the tie. This gives exactly two winners on eight distinct observations.

For orientation, [check.py](2026-12-16-paralogistic/check.py) solves the two stationary equations and the height equality with mpmath. For data $(1,e^\Delta,\ldots,e^\Delta)$ it gives $\Delta\approx71.41093362250748$ and shapes $.13976553226022$ and $.15614555800071$. The exact crossing is defined implicitly. Rounding the observations need not preserve the tie.

## Reproducing the interval proofs

Both standalone research checks use [interval.hpp](2026-12-16-paralogistic/interval.hpp). Endpoints are signed integers scaled by $2^{34}$ and bounded by $2^{60}$ in magnitude before rescaling. Addition and subtraction fit in signed 64 bits. Products use signed 128 bits with outward rounding by adding or subtracting a denominator minus one before truncation. Reciprocals enclose both endpoints by integer division with a positive denominator. In the exponential check evaluate the degree 14 alternating Taylor polynomial at $-|z|/16$, enlarge downwards by one unit for the remainder, then square four times. Each recursive split covers both closed halves. An arithmetic or depth failure stops the check.

Run from the [companion directory](2026-12-16-paralogistic/) with GCC.

```sh
g++ -O3 -std=c++17 -ftrapv valleys.cpp -o /tmp/valleys && /tmp/valleys
g++ -O3 -std=c++17 -ftrapv threshold.cpp -o /tmp/threshold && /tmp/threshold
```

The two checks visit 39,223 and 47,030 boxes respectively.
