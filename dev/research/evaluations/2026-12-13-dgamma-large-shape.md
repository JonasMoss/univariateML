# Discretized gamma uniqueness for positive counts

**Update.** The [full proof](2026-12-13-dgamma-uniqueness.md) now settles the remaining small shapes with zeros. It uses the kernel representation and the large-shape result below.

**Written theorem.** Fit both shape and rate to a nonempty histogram of nonnegative integer counts, with probabilities given by the gamma masses of the unit cells. For range at least two the following hold.

* Every stationary point with shape $a\ge21/4$ has strictly negative profile curvature. There is at most one such point, even with arbitrarily many zeros.
* If all counts are positive, or if the sample mean is at least two and at most a quarter of the counts are zero, there is exactly one stationary point in the entire parameter space. It is the unique global maximum. The rate-profiled log likelihood increases strictly up to this point and decreases strictly afterwards.
* In general any failure of unimodality must have a stationary point of nonnegative profile curvature **below** $21/4$. Thus a failure would require at least one zero count. A unique stationary point above the threshold alone would not rule out a competing peak below it.

The first result proves the [pointwise inequality](2026-12-13-dgamma-curvature.md) for all pivot and evaluation points in this shape range. It applies to arbitrary interval lengths. The second uses the unit grid for smaller shapes. This includes finite histograms with arbitrary normalized nonnegative weights.

## A representation with no singularity at the pivot

Reuse $f,F,s,V,A,B,g,c,v,\lambda,\mu$ from the [cumulative directions](2026-12-13-dgamma-curvature.md#cumulative-directions). The latent $y$ has been scaled to unit rate at the candidate. Put $p(y)=y f(y)$, use a dot for differentiation in $\log y$, and define
$$
 w(y)=-\partial_a F(y)/p(y),\qquad k(y)=-\dot w(y).
$$
Here $w$ is the shape derivative of the log quantile at fixed probability. We use the kernels
$$
 G(z)=\int_0^\infty\frac{e^{-b}}{b+z}\,db,\qquad
 J(z)=-zG'(z)=1-zG(z)=\int_0^\infty\frac{b e^{-b}}{b+z}\,db .
$$
Integration by parts gives the middle identity. With $z=y(1-e^{-t})$,
$$
 w(y)=\int_0^\infty e^{-at} G(z)\,dt,\qquad
 k(y)=\int_0^\infty e^{-at} J(z)\,dt. \tag{1}
$$
Indeed $p(y)$ times the first integral is the convolution of $f$ with $E_1(z)=e^{-z}G(z)=\int_z^\infty e^{-b}\,db/b$, by substituting the latent argument $y e^{-t}$. Its Laplace transform at $h>0$ is $(1+h)^{-a}\log(1+h)/h$, the transform of $-\partial_a F$. Both sides are continuous for $y>0$. Differentiation under the integrals is justified locally by exponential tails, the integrable logarithm of $t$ near zero in $G$, and bounded logarithmic derivatives of the rational kernels relative to their values. In particular $k>0$, $w$ decreases to zero, and $v=w(c)$ since $A=p(v-w)$.

Use the functions
$$
 M=-\partial_a\log k,\qquad \theta=-\dot k/k,\qquad
 b_v=M+v\theta,\qquad K=k(c).
$$
Put $x=\log(y/c)$ and denote by $\langle L\rangle_x$ the mean of $L(c e^z)$ on the segment between 0 and $x$, with weight $k(c e^z)\,dz$. At zero take the value at $c$. Then
$$
 s(y)-B(y)/A(y)=K+\delta,\qquad
 \delta=\langle b_v\rangle_x-b_v(c),\qquad
 \lambda=b_v(c)-K . \tag{2}
$$
To check this, follow the straight parameter line with shape $a+\epsilon$ and relative rate $1+v\epsilon$. The first CDF derivative is $p(v-w)$, with $v$ replaced along the line by $v/(1+v\epsilon)$. Write $T=\partial_a+v\partial_{\log y}$ at zero. The second derivative is $s A+p(-v^2-Tw)$ since $Tp=sp$. Thus $B=s A+p(-v^2-Tw-\mu)+\lambda A$. At $c$, $B=0$ determines $\mu=-v^2-Tw(c)$. Since $\partial_{\log y}(Tw)=k b_v$ and $\dot A(c)=p(c)K$, division gives $s-B/A=\langle b_v\rangle_x-\lambda$. Now $B$ has a double zero at $c$, and $s(c)=K$, giving (2).

Write $H(x)=e^x-1-x$. The function $g$ is affine in $\log y$ and $y$. At $c$ we have $g(c)=K^2$ and $\dot g(c)=K\dot b_v(c)$. Indeed the difference $g-(s-B/A)^2$ vanishes to second order there by the removable singularity of $B/A^2$ and the [differential identity](2026-12-13-dgamma-curvature.md#from-points-to-all-intervals), and the derivative of the weighted segment mean at zero is $\dot b_v(c)/2$. Consequently the desired margin is exactly
$$
 \mathcal D=\lambda H(x)-K\{2\delta-\dot b_v(c)(e^x-1)\}-\delta^2. \tag{3}
$$

## Kernel bounds

Throughout this section $a\ge1$. In expectations use the probability measure proportional to
$$
 e^{-at-b}\frac{b}{b+y(1-e^{-t})}\,dt\,db,\qquad
 \alpha=\frac{y(1-e^{-t})}{b+y(1-e^{-t})}.
$$
Then $M=E t$, $\theta=E\alpha$, and
$$
 0<k\le M\le1/a,\qquad 0<\theta\le k/w,\qquad
 k/w\le(1+\theta)/2. \tag{4}
$$
The upper bound on $M$ follows by tilting the exponential by a decreasing weight. For the lower bound, $L(t)=J(y(1-e^{-t}))$ is log convex with $L(0)=1$. Each integrand is log convex by concavity of the positive denominator, and integration preserves log convexity by Hölder. Thus $L(t+u)\ge L(t)L(u)$. Integrating against $e^{-a(t+u)}$ gives $kM\ge k^2$.

For the remaining bounds, both $w$ and $k$ are log concave in $\log y$. In (1) set $h=\log(1-e^{-t})$ and $j=\log b$. The weight in $h<0$ is $e^h(1-e^h)^{a-1}$, and the other factors are proportional to $\exp(nj-e^j)/(e^j+y e^h)$ with $n=1,2$ respectively. These are jointly log concave in $h,j,\log y$, so the assertion follows by Prékopa's marginal theorem. Differentiating $k/w$ gives $\theta\le k/w$. For the last inequality one can write $k=\int e^{-at-b}z/(b+z)^2\,dt\,db$ by $J=-zG'$. In the probability law for $w$ this gives $k/w=E_w\alpha$ and $\theta=2E_w\alpha^2/E_w\alpha-1$, proving the bound by Jensen.

In particular
$$
 0< v\theta(c)\le\lambda=M(c)-K+v\theta(c)\le M(c)\le1/a .
$$
The following bounds will control changes across the segment.
$$
 0\le\dot\theta\le\theta(1-\theta),\qquad
 \ddot\theta\le\tfrac98\theta,\qquad
 0\le-\dot M\le\min\{\theta/a,M(1-\theta)\},\qquad
 \ddot M\le3(-\dot M). \tag{5}
$$

For the first two, differentiating the normalized integral yields
$\dot\theta=\theta+\theta^2-2E\alpha^2$. Its lower bound follows from log concavity and the upper from Jensen. Moreover $E\alpha^2$ is nondecreasing. To see this, use $h,j$ as above. Before the factor $1/(1+e^{\log y+h-j})$ the joint weight for $k$ is the product of the weight in $h$ and $\exp(j-e^j)$. Thus $h-j$ has a log concave density. Shifting by $\log y$ gives a monotone likelihood ratio in the shifted variable, preserved by the common factor $1/(1+e^{\log y+h-j})$. The square of the logistic function is increasing in that variable. Hence $\ddot\theta\le(1+2\theta)\dot\theta\le9\theta/8$.

For the moment bounds, the conditional expectations of $\alpha$ and $\alpha^2$ given $t$ are increasing in $t$. This follows by the same shift argument applied to $-j$ with shift $\log z$. Therefore
$$
 -\dot M=\operatorname{Cov}(t,\alpha)\ge0,\qquad
 \ddot M=(1+2\theta)\dot M+2\operatorname{Cov}(t,\alpha^2).
$$
The same ordering applied to $2\alpha-\alpha^2$ bounds the last covariance by $2\operatorname{Cov}(t,\alpha)$, proving the last inequality of (5). Trivially $-\dot M\le M(1-\theta)$.

For the other bound put $\eta=t/(e^t-1)$ and $\phi=E(\alpha\mid t)$. Integration by parts in $t$ gives
$$
 a M=1-E(\eta\phi),\qquad
 aE(t\phi)=E\phi+E[\eta(\partial_{\log z}\phi-\phi^2)] .
$$
Indeed the log derivative of $J(z)$ in $t$ is $-\eta\phi/t$, and the factors $t$ and $t\phi$ kill the boundary terms. As for $\theta$, $\partial_{\log z}\phi\le\phi(1-\phi)$. With $j_0=E(\eta\phi)\in[0,\theta]$ this yields
$$
 a(-\dot M)\le(1+\theta)j_0-2E(\eta\phi^2)
 \le (1+\theta)j_0-2j_0^2\le\theta .
$$
For the last step the quadratic is increasing up to $\theta$ when $\theta\le1/3$, and otherwise its unrestricted maximum $(1+\theta)^2/8$ suffices. Also $1-\theta\le aM$. In particular
$$
 \min\{\theta(c)/a,M(c)\}\le2\lambda. \tag{6}
$$
If $v\ge1/(2a)$ use $\lambda\ge v\theta(c)$. Otherwise $M(c)-\lambda=K-v\theta(c)\le v(1-\theta(c))\le M(c)/2$.

## Bounding the two error terms in (3)

Write $\theta_0=\theta(c)$, $M_0=M(c)$ and $b_0'=\dot b_v(c)$. We show for $x\ne0$ that
$$
 K\{2\delta-b_0'(e^x-1)\}+\delta^2 < \tfrac{21}4(\lambda/a)H(x). \tag{7}
$$
First, $K|b_0'|\le\lambda/a$ by (4)–(5), since the two terms in $\dot b_v$ have opposite signs, $K\le v$ and $K\le1/a$. On writing $t=|x|$, $s=|z|$ for a point on the segment, the mean of $s$ lies between the means under weights $e^{-s}$ and $e^s$ on $[0,t]$, by $0\le\theta\le1$ and likelihood ratio ordering. Thus
$$
 |2\langle z\rangle_x-x|\le t^2/6 .
$$
Indeed the upper extreme for $\langle s\rangle_x$ is $t-1+t/(e^t-1)=H(-t)/(1-e^{-t})$, at most $t/2+t^2/12$ by multiplying through by $e^t-1$ and expanding in powers. The lower extreme follows by reflection.

### To the right of the pivot

For $z\ge0$, $\theta(c e^z)\le\theta_0 e^z$. Thus
$$
 K\ddot b_v(c e^z)\le(3+9/8)(\lambda/a)e^z .
$$
Taylor's formula with integral remainder bounds $K(b_v(c e^z)-b_v(c)-b_0'z)$ above by $(33/8)(\lambda/a)H(z)$. Since the weight is decreasing and $H$ has a positive power series starting at degree two, $\langle H(z)\rangle_x\le H(x)/3$ by comparison with uniform averaging. The linear term after averaging and subtracting $K b_0'(e^x-1)$ costs at most $(\lambda/a)(x^2/6+H(x))\le(4/3)(\lambda/a)H(x)$.

For the square, $M_0-M(c e^z)$ is at most $\min\{\theta_0/a,M_0\}(e^z-1)$ by (5), and $v(\theta(c e^z)-\theta_0)\le v\theta_0(e^z-1)$. These changes enter with opposite signs. By (6) and comparison with the uniform mean, $|\delta|\le2\lambda H(x)/x$. To bound the square of the mean change in $M$, multiply its bound $2\lambda H(x)/x$ by $x/(4a)$, since $|\dot M|\le1/(2a)$ and the mean distance is at most $x/2$. For $v\theta$ multiply its mean change bound $\lambda H(x)/x$ by $\min(x,1)/a$. Indeed for $x\le1$ use $H(x)\le x^2$ and $\lambda\le1/a$. For $x>1$ the weighted mean of $v\theta$ is bounded by its mean on the entire positive half-line since $\theta$ increases. That mean equals $vK/w(c)=K$, integrating $-\dot k$ and $-\dot w$ and using their primitives' zero limits at infinity. Thus $\delta^2\le(\lambda/a)H(x)$ by the opposite signs. The total coefficient $(33/8)(2/3)+4/3+1=61/12$ is below $21/4$.

### To the left of the pivot

Here $x=-t$. For every $s\ge0$,
$$
 K|\dot M(c e^{-s})|\le \frac K a\min(\theta_0,1/2)\le\frac{3\lambda}{4a}.
$$
Indeed $K/v\le(1+\theta_0)/2$ by (4), and $(1+\theta_0)\min(\theta_0,1/2)\le3\theta_0/2$. For a sharper second derivative, recall that the covariance argument gave $\ddot M\le(3-2\theta)|\dot M|$. With $q=\theta(c e^{-s})\le\theta_0$,
$$
 K\ddot M(c e^{-s})\le \frac{v}{a}\frac{1+\theta_0}{2}(3-2q)q
 \le\frac{25}{16}\frac{\lambda}{a}.
$$
Indeed $(1+\theta_0)q\le(1+q)\theta_0$ and $(1+q)(3-2q)/2\le25/16$. Hence $K\ddot b_v(c e^{-s})\le(43/16)\lambda/a$.
The increase in $M$ going left is at most $\min(\theta_0/a,M_0)s$. For the second bound use $-\dot M\le a M^2$ by (5) and $1-\theta\le a M$, integrate the derivative of $1/M$, then use $aM(c e^{-s})\le1$. The decrease in $v\theta$ is at most $\lambda s$. Thus $|\delta|\le 2\lambda\langle s\rangle_x$ and also $|\delta|\le1/a$ by the opposite signs and (4).

For every $t>0$ the mean change in $M$ is bounded by both $2\lambda\langle s\rangle_x$ and $\langle s\rangle_x/(2a)$, the latter from (5). The change in $v\theta$ is bounded by $\lambda\langle s\rangle_x$. Hence $\delta^2\le(\lambda/a)\langle s\rangle_x^2$.

For $t\ge1$, drop the negative changes separately in $2\delta+b_0'(1-e^{-t})$. After multiplication by $K$ the result is bounded above by $(\lambda/a)[(3/2)\langle s\rangle_x+1-e^{-t}]$. The square costs at most $(\lambda/a)\min(2\langle s\rangle_x,\langle s\rangle_x^2)$. Put $m_t=H(-t)/(1-e^{-t})$, the upper extreme of the mean. The total after dividing by $(\lambda/a)H(-t)$ is bounded by
$$
 \frac{3/2+\min(2,m_t)}{1-e^{-t}}+\frac1{m_t}.
$$
The function $m_t$ increases, $m_1>4/7$ and $m_{3/2}<1$. For $m_t\le1$ replace $1/(1-e^{-t})$ by $8/5$, then take the maximum at the endpoints of $[4/7,1]$ by convexity. For $m_t\ge1$ use $t>3/2$ and the upper bound $13/10$ for the same reciprocal. On $[1,2]$ check the endpoints by convexity and above 2 use decrease. All bounds are strictly below $21/4$.

For $0<t\le1$, $\langle s\rangle_x\le7t/12$ and $\langle s^2\rangle_x\le(21/50)t^2$. The second follows by comparing $s/t$ to density proportional to $e^u$ on $[0,1]$, whose second moment is $(e-2)/(e-1)<21/50$. Taylor's remainder in the linear part of (7) costs at most $(43/16)(21/50)(\lambda/a)t^2$. Since $2\langle z\rangle_x-x\le0$, only the negative part of $K b_0'$ can raise the linear error. This costs at most $(3/4)(\lambda/a)(t^2/6+H(-t))$. Since $H(-t)\ge t^2/e$ by the integral remainder, the total coefficient is at most
$$
 e\left(\frac{43}{16}\frac{21}{50}+\frac18+\frac{49}{144}\right)+\frac34<21/4.
$$

This proves (7). Since $\lambda>0$, (3) proves $\mathcal D>0$ for every $x\ne0$ when $a\ge21/4$.

## Returning to the likelihood

The [interval interpolation theorem](2026-12-13-dgamma-curvature.md#from-points-to-all-intervals) now gives strict negative profile curvature at every stationary point in this range. In fact the argument works for every direction with unit shape speed and positive relative rate speed at a joint stationary point with an occupied bounded cell strictly inside the positive half-line. For the unit grid the maximizing direction has positive relative rate speed and the inner log-rate curvature is strictly negative by [TASK-243](2026-11-25-dgamma-math-report.md#model-and-rate-profile). The full Hessian at stationarity is consequently negative definite. A continuous score with strictly negative derivative at each zero has at most one zero on the indicated interval.

### Small shapes when every count is positive

Use the original latent variable $Y$ and rate $r$ in this section. Write $m=a/r$, $d(t)=t-1-\log t$ and $\Delta(a)=\log a-\psi(a)$. At rate stationarity,
$$
 m\ge1/\log 2 .
$$
Indeed for any positive cell $j$ the log-rate score has the sign of the upper endpoint log-coordinate density minus the lower one, hence the sign of $a\log(1+1/j)-r$. They cannot all be negative. At joint stationarity,
$$
 E_w E_j d(Y/m)=\Delta(a)<1/(2a)+1/(12a^2),
$$
where $E_w$ averages over observed cells and $E_j$ conditions on a cell. The identity is the [shape score](2026-11-25-dgamma-math-report.md#shape-score-and-a-sufficient-sample-condition). For the bound, the digamma integral gives $\Delta(a)=\int_0^\infty e^{-at}[(1-e^{-t})^{-1}-1/t]\,dt$, also obtained by integrating the trigamma series in $a$ from infinity. The bracket is less than $1/2+t/12$, by multiplying through by $t(e^t-1)$ and expanding.

Use the [within-cell trace criterion](2026-11-25-dgamma2-math-report.md#score-cutoff-and-trace-bound) in statistics $Z=\log Y-Y/m$ and $X=Y/m$, frozen at this candidate. It suffices that
$$
 2a^2 E_w\operatorname{Var}_j(Z)+a E_w\operatorname{Var}_j(X)<1.
$$
Indeed the full covariance is diagonal with entries $\psi'(a)-1/a>1/(2a^2)$ and $1/a$. A within-cell covariance with standardized trace below one is strictly dominated by it. For $0<a<1$ both statistics have range at most one on each positive cell by the derivative bounds, so the range-squared over four bound suffices.

For $a\ge1$ the conditional densities of both $Y$ and $\log Y$ are log concave. On an interval of length $L$ with smooth strictly positive log concave density $p$ up to the endpoints,
$$
 \operatorname{Var}_p(h)\le (L/\pi)^2 E_p[(h')^2].
$$
For completeness take $h$ centered and $U$ the primitive of $hp$ vanishing at both ends. With $g=U/\sqrt p$, integration by parts gives
$$
 E_p h^2=\int U'^2/p
 =\int [(g')^2+((\log p)'^2/4-(\log p)''/2)g^2]
 \ge (\pi/L)^2\int U^2/p
$$
by the Dirichlet Wirtinger inequality. Apply Cauchy–Schwarz to $E_p h^2=-\int h'U$ to conclude.

In $Y$ coordinates this yields $\pi^2\operatorname{Var}_j(X)\le 1/m^2$. In $\log Y$ coordinates the derivative of $Z$ is $1-Y/m$. Use
$$
 (1-t)^2\le2\max(1,t)d(t)
$$
by integrating $(u-1)/u$ between 1 and $t$. With $L_j=\log(1+1/j)$ we have
$$
 \pi^2\operatorname{Var}_j(Z)
 \le 2L_j^2\max(1,(j+1)/m)\,E_j d(Y/m)
 \le 4(\log 2)^3 E_j d(Y/m).
$$
Here $(j+1)L_j^2$ decreases for real $j\ge1$ since $L_j<2/j$. Thus for $1\le a\le21/4$ the trace is bounded above by
$$
 \frac{2(\log 2)^3(2a+1/3)+a(\log 2)^2}{\pi^2}<1 ,
$$
where $\log 2<0.694$ and $\pi>3.14$ suffice.

The [two score tails](2026-11-25-dgamma-math-report.md#shape-score-and-a-sufficient-sample-condition) now imply exactly one root for range at least two and positive counts. Constant and adjacent samples continue to have the unattained limits in the [dossier](../../../univariateML-cpp/include/cppunivariate/distributions/dgamma/README.md#details).

### Allowing zeros

Suppose $\bar k\ge2$ and the fraction $w_0$ of zero counts is at most $1/4$. Then $m>\bar k\ge2$ at the profiled rate. In the zero cell use [TASK-278's variance bound](2026-11-25-dgamma2-math-report.md#zero-cell-variance) $\operatorname{Var}_0(Z)\le1/a^2$, and $\operatorname{Var}_0(X)\le1/(4m^2)$ by range. For $a<1$ the trace is at most
$$
 2w_0+(1-w_0)/2+1/16<1
$$
using the same positive-cell range argument.

For $1\le a\le21/4$, positive cells now satisfy $L_j^2\max(1,(j+1)/m)\le(\log 2)^2$. The zero cell uses at least $w_0 d(1/2)>0.19w_0$ of the deviance average when $w_0>0$. Thus at a stationary point the trace is at most
$$
 2w_0+\frac{a w_0}{16}
 +\frac{(\log 2)^2(2a+1/3-4a^2\cdot0.19w_0)+a/4}{\pi^2}.
$$
Here the positive-cell rate term was bounded without its factor $1-w_0$. The display is increasing in $w_0$ and $a$ on this rectangle, as is seen by differentiation. Its upper corner gives less than one, even with $0.694$ and $3.14$ in place of $\log 2$ and $\pi$. This proves uniqueness by the same crossing argument.

## Scope for other samples

The [finite candidate list and separated two-cell result](2026-11-27-uniq-discrete-math-report.md#dgamma-held-all-free) and the earlier sample-dependent trace and interval checks remain available. For example, when testing negative curvature at all stationary points, one can cap the earlier shape cutoff at $21/4$ for the trace test. Above it only the stationary sign is asserted. The proof gives no assertion of concavity everywhere, no floating-point sign guarantee and no new fitter behavior.

The [stationary vertex argument](2026-11-25-dgamma2-math-report.md#flat-valleys-and-the-sign-test) further localizes the remaining question. If a profile valley exists, there must be a strictly positive curvature example at a stationary histogram supported on **zero and at most two positive counts**. Indeed a flat valley can be perturbed to strict positive curvature, then a vertex selected at those parameters. Vertices with no zero cell have just been excluded. Such a witness would have shape below $21/4$ and either mean below two or zero fraction above a quarter. It suffices to exclude those vertices to establish strict unimodality for all attained samples. A positive curvature vertex alone would establish a valley, leaving equality of competing heights to be decided separately.

### Eliminating the zero-cell weight

For the remaining vertex problem set the pivot equal to the scaled zero-cell boundary $c=r$, so the directional score $s$ with $v=w(r)$ has zero mean in that cell. Use the scaled $y$ again. Let $t_0=p(r)/F(r)$ and write $S_j=E_j s$, $D_j=E_j(y-a)$ in cells $[jr,(j+1)r)$. At fixed $a,r$, choose weights $\pi_j$ normalized on the one or two positive cells. Feasibility with a positive zero fraction is exactly
$$
 \sum_j\pi_j S_j=0,\qquad h=\sum_j\pi_j D_j>0,\qquad
 w_0=h/(t_0+h).
$$
Indeed the log-rate score in the zero cell is $t_0$ and these equations give both score balances. Above $r$ the score $s$ changes sign exactly once, from positive to negative. With two strictly occupied positive cells $i<j$ one must have $S_i>0>S_j$ and $\pi_i=-S_j/(S_i-S_j)$. With just one positive cell its $S_j$ must vanish.

In a direction with relative rate speed $v+u$ and shape speed one, divide stationary curvature by $1-w_0$. The resulting quadratic in $u$ is
$$
 Q(u)=\sum_j\pi_j\operatorname{Var}_j(s-u(y-a))
 -[\psi'(a)-2(v+u)+a(v+u)^2]
 +h[\mu+2(K-v)u+(a-r-1-t_0)u^2].
$$
To verify the last term, differentiate the zero-cell CDF twice as for (2), now with $v+u$. Its log derivative is $t_0 u$, and its second log derivative is $t_0$ times the bracket since $\dot w(r)=-K$ and $\mu=-v^2-Tw(r)$. The leading coefficient $Q_2$ is strictly negative by the inner rate result. For $Q=Q_0+Q_1u+Q_2u^2$, excluding strictly positive curvature therefore reduces to $4Q_0 Q_2\ge Q_1^2$ on these feasible pairs or singletons. The [full proof](2026-12-13-dgamma-uniqueness.md#conclusion) now implies strict inequality for these vertices.

## Checks

[gamma_kernel.py](2026-12-13-curvature/gamma_kernel.py) verifies the final rational constant bounds and compares (3), evaluated by integrating (1), against the earlier CDF quadrature. Run with Python 3, NumPy and SciPy. For shapes $1/4,1,3,21/4,8,20$ and all 600 ordered distinct pairs from $\log(y/a),\log(c/a)\in\{-3,-2.75,\ldots,3\}$ per shape, the largest relative discrepancy was below $5\cdot10^{-10}$. The script also compares the zero-cell quadratic with direct CDF derivatives at the same 150 shape and pivot pairs for $u=-1,0,1$. These numerical cross-checks do not enter the proof.
