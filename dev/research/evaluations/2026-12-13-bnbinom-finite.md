# Finitely many all-free beta-negative-binomial stationary points

**Theorem (computer-assisted).** For every nonempty finite sample of nonnegative integers, the all-free beta negative binomial has only finitely many stationary parameter triples. This includes saddles, both labels under size–beta exchange, and roots below the best boundary height. No transcendence conjecture is required. The [checker](2026-12-13-bnbinom-finite-data/check.py) certifies universal inequalities, independently of any histogram.

Consequently for a positive count, compare the **finite** list of canonical stationary heights with the best face height $F$. Keep all finite points attaining the greatest of these heights, including any at equality with $F$. Count one label per diagonal winner and two per other winner by [identification and the face analysis](2026-11-25-bnbinom-math-report.md). An empty list of winners means escape. All zeros have no stationary point or finite fit, as increasing alpha strictly increases the mass at zero. This advances [#80](https://github.com/JonasMoss/univariateML/issues/80). The [subsequent scalar search](2026-12-13-bnbinom-search.md) gives effective bounds, complete counts on two histograms and a global tie for real weights. General repeated-root isolation, exact height comparisons and global ties between different laws on integer samples remain open.

See the [proof review and separate local certificates](2026-12-13-bnbinom-review.md).

## Reduction to a mixed derivative

Write $a=\alpha$, $r=\mathrm{size}$, $b=\beta$, $u=a+r$, $v=a+b$, $C=a+r+b$. Let $X$ have the empirical distribution with mean $m>0$ and variance $V$. Write $\psi$ for digamma, $P=\psi'$ for trigamma and
$$
 R(s)=E[\psi(s+X)-\psi(s)]=\sum_{j\ge0}\frac{\Pr(X>j)}{s+j}.
$$
By the [score formulas](2026-12-13-bnbinom-swap.md#scores-and-labels), the stationary equations are equivalent to
$$
 R(r)=\psi(v)-\psi(a),\quad R(b)=\psi(u)-\psi(a),\quad
 E\psi(C+X)=\psi(u)+\psi(v)-\psi(a). \tag{1}
$$
At **every** such point we prove the following inequality. In the ordering $r\le b$, the last two equations of (1) alone suffice.
$$
 P(a)\,E P(C+X)>P(u)P(v). \tag{2}
$$
In particular the first of the [two exceptional equalities](2026-12-13-bnbinom-swap.md#all-free-and-a-finiteness-test) is impossible.

Let $L(r,b)$ be the mean log likelihood after optimizing $a$. The scalar score theorem and its strict derivative at a root give a unique analytic optimizing $a$ everywhere. With $H=E P(C+X)$, implicit differentiation gives
$$
 L_{rb}=\frac{P(u)P(v)-P(a)H}{P(a)+H-P(u)-P(v)}<0
$$
at stationary points, since the denominator is minus the conditional alpha curvature. This sign is needed only at the roots.

The next section proves compactness of the entire stationary set. If infinite, project to the labeled $(r,b)$ plane and choose an accumulation point of greatest $r$. It is itself stationary. If $L_{bb}=0$ there, the Hessian determinant is $-L_{rb}^2<0$, so the point is isolated by the inverse function theorem. Otherwise $L_b=0$ locally gives an analytic graph over $r$. On this graph $L_r$ vanishes at a sequence of distinct abscissas converging to the chosen one, hence throughout a neighborhood. This produces accumulation points with greater $r$, again impossible. The argument works across the diagonal because both labels are retained.

## Compactness of the stationary set

Order $r\le b$ by symmetry. The basic bounds $1/x<P(x)\le1/x+1/x^2$ follow by integral comparison. Write $w=\Pr(X>0)>0$.

**Vanishing shapes.** Suppose $r\to0$ along roots. If $b\to\infty$, then
$$
 r/(a+r)\le R(b)\le m/b,\qquad
 w/r\le R(r)\le 1/a+\log(1+b/a).
$$
The first gives $a\ge r(b/m-1)$. Multiplying the second by $r$ now gives a contradiction. Otherwise pass to a subsequence with $b$ bounded. The second inequality forces $a\to0$ and $a=O(r)$ since $a\log(1+b/a)\to0$. The first term of the trigamma series gives
$$
 \frac{r}{a(a+r)}\le R(b)\le m/b .
$$
Thus $r/a$ is bounded above as $b\ge r$, and so is $b/a$. Take positive limits $r/a\to k$, $b/a\to l$. Multiplying (1) by $a$ and using $\psi(x)=-1/x+O(1)$ near zero gives
$$
 w=kl/(1+l)=kl/(1+k),\qquad
 (1-w)/(1+k+l)=1/(1+k)+1/(1+l)-1 .
$$
The first says $k=l$ and $w=k^2/(1+k)$. The second would then require $k^2=0$. This excludes every route to $r=0$. For bounded $b$ and $r$ bounded below, the first equation of (1) bounds $a$ away from zero and infinity.

**Diverging shapes.** It remains to exclude $b\to\infty$. Then $a\ge r(b/m-1)\to\infty$, and
$$
 r/(a+r)\le R(b)\le (r/a)(1+1/a),\qquad bR(b)\to m.
$$
Hence $\lambda=rb/a\to m$. Put $s=1/r$, $t=1/b$, with $s$ bounded and $t\to0$. These and $\lambda$ are independent smooth coordinates inside. Omitting the constant $-E\log(X!)$, the mean log likelihood is
$$
 \ell=-\lambda\int_0^1\int_0^1
 \frac{K(\lambda st/D)}{D}\,dx\,dy
 +E\sum_{j<X}\log\frac{\lambda(1+js)(1+jt)}
 {1+\lambda(s+t+jst)},\quad D=1+\lambda(tx+sy),
 \qquad K(z)=P(1/z)/z.
$$
Indeed integrate the trigamma over the rectangle $[0,r]\times[0,b]$ for $\log p_0$ and use the consecutive mass ratios. The representation
$$
 K(z)=\int_0^\infty e^{-q}\frac{zq}{1-e^{-zq}}\,dq
$$
extends smoothly to $z=0$, with $K(0)=1$, $K'(0)=1/2$. For each finite derivative order the kernel $y/(1-e^{-y})$ and its derivatives grow at most linearly on the nonnegative axis, so differentiation under the integral is justified. The expansion and its differentiated forms are therefore uniform near each finite boundary point with $\lambda>0$.

Pass to a limit $s\to s_0$. If $s_0>0$, the restriction to $t=0$ is NB with size $r_0=1/s_0$ and mean $\lambda$. Stationarity in $s$ gives $R(r_0)=\log(1+m/r_0)$. On the other hand differentiating the display at $t=0$, $\lambda=m$, gives
$$
 \ell_t=\frac{V-m-m^2s_0}{2(1+ms_0)} .
$$
The integral contributes $m^2(1-s_0)/(2(1+ms_0))$. Vanishing forces $s_0$ rational, so the NB equation equates a positive rational to the logarithm of a rational greater than one. This is impossible by [irrationality of nonzero rational exponentials](2026-11-25-bnbinom-math-report.md#faces-and-the-finite-versus-face-test).

If $s_0=0$, set $h=s+t$, $\theta=s/h$. The [Poisson expansion](2026-11-25-bnbinom-math-report.md#faces-and-the-finite-versus-face-test) in the notation above is
$$
 \ell=m\log\lambda-\lambda+\tfrac h2((\lambda-m)^2+V-m)
       +h^2 Q_\lambda(\theta,1-\theta)+O(h^3).
$$
Use the smooth representation above for Taylor expansions of the derivatives as well. Stationarity in $\lambda$ gives $\lambda-m=O(h)$, and stationarity in $h$ at fixed $\theta,\lambda$ first gives $V=m$. In that case, writing $f_3=E[X(X-1)(X-2)]$,
$$
 Q_m(x,y)=\left((m^3-f_3)/6-m^2/4\right)(x^2+y^2)-m^2xy/2
 \le -m^2/12
$$
on $x+y=1$, $x,y\ge0$, since $m(f_3+m^2)\ge m^4$ by Cauchy–Schwarz. Now $\ell_h=2h Q_m(\theta,1-\theta)+O(h^2)<0$ uniformly, a contradiction. Thus the closed-in-domain stationary set stays in a compact positive box.

## Proof of the strict trigamma inequality

In (1) choose the labels with $0<r\le b$. Only the last two equations are used in this part. Set
$$
 f(x)=1/P(x),\quad p=f',\quad q=p^2-ff'',\quad
 M=\frac{f(u)f(v)-f(a)f(C)}{rb}.
$$
We will use
$$
 0<f''(x)<1/(4x^3),\quad f'''(x)<0,\qquad
 q(x)>1-\frac{1}{2(x-1/2)^2},\quad f(x)<x-0.45 \quad(x\ge4.5).
 \tag{3}
$$
The first two inequalities hold for **all** $x>0$. The last two require $x\ge4.5$. See the polynomial verification below. We use $f(0)=p(0)=0$, $f''(0)=2$, $f(x)=x-1/2+O(1/x)$ at infinity. Thus $0<p<1$, $x-1/2<f(x)<x$, and integration of (3) gives
$$
 p(x)\ge1-1/(8x^2),\qquad f(x)\le x-1/2+1/(8x).
$$
Also $f(x)/x$ increases by convexity and $f(x)/x^2$ decreases by the trigamma series. The ratio $f(x+r)/f(x)$ decreases in $x$ by log convexity of $P$ from its Laplace integral.

Write $d(x,h)=(f(x+h)-f(x))/h$ and $e(a,r,b)=(d(a+b,r)-d(a,r))/b$, continuously at zero increments. Then
$$
 M=d(a,r)d(a,b)-f(a)e(a,r,b).
$$
Each $d$ increases in both arguments and $e$ decreases in all three, by averaging $p$ and $f''$ respectively. This supplies a lower bound on $M$ over any box using lower corners for $d,e$ and the upper endpoint for the subtracted factor $f(a)$.

### Small alpha

Suppose $a\le1$. Put $\mu(x,h)=(\psi(x+h)-\psi(x))/h$ with continuous value $P(x)$ at zero. By (1),
$$
 E[\psi(C+X)-\psi(b+X)]=\psi(v)-\psi(b).
$$
The ratio $P(z)/(\psi(z)-\psi(z-u))$ increases for $z>u$, since $P(z-y)/P(z)$ decreases for each $0<y<u$ by log convexity. Applying this at $z=C+X$ gives
$$
 H\ge P(C)\frac{\psi(v)-\psi(b)}{\psi(C)-\psi(b)}.
$$
After clearing denominators, using $\mu(v,r)\le(P(v)+P(C))/2$ by convexity, it suffices to show
$$
 M > \frac{f(a)/a}{b\mu(b,a)}\,\frac{1+f(C)/f(v)}2. \tag{4}
$$
Here $b\mu(b,a)$ decreases in both $a$ and $b$ and is at least 1. The $a$ direction follows by averaging $P$. For $b$, integrate $(1-e^{-ay})/[a(1-e^{-y})]$ against the exponential law of rate $b$. The integrand increases weakly in $y$ for $a\le1$ by concavity of $x^a$ on $[0,1]$, with limit 1 at zero. These monotonicities and those following (3) give the box test `chord` for $1/2048\le a\le1$, $0\le r\le b\le64$. In particular $f(C)/f(v)$ uses the smallest $v$ and largest $r$.

For $b\ge64$ in this alpha range, $d(a,b)\ge1-1/128$, $e\le1/64$ and $f(C)/f(v)\le1+r/(b-1/2)$. For $r\le12$ bound $d(a,r)$ below by $p(a)$ and $r/(b-1/2)$ above by $12/63.5$. Otherwise use $d(a,12)$ and $64/63.5$. The one-dimensional check `chord_tail` verifies the resulting bounds.

For $a\le1/2048$ use $f(a)\le a^2$, $e\le2$ and $b\mu(b,a)\ge\max(1,1/v)$ by the first digamma difference term.

* If $b\le1/16$, then $p(x)\ge2x/(1+2x^2)^2\ge1.8x$ up to $x=v$, by the first trigamma derivative term and $P(x)\le x^{-2}+2$. Thus $M\ge0.81(2a+r)(2a+b)-2a^2$. Since $f(C)/f(v)\le(C/v)^2$, the right side of (4) is at most $a(v+1.5r)$, strictly smaller.
* If $b\ge1/16$, put $j=\min(1,b)$. Then $d(a,b)\ge f(b)/b>0.6j$ by $f(1)>0.6$, and $\min(1,v)\le(129/128)j$. For $r\le1/256$, $d(a,r)\ge p(a)>1.99a$ and $C/v\le17/16$. Thus the lower bound $1.99a\cdot0.6j-2a^2$ beats $a(129/128)j(1+(17/16)^2)/2$. For $r\ge1/256$ use $d(a,r)\ge r/(1+r)\ge1/257$ and $C/v\le2$, so $0.6j/257-2a^2>2.5a(129/128)j$.

### Bounded larger numerator shape

Suppose $a\ge1$, $b\le7/2$. Put $Y=R(C)$, $Z=R(b)$. In the finite sum for $Y$, normalize the weights $\Pr(X>j)/(C+j)$ to sum to one. Under these weights the mean of $(C+j)/(b+j)$ is $Z/Y$. Concavity of $z\mapsto1-1/z$ gives
$$
 P(C)-H\le Y(1-Y/Z)/u .
$$
By (1), $Y=\psi(u)+\psi(v)-\psi(a)-\psi(C)$ and $1-Y/Z=\mu(v,r)/\mu(a,r)$. Thus it suffices to verify
$$
 M > \frac{Y}{rb}\,\frac{f(C)f(v)f(u)}u\,\frac{\mu(v,r)}{\mu(a,r)}. \tag{5}
$$

Here are the normalized factors used in `moment`. Put $d_0=a-1/2$, $V_0=v-1/2$, $C_0=C-1/2$, $N(x)=\log(1+x)/x$ with $N(0)=1$, and
$$
 x=\frac{rb}{d_0 C_0},\quad W=\frac{Y}{\log(1+x)},\quad
 B(z,h)=\frac{(z-1/2)\mu(z,h)}{N(h/(z-1/2))}.
$$
Use continuous limits at zero increments. The right side of (5) equals
$$
 W N(x)\frac{f(C)}{C_0}\frac{f(v)}{V_0}\frac{f(u)}u
 \frac{B(v,r)}{B(a,r)}\frac{N(r/V_0)}{N(r/d_0)} .
$$
The factors are enclosed separately on $1\le a\le64$ as follows.

* $W$ and $B$ increase in each argument ($a,r,b$ for $W$). For $k=1,2$ the ratio $z^k|\psi^{(k)}(z+1/2)|$ increases to 1 for $z>0$, by scaling the Laplace integral to integrate $e^{-y}y^{k-1}$ times $(y/2z)/\sinh(y/2z)$. The factor $B$ is the ratio of the integrals of $P(z+1/2)$ and $1/z$ on a translated interval of length $h$ starting at the first argument minus $1/2$. Likewise $W$ is the ratio of the integrals of $-P'(z+1/2)$ and $1/z^2$ for $z=d_0+i+j$, $0\le i\le r$, $0\le j\le b$. For a positive denominator function $g$ and increasing ratio $h/g$, the ratio of integrals on a sliding interval increases as either endpoint increases, by taking weighted means. Apply this twice for the rectangle, integrating the variable whose length is being varied last. This proves the asserted monotonicities including the limits.
* $N$ decreases and $x$ increases in $r,b$ and decreases in $a$. The ratio $N(r/V_0)/N(r/d_0)$ increases with $r,b$ and decreases with $a$, since $-zN'(z)/N(z)=1-z/((1+z)\log(1+z))$ is nonnegative and increasing. The factor $f(z)/(z-1/2)$ decreases because $p<1$ and $f(z)>z-1/2$.

For $a\ge64$ dispense with the moment bound and use $P(C)-H\le Y/C$. We have $Y\le rb/(d_0 C_0)$ since $W,N\le1$. By (3),
$$
 M\ge(1-1/(8a^2))^2-1/(4a^2)\ge1-1/(2a^2).
$$
The sufficient right side $Y f(C)f(u)f(v)/(rbC)$ is bounded above by
$$
 \frac{C_0}{C}\,(1+49/(4d_0^2))(1+1/(8d_0^2))^3
 \le (1-1/(2(a+7)))(1+14/a^2)<1-1/(2a^2).
$$
Indeed $(u-1/2)V_0=d_0 C_0+rb$ and $d_0\ge127a/128$.

### Large numerator shape

Suppose $a\ge1$ and $b\ge7/2$. We compare two curves in digamma coordinates. For $t>0$ and $y>0$ define $z>t$ by $\psi(z)=\psi(t)+y$, write $w=z-t$ and set
$$
 h_t(y)=f(t)/f(z),\qquad g_t(y)=\psi(w)-\psi(t).
$$
Let $y_0=\psi(v)-\psi(a)$ and $\eta=\psi(C+X)-\psi(u)$. By (1),
$$
 E\eta=y_0,\qquad E g_u(\eta)=g_a(y_0),\qquad E h_u(\eta)=f(u)H.
$$
Our target is $E h_u(\eta)>h_a(y_0)$. Set $c=89/500$ and $\kappa=c(1-e^{-y_0})^2$. We prove that $h_t(y_0)+\kappa g_t(y_0)$ increases strictly from $t=a$ to $t=u$, while $h_u+\kappa g_u$ is convex throughout the range $y\ge\psi(C)-\psi(u)$. Jensen's inequality then gives the target because the $g$ terms cancel.

**Variation with $t$.** Differentiating at fixed $y$ gives
$$
 \partial_t h_t=\frac{p(t)-p(z)}{f(z)},\qquad
 \partial_t g_t=\frac{f(z)-f(t)-f(w)}{f(t)f(w)}>0
$$
by strict convexity of $f$ with $f(0)=0$. Since $p<1$, $y=\int_t^{t+w}1/f(x)\,dx\ge\log(1+w/f(t))$. It suffices to prove, for $t\ge1$ and $w>0$,
$$
 \frac{(p(t+w)-p(t)) f(t) f(w)}{(f(t+w)-f(t)-f(w)) f(t+w)}
 \left(\frac{w+f(t)}w\right)^2 < c . \tag{6}
$$

On $1\le t\le8$, $0\le w\le1024$ the check `curvature` bounds the difference of $p$ by its value at the smallest $t$ and largest $w$ since $f''$ decreases, or by $w f''(t)$. The gap $f(t+w)-f(t)-f(w)$ increases in each variable. At the zero edge use the latter derivative bound, $f(w)\le w^2$ and gap at least $w(p(t)-f(w)/w)$. For $w\ge1024$ in the same $t$ range, bound $p(t+w)$ by 1, $f(w)/f(t+w)$ by 1 and the gap below by its value at $w=1024$. The checker subdivides $t$ in steps of $1/1024$ for this tail.

For $t\ge8$ and $w\le1$ use the zero-edge bounds, $p(t)>0.99$, $f(1)<0.61$ and $f(t+w)\ge f(t)$. The left side is at most $(1+t)^2/(4t^3\cdot0.38)<c$. For $w\ge1$ the gap exceeds $0.38$ by its value at $(8,1)$. Use $f(w)\le w$, $f(t+w)\ge t+w-1/2\ge f(t)+w-1/(8t)$ and
$$
 p(t+w)-p(t)\le\min(w/(4t^3),1/(8t^2)).
$$
In particular $(t+w)/f(t+w)\le18/17$. Splitting the factor $1+t/w$ and using the two bounds respectively on $t/w$ and 1 gives at most $(18/17)(1/4+1/8)/(0.38t)<c$.

**Convexity in $y$.** Now $t=u$, $w\ge b$, $z=u+w$. Differentiation yields
$$
 h_u''=h_u q(z),\qquad
 g_u''=\frac{f(z)}{f(w)^2}\left(p(z)f(w)-p(w)f(z)\right).
$$
As $p$ increases and is below 1, $p(w)f(z)-p(z)f(w)\le u$. Thus it suffices to have
$$
 \frac{f(u)}u q(z)\left(\frac{f(w)}{f(z)}\right)^2>\kappa.
$$
Here $1-e^{-y_0}\le b/(a+b-1/2)$ by integrating $P(x)<1/(x-1/2)$. Also $f(w)/f(z)\ge(w-1/2)/(u+w-0.45)\ge(b-1/2)/(u+b-0.45)$. By (3) it remains to bound
$$
 (1-1/(2u))\,q(z)\left(\frac{(b-1/2)(a+b-1/2)}{b(u+b-0.45)}\right)^2
$$
below by $c$. For $1\le u\le2$ use $q(z)>31/32$, $1-1/(2u)\ge1/2$ and the fraction at least $(b^2-1/4)/(b(b+1.55))$. For $2\le u\le a+b$, $q(z)>0.98$ and $(1-1/(2u))/(u+b-0.45)^2$ takes its minimum at an endpoint by differentiation. At 2 the previous estimate suffices. At $a+b$ the fraction increases with $a$ and is at least $(b^2-1/4)/(b(2b+0.55))$. Both rational lower bounds increase in $b$. The last endpoint thus gives at least $0.98(1-1/9)(12/(3.5\cdot7.55))^2>0.179>c$. This completes (2).

## Polynomial verification and reproduction

For $k=1,\dots,4$, the checker shifts $|\psi^{(k)}(x)|$ by four, adding $k!\sum_{j=0}^3(x+j)^{-k-1}$. For the shifted term use
$$
 \sum_{i=0,1,2,4,6,8} c_i\frac{(k+i-1)!}{i!}(x+4)^{-k-i},
 \qquad (c_0,c_1,c_2,c_4,c_6,c_8,c_{10})
 =(1,1/2,1/6,-1/30,1/42,-1/30,5/66)
$$
as a lower bound and include the $i=10$ term for an upper bound. Indeed in the Laplace integral expand
$y/(1-e^{-y})=1+y/2+2\sum_{n\ge1} y^2/(y^2+4\pi^2 n^2)$
by the partial fractions of coth. The finite geometric remainder in each summand has the sign of the first omitted term and is bounded by it. Integrating against $y^{k-1}e^{-(x+4)y}$ gives the stated bounds.

With $L=-P'$, $R_2=P''$, $S=-P'''$, the numerators of $f''$, $-f'''$ and $q$ with denominators $P^3,P^4,P^4$ are $2L^2-PR_2$, $6PLR_2-6L^3-P^2 S$ and $PR_2-L^2$. Substitute the unfavorable bounds after clearing the positive denominators in (3). Each resulting polynomial is nonzero with nonnegative coefficients in $x$, or in $x-4.5$ for the last two bounds with positive constant term. The checker verifies this with rational arithmetic.

Run with `python-flint==0.9.0` and assertions enabled.

~~~sh
nice -n 10 python3 dev/research/evaluations/2026-12-13-bnbinom-finite-data/check.py
~~~

The interval checks use exact rational endpoints and 128-bit Arb balls. A subbox is accepted only on strict separation. The three recursive covers accepted 5890, 7473 and 10406 boxes respectively, in addition to the polynomial, endpoint and one-dimensional tail checks. These are written and computer-assisted results. There is no Lean formalization here.
