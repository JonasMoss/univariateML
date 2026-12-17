# Discretized gamma uniqueness, including arbitrary zero counts

**Theorem (computer-assisted written proof).** Let a nonempty finite histogram of nonnegative integers have range at least two. Fit shape and rate, both strictly positive, by the gamma probabilities of the unit intervals $[j,j+1)$. There is exactly one joint stationary point. It has negative definite log likelihood Hessian and is the unique global maximum. The profile obtained by optimizing the rate increases strictly up to its optimum and decreases strictly thereafter. The weights may be arbitrary nonnegative reals of total mass one, with the range taken over occupied cells.

Constant samples and samples on two adjacent integers have no finite fit by the [existing boundary analysis](../../../univariateML-cpp/include/cppunivariate/distributions/dgamma/README.md#details). This completes the maximizing-set classification for the unmodified model. No assumption about transcendence or floating-point accuracy is needed.

The [independent review](2026-12-13-uniqueness-review.md#discretized-gamma) covers the analytical reductions and the interval certificate.

## Proof strategy

We prove the [pointwise inequality for gamma intervals](2026-12-13-dgamma-curvature.md#from-points-to-all-intervals) for **every** shape, pivot and evaluation point. This suffices even when the zero fraction is arbitrarily close to one. The [large-shape proof](2026-12-13-dgamma-large-shape.md) covers $a\ge21/4$. Here we treat $0<a\le21/4$. We separate a change in a conditional mean from a change in a logarithmic derivative. They have opposite signs. Bounding each separately removes the evaluation point from the inequalities requiring a computer check.

We give analytic bounds outside a compact rectangle and a finite cover with rigorous ball arithmetic on the rectangle. The [certificate program](2026-12-13-curvature/gamma_certificate.py) uses Python 3 with `python-flint==0.9.0` and Arb. Run `python3 gamma_certificate.py` from its directory. A successful replay at 200 bits certified **88,172 closed rectangles** using 90,622 distinct corners. Each row of output gives the lower log boundary of a unit strip and its number of accepted rectangles. A repeat at 320 bits with the expansion switch moved from 4.25 to 5 and the upper expansion length increased from 40 to 50 gave the same counts. The proof below gives the enclosures, including the series remainders and the parameter monotonicities needed between corners.

## Notation and reduction

Use the [quantile kernels and identities (1)–(3)](2026-12-13-dgamma-large-shape.md#a-representation-with-no-singularity-at-the-pivot). Here dots mean differentiation in $\log y$. Write
$$
 z=y(1-e^{-t}),\quad
 G(z)=\int_0^\infty \frac{e^{-b}}{b+z}\,db,\quad J(z)=1-zG(z),
 \qquad
 (w,k)=\int_0^\infty e^{-at}(G(z),J(z))\,dt.
$$
Then $\dot w=-k$, $M=-\partial_a\log k$, $\theta=-\dot k/k$. For a pivot $c>0$ put $v=w(c)$, $K=k(c)$, $\lambda=M(c)-K+v\theta(c)$. Write $x=\log(y/c)$ and let angle brackets denote averages in the log displacement $u$ on the segment between zero and $x$, weighted by $k(c e^u)$. For example $\langle M\rangle$ averages $M(c e^u)$. Set
$$
 H(x)=e^x-1-x,\quad E=e^x-1,\quad
 d=\langle M\rangle-M(c),\quad b=\langle\theta\rangle-\theta(c).
$$
The margin from (3) is
$$
 \mathcal D=\lambda H(x)+K(\dot M(c)+v\dot\theta(c))E
              -2K(d+vb)-(d+vb)^2 .
$$
We show $d b\le0$ and, for $x\ne0$,
$$
 2b+(v/K)b^2 \le \dot\theta(c)E, \tag{T}
$$

$$
 2Kd+d^2+K N(c) E <\lambda H(x),\qquad N=-\dot M . \tag{M}
$$
Together these prove strict positivity.

## Kernel order and derivative bounds at every shape

Use expectation under the density proportional to $e^{-at-b}b/(b+z)$ in $(t,b)>0$ and put $\alpha=z/(b+z)$. In this section $b$ inside integrals denotes the integration variable. By differentiation,
$$
 M=E t,\quad \theta=E\alpha,\quad
 \dot\theta=\theta+\theta^2-2E\alpha^2,\quad
 N=\operatorname{Cov}(t,\alpha).
$$
All differentiations under these integrals are locally dominated by exponential tails times polynomials in $t$, with integrable logarithms at zero for $G$. We have $k\le M\le1/a$ for every $a>0$ by the log convexity of $J(y(1-e^{-t}))$ in $t$ and the decreasing tilt argument in [the earlier bounds](2026-12-13-dgamma-large-shape.md#kernel-bounds). Also $1-\theta\le aM$ by integration by parts, since $aM=1-E[\alpha t/(e^t-1)]$. Neither argument uses $a\ge1$.

### Why the order extends below shape one

Put $q=y/(y+b)$ and $h_j=\int_0^\infty e^{-b}(1-q)q^j\,db$ for $j\ge0$. Geometric expansion yields
$$
 k=\sum_{j\ge0}\frac{h_j}{a+j},\qquad kM=\sum_{j\ge0}\frac{h_j}{(a+j)^2},
 \qquad \dot h_j=j h_j-(j+1)h_{j+1}.
$$
The boundary terms in summation by parts vanish since $\sum h_j=1$. For the differentiated sums here, absolute convergence follows from the same identity and the $O(1/j)$ or smaller coefficients. The weights $h_j$ shift to the right in monotone likelihood ratio order as $y$ increases. Indeed substituting $b=y(1-q)/q$ gives a common weight in $q$ multiplied by $q^j$ and $y\exp[-y(1-q)/q]$. The ratio of the latter factors at two increasing $y$ values increases in $q$, and its mean under the smaller-$y$ weight tilted by $q^j$ increases in $j$. The order persists under any fixed positive reweighting of $j$ for which the sums converge. The same substitution gives $h_j(y)\le(B/A)h_j(A)$ on $0<A\le y\le B$. Together with the formula for $\dot h_j$, this supplies a summable uniform majorant for termwise differentiation with coefficients $O(1/j)$.

For $k$, the negative logarithmic derivative $\theta$ is the average of $0$ at $j=0$ and $j/(a+j-1)$ at $j\ge1$ under weights $h_j/(a+j)$. For $k\theta=-\dot k$ the coefficients of $h_j$ are $j/[(a+j-1)(a+j)]$ for $j\ge1$. Hence its negative logarithmic derivative is the average of $-1$ at $j=1$ and $(j-a)/(a+j-2)$ for $j\ge2$ under these latter weights. Both averages increase with $y$. For $a\ge1$ the averaged sequences are nondecreasing. For $a<1$ all entries after the first exceed one, whereas the two averages are strictly below one, since they equal $\theta$ and $2E\alpha^2/\theta-1$ respectively. Subtract the old average and use the increasing likelihood ratio across the single change from negative to positive.

Consequently $\theta$ and $E\alpha^2/\theta$ are nondecreasing in $y$. As $E\alpha^2/\theta\ge\theta$, we have $\partial_{\log y} E\alpha^2\ge (E\alpha^2/\theta)\dot\theta\ge\theta\dot\theta$. Thus
$$
 0\le\dot\theta\le\theta(1-\theta),\qquad
 \ddot\theta=(1+2\theta)\dot\theta-2\partial_{\log y} E\alpha^2
 \le\dot\theta .
$$
In particular $\theta$ is concave in **ordinary** $y$. Also $k/w\ge\theta$, since $w(y)=\int_0^\infty k(y e^u)\,du\le k(y)/\theta(y)$ by increasing $\theta$.

### Control of the mean

Given $\alpha$, the density of $t$ is proportional to
$e^{-at}(1-e^{-t})\exp[-y(1-e^{-t})(1-\alpha)/\alpha]$ by substitution. Thus $E(t\mid\alpha)$ increases with $\alpha$. It follows that $N\ge0$ and both $\theta,E\alpha^2$ decrease with $a$ by differentiating the exponential tilt. Also
$$
 \theta N\le \operatorname{Cov}(t,\alpha^2)\le (1+\theta)N .
$$
Indeed the functions $\alpha(\alpha-\theta)$ and $(1-\alpha)(\alpha-\theta)$ each cross their mean from below just once. The first has nonnegative mean and increases above $\theta$, the second has nonpositive mean and increases below $\theta$. Their covariances with the increasing conditional mean of $t$ are nonnegative. Differentiation gives $\dot N=(1+2\theta)N-2\operatorname{Cov}(t,\alpha^2)$, whence $|\dot N|\le N$.

We need the following additional bounds.
$$
 N\le R:=\frac{\theta}{1+a},\qquad N\le M(1-\theta),\qquad
 N\le \min(a,a^2)M^2 . \tag{4}
$$
For the first, $-\partial_{\log y}(kM)/(-\dot k)$ is the average of $1/(a+j-1)+1/(a+j)$ with the weights for $k\theta$ above. After shifting to $i=j-1$, their ratio to the weights for $k$ is
$$
 \frac{i+1}{a+i+1}\frac{h_{i+1}}{h_i}.
$$
This is increasing since $h_i$ is a moment sequence. The average of $1/(a+i)$ therefore does not exceed $M$, while $1/(a+j)\le1/(a+1)$. The ratio on the left is $M+N/\theta$. The second bound in (4) follows from $\alpha\le1$, and implies $N\le aM^2$.

For $a\le1$, $1/M$ is a mixture of the means of $a+j$ with conditional probabilities proportional to $q^j/(a+j)^2$, mixed over $b$ with weight
$$
 e^{-b}(1-q)\sum_{j\ge0}q^j/(a+j)^2.
$$
Write $m_q,V_q$ for the conditional mean and variance of $j$. Since the denominator contains $1/a^2$ and $j^2/(a+j)^2\le1$, we have $(1-q)V_q\le a^2 q$. The derivative of $m_q$ in $\log y$ is $(1-q)V_q$. The logarithmic derivative of the mixing weight is $-q+(1-q)m_q$, decreasing in $q$ since its ordinary derivative is $-1-m_q+(1-q)V_q/q\le0$. Thus differentiating the mixture adds a nonpositive covariance to the mean derivative. The sums can be differentiated under the integral since $m_q$ grows at most logarithmically as $b\downarrow0$ and $(1-q)V_q$ is bounded. This proves $N/M^2=\partial_{\log y}(1/M)\le a^2$, finishing (4).


## A certificate involving just shape and pivot

In this section quantities without arguments are evaluated at $c$. Use the scaled variables
$$
 W=av,\quad U=aK,\quad m=aM,\quad L=a\lambda=m-U+W\theta.
$$
Thus $0<U\le m\le1$, $U\le W$ by the kernels, and $L\ge W\theta>0$. Define
$$
 P=2UR/L,\quad B_*=m(1-m)/L,\quad C_*=\min(a R^2,m^2)/L.
$$
We will certify the following bounds.
$$
 W\dot\theta < U/3, \tag{5}
$$

$$
 3UR+(21/10)aN^2 < L, \tag{6}
$$

$$
 P+B_* < 1-m/3, \tag{7}
$$

$$
 P+\min(B_*,h C_*) < b_* \quad
 ((h,b_*)=(1.32,0.62),(2.16,0.85),(4.10,0.94)). \tag{8}
$$
All decimals in bounds are exact. We first show sufficiency.

### Proof of (T)

Set $\beta=v/K$, $p=\beta\dot\theta\le1/3$. The expression $2b+\beta b^2$ is increasing on $b\ge-\theta$ since $\beta\theta\le1$. Concavity in ordinary $y$ gives $b\le\dot\theta\langle e^u-1\rangle$. The weight decreases, so the uniform mean is an upper bound. Hence
$$
 b\le\dot\theta\, H(x)/x .
$$
For $x>0$ also $\beta b\le1$, by averaging $\theta$ on the entire positive log ray as in the [large-shape proof](2026-12-13-dgamma-large-shape.md#to-the-right-of-the-pivot). Thus if $pE\ge3$, (T) holds immediately. If $x\ge\log 10$ and $pE<3$, use $H(x)/(xE)=1/x-1/E\le1/3$. This ratio decreases by $2\sinh(x/2)\ge x$ and the bound holds at $\log 10$. Now $2b+\beta b^2\le3\dot\theta E/3$.

For $x\le\log 10$, $x\ne0$, it is enough to show
$$
 2H(x)/x+(H(x)/x)^2/3\le E .
$$
For $x>0$ the coefficients of $x^2 E-2xH-H^2/3$ in $x^n/n!$ vanish through degree three and then equal $n(n-3)-(2^n-2-2n)/3$. They are positive through degree six and negative from degree seven on, by induction. Dividing by $x^6$ gives a decreasing function, positive at $\log 10$ by $\log 10>2.30$. For $x=-t<0$, multiply the desired difference by $3t^2 e^{2t}$ to obtain
$$
 (2t^2-4t-1)e^{2t}+(3t^2+4t+2)e^t-1 .
$$
The coefficients vanish through degree three. For $n\ge4$ they are $2^{n-1}(n(n-1)-4n-2)+3n(n-1)+4n+2>0$ in $t^n/n!$. This proves (T).

### Proof of (M) to the right

For $x>0$ write $Z=-d\ge0$. Since $|\dot N|\le N$, the decrease in $M$ up to displacement $u$ lies between $N(1-e^{-u})$ and $N(e^u-1)$. The weighting by $k$ lies between weights $e^{-u}$ and 1 in likelihood ratio order, since $0\le\theta\le1$. Therefore
$$
 N(1-e^{-x})/2\le Z\le N H(x)/x,\qquad Z\le M.
$$
If $0<x\le2$,
$$
 -2K Z+Z^2+K N E
 \le K N(E-1+e^{-x})+N^2 H(x)^2/x^2
 \le (2K N+1.1 N^2)H(x).
$$
Here $H(-x)\le H(x)$ and $H(x)/x^2$ increases to $(e^2-3)/4<1.1$ on this interval. Apply (6) and $N\le R$. For $x\ge2$, $Z-2K\le M-K\le\lambda$ and $Z\le H(x)/x$ since $N\le m^2\le1$. Also $E/H(x)\le(e^2-1)/(e^2-3)<3/2$. Thus the two terms $Z(Z-2K)$ and $KNE$ together are strictly below $\lambda H(x)$ by (6).

### Proof of (M) to the left

For $x=-t<0$ put $s=-u$. Here $d\ge0$. For $0<t\le1$ the increase in $M$ at $s$ is at most $N(e^s-1)$. Comparing the weight to $e^s$ gives $d\le N(e^t-1)/2$. Hence
$$
 2Kd+d^2-KN(1-e^{-t})
 \le KN(e^t+e^{-t}-2)+N^2(e^t-1)^2/4
 \le (3KN+2.1 N^2)H(-t).
$$
Indeed $H(-t)\ge t^2/e$ by Taylor's integral remainder, and both positive numerators divided by $t^2$ are increasing, so the constants follow at $t=1$. Again use (6).

For $t\ge1$ the increase in $M$ at $s$ is at most $R s$ by (4) and monotonicity of $\theta$. It is also at most $\min(1,a) M s$ by integrating $\partial_{\log y}(1/M)\le\min(a,a^2)$ and using $M(c e^{-s})\le1/a$. Write
$$
 m_t=t-1+t/(e^t-1)=H(-t)/(1-e^{-t}).
$$
This is the mean of $s$ under weight $e^s$, hence an upper bound for $\langle s\rangle$. It follows that
$$
 d\le\min(R,\min(1,a)M)m_t,\quad d\le1/a-M,\quad
 \frac{2Kd+d^2}{\lambda m_t}\le P+\min(C_*m_t,B_*).
$$
For the $B_*$ term multiply the bounds $d\le aM m_t$ and $d\le1/a-M$. To finish, the right side must be less than $1-e^{-t}$. On $[1,2],[2,3],[3,5]$ respectively, (8) gives this since $m_t$ is increasing and the listed $h$ exceed its upper-end values, while $b_*$ are below the lower-end values of $1-e^{-t}$.

For $t\ge5$ use (7) if $m\ge3e^{-t}$. Otherwise $m<1/2$ and $L\ge m-U(1-\theta)\ge m-m^2$ by $1-\theta\le m$. Hence $C_*\le2m$ and $P+C_*m_t<0.62+6t e^{-t}<1-e^{-t}$ by (8). This proves (M).

## Certifying (5)–(8)

### Small and large pivots

Let $X=\log c$. For $X=-s\le-6$, we have
$$
 s-1\le W\le s+4,\qquad 1-U\le cW,\qquad \theta\le(1-U)/U.
$$
Indeed $W$ is the exponential-rate-$a$ average of $G(c(1-e^{-t}))$. The lower bound follows from $G(c)\ge\log(1+1/c)-1$ by $e^{-b}\ge1-b$ on $[0,1]$. For the upper bound, $G(z)\le\log(1+1/z)+1$ by splitting at one. The mean of $-\log(1-e^{-t})$ is bounded by its value at rate six, the sixth harmonic number by geometric expansion. The other bounds follow from $1-J=zG$ and the bound $b z/(b+z)^2\le z/(b+z)$ in the numerator of $\theta$. Thus $W\dot\theta/U\le cW^2/U^2<1/3$, using the decreasing bound $e^{-s}(s+4)^2$ and $U\ge1-10e^{-6}$. For (6) its left side is at most $3\theta+2.1\theta^2/4$ by $N\le R$, whereas $L\ge5\theta$. Finally $P+B_*\le3\theta/L\le3/5$ since $1-m\le\theta$. This proves (7)–(8).

For $X\ge24$ monotonicity in $a$ and $c$ gives $\theta>0.9$ from the certified corner $(21/4,24)$ in $(a,X)$. Then $W\dot\theta/U\le1-\theta$ as required. Also
$$
 W\le [1+a(X+5)]e^{-X},\qquad
 m\ge[2+(21/4)(X+6)]^{-1}.
$$
For the first, split the exponential average at $t=1/c$. Below $1/c$, $1-e^{-t}\ge t/2$ gives $G\le1+\log(3/(ct))$, contributing at most $(2+\log 3)a/c$. Above $1/c$, use $G(z)\le1/z$ and split $(1-e^{-t})^{-1}=1+1/(e^t-1)$. The contribution to $W$ is at most
$$
 \frac ac\left(\int_{1/c}^\infty e^{-at}\,dt+
                 \int_{1/c}^\infty\frac{dt}{e^t-1}\right)
 \le\frac{1-a\log(1-e^{-1/c})}{c}
 \le\frac{1+a(X+\log 2)}{c},
$$
since $1-e^{-1/c}\ge1/(2c)$. For the second, integrate $\partial_X(1/m)\le a$ from $X=-6$, where $m\ge U>1/2$. These give $U\le W<m^2/100$ by substitution at 24 and exponential decay relative to the polynomial. Thus $L\ge m-U\ge0.99m$. For (6), $a N^2\le m^3(1-\theta)$ by (4), and for (7), $2UR+m(1-m)\le m-0.98m^2<(m-U)(1-m/3)$. For (8) use
$$
 P+\min(B_*,h C_*)\le
 \frac{2U+m\min(1-m,hm)}{m-U}
 \le \frac{0.02+h/(1+h)}{0.99}<b_* .
$$

### Enclosing a whole rectangle

It remains to cover $[0,21/4]\times[-6,24]$ in $(a,X)$, using continuous limits at $a=0$. In the program `w,k,mnum,th,sec` at a corner stand for $W,U,mU,\theta,E\alpha^2$. Here are the bounds used by `fails`.

* $W,U,mU$ increase with $a$ and decrease with $X$. Indeed after putting $s=at$ their integrands in $ds$ are $e^{-s}$ times $G(z),J(z),sJ(z)$ respectively with $z=e^X(1-e^{-s/a})$. These formulas also give their limits at zero by dominated convergence. At fixed $a$, $m$ decreases with $X$ since $N\ge0$. To bound $m$ below, take the upper $X$ and divide the lower $mU$ there by the upper $U$ there. Reverse these choices for the upper bound and cap it at one.
* $\theta,E\alpha^2$ decrease with $a$ and increase with $X$ by the order results above. For (5) use either $W\dot\theta/U\le1-\theta$ or $\dot\theta=\theta+\theta^2-2E\alpha^2$.
* A lower bound for $L$ comes from $(m-U)_++W\theta$. In (6) use
$$
 a N^2\le\min(aR^2,am^4,Rm(1-\theta),m^3(1-\theta))
$$
by multiplying pairs of upper bounds from (4). All comparisons for (6)–(8) are made after multiplying through by positive $L$ where needed. In the code `p,b,c` are bounds on the numerators of $P,B_*,C_*$.

The initial strips have integer endpoints in $X$. If the bounds fail to prove a strict sign, `split` bisects one axis and requires both closed children to pass. Failure at depth 30 raises an error. The split heuristic cannot affect validity. The coordinates are dyadic and all midpoints to this depth fit exactly in binary64. The sign tests themselves use Arb balls and only accept strict separation. No fitted parameters or observations are used.

### Corner evaluation and rigorous truncation

At each corner let $y=e^X$, $D=\psi(1+a)$ and $D'=\psi'(1+a)$, obtained from the first two nonconstant Taylor coefficients of $\log\Gamma$ at $1+a$. Compute $W$ and $W_a$, then use
$$
 \begin{aligned}
 U &=1+a(X-D)+(a-y)W,\\
 U_a&=X-D-aD'+W+(a-y)W_a,\qquad mU=U-aU_a,\\
 \theta&=a-y+(yW-a)/U,\\
 \dot\theta&=y(W-U)/U-y+(\theta-a+y)\theta,\qquad
 E\alpha^2=(\theta+\theta^2-\dot\theta)/2 .
 \end{aligned}
$$
The first identity follows from $s(y)=k(y)$ when the pivot is $y$, using the digamma recurrence. The others follow by differentiation. The expansions below are regular at $a=0$ and extend these formulas by continuity.

For $X<4.25$ use the lower CDF representation of $w=-\partial_a F/(y f)$, substituting the integration argument $y u$ and expanding $e^{y(1-u)}$. The beta integral and its derivative give
$$
 W=\sum_{i=0}^\infty V_i[\psi(1+a+i)-X],\qquad
 V_i=\frac{y^i}{(1+a)\cdots(i+a)} .
$$
The empty product is one. The code differentiates the recurrence too. After including term $i\ge20$ with $i\ge2y$ and $V_i<10^{-32}$, $V_{i+j}\le V_i 2^{-j}$. For index $n=i+j$, $|\psi(1+a+n)-X|\le n+9$ by recurrence, $\psi'(1+a+n)\le2$, and $|\partial_a V_n|\le n V_n$. Thus both tails are bounded by $20 V_i(i+10)^2$ by summing the geometric majorants. Both balls are widened by this amount.

For $X\ge4.25$ use the upper CDF instead, with integration argument $y+t$. This gives
$$
 W=\frac1y\int_0^\infty e^{-t}(1+t/y)^{a-1}
       [g+a\log(1+t/y)]\,dt,\qquad g=1+a(X-D).
$$
Write $P_i=\prod_{j=1}^i(a-j)$. Taylor expansion in $t/y$ through degree 39 and integration give the finite sum
$$
 y^{-1}\sum_{i=0}^{39} y^{-i}(P_i g+a P_i').
$$
Use its derivative for $W_a$. For both remainders the program adds a radius $10^6\,40!\, y^{-41}$. To verify the bound, apply the Taylor remainder separately to the integrand and its shape derivative before integration. For $N=40$, each factor $|a-j|$ is bounded by $\max(j,6-j)$ for $1\le j\le N$. The product of these upper bounds is $10 N!$, and the sum of their reciprocals is at most the harmonic number $H_N<5$. Thus $|P_N^{(i)}|\le10N!5^i$ for $i=0,1,2$ by the product rule. The $N$th derivative of $(1+u)^{a-1}$ is $P_N(1+u)^{a-1-N}$, and multiplying the power by $\log^j(1+u)$ for $j=0,1,2$ keeps its absolute value at most one for $u\ge0$. The integrand excluding $e^{-t}$ is $g$ times the power plus $a$ times its shape derivative. Its $N$th derivative and the shape derivative thereof are bounded by $10^6 N!$, using $|g|<150$, $|g_a|<40$ and $a\le21/4$. Finally $\int_0^\infty e^{-t} t^N\,dt=N!$ gives the claimed integrated bound.

## Conclusion

The certified bounds prove (T) and (M), hence $\mathcal D>0$ for all $y\ne c$ at the remaining shapes. Together with the large-shape result this proves the [interval bound](2026-12-13-dgamma-curvature.md#from-points-to-all-intervals) for every positive shape and every direction with unit shape speed and positive relative rate speed. At a stationary histogram the affine corrections cancel. A positive count has two distinct, positive, finite endpoints, so at least one interval inequality is strict.

The [inner rate result](2026-11-25-dgamma-math-report.md#model-and-rate-profile) gives a unique smooth profiled rate with positive relative speed and strictly negative inner curvature. At a stationary point the profile curvature is the straight-line curvature in that direction, since the rate score vanishes. It is strictly negative, giving a negative definite Hessian by the Schur complement. The [two score tails](2026-11-25-dgamma-math-report.md#shape-score-and-a-sufficient-sample-condition) guarantee a root for range at least two. Every root crosses strictly downwards, so there is just one. This proves the stated theorem, and in particular excludes a violating zero-cell vertex in the [earlier quadratic test](2026-12-13-dgamma-large-shape.md#eliminating-the-zero-cell-weight).

The numerical consequence is that a rigorously signed bracket of the profile score isolates the global optimum. Checking signs and enclosing the reported coefficients in finite precision remain separate tasks. The proof does not change fitter behavior.

## Transfer to unequal observation intervals

The proof gives a wider result for the likelihood $\prod_i\Pr(l_i<Y<u_i)^{w_i}$ of a finite collection of gamma interval observations with fixed $0\le l_i<u_i\le\infty$ and positive weights. Assume **at least one observation has $0<l_i<u_i<\infty$**. Other observations may be one-sided. Then a finite fit exists if and only if
$$
 \max_i l_i>\min_i u_i ,
$$
and in the attained case there is exactly one stationary point, the unique maximum. The strict inequality matters even though endpoint inclusion has no effect on any finite probability.

Indeed, at fixed shape the interior bounded observation forces the likelihood to zero at both rate ends. The [inner rate proof](2026-11-25-dgamma-math-report.md#model-and-rate-profile) is an integration by parts on each log interval. The endpoint terms vanish at either infinite end, since a log-gamma density decays exponentially on the left and faster on the right. Thus log-rate curvature is strictly negative and the shape/log-rate mixed derivative strictly positive for every informative interval. Whole-line observations contribute zero. This gives the same smooth increasing rate profile. The bounded interior interval guarantees strictness in the curvature argument at every joint stationary point. Hence any stationary point is the unique global maximizer, even without knowing the tail signs of the profile.

With a strict gap, positive likelihood superlevels are compact. As shape tends to zero the bounded interior probability is bounded by its log width times $a^a e^{-a}/\Gamma(a)$, the maximum log-coordinate density, which tends to zero. As shape tends to infinity, the latent variable divided by its mean tends to one in probability since its variance after division is $1/a$. Split possible means at the midpoint between the two separated endpoints. On either side, at least one interval requires a fixed positive relative deviation from the mean, so its probability vanishes uniformly. For shapes in a compact subset of $(0,\infty)$ the bounded interior observation excludes either rate end uniformly by scaling to unit rate. Attainment follows by continuity.

If all intervals share an interior point, concentration there approaches probability one for every observation, unattainable at finite parameters. If the common closed intersection is a singleton $b$, let $w_-,w_+$ be the total weights ending and beginning at $b$ respectively. Both are positive and $0<b<\infty$. Put $q=F_{a,r}(b)$. The likelihood is at most $q^{w_-}(1-q)^{w_+}$, strictly so by the bounded interior observation. Choose rate at each shape so $q=w_-/(w_-+w_+)$. As shape tends to infinity the means must tend to $b$ by relative concentration and this fixed interior quantile. All observations extending strictly across $b$ then have limiting probability one, and the other probabilities tend to $q$ or $1-q$ as appropriate. This approaches the optimized upper bound. Thus neither intersection case has a finite fit.
