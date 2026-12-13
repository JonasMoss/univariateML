# Beta negative binomial with beta or size held

**Results.** Fix any real $b>0$ as the second beta shape and fit $a=\alpha>0$ and $r=\mathrm{size}>0$. The same statements hold at fixed size $b$ with the free second beta shape in place of $r$.

* Every finite histogram containing a positive count has **finitely many stationary pairs**, even at exact NB equidispersion. A scalar equation and a comparison with one face give the full maximizing set. At the dispersion seam the direction of the profile near the face is decidable by rational arithmetic for integer frequencies.
* On the sample $(0,60,60,60)$ some $b\in(1/5,3)$ gives a **finite maximum tied with the optimized NB face**. Strict underdispersion holds throughout this interval.
* Repeat this block $M$ times and append a single count $M$. For every sufficiently large integer $M$ there is some $b$ giving **at least two distinct finite global maxima**, strictly above the NB face. A separate interval certificate proves this for $M=100000$ with $2<b<3$. The fitted laws differ. A swap of labels cannot explain the tie.

The first two sections and the existence construction are analytical written proofs. Only the specific bound on the example uses computer assistance. The constructions specify real holds by existence. They give no exact rational or binary64 hold for a global tie. For arbitrary noninteger holds a terminating equality test for isolated critical heights remains open.

## Finite list and cardinality

Write $X$ for the empirical count with normalized frequencies, $\mu=EX$, $V=\operatorname{Var}X$, $T=a+r$ and $q=r/T$. With $(s)_x$ denoting a rising factorial, the masses are
$$
 p_x=\frac{\Gamma(a+b)\Gamma(T)}{\Gamma(a)\Gamma(T+b)}
       \frac{(b)_x(r)_x}{x!(T+b)_x}.
$$
They are symmetric in $b,r$ by expanding the products. Equivalently integrate $g_x(y)=(b)_x(1-y)^b y^x/x!$ against $Y\sim\mathrm{Beta}(r,a)$, where $y$ is the NB failure probability. For all zeros the finite maximizing set is empty and the supremum is one. Assume $\mu>0$ from here on. Omit $\log((b)_x/x!)$ in the mean log likelihood $\ell$ and in its face value
$$
 F(b)=b\log(1-q_0)+\mu\log q_0,\qquad q_0=\mu/(\mu+b).
$$

Define
$$
 D(s)=\psi(s+b)-\psi(s),\qquad
 R(s)=E\sum_{j=0}^{X-1}\frac1{s+j},\qquad P(s)=R(s+b).
$$
The scores in $a,r$ are $D(a)-D(T)-P(T)$ and $R(r)-D(T)-P(T)$. Since $R$ strictly decreases from infinity to zero, put
$$
 r_0(a)=R^{-1}(D(a)),\quad T_0=a+r_0(a),\qquad
 G(a)=D(a)-D(T_0)-P(T_0).
$$
This eliminates one variable from the **joint** equations. For each positive root $a$ of $G$, list $(a,r_0(a))$ with height $\ell(a,r_0(a))$. Take the greatest height among these entries and $F(b)$. Keep exactly the finite entries at that height. Their number is the cardinality, including zero when the face alone wins. Equality with the face retains every tying entry.

Indeed by the [mixture closure](2026-11-27-uniq-atlas-math-report.md#bnbinom-held-beta) the fitted NB is the only possible winning escape. For later use, compactify by $(q,T/(1+T))\in[0,1]^2$. The masses extend continuously, also jointly with $b$ on any compact positive interval. At $T=\infty$, $\operatorname{Var}Y=q(1-q)/(T+1)$ vanishes. At $T=0$, $E[Y(1-Y)]=q(1-q)T/(1+T)$ vanishes, giving endpoint masses with mean $q$. At $q=0,1$ the mean itself forces the corresponding endpoint. These limits follow by weak compactness on $[0,1]$ and continuity of $g_x$. All edges except $T=\infty$ have zero joint likelihood. Use the exponential of the reduced objective for continuity at zero likelihood.

The sign of $G$ also gives the sign of the derivative after optimizing $r$ at fixed $a$. At $r_0$ both scores equal $G$. The [conditional $r$ score](../../../univariateML-cpp/include/cppunivariate/distributions/bnbinom/README.md#scalar-certificates) crosses down exactly once, so for $G>0$ its root lies to the right and for $G<0$ to the left. The $a$ score strictly increases in $r$ since $D',P'<0$. At the conditional optimum that score is the profile derivative.

## Why the stationary equation cannot be flat

The residual $G$ is real analytic on $a>0$. As $a\downarrow0$, writing $\omega=\Pr(X>0)$, we have $D(a)\sim1/a$, $R(r)\sim\omega/r$, $r_0(a)\sim\omega a$ and $G(a)\sim\omega/[(1+\omega)a]$. Thus it suffices to exclude zeros accumulating at infinity. Put $x=1/a$ and use asymptotic power series as $x\downarrow0$. In particular
$$
 D(1/x)\sim d(x)=x f(x),\quad f(0)=b,\qquad
 D(s)=\int_0^\infty e^{-st}\frac{1-e^{-bt}}{1-e^{-t}}\,dt .
$$
The integral follows from the digamma difference series. If the Taylor coefficients of the quotient at zero are $c_j$, the coefficient of $x^j$ in $f$ is $j!c_j$. This follows to every fixed order by integrating a Taylor remainder on a short interval and bounding the rest by an exponential tail. For noninteger $b$ the quotient has a pole at $2\pi i$. Thus $f$ has **zero radius of convergence**, since convergence on any disk would make $\sum c_j t^j$ entire.

Let $h(z)=z g(z)$ be the local analytic inverse at zero of $u\mapsto R(1/u)=\mu u+O(u^2)$, so $g(0)=1/\mu$. Set $p(z)=P(1/z)/z$, analytic with $p(0)=\mu$. Substituting asymptotic series to each finite order gives
$$
 1/r_0\sim h(x f),\quad 1/T_0\sim x H(x,f),\qquad
 H(x,v)=\frac{v g(xv)}{1+v g(xv)},\quad H(0,b)=\lambda=\frac b{\mu+b}<1.
$$
The leading constants justify every division after removing the displayed powers of $x$. If every coefficient of $G(1/x)$ vanishes, then formally $f=H(x,f)[f(xH(x,f))+p(xH(x,f))]$. Dividing by $H$ gives
$$
 f(x)=f(xH(x,f(x)))+p(xH(x,f(x)))-1/g(xf(x)). \tag{1}
$$

**Every formal solution of (1) with constant $b$ converges.** Iterate its right side, starting with the constant function $b$. Fix $\lambda<\rho<1$. Near $(0,b)$ we have $|H|\le\rho$, and near zero $|p(z)-\mu|\le A|z|$, $|1/g(z)-\mu|\le B|z|$. Choose $C$ so that $C\rho+A\rho+B(b+1)<C$. On a sufficiently small complex disk $|x|<\delta$, the bound $|f(x)-b|\le C|x|$ ensures all these estimates apply and $|f|\le b+1$. The right side differs from $b$ by at most $(C\rho+A\rho+B(b+1))|x|$. Thus every iterate is analytic on the same disk with this uniform bound.

At degree $n\ge1$ the new coefficient is $\lambda^n$ times the old coefficient plus a polynomial in lower coefficients. Dependence of the argument $xH$ on the old degree $n$ first appears at degree $n+1$, as does that of $xf$. By induction each coefficient therefore converges to its unique formal fixed value, since the scalar multiplier is strictly below one. Cauchy's coefficient estimates on $|x|=\delta/2$ pass to the limit and prove the assertion.

For noninteger $b$ this contradicts divergence. For integer $b$, $D$ is a rational sum of reciprocals, and $G(1/x)$ extends analytically at zero by the same inverse substitution. Vanishing to all orders would force $G$ to vanish identically, contrary to its small-$a$ behavior. Thus some coefficient is nonzero in every case. It determines a strict eventual sign. All roots now lie in a compact subinterval of $(0,\infty)$, so there are only finitely many.

**Dispersion check and scope.** The first possible term is
$$
 G(a)=\frac{b^3}{2\mu(b+\mu)^2}\left(\mu+\frac{\mu^2}b-V\right)a^{-2}+O(a^{-3}),
$$
by $D(1/x)=bx+b(1-b)x^2/2+O(x^3)$ and $R(1/x)=\mu x-E[X(X-1)]x^2/2+O(x^3)$. At equality $b=\mu^2/(V-\mu)$ is rational for integer frequencies. All subsequent series operations are rational then, and generating coefficients until the first nonzero one terminates. This decides the eventual sign, without certifying a numerical cutoff or comparing finite heights. At positive integer holds [real quantifier elimination](2026-11-27-uniq-discrete-math-report.md#bnbinom-held-beta) already decides the entire set.

In fact, for each fixed maximum count there is a uniform finite bound on the order needed. Every coefficient is rational in $b$ and the finitely many frequencies with denominators nonzero for $b,\mu>0$. Clear these denominators. By the Hilbert basis theorem the ascending chain of ideals generated by successive initial segments stabilizes. A common admissible zero of that finite segment would annihilate every coefficient, which was just excluded. Testing feasibility of increasingly long segments by real quantifier elimination therefore terminates in principle. This argument gives no practical complexity bound.

## From a face tie to two finite winners

Take the block $(0,60,60,60)$ with $\mu=45$, $V=675$ and vary $b$ over $I=[1/5,3]$. Write $L$ for the reduced mean log likelihood of this block. Throughout $I$, $V<\mu+\mu^2/b$. Hence for some fixed $A$,
$$
 L(T,q,b)< F(b)\qquad (T\ge A\text{ finite},\ 0<q<1,\ b\in I).
$$
Here and below we use $(T,q)$ as coordinates for $(a,r)$. To see uniformity, a violating sequence with $T\to\infty$ has a subsequence with $b\to b_*\in I$, $q\to q_0(b_*)$ by compactness and strictness of the NB optimum. In that neighborhood the [beta mixture expansion](2026-11-27-uniq-atlas-math-report.md#bnbinom-held-beta) adds to the NB mean log likelihood
$$
 \frac{q(1-q)}{2(T+1)}E_X\frac{g_X''(q)}{g_X(q)}+o(T^{-1}).
$$
The remainder is uniform because there are finitely many counts, the kernels are uniformly bounded and their first three derivatives are uniformly bounded near the interior limit. The fourth centered beta moment is $O(T^{-2})$, controlling excursions outside that neighborhood. At $q_0$ the coefficient of $1/(T+1)$ is $b(V-\mu-\mu^2/b)/(2\mu)$, strictly negative at the limit. The leading NB height cannot exceed $F$, a contradiction.

At $b=1/5$ the face alone wins. To check the supporting inequality, maximize
$$
 (1-y)^b[1+3(y/q_0)^{60}]
$$
on $[0,1]$. Its derivative has the sign of $-b+3y^{59}[60-(60+b)y]/q_0^{60}$. The variable term first rises then falls, and $q_0$ is a root on the falling part since $q_0>59/(60+b)$. The candidates are $0$ and $q_0$, and $4/226^{1/5}>1$ favors $q_0$. Thus the average mass ratio to the fitted NB is at most one for each $y$, strictly less almost everywhere. Integrating against the beta density and using $\log z\le z-1$ proves strict loss for every finite pair.

At $b=3$ the finite pair $(a,r)=(1/2,1)$ beats the face. Its full block likelihood is $7^{-4}[(3)_{60}/(9/2)_{60}]^3$. The exact check against the fitted NB uses only rational products.

~~~python
from fractions import Fraction as Q
from math import prod
finite = Q(1, 7)**4 * prod(Q(6+2*j, 9+2*j) for j in range(60))**3
face = Q(1, 16)**12 * (1891 * Q(15, 16)**60)**3
assert finite > 2 * face
~~~

Maximize $\exp L$ on $T\le A$ in the compactification. This maximum is continuous in $b$ by compactness. It crosses $\exp F(b)$ by the endpoint inequalities. At equality it is attained at a finite point with $T<A$, and nothing beyond $A$ beats the face. This proves the first tie.

The [general crossing theorem](2026-12-13-face-crossings.md#beta-negative-binomial) extends the argument below to a range of added counts. Even $\lceil M^{3/4}\rceil$ suffices for all large $M$, with the sample mean still tending to 45.

**Adding one extreme observation.** Now take $M$ copies of the block and append the count $M$. Divide the log likelihood by $4M$ and again omit the data factors. This gives
$$
 L_M=L+\frac1{4M}\log\left[p_0\frac{(r)_M}{(T+b)_M}\right]\le L .
$$
At every fixed finite pair $L_M\to L$ uniformly in $b\in I$. The successive log factors $\log((r+j)/(T+b+j))$ tend uniformly to zero, so their Cesàro means do too. Every limit of maximizers along $M\to\infty$, $b_M\to b_*$ must therefore maximize the base objective at $b_*$. Indeed the upper bound by $\exp L$ passes to the limit, while comparison to each fixed finite competitor gives the opposite inequality against that competitor. Density and continuity include the entire boundary.

It follows by compactness that for all sufficiently large $M$ no winner has $T=A$ anywhere in $I$. At the left endpoint all winners have $T>A$, and at the right all have $T<A$. Moreover the new mean is $181M/(4M+1)$ and the second moment is $(10800M+M^2)/(4M+1)$. The variance tends to infinity while the mean stays bounded. The new sample is strictly overdispersed throughout $I$ for all large $M$. The same expansion at its own fitted NB mean now proves a strict finite improvement for every $b$.

The two maxima of $\exp L_M$ restricted to $T\le A$ and $T\ge A$ are continuous in $b$, and their ordering reverses. At equality each side has a **finite global winner**, and neither winner lies on the separator. They give distinct laws since dividing successive mass ratios by $(b+j)/(1+j)$ gives $(r+j)/(T+b+j)$, which determines $r,T$ uniquely as $T+b>r$. By finiteness both peaks are isolated. Both sides still strictly beat the separator and the face on a neighborhood of the crossing. Thus two strict local maxima coexist even for some rational holds in that neighborhood.

## A certified integer histogram

For $M=100000$ take $100000$ zeros, $300000$ sixties and one count of $100000$. Use $I=[2,3]$, separator $T=400$. Direct substitution of the moments above gives $V_M>\mu_M+\mu_M^2/2$. Only three strict comparisons remain. The [certificate](2026-12-13-bnbinom/crossing.py) uses Arb at 128 bits with Python 3 and `python-flint==0.9.0`. Run `python3 crossing.py` in its directory. It checks 180 left nodes, the right bound and 64 separator intervals. A failed strict comparison raises an exception.

For fixed $T,b$, $L$ is strictly concave in $q$. Its second derivative is negative by the decreasing trigamma function in the term $\log\Gamma(a+b)-\log\Gamma(a)$ and concavity of $\log(r)_{60}$. Thus at any trial $q$ the upper bound $L+|\partial_q L|$ covers the entire unit interval. Bisection in `ceiling` just chooses the tangent. For fixed $T,q$, both $L$ and $L_M$ are convex in $b$. Each reduced log mass has second derivative $\psi'(a+b)-\psi'(T+b+x)>0$. This is why the certificate omits the combinatorial factors on **both** sides of every comparison.

1. **Left endpoint.** At $b=2$ bound $L_M\le L$ on $T\le400$ and compare with $L_M(2000,45/47,2)$. For $T\le1/128$ use $p_0\le1$ and $(r)_{60}/(T+2)_{60}\le T(T+1)/(60\cdot61)$. For larger $T$ use nodes starting at $1/128$, multiplying by $17/16$ and ending at $400$. At fixed $q$, the second derivative of $L$ in $\log T$ is at least $-46/4$. Indeed $p_0=(1-q)(a+1)/(T+1)$, and each term $\log(cT+d)$ for $c,d\ge0$, $c+d>0$, has second derivative between zero and $1/4$ in that coordinate. The negative terms have total weight $1+60\cdot3/4=46$. Linear interpolation of endpoint upper bounds needs at most $(46/4)(1/16)^2/8=23/4096$ added.
2. **Right endpoint.** At $b=3$, $T\ge400$, we have $p_0\le[(a+2)/(T+2)]^3$. Concavity of $j\mapsto\log[(r+j)/(T+3+j)]$ gives $(r)_{60}/(T+3)_{60}\le z^{60}$ at $z=(r+29.5)/(T+32.5)$. Since $1-z=(a+3)/(T+32.5)$, the resulting bound is $L_M\le F(3)+3\log(865/804)$, including the limit. Compare this with $L_M(3/2,2/3,3)$.
3. **Separator.** On each interval of width $1/64$ in $b$ use a chord between the upper bounds for $L(400,q,b)$, uniformly in $q$. With $b_c$ the midpoint, take the tangent in $b$ to $L_M(2000,45/(45+b_c),b)$ at $b_c$, keeping that $q$ fixed. The lower tangent exceeds the upper chord at both ends, hence throughout.

These inequalities give the same reversal as in the analytical construction. Therefore some $2<b<3$ has co-winners with $T<400$ and $T>400$. Neither the interval comparisons nor the continuity argument counts possible additional winners.
