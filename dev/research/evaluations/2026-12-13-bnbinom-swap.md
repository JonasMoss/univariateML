# Beta negative binomial with size and beta free

These are the two remaining beta-negative-binomial masks for [#80](https://github.com/JonasMoss/univariateML/issues/80). The [fixed size or beta results](2026-12-13-bnbinom-uniqueness.md) use different profiles.

* **Held alpha.** For every positive real hold there are finitely many stationary pairs. Exactly one lies on the seam when a positive count occurs. The integer histogram below has exactly one, three and two labeled global maxima in succession as the hold increases across a short interval. At the crossing there are exactly **two different maximizing laws**.
* **All free.** The same fixed-sum reduction works. Two integer histograms each have **two different strict local modes above every face**, with opposite rankings. A separate necessary condition for an infinite set of winners reduces the obstruction to simultaneous score and trigamma equalities. The [subsequent finiteness proof](2026-12-13-bnbinom-finite.md) rules out that obstruction and shows that even the entire stationary set is finite. Global uniqueness up to swap remains open.

The specific histograms use interval certificates. The structural results are analytic. No claim below gives an exact machine-representable hold at the crossing or a general terminating comparison of isolated heights.

## Scores and labels

Use $r=\mathrm{size}$, $b=\beta$, $a=\alpha$, $C=a+r+b$. Write $E$ for sample averaging, $w_j=\Pr(X>j)$ under the empirical law and $m=EX$. All shapes are positive. All zeros give no finite MLE in either mask. Henceforth $w_0>0$. The masses are
$$
 p_x=\frac{\Gamma(a+r)\Gamma(a+b)}{\Gamma(a)\Gamma(C)}
       \frac{(r)_x(b)_x}{x!(C)_x}.
$$
By [identification from the recurrence](2026-11-25-bnbinom-math-report.md#canonical-parameters-and-the-exact-orbit-test), each canonical point $r\le b$ represents a distinct law. It has one label when $r=b$ (the seam), two otherwise.

With $\psi$ the digamma and $\psi_1$ its derivative, set
$$
 R(z)=\sum_{j\ge0}\frac{w_j}{z+j},\quad J(z)=-R'(z),\quad
 G(z)=\psi(a+z)+R(z),\quad D(C)=E\psi(C+X).
$$
The mean log likelihood $\ell$ has scores
$$
 S_r=G(r)-D(C),\qquad S_b=G(b)-D(C),\qquad
 S_a=\psi(a+r)+\psi(a+b)-\psi(a)-D(C).
$$
For each shape its score at fixed other shapes has one zero, positive sign before and negative after, by the [scalar theorem](../../../univariateML-cpp/include/cppunivariate/distributions/bnbinom/README.md#scalar-certificates). Its derivative there is strictly negative. Indeed at a zero in the integral proof subtract the integral of the score kernel multiplied by minus its sign-change location $t_0$ from its derivative. The multiplier $t_0-t$ gives a strictly negative integrand on both sides. Thus each conditional optimizer is real analytic.

## One imbalance at every fixed sum

Fix **any** $a>0$ and $s=r+b=2d>0$. The unique canonical optimum at this sum is on the seam exactly when $G'(d)\le0$. Otherwise it has $r=d-u$, $b=d+u$ at the sole positive solution of $G(d-u)=G(d+u)$ in $0<u<d$. This extends the [integer hold argument](2026-11-25-bnbinom-math-report.md#what-can-be-proved-about-canonical-uniqueness).

Indeed, the derivative in $u$ divided by $2u$ is the symmetric average of $G'$ over $[d-u,d+u]$. Including the continuous value at zero, this equals
$$
 \int_0^\infty
 \frac{t e^{-dt}}{1-e^{-t}}
 \left[e^{-at}-1+E e^{-Xt}\right]
 \frac{\sinh(ut)}{ut}\,dt .
$$
This follows from the trigamma integral and the finite sum for $J$. The bracket strictly decreases from 1 to $-w_0$. For $0\le u<v<d$ the ratio of the last factors at $v,u$ increases strictly in $t$, since $y\coth y$ increases for $y>0$. Subtracting the ratio at the bracket's zero shows that a nonpositive integral becomes strictly negative as $u$ increases. As $u\uparrow d$, $G(d-u)$ diverges to $+\infty$. These facts prove the rule including equality at the seam.

Likewise $G'$ changes sign exactly once, from negative to positive. At $u=0$ increasing $d$ tilts the integral by a strictly decreasing exponential, and the endpoint signs follow from $J(d)\ge w_0/d^2$ at zero and $J(d)\le m/d^2$ at infinity. Thus the optimal split leaves the seam just once as the sum increases. Every off-seam stationary pair straddles the minimum of $G$. This conclusion concerns the split at each sum. The height as a function of the sum can still have several peaks.

## Held alpha and the finite list

Let $f_a(b)$ solve $S_r=0$ and put $P_a(b)=S_b(f_a(b),b,a)$, writing the arguments in order $r,b,a$. This is the derivative of the profiled mean log likelihood. With
$$
 A=\psi_1(a+r),\quad B=\psi_1(a+b),\quad T=\psi_1(a),\quad H=D'(C),
$$
we have $\ell_{rb}=-H<0$, $\ell_{ra}=A-H>0$, $\ell_{ba}=B-H>0$. Thus $f_a$ decreases strictly in $b$ and increases strictly in $a$. Its unique fixed point $d_a$ exists by continuity and positivity on the whole positive axis. This is the only seam stationary pair. The canonical list is given by the zeros of $P_a$ for $b\ge d_a$, equivalently the fixed point and the larger member of every two-cycle of $f_a$.

**Finiteness.** At a stationary pair,
$$
 \frac rC\le \psi(C)-\psi(a+b)
 =R(b)-R(C)\le\frac{m(a+r)}{bC}.
$$
The first bound uses $\psi_1(z)>1/z$ and the last one follows termwise. If $b>m$ this gives $r\le am/(b-m)$. But
$$
 \frac{w_0}{r}\le R(r)=D(C)-\psi(a+r)
 \le\log(C+\max X)-\psi(a)
$$
by the digamma bound $\psi(z)<\log z$. As $b\to\infty$ the lower bound grows at least linearly and the upper bound at most logarithmically. Thus all canonical roots lie in a compact positive interval of $b$, and $P_a$ is real analytic and nonzero for all sufficiently large $b$. Its root list is finite.

By [compact superlevels](../../../univariateML-cpp/include/cppunivariate/distributions/bnbinom/README.md#scalar-certificates), retain all entries at the greatest height. If there are $k$ winning entries strictly above $d_a$ in the $b$ coordinate, the labeled count is $2k+\mathbf1\{d_a\text{ wins}\}$. In particular parity detects whether the seam wins.

## Exactly three labeled maxima at a crossing

Take 13 zeros, 70 ones and 17 counts of 1000. There is a unique $a_*\in(1.421,1.423)$ such that on this closed interval the entire winning set is as follows.

| Hold | Global maximizers | Laws |
|---|---|---:|
| $a<a_*$ | The seam point | 1 |
| $a=a_*$ | The seam point and both labels of the larger-$b$ off-seam peak | 2 |
| $a>a_*$ | Both labels of that off-seam peak | 1 |

Here is the proof with the interval steps in [crossing.py](2026-12-13-bnbinom-swap-data/crossing.py). For $b\ge4096$, $m<171$ gives $r\le 1.5\cdot171/(b-171)<0.066$ at any root. The preceding bound would require
$$
 0.87(b-171)/(1.5\cdot171)\le\log(b+1002)+1
$$
since $\psi(a)>\psi(1)>-1$. This fails at 4096 and the left derivative is larger thereafter. The seam lies in $(1.64,1.66)$ by opposite signs of $S_r$ on the diagonal at those endpoints, checked at the adverse holds. The following strict signs hold uniformly over the entire hold interval.

| Interval of $b$ | Quantity | Sign | Accepted subintervals |
|---|---|---|---:|
| $[1.64,2]$ | $P_a'$ | $-$ | 16 |
| $[2,24]$ | $P_a$ | $-$ | 37 |
| $[24,31]$ | $P_a'$ | $+$ | 64 |
| $[31,640]$ | $P_a$ | $+$ | 145 |
| $[640,690]$ | $P_a'$ | $-$ | 256 |
| $[690,4096]$ | $P_a$ | $-$ | 143 |

Indeed the conditional root is bracketed at opposite corners by monotonicity. The derivative used on each box is
$$
 P_a'= B-H-J(b)+\frac{H^2}{J(r)+H-A}.
$$
The denominator is positive at the conditional root. To bound $B-H$ tightly, each trigamma difference $\psi_1(z)-\psi_1(z+h)$ decreases in $z$ and increases in $h$ by the trigamma series. For score signs the checker encloses $S_b$ at the midpoint in $b$ using monotonicity in $a,r$ separately, then adds the derivative enclosure times the displacement. This proves the table by subdivision.

There are exactly three canonical stationary points, the seam peak, an intervening profile minimum and one further peak. Both peaks are analytic in $a$ by the strict derivatives. For the further peak minus the seam the mean log height difference lies in $(-0.000598,-0.000597)$ at the left endpoint and $(0.000552,0.000553)$ at the right. The derivative of this difference is the difference of the two $S_a$ values by stationarity. It exceeds $0.48$ throughout, by the same root boxes. This proves the single crossing and the full global count.

## All free and a finiteness test

For $m>0$ let $F$ be the best boundary height. It is the fitted NB when the empirical variance exceeds $m$, otherwise Poisson at $m$. The [face and exterior analysis](2026-11-25-bnbinom-math-report.md#faces-and-the-finite-versus-face-test) confines every finite global winner to a compact subset of the open parameter space, including possible equality to $F$. Include the reflected box when using both labels. All winners on the seam form a finite list. Indeed, on setting $r=b=d$ and optimizing $a$ conditionally the height is real analytic in $d>0$. It tends to $-\infty$ at zero since for any observed $x>0$, $p_x\le(d)_x/x!$ uniformly in $a$ by the mass formula. Thus a fixed finite height has only finitely many preimages on a compact interval.

**Necessary obstruction to finiteness.** If there are infinitely many finite winners, some labeled winner satisfies **both**
$$
 TH=AB,\qquad J(b)=\frac{B(T-A)}{T-B}.
$$
In particular excluding those simultaneous equalities at full score roots of competitive height in the compact box suffices for finiteness. No strict definiteness assumption on the full Hessian is needed. The choice of which numerator shape is called $b$ matters in checking the second equality.

To prove this, optimize $a$ analytically at each $r,b$ and call the resulting function $L$. Put $Q=T+H-A-B=-\ell_{aa}>0$ there. Differentiating the conditional score gives
$$
 L_{rb}=-H+\frac{(A-H)(B-H)}Q=\frac{AB-TH}Q,\qquad
 L_{bb}=B-J(b)-H+\frac{(B-H)^2}Q .
$$
The compact set of labeled winners projects to a compact set in the positive $(r,b)$ quadrant, with exactly one $a$ over each point. If infinite, choose among its accumulation points one with largest $r$. If $L_{bb}\ne0$, the equation $L_b=0$ locally gives an analytic graph $b=b(r)$. Infinitely many distinct graph points tending to the chosen point have the winning height. By the one-variable identity theorem the height is constant on the local graph. This gives accumulation points with still larger $r$, a contradiction. Hence $L_{bb}=0$. Negative semidefiniteness at this interior maximum now gives $L_{rb}=0$. Substitution gives the two identities above. This argument uses the full labeled domain so even a seam point is interior.

A complementary description follows from restricted analyticity. On a compact positive box containing the winners, $\ell$ is analytic on a neighborhood, so its winning level there is definable in the restricted analytic structure $\mathbb R_{\rm an}$. By cell decomposition it is a finite union of points and arcs. Indeed every fixed-$a$ fiber is finite by the held-alpha theorem, so decomposition with $a$ first gives only points and graphs over intervals. Likewise a fixed-$r$ or fixed-$b$ fiber is finite by the [other two held masks](2026-12-13-bnbinom-uniqueness.md#finite-list-and-cardinality). These observations do not exclude arcs or count isolated points. No global tameness assumption on gamma is used.

## Two strict local modes above the best face

For the all-free sample take 87000 zeros, $k$ ones, 4000 eights and one count of 1000. The following are certified strict local maxima in the full three-dimensional parameter space, listed once per swap orbit. Each coordinate is within $10^{-5}$ of the displayed center. The last column encloses the excess mean log likelihood over $F$.

| $k$ | $r$ | $b$ | $a$ | $\ell-F$ |
|---:|---:|---:|---:|---:|
| 8000 | 0.35428664 | 0.35428664 | 1.07183950 | $(0.000445,0.000446)$ |
| 8000 | 0.06519288 | 113.532144 | 19.1012007 | $(0.000784,0.000785)$ |
| 9000 | 0.38634201 | 0.38634201 | 1.15461393 | $(0.002936,0.002937)$ |
| 9000 | 0.07426676 | 69.64957061 | 13.48941237 | $(0.000996,0.000997)$ |

The [interval check](2026-12-13-bnbinom-swap-data/modes.py) refines each proposed center to $z$ and takes a cube of radius $\rho=2^{-70}$. With $M$ the inverse Hessian at $z$, the infinity norm of $M\nabla\ell(z)$ is below $\rho/2$ and the maximum absolute row sum of $I-M\nabla^2\ell$ is below $1/2$ throughout the cube. Thus the map $v\mapsto v-M\nabla\ell(v)$ is a contraction into the cube. The leading principal minors of the Hessian have signs $-,+,-$ throughout, proving strict maximality at the unique root. On the seam, symmetry of the cube and uniqueness force exact equality. The variance exceeds the mean and the [NB size score](../../../univariateML-cpp/include/cppunivariate/distributions/nbinom/README.md#existence-and-uniqueness-proof) brackets its unique root in $(0.06,0.08)$. The checker bisects it and compares heights with the common $-E\log(X!)$ omitted.

Both histograms therefore have an attained finite global fit. The lower listed peak is a strict local maximum of a different law even though it beats every escape. The order reverses between samples. The [subsequent global cover](2026-12-13-bnbinom-search.md#two-complete-integer-examples) proves that the higher listed peak wins alone up to swap on each histogram. An exact tie for all-free integer data remains open.

## Reproduction

Run with Python and `python-flint==0.9.0`, with assertions enabled. The proofs use Arb ball enclosures at 128 and 192 bits respectively.

~~~sh
p=dev/research/evaluations/2026-12-13-bnbinom-swap-data
nice -n 10 python3 "$p/crossing.py"
nice -n 10 python3 "$p/modes.py"
~~~
