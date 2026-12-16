# Fatigue with held scale, free threshold and shape

Written results for [#80](https://github.com/JonasMoss/univariateML/issues/80) on the [Birnbaum–Saunders model](../../../univariateML-cpp/include/cppunivariate/distributions/fatigue/README.md). Assume a nonempty sample, a fixed scale $b=\beta>0$, shape $\alpha>0$ and threshold $\mu<\min x_i$.

* For **every histogram**, the number of finite maxima and any contact with the support edge are given by signs of polynomials in the input. This includes ties and degenerate critical points.
* For **each fixed count pattern with at least two occupied levels**, finite winners are unique and nondegenerate whenever attained off a proper algebraic subset of level space. On the critical stratum the same exception covers ties with the edge. This lowers the earlier [five- and four-level thresholds](2026-11-27-uniq-shape-math-report.md#fatigue-held-beta).
* Nonuniqueness really occurs. At $b=1$, the sample $(0,d,1,1)$ has **exactly two** global maxima for exactly one $d$ in $[0.051,0.052]$. This $d$ is algebraic.

## Profile and score

Let $x_1<\dots<x_k$ be the distinct levels, with positive counts $m_i$, total $n$ and weights $p_i=m_i/n$. Write $t=(x_1-\mu)/b$, $d_i=(x_i-x_1)/b$ and $z_i=t+d_i$. Constant samples are unbounded by taking $t=1$ and $\alpha\downarrow0$. Otherwise the [profile calculation](2026-11-25-fatigue-math-report.md#scale-held-shape-free) gives the unique conditional $\alpha^2=Q$ and squared likelihood proportional to $W$, where

$$
 Q=\sum_i p_i(z_i+1/z_i-2),\qquad
 W=Q^{-n}\prod_i(z_i+1)^{2m_i}z_i^{-3m_i}.
$$

Here $Q>0$ for $t>0$. Put $C=\prod z_i$, $D=\prod(z_i+1)$ and $H=CQ$. Then

$$
 W=A/B=H^{-n}\prod_i(z_i+1)^{2m_i}z_i^{n-3m_i},
$$

placing negative powers in the denominator. Both polynomials are positive on the open half-line. At infinity $W\sim t^{-2n}$. At zero $H(0)=p_1\prod_{i>1}d_i>0$, so $3m_1>n$ gives unbounded likelihood. Henceforth $3m_1\le n$. The face value $W_0=A(0)/B(0)$ is zero for strict inequality and positive for equality. In the latter case the shape diverges at the edge, which is never itself a finite fit.

Use the monic score polynomial

$$
 S=-\frac{CDH}{2n\prod_{i:3m_i=n}z_i}
 \left[\sum_i\left(\frac{2m_i}{z_i+1}+\frac{n-3m_i}{z_i}\right)-n\frac{H'}{H}\right].
$$

Each indicated division cancels as a polynomial. Its degree is $h=3k-\#\{i:3m_i=n\}$ by the tail. Its positive zeros are precisely the stationary points. There are at most $\lfloor(h+1)/2\rfloor$ finite winners by Rolle's theorem.

## A coefficient criterion

Work in the algebra $\mathbb R[X]/S(X)$. Let $T(f)_{ij}=\operatorname{Tr}(M_{X^{i+j} f})$ for $0\le i,j<h$, where $M$ is multiplication. Use the [trace identity and coefficient rule](2026-12-16-location-multiplicity.md#a-coefficient-criterion-for-each-multiplicity)

$$
 \operatorname{sig} T(f)=\sum_{S(x)=0,\ x\text{ real distinct}}\operatorname{sign} f(x).
$$

Compute signatures by sign variations of the descending characteristic coefficients minus variations after negating odd indices (starting at zero). This works for singular matrices and repeated score roots.

Put $E(X,t)=A(X)B(t)-A(t)B(X)$. Make a list $g$ of $t$, $E(t,0)$, and the four blocks of nonleading characteristic coefficients of

$$
 T(X^i E(X,t)^j),\qquad i,j\in\{1,2\}.
$$

Reduce each polynomial in $t$ modulo $S(t)$. For a sign word on this list let $J$ be the sum of the four signatures read from the blocks, prefixing each with a positive sign. At a positive root $t$, each real score root $x$ contributes

$$
 (\operatorname{sign}x+\operatorname{sign}^2 x)
 (\operatorname{sign}E(x,t)+\operatorname{sign}^2 E(x,t)).
$$

This is four exactly for $x>0$ with $W(x)>W(t)$ and zero otherwise. Thus the maximizing roots are precisely those with first sign positive, second nonnegative and $J=0$. The two end limits and attainment on compact subintervals justify excluding all other points.

For an input-only formula use $L_0(u)=1-u^2$, $L_{\pm1}(u)=(u^2\pm u)/2$. For $s=0,+1$ define

$$
 c_{s,e}=[Z^e]\sum_{a:a_1=1,\ a_2=s,\ J(a)=0}\prod_i L_{a_i}(Z_i),
 \qquad N_s=\sum_{e\in\{0,1,2\}^{4h+2}} c_{s,e}\operatorname{sig}T\left(\prod_i g_i^{e_i}\right).
$$

The summation over $a$ uses sign words in $\{-1,0,1\}^{4h+2}$. The product of the $L$'s selects exactly one word, so the trace identity proves the count. $N_1$ counts winners strictly above the edge and $N_0$ counts finite co-winners with it. They cannot both be positive. Both vanish precisely for escape only. Consequently $N_1+N_0=1$ characterizes finite uniqueness, including a possible contact. All data denominators clear by positive factors. The [incremental sign computation](2026-12-16-location-multiplicity.md#evaluating-the-formula-without-exponential-expansion) uses at most $3h(4h+2)$ signature queries and avoids expanding the full formula. Exact real signs are assumed. This is a mathematical classification, with no change to the fitter.

## Generic separation down to two levels

As above assume at least two levels and $3m_1\le n$, since the other cases never have finite winners. We show the score has only simple roots, with distinct heights, generically. For $3m_1=n$ also include the height at zero. The bad set is contained in a polynomial zero set. Indeed take the discriminant of $S$, the resultant of $S,B$, and the discriminant in $Y$ of

$$
 \operatorname{Res}_t(S,A-YB)
$$

with the extra factor $A(0)-YB(0)$ inserted **before** taking this last discriminant in the contact case. It suffices to produce one configuration where all three tests are nonzero. This argument needs control even of roots outside the admissible half-line.

Dilate the gaps to $d_i=\lambda a_i$ for generic $0=a_1<a_2<\dots<a_k$ and let $\lambda\to\infty$. Write $M=\sum p_i a_i$, $u_i=M-a_i\ne0$. There are three groups of score roots.

1. With $t=\lambda v+2$, the limiting scaled log derivative is
   $-\sum m_i/(v+a_i)-n/(v+M)$. Its $k$ roots are simple, one between each consecutive pair of poles by strict increase and the end signs. At each such root the height is asymptotic to
   $\lambda^{-2n}F(v)$ where $F(v)=(v+M)^{-n}\prod(v+a_i)^{-m_i}$.
2. At each level set $z_i=y$ bounded. The limiting log derivative $2m_i/(y+1)-3m_i/y$ has the simple zero $-3$. The corresponding height is asymptotic to
   $\lambda^{-2n+m_i}(-4/27)^{m_i} u_i^{-n} P_i$, where $P_i=\prod_{j\ne i}(a_j-a_i)^{-m_j}$.
3. With $z_i=s/\lambda$, the limiting log derivative in $s$ is
   $-3m_i/s+np_i/[s(u_i s+p_i)]$. For $3m_i\ne n$ it has the simple nonzero root $s_i=(1-3p_i)/(3u_i)$. The height is asymptotic to
   $\lambda^{-2n+4m_i}s_i^{-3m_i}(u_i+p_i/s_i)^{-n}P_i$.
   For $3m_1=n$ the extra face has height asymptotic to $\lambda^{-2n+4m_1}p_1^{-n}P_1$.

These limits follow by substitution into $W$ and $W'/W$. Near each stated simple zero the rescaled rational expressions are regular in $1/\lambda$ after clearing the displayed powers, so the implicit function theorem supplies distinct real roots. They avoid the poles and exhaust the degree $h$.

For $k\ge3$, two first-group heights cannot agree to leading order on an open set. Otherwise differentiate the log absolute values of $F$ along the two critical branches $v,w$ with respect to each $a_i$. Translation invariance permits varying $a_1$ too. Stationarity eliminates the derivatives of the roots. Equality forces

$$
 (v+a_i)(w+a_i)=-(v+M)(w+M)
$$

for all $i$, impossible for a monic quadratic at three distinct arguments. The other groups and the face have different powers from the first group. Their leading constants are nonzero count-dependent factors times $P_i u_i^{-n}$ or $P_i u_i^{3m_i-n}$. For equal powers the levels must differ. The rational functions for $i\ne j$ differ because moving a third level onto $a_j$ makes the $j$ expression singular while the $i$ expression remains finite for generic remaining levels. Both $u_i,u_j$ stay nonzero there. This comparison of rational identities permits unordered levels. Hence all required separations hold simultaneously for generic $a$.

For $k=2$ take $a=(0,1)$ and $p=p_1\le1/3$, $q=1-p$. The only possible equal powers outside group one are $4m_1=m_2$. For counts $(1,4)$ the two constants are $216/32$ and $5^5(4/27)^4$, different even in magnitude. Proportional counts raise both to the same positive integer power.

The first-group limiting roots $v,w$ solve $z^2+z+pq/2=0$. To separate their heights expand $\log|\lambda^{2n} W(\lambda z+2)|$ around either root. The shift by two removes the entire first-order term. The expansion is

$$
 \log|F(z)|+\lambda^{-2} n T(z)+O(\lambda^{-3}),\qquad
 T(z)=-3\left(\frac{p}{z^2}+\frac{q}{(z+1)^2}\right)+\frac1{(z+q)^2}
$$

at the limiting roots. Indeed before evaluating at a root the last term in $T$ is $-(p/z+q/(z+1))/(z+q)$, giving the displayed expression by stationarity. The smooth expansion also shows the scaled roots move by $O(\lambda^{-2})$, leaving the two displayed orders unchanged. Using the sum and product of the roots gives
$(T(v)-T(w))/(w-v)=8(2p-1)/(p^2q^2)\ne0$.
Thus even equality of the leading constants would be broken. This proves properness for every count pattern under consideration. In particular each two-level pattern has only finitely many exceptional normalized gaps.

## An algebraic exchange with two finite winners

For $(0,d,1,1)$ use $U=W/4^4$. On the stated interval of $d$, the numerator of $U'/U$ in $t$ with positive denominator has descending signs $---++--+$. It has at most three positive roots. Its signs are positive then negative at the two ends of each of $[.012,.015]$ and $[.570,.590]$. Thus each interval contains one simple local maximum, with one simple minimum between them. The edge and tail vanish. On the first box $\partial_d\log U<0$, and on the second it is positive. Consequently the first optimized height decreases strictly and the second increases strictly. At $d=.051$ the heights are respectively in $(496,497)$ and $(482,483)$. At $.052$ they are in $(480,481)$ and $(483,484)$. There is exactly one exchange, algebraic since its singleton is semialgebraic over the rationals by the coefficient criterion.

Exact certificate in Python with SymPy follows. The two score denominators have positive sign by the displayed definition of $U$ after cancellation. Each box bound adds the individual monomial bounds over nonnegative coordinates. Only rational arithmetic enters the sign checks.

```python
import sympy as s
t,d = s.symbols("t d")
z = [t,t+d,t+1,t+1]
U = s.factor(s.prod((q+1)**2/q**3 for q in z)/sum((q-1)**2/q for q in z)**4)
N,B = s.fraction(U)
def score(x):
    return s.Poly(s.fraction(s.factor(s.diff(U,x)/U))[0],t,d)
P,R = score(t),score(d)
def box(p,a,b,c,e):
    return [sum(v*(x if v>0 else y)**i*(z if v>0 else w)**j
                for (i,j),v in s.Poly(p,t,d).terms())
            for x,y,z,w in [(a,b,c,e),(b,a,e,c)]]
c,e = s.Rational(51,1000),s.Rational(52,1000)
for p,h in zip(s.Poly(P.as_expr(),t).all_coeffs(),[-1,-1,-1,1,1,-1,-1,1]):
    assert box(h*p,0,0,c,e)[0]>0
def heights(l,r,h):
    a,b = s.Rational(l,1000),s.Rational(r,1000)
    assert box(P,a,a,c,e)[0]>0 and box(P,b,b,c,e)[1]<0
    assert box(h*R,a,b,c,e)[0]>0
    for y in [c,e]:
        i,j = a,b
        for _ in range(20):
            m=(i+j)/2
            if P.eval({t:m,d:y})>0: i=m
            else: j=m
        u,v=box(N,i,j,y,y)
        w,z=box(B,i,j,y,y)
        assert min(u,w)>0
        yield u/z,v/w
L,M=heights(12,15,-1)
J,K=heights(570,590,1)
assert L[0]>J[1] and M[1]<K[0]
for (a,b),j in zip((L,J,M,K),(496,482,480,483)):
    assert j<a<=b<j+1
```
