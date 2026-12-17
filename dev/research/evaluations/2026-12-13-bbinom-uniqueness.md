# Fixed-size beta-binomial uniqueness at every size

**Written proof, unconditional.** Let $m\ge2$ be the common known number of trials. For a nonempty compatible sample, the likelihood in the two positive shapes has **exactly one stationary point** if both conditions hold.

1. At least one count lies strictly between zero and $m$.
2. The empirical variance (divisor equal to sample size) exceeds $m u(1-u)$, where $u=\bar x/m$.

This point is the unique global maximum and its log likelihood Hessian is negative definite. Otherwise there is no finite stationary point or finite maximum. The proof allows arbitrary normalized histogram weights. It resolves the conjecture in [TASK-275](2026-11-25-bbinom3-math-report.md) and recovers [TASK-244](2026-11-25-bbinom-math-report.md) including equality.

At $m=0$ all positive pairs maximize. At $m=1$ mixed data give the ray $t(u,1-u)$ for $t>0$ and constant data give no finite fit. For ordinary integer histograms the unique fit at $m\ge2$ is algebraic, since the stationary equations are rational with rational coefficients and isolate a singleton in the positive quadrant (real closed field elimination). This settles neither comparisons across different trial counts nor the numerical accuracy of computed roots.

**Consequence for computation.** When $m\ge2$ and a maximum is attained, any bracket with opposite profile score signs encloses the unique solution. Bisection can use the [finite bracket in TASK-274](2026-11-25-bbinom2-math-report.md) in reciprocal concentration. A numerical certificate must still justify the signs after solving for the inner mean and bound the errors in both reported shapes. The [independent finite checks](2026-12-13-latent-curvature.md#finite-cross-check) are optional cross-checks.

See the [independent proof review](2026-12-13-uniqueness-review.md#fixed-size-beta-binomial) for checks of the general argument and the separate finite computations.

## The argument in any number of categories

Consider the Dirichlet–multinomial with $d\ge2$ categories, common row size $m\ge2$, positive shapes $a_i$, $t=\sum_i a_i$, and a random empirical row $X$ of nonnegative counts with $\sum_i X_i=m$ almost surely. The beta-binomial uses $d=2$ and row $(X_1,m-X_1)$. Up to constants the mean log likelihood is
$$
 \ell(a)=\sum_i E\log(a_i)_{X_i}-\log(t)_m,
 \qquad (a)_k=\prod_{j=0}^{k-1}(a+j).
$$
Set $H_a(k)=\sum_{j<k}1/(a+j)$ and $J_a(k)=\sum_{j<k}1/(a+j)^2$, starting at $j=0$. The key step is a change of the count coordinate.

**Interpolation lemma.** For real $x\ge1$ interpolate by
$$
 H_a(x)=\int_0^\infty e^{-as}\frac{1-e^{-xs}}{1-e^{-s}}\,ds,\qquad
 J_a(x)=-\partial_a H_a(x).
$$
The finite geometric sum gives the integer values. For fixed $a>0$, the coordinate $z=x/(a H_a(x))$ runs strictly increasingly from 1 to infinity. In this coordinate
$$
 F_a(z)=\frac{H_a(x)}{aJ_a(x)}
$$
is positive and strictly concave. Also $F_a(1)=1$ and **at fixed $z>1$** it increases strictly with $a$. The proof occupies the last two sections. This $F$ is local notation, distinct from the log-factorial interpolation in TASK-244.

### Curvature at stationary points

Write $C=H_t(m)$, $D=J_t(m)$, $U_i=E J_{a_i}(X_i)$. At a stationary point $E H_{a_i}(X_i)=C$ for every $i$, so all $U_i>0$. In category $i$, reweight rows by $H_{a_i}(X_i)/C$. Zeros disappear and the new mean of $z$ is $z_i=E X_i/(a_i C)$. The new mean of $1/F_{a_i}(z)$ is $a_i U_i/C$. Since a positive concave function has a convex reciprocal, Jensen gives
$$
 \frac{1}{U_i}\le \frac{a_i}{C}F_{a_i}(z_i).
$$
The $a_i/t$ weighted mean of $z_i$ is $m/(tC)>1$, since $m\ge2$. At least one argument therefore permits strict improvement when $a_i$ is replaced by $t$. Apply Jensen again, now across categories, to obtain
$$
 \sum_i\frac1{U_i}<\frac1C\sum_i a_i F_t(z_i)
 \le \frac{t}{C}F_t\left(\frac{m}{t C}\right)=\frac1D .
$$
By weighted Cauchy–Schwarz this makes the Hessian $D\mathbf1\mathbf1^\top-\operatorname{diag}(U_i)$ negative definite.

### From a local inequality to the global count

An unobserved category rules out a finite maximum or stationary point, since decreasing its shape strictly improves the likelihood for $m>0$. Otherwise at fixed $t$ the numerator log likelihood is strictly concave on the shape simplex, with Hessian $-\operatorname{diag}(U_i)$, and tends to $-\infty$ at its boundary. There is a unique inner maximum $a(t)$. The common value $\lambda(t)=E H_{a_i(t)}(X_i)$ and the shapes are smooth by the implicit function theorem. Indeed the linearized equations $-U_i\,da_i=d\lambda$, $\sum_i da_i=dt$ are invertible. For $M(t)=\ell(a(t))$ this gives
$$
 M'(t)=\lambda(t)-H_t(m),\qquad M''(t)=J_t(m)-1/\sum_i(1/U_i).
$$
Every zero of $M'$ is a joint stationary point, hence has $M''<0$. There can be at most one such zero. Two consecutive downward crossings are impossible, and the zeros are isolated and finite on any compact interior interval by continuity and the strict derivative there. If a zero exists the profile increases before it and decreases after it.

### Existence including the borderline case

Assume $m\ge2$ and every category observed. If every row is pure (only one occupied category), decreasing $t$ at fixed $p_i=a_i/t$ improves every row, since its probability is $p_i\prod_{j=1}^{m-1}(t p_i+j)/(t+j)$. Each factor after $p_i$ has derivative $j(p_i-1)/(t+j)^2<0$. Otherwise $M'$ is positive near zero, because
$$
 t M'(t)=\sum_i a_i E H_{a_i}(X_i)-t H_t(m)
 =E\,\#\{i:X_i>0\}-1+O(t).
$$
All terms with $j\ge1$ contribute $O(t)$ uniformly.

Set $u_i=E X_i/m$, $R_i=E\binom{X_i}{2}$, $T=\binom m2$ and $T_2=\sum_{j=0}^{m-1}j^2$. For a mixed row present, the **necessary and sufficient condition** for a unique finite fit is
$$
 \sum_i R_i/u_i>T.
$$
To see this, near $s=1/t=0$ use
$$
 L(p,s)=\sum_i E\sum_{j<X_i}\log(p_i+js)-\sum_{j<m}\log(1+js).
$$
At zero the simplex optimum is $u$. It extends smoothly nearby by the negative definite restricted Hessian, and by strict concavity agrees with the global simplex optimum for small positive $s$. Write $P(s)$ for the optimized value. Then $P'(0)=\sum_i R_i/u_i-T$ and $M'(t)=-s^2 P'(s)$. A positive sign gives a crossing, a negative one excludes it.

At equality, $L_{pp}=-m\operatorname{diag}(1/u_i)$ and $(L_{ps})_i=-R_i/u_i^2$ at $(u,0)$. Differentiating the simplex optimum gives $p_i'(0)=u_i(T-R_i/u_i^2)/m$ and
$$
 P''(0)=T_2-\sum_i \frac{E\sum_{j<X_i}j^2}{u_i^2}
 +\frac{1}{m}\left(\sum_i R_i^2/u_i^3-T^2\right).
$$
Under weights $X_i/(m u_i)$ apply Jensen to $(X_i-1)^2$. This gives
$$
 E\sum_{j<X_i}j^2=\tfrac13 E[X_i(X_i-1)^2]+R_i/3
 \ge 4 R_i^2/(3m u_i)+R_i/3.
$$
Since $\sum_i R_i^2/u_i^3\ge(\sum_i R_i/u_i)^2=T^2$ and $T_2=4T^2/(3m)+T/3$,
$$
 P''(0)\le \tfrac13(T-\sum_i R_i/u_i^2)<0 .
$$
Here every $u_i<1$ and $T>0$. Thus $M'$ is again positive near infinity and cannot have a downward crossing. In two categories $2(\sum_i R_i/u_i-T)=(\operatorname{Var}X_1-mu(1-u))/(u(1-u))$, giving the stated test. For $m=1$ the likelihood depends only on proportions and for $m=0$ it is constant.

## Proof of the interpolation lemma — dependence on shape

Let $\delta=1/a$, $y=x/a$, $L(w)=(1-e^{-w})/w$, $K(s)=L(ys)/L(\delta s)$. Scaling the integrals gives
$$
 \int_0^\infty K(s)e^{-s}\,ds=1/z,\qquad
 \int_0^\infty sK(s)e^{-s}\,ds=1/(z F_a(z)).
$$
As $y$ increases from $\delta$ to infinity the first integral decreases strictly from 1 to 0 by dominated convergence. Its $y$ derivative is strictly negative. Thus at fixed $z>1$ we have a smooth $y(\delta)>\delta$. All differentiations here are dominated locally by polynomials times $e^{-s}$ since $K\le1$ and the logarithmic derivatives below are bounded.

Write $\phi(w)=-w(\log L)'(w)=1-w/(e^w-1)>0$. Its logarithmic derivative in $\log w$ is strictly decreasing. Indeed
$$
 \frac{w\phi'(w)}{\phi(w)}
 =\frac{w[(w-1)e^w+1]}{(e^w-1)(e^w-1-w)}.
$$
In the basis $w^n/n!$ numerator and denominator start at $n=3$ with coefficient ratios $n(n-2)/(2^n-n-2)$. These decrease strictly from 1 to $4/5$ and onward, since for $n\ge4$ the numerator grows by a factor less than two and the denominator by more than two. The ratio of series is the mean of these ratios weighted by denominator terms. Differentiating in $\log w$ gives their strictly negative covariance with $n$.

Consequently $\phi(\delta s)/\phi(ys)$ increases strictly with $s$. Put $b=d\log y/d\log\delta$. At fixed $z$,
$$
 \frac{d\log K(s)}{d\log\delta}
 =\phi(ys)\left(\frac{\phi(\delta s)}{\phi(ys)}-b\right).
$$
Constancy of the first integral says $b$ is the mean of the ratio under weights $\phi(ys)K(s)e^{-s}$. The derivative of the second integral in $\log\delta$ is therefore the positive mass of these weights times the strictly positive covariance of $s$ with that ratio. This proves strict increase of $F_a(z)$ in $a$. At $z=1$ the two integrals equal 1.

## Proof of the interpolation lemma — concavity

Fix $a>0$ and abbreviate $H=H_a(x)$ and $J=J_a(x)$. In this section $m$ and $M$ are moments.

### Reduction to a moment inequality

Differentiate in $x$ and put $U=H'$, $V=-H''=J'$, $W=-J''$, $A=H-xU>0$, $B=UJ-HV$. Differentiation under the integrals is justified by exponential tails, with derivatives bounded near the origin on compact parameter intervals. The derivative of $F_a$ in $z$ is $H^2B/(J^2 A)$. Use $A'B-B'A=H[VJ-HW+x(UW-V^2)]$ and $dz/dx=A/(aH^2)>0$. After clearing positive factors the condition $F_a''(z)<0$ becomes
$$
 H^2J[VJ-HW+x(UW-V^2)]>2AB^2.
$$

Put $c=1/x\le1$, $\beta=1+a/x>1$, and use the probability law
$$
 \nu(dr)=Z^{-1}\frac{r^2 e^{-\beta r}}{1-e^{-cr}}dr,\quad r>0.
$$
Write $Q(r)=(e^r-1-r)/r^2$ and
$$
 m=E r,\quad u=E(1/r),\quad q=E Q,\quad M=E(rQ)/q.
$$
The substitution $r=xs$ gives
$$
 (H,J,U,V,W)=Z\big(c(q+u),c^2(1+qM),c^2u,c^3,c^4m\big).
$$
Consequently $A=Zcq$, $B=Z^2 c^4 q(uM-1)$ and the desired inequality becomes
$$
 (M-m)(1+qM)>2q^2\left(\frac{uM-1}{u+q}\right)^2. \tag{1}
$$
Here $M>m$ by strict monotonicity of $Q$, and $um\ge1$.

### Moment bounds

Write $L(r)=r/(1-e^{-cr})$, $g=(\log L)'$. Then $g>0$ and $-1/12\le g'\le0$. Indeed, for $z=cr$,
$$
 -g'/c^2=1/z^2-1/(4\sinh^2(z/2)).
$$
The lower bound 0 follows from $2\sinh(z/2)\ge z$. The upper bound $1/12$ follows from $2(1-z^2/12)(\cosh z-1)\le z^2$, by the power series.

Integration by parts in $r e^{-\beta r} L(r)$ gives
$$
 E[r^k(\beta-g)]=(k+1)E r^{k-1}\quad(k=0,1,2,3).
$$
Since $\beta-g$ is increasing, under weights proportional to $r^k$ its mean increases with $k$. Thus
$$
 u\le 2/m,\quad E r^2\le3m^2/2,\quad E r^3\le3m^3,\quad m\ge2/\beta.
$$
Also
$$
 m=E[r(r-m)(\beta-g)]
 \le 2\operatorname{Var}(r)/m+ E[r(r-m)^2]/12
 \le 2\operatorname{Var}(r)/m+m^3/6.
$$
For the first inequality, write $E_r$ for expectation under weights $r/m$. Since $E_r(\beta-g)=2/m$, the middle expression before bounding is
$$
 2\operatorname{Var}(r)/m+m\operatorname{Cov}_r(r,\beta-g).
$$
The independent-copies formula bounds the last covariance by $\operatorname{Var}_r(r)/12\le E_r[(r-m)^2]/12$. For the second use $E r^3\le3m^3$ and $E r^2\ge m^2$. From the first two nonconstant terms of $Q$,
$$
 q(M-m)=\operatorname{Cov}(r,Q)
 \ge (1/6+m/24)\operatorname{Var}(r),
$$
since $\operatorname{Cov}(r,r^2)=E[(r-m)^2(r+m)]$. Thus
$$
 M-m\ge m^2(1-m^2/6)(1+m/4)/(12q). \tag{2}
$$

Expand $1/(1-e^{-cr})$ geometrically to express $\nu$ as a mixture of Gamma laws of shape three and scales $s_j=1/(\beta+jc)$ with weights proportional to $s_j^3$. In a single component,
$$
 E r=3s,\quad E Q=\frac1{2(1-s)},\quad E(rQ)/E Q=f(s)=\frac{s(3-2s)}{1-s}.
$$
The last two identities follow by integrating the power series of $Q$. Define $v$ by $M=f(v)$. The function $f(s)=2s+s/(1-s)$ is increasing and convex. Under mixture weights tilted by $1/(1-s_j)$ the mean of $f(s_j)$ is $M$, so their mean scale is at most $v$ by Jensen, and at least the original mean scale by positive association. Also $v\le1/\beta$. The tilted mean of $1-s_j$ is $1/(2q)$. We obtain
$$
 2v\le m\le3v,\quad q\le q_*:=1/[2(1-v)],\quad 0<v<1.
$$

### Final scalar bounds

Because $u\le2/m$ and $(uM-1)/(u+q)$ increases with $u$, it suffices for (1) to show
$$
 R(m,q)=\frac{2q^2(2M-m)^2}{(M-m)(1+qM)(2+qm)^2}<1.
$$
For fixed $M,q$, its logarithmic derivative in $m$ is
$$
 \frac{m}{(2M-m)(M-m)}-\frac{2q}{2+qm},
$$
strictly increasing. Thus on any closed subinterval of $[2v,3v]$, the maximum occurs at an endpoint. For $qm\le2$, $R$ increases with $q$ since $q\partial_q\log R=4/(2+qm)-qM/(1+qM)>0$. At all $q>0$ one has
$$
 R<\frac{1}{m}\left(1+\frac1{4h(h-1)}\right),\quad h=M/m,
$$
by $q/(2+qm)^2\le1/(8m)$ and $q/(1+qM)<1/M$.

* At $m=2v$, when $v\ge2/3$ this last bound suffices since $h\ge5/2$. Otherwise $q_*m\le2$ and $1-R(2v,q_*)=(4v^2-5v+2)/(2-v)>0$.
* To treat the other endpoints, write $T(m,q)=(M-m)R(m,q)$. At $m=v(3-e v)$ for $e=0$ or $1/5$,
$$
 \frac{T(m,q_*)}{v^2}=\frac{4[3-v+e v(1-v)]^2}{(2-v)[4-v-e v^2]^2}<\frac{9}{4(2-v)},
$$
because $3-v+e v(1-v)<3(4-v-e v^2)/4$.
* For $m=3v$ and $v\ge4/7$ use $h\ge13/9$, $m\ge12/7$. For $1/5\le v\le4/7$ use $q_*m\le2$ and $(M-m)/v^2=1/(1-v)\ge9/[4(2-v)]$.
* If $0<v\le1/5$, put $m_0=v(3-v/5)$. Here $3v q_*\le2$. For $2v\le m\le m_0$, use the two endpoint bounds at $2v,m_0$. At $m_0$, $(M-m_0)/v^2=1/(1-v)+1/5>9/[4(2-v)]$ by clearing denominators. For $m_0\le m\le3v$, $T(m,q)$ decreases with $m$ and increases with $q$ here, whereas the right side of (2) increases with $m$ on this interval inside $(0,3/5]$. Since $m_0/v\ge74/25$ and $(1-v)(1+74v/100)$ decreases on $[0,1/5]$, we obtain
$$
 \frac{M-m}{v^2}\ge \frac16\left(\frac{74}{25}\right)^2
 \left(1-\frac{(3/5)^2}6\right)\frac45\left(1+\frac{74}{500}\right)
 >\frac54\ge\frac9{4(2-v)}>\frac{T(m,q)}{v^2}.
$$
This proves strict concavity throughout.
