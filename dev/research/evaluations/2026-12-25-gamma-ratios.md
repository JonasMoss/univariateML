# Counting roots for gamma ratios

For [#85](https://github.com/JonasMoss/univariateML/issues/85). The earlier Student notes named there were never pushed and could not be found on GitHub. The proofs here are new and do not use them. Student is the case $a=1/2$.

For $a>0$ and $x>0$ put
$$
R(x)=\frac{\Gamma(x+a)}{\Gamma(x)},\qquad D(x)=(\log R)'(x)=\psi(x+a)-\psi(x),\qquad f(x)=\frac1{x+a}-\frac1x .
$$
Then $R(x+1)=\frac{x+a}{x}R(x)$ and $D(x+1)=D(x)+f(x)$. The beta constant $\Gamma(x+a)/(\Gamma(x)\Gamma(a))$ only rescales $R$. The Student functions are $B(q)=R(q/2)/\sqrt\pi$ and $(\log B)'(q)=D(q/2)/2$ at $a=1/2$.

**Results.** Let $a>0$ be real and not an integer, and let $P$ be a nonzero real polynomial in $x,R,D,\dots,D^{(r)}$ of degree at most $d$.

1. $P$ has finitely many positive roots. Their number, with multiplicity, is at most some $N(a,r,d)$ that does not depend on the coefficients.
2. $N(a,r,d)$ can be computed when $a$ is algebraic, or computable and known to be transcendental. A bound that also holds for all $a$ at once exists, but its proof gives no value.
3. For $0<a<1$, a nonzero $P$ of degree one in $x,R,D$ has at most **three** positive roots. Three is sharp.
4. Given an oracle for the signs of real numbers, the roots of $P$ can be isolated and the sign of $P$ decided between them. No assumption that $a$ is rational is needed. Without the oracle this works if every root is simple and the leading coefficients at both ends are known to be nonzero.
5. For the beta prime with first shape held at $a$, scale and second shape free, the number of stationary fits is bounded in terms of $a$ and the number $k$ of distinct levels alone.

If $a$ is an integer then $R$ and $D$ are rational functions of $x$. Independence fails, but the root count is elementary.

The proofs are written and have not been independently reviewed or formalized. The [check script](2026-12-25-gamma-ratios/check.py) tests the identities numerically and proves the example count by interval arithmetic.

## Independence

**Theorem 1.** For noninteger $a>0$ the functions $x,R,D,D',\dots,D^{(r)}$ are algebraically independent over $\mathbb R$. So are their asymptotic series at $+\infty$.

*Setting.* Let $H$ be the field of formal series $\sum c_\alpha x^\alpha$ with real exponents whose support is well ordered from the top. The shift $\sigma:x\mapsto x+1$ acts on $H$ by the binomial series. If $\sigma h=h$, then $h$ is constant. Otherwise remove the constant term. The leading term $cx^\alpha$ has $\alpha\ne0$, and $\sigma h-h$ has leading term $c\alpha x^{\alpha-1}\neq0$.

Stirling's formula gives series in $H$ for $R$ and $D^{(j)}$ that satisfy the same shift equations. We write the same letters for them. A polynomial relation between the functions gives the same relation between the series, so it suffices to work in $H$. Every shift-stable subfield of $H$ containing $\mathbb R$ has constants $\mathbb R$. Let $K=\mathbb R(x)$.

*Lemma.* Let $M\subset H$ be a shift-stable field containing $K$, and let $t\in H$ be transcendental over $M$ with $\sigma t-t\in M$.

* If $h\in M(t)$ and $\sigma h-h\in M$, then $h=ct+g$ with $c\in\mathbb R$ and $g\in M$.
* If $h\in M(t)$ is nonzero and $\sigma h/h\in M$, then $h\in M$.

*Proof.* Write $h=wp/q$ with $w\in M$ and $p,q\in M[t]$ monic and coprime. The shift preserves degree and monicity in $t$. In the second case unique factorization gives $\sigma p=p$ and $\sigma q=q$. Both are then real constants, hence equal to one. In the first case the reduced denominators of $\sigma h$ and $h$ agree, so $\sigma q=q$ and $q=1$. Let $h$ have degree $n\ge1$ in $t$. Its leading coefficient is fixed by the shift, so it is a real constant $c$. If $n\ge2$, the coefficient of $t^{n-1}$ gives $\sigma v-v=\sigma t-t$ with $v=-h_{n-1}/(nc)\in M$. Then $t-v$ is constant and $t\in M$, a contradiction. $\square$

*The functions $D^{(j)}$.* Suppose they are dependent over $K$. Take the least $m$ such that $D^{(m)}$ is algebraic over $K_m=K(D,\dots,D^{(m-1)})$. Let its minimal polynomial have degree $n$ and next coefficient $b$. Applying the shift and using uniqueness gives $\sigma b+nf^{(m)}=b$. So $h=-b/n\in K_m$ satisfies $\sigma h-h=f^{(m)}$. Apply the first part of the lemma to $t=D^{(m-1)},\dots,D$ in turn. This leaves $g\in K$ and real $c_i$ with
$$
\sigma g-g=f^{(m)}-\sum_{i<m}c_if^{(i)} .
$$
Look at the poles at integers. On the right there is exactly one, at $0$, since $a\notin\mathbb Z$. On the left there are none if $g$ has none. If $g$ has some, let $p$ and $p'$ be the smallest and the largest. Then $p-1$ and $p'$ are distinct poles of $\sigma g-g$. This is a contradiction.

*The function $R$.* Suppose $R$ is algebraic over $M=K(D,\dots,D^{(r)})$, with minimal polynomial of degree $n$ and constant term $b\ne0$. The shift gives $\sigma b=\left(\frac{x+a}{x}\right)^nb$. The second part of the lemma, applied to $D^{(r)},\dots,D$, gives $b\in K$. The orders of $\sigma b/b$ at the integers sum to zero. Those of the right side sum to $-n$. This is a contradiction. $\square$

*Several shifts.* The same pole and order counts work for $a_1,\dots,a_s$ that are noninteger and pairwise incongruent modulo $\mathbb Z$. The orbit $-a_i+\mathbb Z$ isolates the $i$th pair. For the ratios one also needs that a monic polynomial in $t$ which the multiplicative shift preserves up to a factor is a power of $t$. This follows from the second part of the lemma.

## Finiteness and a uniform bound

**Theorem 2.** For noninteger $a>0$ and all $r,d$ there is $N(a,r,d)$ that bounds the number of positive roots, with multiplicity, of every nonzero $P$ of degree at most $d$.

*Proof.* List the monomials $u_1,\dots,u_M$ of degree at most $d$, where $M=\binom{r+3+d}{d}$. Let $W_i$ be the Wronskian of $u_1,\dots,u_i$. Since $R'=RD$, it is again a polynomial in $x,R,D,\dots,D^{(r+M)}$. The $u_i$ are linearly independent analytic functions, so $W_i$ is not identically zero. By Theorem 1 its asymptotic series is nonzero.

Each $W_i$ has finitely many positive roots. For large $x$ it is asymptotic to a nonzero multiple of a power of $x$. Near $0$ the only singularities are poles of $D^{(j)}$, so some $x^LW_i$ is analytic at $0$ and not identically zero. Between the two ends it is analytic.

Let $Z$ be the number of distinct positive roots of $W_1\cdots W_M$. They split $(0,\infty)$ into $Z+1$ open intervals. By Pólya's theorem a nonzero real combination of the $u_i$ has at most $M-1$ roots, with multiplicity, on an interval where no $W_i$ vanishes. At a root of some $W_i$, the multiplicity of a combination is at most a finite $\mu$, the largest order of a nonzero element of the finite-dimensional span there. Hence
$$
N\le(Z+1)(M-1)+Z\mu. \qquad\square
$$

**The bound can be computed.** Assume $a$ is algebraic, or computable and known to be transcendental.

* *Near infinity.* The Stirling coefficients lie in $\mathbb Q[a]$, so the first nonzero term of each $W_i$ can be found exactly. Explicit Stirling remainders then give $X$ beyond which no $W_i$ vanishes.
* *On $[0,X]$.* The function $x^LW_i$ is analytic for $\operatorname{Re}x>-a$. Cover $[0,X]$ by finitely many discs whose doubles lie in this region. Choose centers where interval arithmetic shows the function is nonzero. Jensen's formula bounds the number of roots in each disc by $\log_2$ of the maximum on the double disc over the value at the center.

This bounds $Z$. It also bounds $\mu$. At any point the nonzero elements of the span take exactly $M$ distinct orders $e_1<\dots<e_M$, and $W_M$ vanishes there to order $\sum_i(e_i-i+1)\ge e_M-M+1$. So $\mu$ is at most $M-1$ plus the largest multiplicity of a root of $W_M$, which Jensen's formula bounds as well.

The construction is explicit but I have not run it, and I expect its values to be far too large to be useful. The dependence on $a$ enters through $X$, the centers and the maxima.

**A bound for all $a$.** The functions $\Gamma|_{(0,\infty)}$ and $\exp$ are definable in one o-minimal structure (van den Dries and Speissegger, *The field of reals with multisummable series and the exponential function*, Proc. London Math. Soc. 81, 2000, 513–565; I have read the abstract and not the proof). The sets $\{x>0:P(x,R,\dots,D^{(r)})=0\}$ form a definable family with the coefficients and $a>0$ as parameters. Uniform finiteness bounds the number of their components by some $N(r,d)$. For noninteger $a$ and $P\neq0$ the components are the distinct roots. The same argument allows $\log$ and $\exp$ of the terms, provided the function is not identically zero on an interval. It gives no explicit number, and I know of no effective version. The function $\Gamma$ satisfies no algebraic differential equation (Hölder), so explicit bounds for Pfaffian functions do not apply.

## A sharp bound in degree one

**Theorem 3.** Let $0<a<1$ and $m\ge0$. A nonzero function $p(x)+\beta R(x)+\gamma D(x)$ with $p$ a real polynomial of degree at most $m$ has at most $m+2$ positive roots, with multiplicity. This is sharp.

*Proof.* The beta integral and one integration by parts give
$$
R(x)=\int_0^\infty(1-e^{-xt})\,\nu(t)\,dt,\qquad \nu(t)=\frac{a}{\Gamma(1-a)}\,e^t(e^t-1)^{-a-1},
$$
$$
D(x)=\int_0^\infty e^{-xt}\kappa(t)\,dt,\qquad \kappa(t)=\frac{1-e^{-at}}{1-e^{-t}} .
$$
Take the order $1,x,\dots,x^m,R,D$. The first $m+1$ Wronskians are positive constants. The next is a positive multiple of $R^{(m+1)}$, which has a fixed nonzero sign. Up to a positive factor the last is
$$
R^{(m+1)}D^{(m+2)}-R^{(m+2)}D^{(m+1)} .
$$
Put $s=m+1$, $A_i=\int e^{-xt}t^{i}\nu\,dt$ and $C_i=\int e^{-xt}t^{i}\kappa\,dt$. Then $R^{(s)}=(-1)^{s+1}A_s$ and $D^{(s)}=(-1)^sC_s$, so the last expression equals $A_sC_{s+1}-A_{s+1}C_s$. This is positive exactly if the mean of $t$ under the density proportional to $e^{-xt}t^s\kappa$ exceeds the mean under $e^{-xt}t^s\nu$. That holds since
$$
\frac{\kappa(t)}{\nu(t)}=\frac{\Gamma(1-a)}{a}\,(1-e^{-at})(e^t-1)^a
$$
is strictly increasing. No Wronskian vanishes, so Pólya's theorem gives the bound $m+2$. The $m+3$ functions form a Chebyshev system, so some nonzero combination vanishes at any prescribed $m+2$ points. $\square$

The case $m=1$ is result 3. For a combination of $D,\dots,D^{(r)}$ alone, $\sum_jc_jD^{(j)}$ is the Laplace transform of $\kappa(t)\sum_jc_j(-t)^j$. By variation diminution it has at most as many positive roots as $\sum_jc_j(-t)^j$, so at most $r$.

## Exact decisions

**Theorem 4.** Let $a$ and the coefficients of $P\ne0$ be computable. Suppose we can decide the signs of computable real numbers. Then a finite procedure isolates the positive roots of $P$ and gives its sign between them.

*Proof.* The first nonzero coefficient of the series at infinity exists by Theorem 1. The oracle finds it, and the Stirling remainders give a last possible root. The power series of $x^LP$ at $0$ gives a first possible root in the same way.

Every point of the remaining compact interval has a neighborhood on which some derivative $P^{(i)}$ has no root. By compactness, a search with interval arithmetic finds a finite cover by rational intervals with such certificates. On one of them $P^{(i-1)}$ is strictly monotone. Its signs at the ends decide whether it has a root, and bisection computes the root. This splits the interval into two on which $P^{(i-2)}$ is strictly monotone. Its signs at the ends, including the root just found, decide the next step. After $i$ steps the roots of $P$ are known. $\square$

This separates two questions.

* **Finiteness, bounds and termination** need no arithmetic input beyond Theorem 1.
* **Equality** is needed only where a computed number is exactly zero. For the end terms with $a$ and coefficients algebraic, the test at infinity is exact arithmetic. The test at zero involves $\psi^{(j)}(a)$, $\Gamma(a)$ and zeta values. In the interior it is needed only at a multiple root of $P$ or when comparing with another function at a root of $P$.

If all roots are simple and the leading terms are known, interval arithmetic alone terminates. The oracle cannot be removed in general by a known theorem. A multiple root of an irreducible $P$ with rational coefficients forces two independent algebraic relations between $x,R(x),D(x),\dots$ at one point. I know of no transcendence theorem, conditional on Schanuel or not, that excludes this. Real Schanuel says nothing about $\Gamma$ at such points.

## The Student argument for other shifts

| ingredient | which $a$ | what is needed |
|---|---|---|
| shift and pole argument (Theorem 1) | every noninteger $a>0$ | nothing more |
| uniform finiteness (Theorem 2) | every noninteger $a>0$ | nothing more |
| computed bound | algebraic or known transcendental $a$ | zero tests in $\mathbb Q[a]$ |
| one bound for all $a$ | all $a>0$ | definability of $\Gamma$ |
| exact isolation (Theorem 4) | every computable $a$ | sign oracle |
| degree-one bound (Theorem 3) | $0<a<1$ | nothing more |

Issue #85 proposed to do the Laplace transform recursion first for rational $a$. For $a=p/m$ the kernel $\kappa$ is a rational function of $e^{-t/m}$, which is presumably what that recursion used. Theorem 4 replaces it by local monotonicity and does not use the kernel.

## Worked example: beta prime with a held shape

The [beta prime](../../../univariateML-cpp/include/cppunivariate/distributions/betapr/README.md) with `shape1` held at $a$ has free scale $s$ and second shape $x$. At $a=1/2$ this is the square of a scaled half-Student variable with $2x$ degrees of freedom. At $a=1$ it is Lomax. For noninteger $a$ other than these, such as $a=1/3$, it lies outside both.

Let the positive levels be $y_1<\dots<y_k$ with counts $w_i$ and $n=\sum w_i$. All sums run over the levels. Put
$$
T(s)=\sum\frac{w_iy_i}{s+y_i},\qquad U(s)=\sum\frac{w_iy_i}{(s+y_i)^2}=-T'(s).
$$

**One equation.** The scale score vanishes exactly when $(a+x)T(s)=na$, so
$$
x(s)=a\,\frac{n-T(s)}{T(s)} .
$$
This is an increasing bijection of $(0,\infty)$, and for each $x$ the corresponding $s$ is the unique best scale. The stationary fits are therefore the roots of the derivative in $x$ of the scale-profiled likelihood,
$$
G(s)=nD(x(s))-\sum w_i\log(1+y_i/s).
$$

**Removing the logarithms.** Differentiation gives
$$
G'(s)=\frac{an^2U(s)}{T(s)^2}\,D'(x(s))+\frac{T(s)}s .
$$
Write $Q=\prod(s+y_i)$, $T=A_1/Q$ and $U=A_2/Q^2$. A root of $G'$ satisfies
$$
(x+a)A_1-anQ=0,\qquad an^2sA_2Q\,z+A_1^3=0,\qquad z=D'(x).
$$
Let $P(x,z)$ be the resultant in $s$. The first polynomial has degree $k$ in $s$ with constant leading coefficient $-an$. So $P$ is a nonzero constant times the product of the second polynomial over the roots $s_j(x)$ of the first. At $z=0$ this product is $\prod_jA_1(s_j)^3$. It is not identically zero, because $A_1(s_j)=0$ would force $Q(s_j)=0$, and $A_1$ and $Q$ have no common root. The second polynomial has degree at most $3k-1$ in $s$, so $P$ has degree at most $3k-1$ in $x$ and at most $k$ in $z$.

**Theorem 5.** For noninteger $a>0$ there are at most $1+N$ stationary fits, where $N=N(a,1,4k-1)$ is the bound of Theorem 2. This holds for all levels and all real positive weights. For fixed $k$ there is also a bound valid for all $a>0$ at once.

*Proof.* The map $s\mapsto x(s)$ is injective, so $G'$ has at most as many roots as $P(x,D'(x))$. Rolle gives one more for $G$. The last claim follows from uniform finiteness applied to the definable family $G$. It remains to exclude an identically zero $G$, which the behavior at $0$ below does for every $a>0$. $\square$

**The ends.** As $s\to0$ we have $sG(s)\to n^2/(a\sum w_i/y_i)>0$, so the profile starts by increasing. As $s\to\infty$, with $m_j=\frac1n\sum w_iy_i^j$,
$$
s^2G(s)/n\to\tfrac12\left[(1+1/a)\,m_1^2-m_2\right].
$$
If $m_2>(1+1/a)m_1^2$, the sample is more dispersed than a gamma with shape $a$ and the maximum is attained. If the inequality is reversed, the profile increases again toward the gamma limit. For rational data and rational $a$ this test is exact arithmetic.

**What is decided and what is not.**

| comparison | status |
|---|---|
| sign of the profile at both ends, $m_2\neq(1+1/a)m_1^2$ | exact for rational input |
| roots of $P$, hence of $G'$ | Theorem 4 |
| sign of $G$ at a root of $G'$ | intervals if nonzero. Zero means a multiple stationary fit and needs the oracle |
| number and position of stationary fits | follows from the row above |
| two finite fits with the same height | needs the oracle |
| a finite fit and the gamma limit with the same height | needs the oracle |

The heights contain $\log R(x)$ and $x\log(1+y_i/s)$ at roots $x,s$ that are not known to be algebraic. The theorem gives finitely many candidates and no equality test between them. Ties do occur for real levels by the [separation proof](2026-11-27-uniq-shape-math-report.md#betapr-held-shape1), so the oracle cannot be avoided by proving uniqueness.

**A sample.** Take $a=1/3$ and
$$
y=(1,1,1,1,1,16,608,608,608,3040).
$$
There are exactly three stationary fits. The check encloses $G$ and $G'$ on a finite cover of $e^{-8}\le s\le e^{13}$. On each cell $G$ has a fixed sign or is strictly monotone. Below $e^{-8}$ it uses $n-T\le s\sum w_i/y_i$ and $D(x)\ge\frac1x-\frac1{x+a}$. Above $e^{13}$, with $v=1/s$ and $\rho=1-m_1v$, it uses
$$
\frac{G}{nv^2}\le-\frac{m_2}2+m_3v+m_1^2\left(\frac12+\frac1{2a\rho}\right)+\frac{m_1^3v}{3\rho}+\frac{m_1^2}{12a^2}\left(\rho^{-2}-1\right),
$$
whose right side increases with $v$. This follows from $\frac1{1-e^{-t}}\le\frac1t+\frac12+\frac t{12}$ in the integral for $D$ and $T/n\le m_1v-m_2v^2+m_3v^3$. The values below come from ordinary 35-digit arithmetic.

| fit | scale | `shape2` | log likelihood |
|---|---:|---:|---:|
| maximum | 6.34970 | 0.288198 | **-57.35066** |
| saddle | 139.219 | 0.609352 | -57.64140 |
| maximum | 3228.85 | 3.11444 | -57.47151 |
| gamma limit | | | -57.50253 |

The lower maximum also beats the gamma limit. A search that starts from the gamma side can therefore stop at the wrong fit.

## Literature

* **Known ingredients.** Hölder's theorem gives differential independence of $\Gamma$. [Wang and Yao](https://arxiv.org/abs/2303.02767) prove that $x$ and $\Gamma(x+a_0),\dots,\Gamma(x+a_{n-1})$ are algebraically independent for shifts that are pairwise incongruent modulo $\mathbb Z$, and trace the shift case to Hardouin. Difference Galois theory treats both kinds of relation. I expect Theorem 1, which mixes one shift with derivatives, to follow from it. The proof here is elementary and also covers the formal series, which the computed bound needs.
* **Known method.** The Wronskian bound is Pólya's. Definability of $\Gamma$ on $(0,\infty)$ is due to van den Dries and Speissegger, and qualitative uniform finiteness follows at once.
* **Not found.** A short search found no computable uniform bound for this class, no analogue of the sharp bound in Theorem 3, and no bound for the number of beta prime fits. These are candidates for new results. A proper search, including MathSciNet and the Chebyshev system literature, should come before any claim of novelty.

## Open

Tracked in [#140](https://github.com/JonasMoss/univariateML/issues/140).

* A usable explicit bound for the stationary fits in Theorem 5. For Lomax, $a=1$, there are at most [$k-1$ finite winners](2026-12-16-pareto-peaks.md). Whether the same holds for other $a$ is not settled here.
* Theorem 3 for $a>1$, and sharp bounds in degree two.
* Whether height ties can be excluded for algebraic data when $a$ is not an integer.
