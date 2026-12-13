# Distinct stationary Lomax rates on algebraic samples

[Review #61](https://github.com/JonasMoss/univariateML/issues/61) · 2026-12-13 · Base `42f3ba8bb`

**Theorem (conditional on real Schanuel).** Let $n\ge1$ and let all $x_i$ be
positive real algebraic numbers. In the uncensored Lomax model with rate and
shape free, distinct positive stationary rates of the shape profile have
distinct likelihoods. Consequently, if a finite joint MLE exists, it is unique.

The argument needs only the following case of real Schanuel. If $u,v$ are
linearly independent over $\mathbb Q$, then
$\mathbb Q(u,v,e^u,e^v)$ has transcendence degree at least two.
We use classical Hermite–Lindemann for the single-exponent step. Rank one of
real Schanuel would also suffice for that step. This is a written proof.
[Lean formalization #71](https://github.com/JonasMoss/univariateML/issues/71) is pending.

## Profile and stationarity

Write $r=\lambda$ in the original units. The [dossier](../../../univariateML-cpp/include/cppunivariate/distributions/lomax/README.md)
and [Lean profile](../../lean/UnivariateML/Family/Lomax.lean#L214) use the normalized
rate $r\bar x$ with observations $x_i/\bar x$, leaving every product $rx_i$
unchanged. Below $q$ denotes a ratio of log averages. We follow the
[ties report](2026-11-25-ties-math-report.md#L49) for $U,B$. The dossier calls
our $U$ its $B$.

Let $K$ be the field of real algebraic numbers. Put

$$
 P(r)=\prod_i(1+rx_i),\quad A(r)=\frac{\log P(r)}n,\quad
 U(r)=\frac1n\sum_i\frac{rx_i}{1+rx_i},\quad B(r)=\frac{U(r)}{1-U(r)}.
$$

For $r>0$, $P(r)>1$, $A(r)>0$ and $0<U(r)<1$. The mean log likelihood
$\log\kappa+\log r-(\kappa+1)A(r)$ has shape derivative $1/\kappa-A(r)$,
strictly decreasing through zero at $\kappa=1/A(r)$. Hence the unique
conditional maximum gives

$$
 \ell(r)=\log r-\log A(r)-A(r)-1,\qquad
 r\ell'(r)=1-U(r)/A(r)-U(r),
$$

since $rA'=U$. Thus $\ell'(r)=0$ exactly when $A(r)=B(r)$.
In particular, every positive stationary rate is transcendental.
An algebraic rate would make $nB(r)$ nonzero algebraic with algebraic
exponential $P(r)$, contradicting Hermite–Lindemann.

## Why a tie leaves at most one transcendental generator

Define $D(X)=nP(X)-XP'(X)=\sum_i\prod_{j\ne i}(1+Xx_j)$.
Then $U=rP'/(nP)$ and $B=rP'/D$. Both $D$ and $P'$ are positive for
positive arguments and have degree exactly $n-1$, including for repeated
observations. At stationary rates only, the following rational expression
represents the rescaled likelihood.

$$
 e^{n(\ell(r)+1)}=F(r),\qquad
 F(X)=\frac{D(X)^n}{P'(X)^n P(X)}.
$$

Suppose $0<r_1<r_2$ are stationary and tie. With $c=F(r_1)>0$, the polynomial

$$
 D(X)^n-cP'(X)^n P(X)\in K(r_1)[X]
$$

vanishes at $r_2$. Its terms have degrees $n(n-1)$ and $n^2$ respectively.
It is nonzero, even if numerator and denominator share factors. This proves
both nonconstancy of $F$ and algebraicity of $r_2$ over $K(r_1)$. This
extra relation was missing from the [earlier discussion](2026-11-25-ties-math-report.md#L43).

Write $A_i=A(r_i)$. Both $A_i=B(r_i)$ belong to $K(r_1,r_2)$ and both
$e^{A_i}$ are algebraic over it, as roots of $Y^n-P(r_i)$. Since
$K/\mathbb Q$ is algebraic, the four numbers generate a field of
transcendence degree at most one over $\mathbb Q$. Real Schanuel forces
rational dependence of $A_1,A_2$. Since $A'=U/r>0$, we have
$0<A_1<A_2$, so $A_2/A_1=q=a/b$ for integers $a>b>0$.

## Checking the original elimination

Equality of log likelihoods gives
$\log(r_2/r_1)=\log q+A_2-A_1$. Set $E=\exp((q-1)A_1)$.
Then $r_2=qr_1 E$, $P(r_2)=P(r_1)E^n$ and
$E^{bn}=\exp(n(a-b)A_1)=P(r_1)^{a-b}$. Put

$$
 T=1/r_1,\qquad Z=T/E,\qquad H(X)=\prod_i(X+x_i).
$$

Since $Zr_2=q$ and $T^nP(r_1)=H(T)$, we get

$$
 \begin{aligned}
 \prod_i(Z+qx_i)&=Z^n P(r_2)=T^nP(r_1)=H(T),\\
 Z^{bn}H(T)^{a-b}
 &=T^{bn+n(a-b)}P(r_1)^{a-b}/E^{bn}=T^{an}.
 \end{aligned}
$$

Thus the following polynomials in $K[X,Y]$ vanish at $(T,Z)$.

$$
 f(X,Y)=\prod_i(Y+qx_i)-H(X),\qquad
 g(X,Y)=Y^{bn}H(X)^{a-b}-X^{an}.
$$

Let $R(X)=\operatorname{Res}_Y(g,f)$. At $X=T$ and $X=0$ the leading
coefficients in $Y$ are $H(X)^{a-b}$ and $1$, both nonzero. Hence both
specializations preserve degrees $bn,n$ and commute with the Sylvester
determinant. The common root $Z$ gives $R(T)=0$. To check that $R$ is
nonzero, $g(0,Y)$ is a nonzero multiple of $Y^{bn}$, and
$f(0,0)=(q^n-1)H(0)>0$. In this order the exact value is

$$
 R(0)=H(0)^{n(a-b)}\big((q^n-1)H(0)\big)^{bn}>0.
$$

This evaluates a polynomial, without assuming any likelihood identity near
$X=0$. It makes $T$ algebraic over $K$, hence algebraic over $\mathbb Q$.
Then $r_1=1/T$ is algebraic, a contradiction. This completes the proof.

## An independent strengthening

**Unconditional lemma.** At any two distinct positive stationary rates on the
specified sample, $A_2/A_1$ is irrational, regardless of their heights.

Order the rates as above. A rational ratio $q=a/b>1$ would give two relations
from the definition of $A$ and stationarity alone.

$$
 P(r_2)^b=P(r_1)^a,\qquad B(r_2)=q B(r_1).
$$

The first relation suggests scaling the two rates with different powers of
one variable. Let $t=r_1^{-1/b}>0$ and $y=t^a r_2$, so $r_1=1/t^b$ and
$r_2=y/t^a$. Define

$$
 L(S,Y)=\prod_i(S+Yx_i),\quad M=\partial_S L,\quad N=Y\partial_Y L .
$$

Direct substitution gives
$P(Y/S)=S^{-n}L(S,Y)$ and $B(Y/S)=N(S,Y)/(S M(S,Y))$ for $S,Y>0$.
After clearing the positive denominators, $(t,y)$ is a common zero of

$$
 \begin{aligned}
 f_*(X,Y)&=L(X^a,Y)^b-L(X^b,1)^a,\\
 g_*(X,Y)&=N(X^a,Y)M(X^b,1)-qX^{a-b}N(X^b,1)M(X^a,Y).
 \end{aligned}
$$

Put $c_0=\prod_i x_i>0$ and $d_0=\sum_i\prod_{j\ne i}x_j>0$.
The respective degrees in $Y$ are $nb,n$ since the second term of $g_*$
has degree at most $n-1$. At $X=0$ the polynomials become

$$
 c_0^bY^{nb}-c_0^a,\qquad n c_0 d_0 Y^n .
$$

Both retain full degree and they have no common root. The leading
coefficients at $X=t$ are $c_0^b$ and $n c_0 M(t^b,1)>0$, again nonzero.
Exactly the same resultant argument makes $t$ algebraic, contradicting
transcendence of $r_1=t^{-b}$. This proves the lemma.

**Conditional corollary.** Under real Schanuel, any two distinct positive
stationary rates are algebraically independent over $K$. Indeed the lemma
makes the two exponents rationally independent, and the four numbers in
Schanuel's bound are algebraic over $K(r_1,r_2)$. Thus this latter field has
transcendence degree two. Since $F$ is nonconstant, each $r_i$ is algebraic
over $K(F(r_i))$ by the degree calculation above. The two values $F(r_i)$
are therefore algebraically independent as well. In particular the ratio
of the two ordinary likelihoods, $F(r_2)/F(r_1)$, is transcendental.
The common factor $e^{-n}$ cancels in the ratio.

## Scope and consequences

- A finite joint maximizer is interior and must use the unique conditional
  shape. Two different joint maxima would therefore give two different
  stationary rates at the same height. No simplicity or root count is needed.
  Multiple local maxima with different heights remain possible.
- The [finite/exponential exclusion](2026-11-25-ties-math-report.md#L47)
  is unconditional. On these algebraic samples an attained finite maximum
  strictly beats the optimized exponential. In the dossier's existence
  test one may therefore replace the weak witness by a strict witness.
  The weak test remains the appropriate general real-data statement.
- Assuming real Schanuel, the free observation $a_*$ of the
  [21-observation crossing](2026-11-25-lomax-uniq-math-report.md#exact-tie-construction)
  is transcendental. All the other observations are integers.
- Positive rational weights reduce to integer multiplicities by clearing
  denominators. Common positive rescaling of all observations by $s$ replaces
  $r$ by $r/s$ and subtracts $\log s$ from the mean log likelihood. Hence
  the exclusion also applies when all sample ratios are algebraic.
- The proof allows $n=1$ and constant samples (then $A=\log(1+rx)<rx=B$,
  so there is no stationary rate). Strict positivity matters at $H(0)$.
  Zero observations, arbitrary real weights and censoring are outside the
  argument. Positive finite binary64 observations are rational. The result
  gives no numerical separation bound or change to a fitter certificate.
