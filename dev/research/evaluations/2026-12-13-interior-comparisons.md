# Interior likelihood comparisons for folded normal and shifted Gompertz

2026-12-13 · Base `499760382` · Written proof

**Theorem under real Schanuel.** Fix either family with both coefficients free.
Take nonnegative rational observations with positive total. At any two distinct
joint stationary points in the interior, the ratio of ordinary likelihoods is
transcendental. The same holds between any interior stationary point and the
optimized face. Thus every nonconstant sample in this class has a **unique
joint MLE**, including the possibility that it lies on the face.

The face is $\mu=0$ in the [folded normal](../../../univariateML-cpp/include/cppunivariate/distributions/foldnorm/README.md)
with $\mu\ge0$, and $\eta=0$ in the [shifted Gompertz](../../../univariateML-cpp/include/cppunivariate/distributions/sgomp/README.md)
with $\eta\ge0$. Both dossiers give existence for nonconstant samples and
unbounded likelihood for constant samples, including all zeros. The face
maximum is unique for positive total. Any other maximizer is stationary in
the interior, which proves the uniqueness consequence once the comparisons
are established.

The two-point comparison needs real Schanuel only up to rank three.
A stronger statement using higher ranks appears at the end.

## A common coordinate

Write $x_i=d k_i$ with $d>0$ rational and $k_i$ nonnegative integers.
Let $n$ be the sample size, $S=\sum_i x_i>0$, $L$ the ordinary likelihood
and $L_0$ the optimized face likelihood. In each family use a negative
exponent $u$ and $t=e^u\in(0,1)$. We will verify three facts.

1. At every interior stationary point, $t$ determines the point and
   $1/u=G(t)$ for a single real analytic function on $(0,1)$ algebraic
   over $\mathbb Q(T)$ in the argument $T$. At the point, $u$ is algebraic over $\mathbb Q(t)$
   and $t$ is transcendental over $\mathbb Q$.
2. At such a point, $(L/L_0)^h=A e^{-w}$ with $h$ a positive integer,
   $A>0$ and $A,w$ algebraic over $\mathbb Q(t)$.
3. For every rational $r$, $w-r u$ is transcendental over $\mathbb Q$.

We use a simple observation about algebraic analytic functions. On a
connected open interval, a real analytic function algebraic over $K(T)$
for $K$ the real algebraic numbers cannot vanish at a transcendental
argument unless it vanishes identically. Indeed a nonzero function has
a minimal polynomial over $K(T)$ with nonzero constant term. Clearing
denominators gives a polynomial identity with nonzero constant coefficient
in $K[T]$, impossible at such a zero. The identity holds on the whole
interval by analyticity. This also applies to sums, products and
compositions with $T\mapsto T^q$ for positive rational $q$ on $(0,1)$,
by algebraicity of rational powers and transitivity.

## Folded normal

Use physical units, $v=\sigma^2$, $a=\mu/v$, $m_2=\overline{x^2}$,
$u=-2ad$. This $t$ is the reciprocal of $Y$ in the
[half-normal comparison](2026-11-25-foldnorm-math-report.md#exact-and-near-ties).
Up to an additive constant the log likelihood is
$$
 -\tfrac n2\log v-\frac{n(m_2+\mu^2)}{2v}+\sum_i\log\cosh(ax_i).
$$
The location score gives $\mu=\overline{x\tanh(ax)}$. Substituting into
the variance score gives $v=m_2-\mu^2$. Thus with
$$
 M(T)=\frac1n\sum_i x_i\frac{1-T^{k_i}}{1+T^{k_i}},\qquad
 G(T)=-\frac{m_2-M(T)^2}{2d M(T)}
$$
we have $\mu=M(t)$ and $1/u=G(t)$. On $(0,1)$, $0<M(T)<\bar x$
and $M$ strictly decreases. An algebraic $t$ would give a nonzero
algebraic $u$ with algebraic exponential, contrary to Hermite–Lindemann.
Also $\mu$ is transcendental by nonconstancy of $M$.

The face optimum has $v=m_2$. Subtracting its log likelihood and doubling
gives the representation with
$$
 h=2,\qquad A=(m_2/v)^n\prod_i\frac{t^{k_i}+2+t^{-k_i}}4,\qquad
 w=2na\mu .
$$
For rational $r$,
$$
 w-r u=\frac{2\mu(n\mu+rd)}{m_2-\mu^2}.
$$
This is a nonconstant rational function of the transcendental $\mu$.
Its value is zero at argument zero and its numerator is nonzero as a
polynomial. This proves the third fact.

## Shifted Gompertz

Use $u=-bd$ and the [two scores](2026-12-13-sgomp-transcendence.md#the-two-scores).
For $0<T<1$ put $v_i=T^{k_i}$, $a_i=1-v_i$, $V=\sum_i v_i$.
Define $E=E(T)$ by
$$
 \sum_i\frac{a_i}{1+E a_i}=V,\qquad E>-1/\max_i a_i .
$$
This extension allows negative values solely for the analytic argument.
On that half-line the left side decreases from infinity to zero with
strictly negative derivative, so the solution is unique and real analytic
throughout $(0,1)$ by the implicit function theorem. Clearing denominators
gives an algebraic equation. For every $T$ the polynomial is nonzero
because the rational left side is strictly decreasing. Set
$$
 H_i=1+E a_i,\qquad J=\sum_i x_i v_i(1+1/H_i),\qquad
 D=S-EJ,\qquad G(T)=-D/(nd).
$$
At stationarity $\eta=E(t)$ by the shape score and $b=n/D(t)$ by the
rate score, so $D(t)>0$ and $1/u=G(t)$. Again an algebraic $t$ would give
an algebraic $E(t)$ and nonzero algebraic $u$, contradicting
Hermite–Lindemann. Zero observations give $H_i=1$ and contribute to $V$.

At the stationary point the ratio to the exponential fit $b_0=n/S$ has
$$
 h=1,\qquad A=(b/b_0)^n\prod_i H_i,\qquad w=bS+\eta V-n,
$$
where all functions are evaluated at $t$. Suppose $w-r u=c$ for rational
$r$ and algebraic $c$. Then the analytic algebraic function
$$
 n(S+rd)+(E V-n-c)D
$$
vanishes at $t$, hence on $(0,1)$. But as $T\uparrow1$, $V\to n$ and
$E\to-\infty$. Indeed for any fixed real lower bound on $E$, the sum
in the shape equation tends uniformly to zero above that bound as
all $a_i\to0$. Also $J\ge\sum_i x_i v_i\to S>0$, so $D\to+\infty$.
The displayed function tends to $-\infty$, a contradiction. Clearing $D$
before continuation avoids any need to control its zeros away from $t$.

## Irrational stationary coordinate ratios, unconditionally

For two different points $u_1,u_2$ are distinct. If proportional over
$\mathbb Q$, order them so $u_2=q u_1$ with $q>1$ rational.
Then $t_2=t_1^q$ and $qG(t_1^q)=G(t_1)$. The algebraic analytic
observation promotes this to $qG(T^q)=G(T)$ for all $0<T<1$.

Iteration gives $G(t_1^{q^m})=q^{-m}G(t_1)$ for every integer $m\ge0$.
Choose a nonzero polynomial $P(X,Y)$ over $\mathbb Q$ with
$P(T,G(T))=0$, dividing out the largest common power of $X$ so that
$P(0,Y)$ is nonzero. Let $j$ be the least degree in $P(0,Y)$ with
nonzero coefficient $c_j$. Then
$$
 0=q^{mj}P(t_1^{q^m},q^{-m}G(t_1))\ \longrightarrow\
 c_j G(t_1)^j\ne0.
$$
Every monomial containing $X$ vanishes in the limit since
$q^{mj}t_1^{q^m}\to0$. This contradiction proves irrationality of
$a_2/a_1$ for folded normal and $b_2/b_1$ for shifted Gompertz.
No assumption on simplicity, type or heights of the stationary points
enters this argument.

## Likelihood ratios under real Schanuel

Real Schanuel asserts that $m$ rationally independent real exponents
together with their exponentials generate a field of transcendence
degree at least $m$ over $\mathbb Q$. Applying it to $u_1,u_2$ proves
$t_1,t_2$ algebraically independent, since $u_i$ is algebraic over
$\mathbb Q(t_i)$.

The three exponents $u_1,u_2,w_2-w_1$ are rationally independent.
Otherwise $w_2-r_2u_2=w_1-r_1u_1$ for suitable rationals $r_i$.
The common value is transcendental by the third fact and algebraic
over each $\mathbb Q(t_i)$. Each $t_i$ would then be algebraic over
the field generated by this value, contradicting their independence.

An algebraic $L_2/L_1$ would give
$$
 e^{w_2-w_1}=(A_2/A_1)(L_1/L_2)^h
$$
algebraic over $\mathbb Q(t_1,t_2)$. All three exponents and their
exponentials would be algebraic over that field of transcendence
degree two, contradicting real Schanuel. For one interior point against
the face, $u,w$ are rationally independent by the third fact, and an
algebraic ratio would similarly force $e^w$ algebraic over $\mathbb Q(t)$.

## Extension to arbitrary finite sets

Under full real Schanuel, for any $m$ distinct interior stationary points
the $2m$ numbers
$$
 t_1,\ldots,t_m,\quad L_1/L_0,\ldots,L_m/L_0
$$
are algebraically independent. We give the extra argument separately
because it is unnecessary for uniqueness.

First choose a rational basis $u_1,\dots,u_s$ from the stationary
exponents. Real Schanuel makes $t_1,\dots,t_s$ algebraically independent
as before. If another exponent $u_*=\sum_i c_i u_i$ occurs, at least
two coefficients $c_i,c_j$ are nonzero by the irrationality result.
Also $t_*=\prod_i t_i^{c_i}$ is algebraic over the basis field
$F=\mathbb Q(t_1,\dots,t_s)$. On $F$ use the Euler derivations
$D_i=t_i\partial_{t_i}$, extended uniquely through the finite algebraic
adjunctions of $t_*$ and all the exponents in characteristic zero.
See the [derivation construction](2026-12-13-sgomp-transcendence.md#independence-under-an-algebraic-likelihood-ratio).

By the power identity after clearing denominators, $D_i t_*=c_i t_*$.
On $\mathbb Q(t_*,u_*)$ this gives $D_i=c_i\delta$ by uniqueness of
extension, with $\delta t_*=t_*$. On $\mathbb Q(t_k,u_k)$ for basis
indices $k\ne i$, $D_i$ is zero. Consequently
$$
 c_i c_j\delta^2 u_*=D_iD_j u_*=\sum_k c_k D_iD_j u_k=0.
$$
Here $D_j u_j$ lies in $\mathbb Q(t_j,u_j)$ by algebraic differentiation.

This is impossible. On a finite extension of $\mathbb Q(t_*)$ the
constants of $\delta$ are algebraic over $\mathbb Q$, since a
transcendental constant would make $t_*$ algebraic over a constant
field and thus constant. So $\delta u_*=C$ is algebraic. If $C=0$,
$u_*$ is algebraic. Otherwise on $\mathbb Q(C,t_*)$ the derivation is
$t_*\partial_{t_*}$. Differentiating the monic minimal polynomial
of $u_*$ over that field at its root yields a polynomial of degree
strictly less than the original degree $l$. All coefficients vanish, including
$\delta p_{l-1}+l C$ for the next-to-leading coefficient $p_{l-1}$.
The Euler derivative of a rational function has zero constant term in
its Laurent series at zero, ruling out $C\ne0$. Finally $u_*$ cannot
be algebraic either. Indeed $G(T)$ is nonconstant by the family formulas
(for folded normal by strict decrease of $M$, for shifted Gompertz by
divergence of $D$ at one), so $G(t_*)=1/u_*$ is transcendental by the
analytic observation. This proves $s=m$.

Now all $u_i,w_i$ together are rationally independent. In any rational
relation with a nonzero coefficient of $w_i$, solving for $w_i-r u_i$
would make that transcendental value algebraic over the field of all
other $t_j$. As it is algebraic over $\mathbb Q(t_i)$ too, $t_i$ would
be algebraic over the other coordinates. Real Schanuel applied to the
$2m$ exponents therefore gives the claim, since all exponents and
exponentials are algebraic over the field of the displayed $2m$ numbers.

## Scope

Common positive rescaling multiplies $\mu,\sigma$ by the scale factor
or divides $b$ by it, leaving $\eta$ unchanged. The exponent coordinates
stay fixed when the grid step is rescaled too. Every ordinary likelihood
acquires the same factor, so the comparisons extend to data on any common
positive real multiple of a rational grid. Positive rational weights reduce
to multiplicities by clearing denominators, raising the ratios to a common
positive integer power. These results give no numerical separation bound
or unconditional exclusion of ties on the stated free masks.

## Extension beyond a rational grid

**Theorem.** Allow any nonnegative real algebraic observations of positive
total. Let $d_1,\ldots,d_r$ be a rational basis of their rational span,
rescaled by a common positive rational factor so that
$x_k=\sum_j m_{kj}d_j$ with integer $m_{kj}$. Put $p=2a$ for folded
normal and $p=b$ for shifted Gompertz. At $m\ge1$ distinct interior
stationary points, the following $mr+m$ numbers are algebraically independent
under real Schanuel through rank $mr+m$.

$$
 t_{ij}=\exp(-p_i d_j)\quad(1\le i\le m,\ 1\le j\le r),
 \qquad R_i=L_i/L_0\quad(1\le i\le m).
$$

For transcendence of a single face comparison, ranks through $r+1$ suffice.
For a pair of interior points, ranks through $2r+1$ suffice for transcendence
of their likelihood ratio. Hence the same uniqueness theorem holds for
nonconstant algebraic data under this latter assumption. Common positive
rescaling and positive rational weights work as above.

### The stationary rate as a function of the exponential coordinates

Use $K$ for the real algebraic numbers. For a variable $p>0$ set
$v_k=\exp(-p x_k)$. Define a function $C$ by the following formulas.

- For folded normal put $M=\overline{x_k(1-v_k)/(1+v_k)}$ and
  $C=2M/(m_2-M^2)$.
- For shifted Gompertz use $E,V,H_k,J,D$ from the shape equation above
  with $a_k=1-v_k$, and put $C=n/D$.

Thus $C(p_i)=p_i$ at a stationary point. Each $p_i$ also determines the
other parameters by the same scores, so the $p_i$ are distinct.
Write $C=N/B$ using the displayed numerators and denominators.
Both $N,B$ are analytic on $p>0$, including at any zeros of $B$.
As functions of the $v_k$ they are semialgebraic over $K$ and algebraic
over $K(v_1,\ldots,v_n)$ at each point. Indeed the shifted Gompertz
branch is specified uniquely by its rational equation and $H_k>0$.
The cleared polynomial is nonzero by strict decrease. This description
uses $v_k=1$ for zeros and $0<v_k<1$ otherwise.

We need that the Laurent expansion of $C$ at $p=0$ has **infinitely
many nonzero coefficients**. First, $C$ is meromorphic there. For folded
normal this follows directly. For shifted Gompertz take $x_* = \max_k x_k$
with multiplicity $l$, put $a_*=1-\exp(-p x_*)$, and set $H_*=1+E a_*$.
The functions $\rho_k=a_k/a_*$ extend analytically with values $x_k/x_*$
at zero. The shape equation multiplied by $H_*$ becomes

$$
 l a_*+H_*\sum_{x_k<x_*}\frac{a_k}{1-\rho_k+H_*\rho_k}-H_*V=0.
$$

At $(p,H_*)=(0,0)$ its derivative in $H_*$ is $-n$. The analytic solution
has $H_*'(0)=l x_*/n>0$, so all $H_k$ are positive for small positive
$p$ and uniqueness selects precisely the required branch. Thus $E,J,D$
are meromorphic. Also $E\to-\infty$, $J\ge\sum_k x_k v_k\to S>0$,
so $D\to+\infty$. In both families $C\to0$ at zero and $C$ is positive
for small positive $p$, hence nonconstant.

If $C$ were a finite Laurent polynomial, its algebraic equation over
the field generated by the functions $v_k$ over $K$ would give
$$
 \sum_\gamma e^{-\gamma p} P_\gamma(C(p))=0
$$
for finitely many distinct real $\gamma$ and polynomials over $K$, some
$P_\gamma\ne0$. Indeed one clears denominators in the field of functions
and collects equal exponents, so a nonzero coefficient survives. The
algebraicity here follows from the same formulas, with the shape polynomial
nonzero even after substitution since it is nonzero at every positive $p$.
Substituting the alleged Laurent polynomial and multiplying by a power
of $p$ gives polynomial coefficients in $p$, some nonzero by nonconstancy.
The identity continues to every $p>0$. Dividing by $e^{-\gamma p}$ for the
smallest $\gamma$ with nonzero coefficient and sending $p$ to
infinity would force a nonzero polynomial to tend to zero. This proves
the assertion.

### Separating all the exponents

Take a rational basis $z_1,\ldots,z_s$ for the span of the $-p_i d_j$,
again rescaled so all their coordinates are integers. Each $v_k(p_i)$
is a Laurent monomial in $y=(e^{z_1},\ldots,e^{z_s})$. Hence each
$p_i=C(p_i)$ is algebraic over $K(y)$, as is every $z_l$.
Real Schanuel at rank $s\le mr$ implies algebraic independence of $y$
over $K$.

Suppose $\sum_i \alpha_i p_i=0$ for $\alpha_i\in K$. Replace each
$p_i$ in this equality by the formula for $C$ applied to its monomials
in $y$. The set of positive tuples satisfying that equality, with all
branch conditions and nonzero denominators, is semialgebraic over $K$
by real quantifier elimination. It contains an open neighborhood of $y$.
Indeed no nonzero polynomial in a finite sign description can vanish
at an algebraically independent tuple. In particular the equality persists
at $(e^{\lambda z_l})_l$ for $\lambda$ near one. Thus
$$
 \sum_i \alpha_i C(\lambda p_i)=0 .
$$
After multiplication by $\prod_i B(\lambda p_i)$ this is an analytic
identity on $\lambda>0$, hence holds also near zero where every denominator
is nonzero for positive $\lambda$. Comparing Laurent coefficients gives
$\sum_i \alpha_i p_i^k=0$ for arbitrarily large integers $k$. Dividing
by the largest $p_i^k$ with nonzero coefficient and passing to the limit
rules out any nonzero coefficient. Thus the $p_i$ are linearly independent
over $K$. In particular the $-p_i d_j$ are rationally independent by the
basis property of the $d_j$. We have $s=mr$, and the $t_{ij}$ themselves
are algebraically independent by Schanuel at this rank.

### Adding the likelihoods

At each point the same formulas give $R_i^h=A_i e^{-w_i}$, where $A_i,w_i$
are algebraic over the field of its own row of $t_{ij}$ over $K$.
For every $\beta\in K$, the value $w_i-\beta p_i$ is transcendental.
Indeed if it equaled $c\in K$, the same open-neighborhood argument for
that row would give an identity near $p_i$ on replacing the rate in the
expression by $C(p)$ and using $v_k(p)$. For folded normal $w_i=np_iM(p_i)$, so this gives
$$
 2M(nM-\beta)=c(m_2-M^2),
$$
impossible since $M$ varies strictly and the polynomial coefficients
cannot agree. For shifted Gompertz it gives
$$
 n(S-\beta)+(EV-n-c)D=0,
$$
which continues to all positive $p$ and tends on the left to $-\infty$
as $p\downarrow0$.

Consequently the $-p_i d_j$ and the $w_i$ together are rationally
independent. A relation involving $w_i$ would make a transcendental
$w_i-\beta p_i$ algebraic over the field of all other rows. It is already
algebraic over its own row. These fields cannot share such a value even
in their algebraic closures. Adjoining the value to $K$ would reduce
the transcendence degrees of the two blocks to $r-1$ and $(m-1)r-1$
for $m\ge2$, leaving transcendence degree at most $mr-1$ over $K$. For $m=1$
the relation directly contradicts transcendence.

Finally every exponent and exponential is algebraic over
$K((t_{ij})_{ij},(R_i)_i)$ by the height formulas. Schanuel at rank
$mr+m$ proves the asserted independence. To compare two interior points
one can instead add only $w_2-w_1$ to their $2r$ independent exponents.
An algebraic ratio would make $e^{w_2-w_1}$ algebraic over the two rows,
contradicting rank $2r+1$.
