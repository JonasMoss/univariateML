# Shifted Gompertz against the optimized exponential

[Review #63](https://github.com/JonasMoss/univariateML/issues/63) · 2026-12-13 · Base `002d82707`

**Theorem (using [real Schanuel](../transcendence/README.md)).** For nonnegative rational observations
of positive total, at every joint stationary point with $b,\eta>0$, the ordinary
likelihood divided by the optimized exponential likelihood is transcendental.
In particular the two heights cannot tie. A [subsequent argument](2026-12-13-interior-comparisons.md) also separates
two positive-shape stationary points and gives uniqueness for nonconstant samples.

The key implication is unconditional. **If the ratio is algebraic, the two
exponents below are linearly independent over $\mathbb Q$.** After a single
Hermite–Lindemann step the proof uses only field algebra. It replaces the
[analytic continuation and endpoint comparisons](2026-11-25-sgomp-math-report.md#rational-samples-and-exponential-ties)
for this question. [Lean formalization #73](https://github.com/JonasMoss/univariateML/issues/73)
is pending.

## The two scores

Write $x_i=d k_i$ with $d>0$ rational and $k_i$ nonnegative integers, using
a common denominator. Put $S=\sum_i x_i>0$, $n$ the sample size and
$b_0=n/S>0$. Define

$$
 u=-bd,\quad t=e^u\in(0,1),\quad v_i=t^{k_i},\quad
 a_i=1-v_i,\quad V=\sum_i v_i,\quad h_i=1+\eta a_i.
$$

The log likelihood is $\ell=n\log b-bS-\eta V+\sum_i\log h_i$.
Here $V>0$, every $h_i\ge1$ and at least one $a_i>0$. Ordinary partial
differentiation, using $\partial_b v_i=-x_i v_i$, gives the stationary equations

$$
 V=\sum_i\frac{a_i}{h_i},\qquad
 \frac nb=S-\eta J,\qquad
 J=\sum_i x_i v_i(1+h_i^{-1}).
$$

In particular $S-\eta J=n/b>0$, so $b=n/(S-\eta J)$.
Multiplying the shape equation by $\prod_i h_i>0$ gives $F(\eta)=0$ for

$$
 F(Y)=\sum_i a_i\prod_{j\ne i}(1+Y a_j)
       -V\prod_j(1+Y a_j)\in\mathbb Q(t)[Y].
$$

At the stationary point,
$F(0)=n-2V=\sum_i(a_i-a_i/h_i)=\eta\sum_i a_i^2/h_i>0$.
Thus $F$ is nonzero. A zero observation contributes $v_i=1$, $a_i=0$,
$h_i=1$ and zero to $J$. In particular, with $z$ zeros, $z<V<n/2$ is
necessary. No division by $a_i$ or assumption that the degree is $n$ enters.

It follows that $\eta$ is algebraic over $\mathbb Q(t)$ and
$b\in\mathbb Q(t,\eta)$. If $t$ were algebraic over $\mathbb Q$, so would
be $u=-bd\ne0$, contradicting Hermite–Lindemann for $e^u=t$. Hence $t$
is transcendental.

## Independence under an algebraic likelihood ratio

Set
$$
 w=bS+\eta V-n,\qquad A=(b/b_0)^n\prod_i h_i,\qquad
 R=\exp(\ell(b,\eta)-\ell(b_0,0))=A e^{-w}.
$$
Both $A$ and $R$ are positive. Suppose $R$ is algebraic over $\mathbb Q$.
Then $K=\mathbb Q(t,\eta,R)$ is finite over $\mathbb Q(t)$ and contains
$u,w,t,e^w=A/R$. A tie simply takes $R=1$.

On $\mathbb Q(t)$ take the derivation $D=t\,d/dt$, possible since $t$
is transcendental. Extend it to $K$. For clarity, at each simple algebraic
adjunction with monic minimal polynomial $P$ and root $\alpha$, prescribe
$D\alpha=-P^D(\alpha)/P'(\alpha)$, where $P^D$ differentiates coefficients.
Separability in characteristic zero gives $P'(\alpha)\ne0$. The resulting
Leibniz rule on polynomial evaluations kills the ideal $(P)$, so descends
to the field. In particular $DR=0$ by the minimal polynomial over $\mathbb Q$.

Assume dependence. Since $u\ne0$, write $w=r u=-rbd$ with
$r=p/q\in\mathbb Q$, $p\in\mathbb Z$, $q\in\mathbb N_{>0}$.
The real exponential law gives $(A/R)^q=t^p$. Taking the field derivation
of this power identity and dividing by its nonzero common value gives
$q\,DA/A=p$ since $Dt=t$ and $DR=0$. Negative powers can equivalently be
moved to the left. Separately, the linear relation gives $Dw=-rd\,Db$.
Neither step uses an exponential chain rule for $D$.

Now $Dv_i=k_i v_i=x_i v_i/d$, including $k_i=0$. Expanding both expressions,

$$
 \begin{aligned}
 r=\frac{DA}{A}
 &=\frac nb Db+V D\eta-\frac{\eta}{d}\sum_i x_i v_i/h_i,\\
 -rd\,Db=Dw
 &=S Db+V D\eta+\frac{\eta}{d}\sum_i x_i v_i.
 \end{aligned}
$$

The first line uses the shape score. Subtracting the second and using the
rate score gives
$$
 r+rd\,Db=-\eta J\,Db-\eta J/d,
 \qquad (rd+\eta J)(Db+1/d)=0.
$$
The first factor cannot vanish. Indeed $bS-n=b\eta J$, hence
$-rbd=w=b\eta J+\eta V$ and $rd+\eta J=-\eta V/b<0$.
Consequently $Db=-1/d$ and $Du=1$.

## Why the derivation cannot have these values

In a field of transcendence degree one over $\mathbb Q$, $Du=1$ and
$Dt=t\ne0$ are incompatible. Indeed $u$ is transcendental since $D$ kills
algebraic numbers. Then $t$ is algebraic over $\mathbb Q(u)$ by the
transcendence degree bound. Write its monic minimal polynomial as
$H(X)=X^m+\sum_{j<m} c_j X^j$, with $m>0$ and $c_0\ne0$ since $t\ne0$.
Differentiating $H(t)=0$ and subtracting $mH(t)$ yields
$$
 \sum_{j<m}(Dc_j+(j-m)c_j)t^j=0.
$$
Minimality forces every coefficient to vanish, in particular $Dc_0=m c_0$.
But $D$ acts as ordinary formal differentiation on $\mathbb Q(u)$.
Writing $c_0=P(u)/Q(u)$ for nonzero rational polynomials gives
$P'Q-PQ'=mPQ$ as a polynomial identity by transcendence of $u$. The left
side has degree strictly below $\deg P+\deg Q$ or is zero, while the right
side is nonzero of precisely that degree. This contradiction proves independence.

**Conditional conclusion.** Real Schanuel for the independent pair $u,w$
requires $\mathbb Q(u,w,e^u,e^w)$ to have transcendence degree at least two.
It lies in $K$, of transcendence degree one. Thus under this hypothesis
$R$ cannot be algebraic.

## Rescaling

The ratio conclusion extends to a sample of positive total when all
observations are nonnegative rational multiples of one real scale
$c>0$. In fact $x_i=c x'_i$ replaces the rate $b$ by $b'=bc$ on the
rational sample $x'$. Both log likelihoods on the original sample
are their counterparts on $x'$ minus $n\log c$. Stationarity is
preserved by this invertible rate change, and the common shift cancels
in the comparison. The field argument applies in the rescaled units.

## Lean proof obligations

- Start from [the likelihood and exponential rate](../../lean/UnivariateML/Family/ShapeFacesShiftedGompertz.lean#L29).
  The [rate derivative](../../lean/UnivariateML/Family/ShapeFacesShiftedGompertz.lean#L240)
  is private. Expose a score identity or rederive it, and take the shape
  derivative at positive shape. The remaining family algebra needs only the
  two scores, the positivity conditions and the exponential power identities.
- Separate the generic field lemmas from the finite sums. One needs an Euler
  derivation on the rational function field transported by transcendental
  evaluation, extension across separable adjunctions, and the minimal-polynomial
  obstruction above. For the tie alone omit the adjunction of $R$. For the
  theorem above, rank one of real Schanuel can supply the single-exponent
  step if Hermite–Lindemann is unavailable.
- Apply the pair case of real Schanuel as an explicit hypothesis. No
  parameterization of an algebraic branch, seam limit, or asymptotic estimate
  for the conditional shape is required. This argument supplies no numerical
  separation bound or change to fitter behavior.
