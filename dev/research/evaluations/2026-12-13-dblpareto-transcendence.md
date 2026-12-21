# Double Pareto likelihood ratios with one rate held

[Review #62](https://github.com/JonasMoss/univariateML/issues/62) · 2026-12-13

**Theorem (using [real Schanuel](../transcendence/README.md)).** Let $x_1,\ldots,x_n>0$, $n\ge1$,
with all $x_\ell/x_1$ algebraic. Hold exactly one of the two rates at a
positive algebraic number $h$ and leave the kink free. At each distinct
observed kink take the supremum of the ordinary sample likelihood over
the other positive rate. The ratio of these suprema at any two distinct
observed kinks is transcendental. This includes comparisons with the
one-sided face where the supremum is approached as the free rate diverges.

In particular, distinct candidates cannot tie on positive rational data
with an algebraic hold. The [one-rate crossing theorem](2026-11-25-dblpareto-math-report.md#one-held-rate)
therefore gives a transcendental crossing rate for every pair when the
sample ratios are algebraic. The proof below replaces analytic continuation
with a polynomial identity. [Real Schanuel](../transcendence/README.md)
is an explicit assumption throughout. This is a written proof.
[Lean formalization #72](https://github.com/JonasMoss/univariateML/issues/72) is pending.

## Profile including the face

Write $z_\ell=\log x_\ell$ and $c=\log b$ for a kink at $b$. With the
left rate $\alpha=h$ held, define
$$
u(c)=\frac1n\sum_\ell(c-z_\ell)_+,\qquad
t(c)=\frac1n\sum_\ell(z_\ell-c)_+.
$$
If the right rate $\beta=h$ is held, negate both the log observations
and the log kink before using these definitions. In either orientation
$u$ measures the held side and $t$ the free side. The ordinary likelihood
with free rate $r$ is
$$
\frac{1}{\prod_\ell x_\ell}
\left(\frac{hr}{h+r}\right)^n \exp[-n(hu+rt)].
$$
The orientation changes only the distances used in the formula.
Order two distinct observed log knots in this orientation as $c_i<c_j$.
Then $t_i>t_j\ge0$ since every summand decreases weakly and an observation
at $c_j$ gives strict decrease.

Put $s=ht$ and $y=(s+\sqrt{s^2+4s})/2$. For $t>0$ the
[conditional optimizer](2026-11-25-dblpareto-math-report.md#all-eight-masks)
satisfies $t=h/[r(r+h)]$, so $y=h/r$. For $t=0$ the likelihood increases
to its supremum as $r\to\infty$, with $y=0$. This occurs at the maximum
observation for held $\alpha$ (power face) and the minimum for held
$\beta$ (Pareto face), with the endpoint included. In both cases
$s=y^2/(1+y)$ and $y/(1+y)=y-s$. Thus the profiled ordinary likelihood is
$$
\mathcal L_k=\frac{h^n}{\prod_\ell x_\ell}
(1+y_k)^{-n}\exp[-n(hu_k+y_k-s_k)].
$$
In particular the common sample scale cancels. Write
$$
W=h(u_j-u_i)-(y_i-y_j)+(s_i-s_j),\qquad
\frac{\mathcal L_i}{\mathcal L_j}
=\left(\frac{1+y_j}{1+y_i}\right)^n e^{nW}.
$$

## An algebraic ratio forces a linear form

Put $\Delta u=u_j-u_i$. Only $t_i,t_j,\Delta u$ are needed for
this pair. Each is a rational linear combination of log observation
ratios, since each nonzero summand of a distance at an observed knot is a
signed log ratio. In fact $e^{nt_i},e^{nt_j},e^{n\Delta u}$ are products
of algebraic ratios and their inverses, so $e^{t_i},e^{t_j},e^{\Delta u}$
are algebraic. Choose a basis $a_1,\ldots,a_m$ from $t_i,t_j,\Delta u$
for their rational span. Then $1\le m\le3$ and every $e^{a_d}$ is algebraic.
The values $s_i,s_j,\Delta u$ are homogeneous linear forms evaluated at
$a$ with algebraic coefficients.

Real Schanuel says that a rationally independent family of real numbers
together with its exponentials generates a field of transcendence degree
at least the size of the family over $\mathbb Q$. Applied to $a$, this
makes the $a_d$ algebraically independent over $\overline{\mathbb Q}$,
since adjoining algebraic elements preserves transcendence degree.
Set $K=\overline{\mathbb Q}(a_1,\ldots,a_m)$. Both $y_k$ are algebraic
over $K$ by their quadratic equations, so $W$ is algebraic over $K$.

Suppose $\mathcal L_i/\mathcal L_j$ is algebraic over $\mathbb Q$.
The ratio formula makes $e^{nW}$ algebraic over $K$, and hence so is
$e^W$ since $n\ge1$. If $W$ lay outside the rational span of $a$, real
Schanuel applied to $(a,W)$ would give transcendence degree at least
$m+1$. All these numbers and their exponentials are algebraic over $K$,
whose transcendence degree is $m$. Thus $W$ lies in the rational span.
These two uses of Schanuel require at most four exponents, regardless of
sample size. At the face $t_j=0$, three suffice.

## The degree-two obstruction

Represent $W,\Delta u,s_i,s_j$ by their homogeneous linear forms in
indeterminates $Z_1,\ldots,Z_m$ over $\overline{\mathbb Q}$, using the
same letters for the forms. Define
$$
D_k=s_k^2+4s_k,\qquad A=2h\Delta u+s_i-s_j-2W.
$$
At $Z=a$ the expression for $W$ gives
$\sqrt{D_i}-\sqrt{D_j}=A$. Squaring twice yields $P(a)=0$ for
$$
P=(D_i-D_j)^2-2A^2(D_i+D_j)+A^4.
$$
Algebraic independence forces $P$ to be the zero polynomial. But its
homogeneous part of degree two is $16(s_i-s_j)^2$, since the terms
involving $A$ have degree at least three. This part is nonzero because
$s_i(a)-s_j(a)=h(t_i-t_j)>0$. The contradiction proves the theorem.
The elimination uses no division by a radical and works with $D_j=0$
at the face.

By the [exhaustive candidate rule](2026-11-25-dblpareto-math-report.md#all-eight-masks),
there is consequently a unique winning knot. A finite winner gives a
unique MLE and a face winner gives nonattainment. A constant sample has
only the face and no pair to compare. The argument leaves unconditional
tie exclusion on binary64 inputs open and supplies no numerical separation
bound for distinct likelihoods.
