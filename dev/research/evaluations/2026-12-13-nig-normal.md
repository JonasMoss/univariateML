# Normal truth for the normal inverse Gaussian family

Written proof, 13 December 2026. This covers the three normal rows
of the [NIG dossier](../../../univariateML-cpp/include/cppunivariate/distributions/nig/README.md).
It supplies the localization and exact selection steps left open in
the [earlier normal analysis](2026-12-06-asymp-nig2-report.md).
The [Lean results](../asymptotics-coverage/written.md#nig-boundaries) cover
the [global fit](../../lean/Asymptotics/Families/NIGNormalGlobal.lean)
and exact attainment probabilities in all three rows. They include
the [shape triangle and refitted likelihood ratio](../../lean/Asymptotics/Families/NIGNormalLaw.lean).
The formal proof uses relative variance, equal to twice log SD to
first order, and a chord comparison in place of the gradient argument
below. It allows ties within a branch. The uniqueness claim, the
named degrees of freedom for the gain over specified truth and the
further conditional coefficient conversions remain written here.

| Held coefficients | Ordinary finite NIG | Exact normal | Translated or reflected inverse Gaussian |
|---|---:|---:|---:|
| none | $1/2$ | 0 | $1/4$ each orientation |
| $\mu$ | $1/2$ | $1/2$ | 0 |
| $\mu,\beta$ | $1/2$ | $1/2$ | 0 |

These are limiting probabilities for the global maximum in the
closure. On a strict face win the ordinary finite likelihood has a
supremum but no maximizing finite parameter. With all parameters
free, the two orientations of the inverse Gaussian provide a signed
skewness direction through the normal law. Holding the physical
location removes that direction as a separate parameter.

## Coordinates and assumptions

Let the data be iid $N(M_0,s_0^2)$ with $s_0>0$. A held $\mu$ can
be any finite number. If $\beta$ is also held we require
$M_0=\mu+\beta s_0^2$. For a finite NIG write
$$
 \gamma=\sqrt{\alpha^2-\beta^2},\qquad
 M=\mu+\beta\delta/\gamma,\qquad
 s^2=\delta\alpha^2/\gamma^3,\qquad
 \eta=\delta\gamma,\qquad w=\beta/\alpha.
$$
Use the [global existence and consistency proof](2026-12-13-nig-global.md).
Its needed conclusion here is that with probability tending to one
global closed fits exist and all enter any fixed neighborhood of
$M=M_0$, $s=s_0$, $1/\eta=0$ in this chart, including the
$w=\pm1$ inverse Gaussian faces. We identify representations
of the same normal distribution. We use measurable maximizing
choices with arbitrary fallback on vanishing exceptional events.

Take the shape coordinates of the
[normal chart](../../lean/Asymptotics/Families/NIGBoundaryNormalSeam.lean)
$$
 A=w/\sqrt\eta,\qquad B=(1-w^2)/\eta,\qquad T=A^2+B=1/\eta.
$$
The normal is $A=B=0$. All $A\in\mathbb R$, $B>0$ are accessible
with free coefficients, via the exact inverse
$$
 \alpha=\frac{\sqrt T}{sB},\qquad
 \beta=\frac A{sB},\qquad
 \delta=\frac{s\sqrt B}{T},\qquad
 \mu=M-\frac{sA}{T}.                                         \tag{1}
$$
At $B=0$, $A\ne0$ the face has threshold $m=M-s/A$ and a positive
inverse Gaussian distance from $m$ in direction $\operatorname{sign} A$,
with mean $s/|A|$ and shape $s/|A|^3$.

Write $c=(M-M_0)/s_0$, $d=\log(s/s_0)$ and use the following
independent coordinates $y$ near zero, with $B$ last. Denote the
map to $(c,d,A,B)$ by $\Phi$, its derivative at zero by $P$ and
put $K=(M_0-\mu)/s_0$ in the held rows.

* All free uses $y=(c,d,A,B)$ and the identity map.
* Holding $\mu$ uses $y=(c,d,B)$. Put $k=(M-\mu)/s$ and
  $$
    A=\frac{2kB}{1+\sqrt{1-4k^2B}} .
  $$
  The derivative sends $(c,d,B)$ to $(c,d,KB,B)$. Indeed (1)
  requires $A=k(A^2+B)$, whose unique small root is displayed,
  including at $k=0$. A nonzero inverse Gaussian side with
  $B=0$ would have $kA=1$ and cannot approach this normal.
* Holding $\mu,\beta$ uses $y=(d,B)$, with $K=\beta s_0$, and
  $$
     A=\beta sB,\qquad M=\mu+\frac{\beta s^2}{1+\beta^2s^2 B}.
  $$
  The derivative sends $(d,B)$ to $(2Kd-K^3 B,d,KB,B)$.

These maps are smooth, one-to-one and of full derivative rank near
truth. Every point of a sufficiently small box subject only to
$B\ge0$ is available in the respective closure, by (1) and taking
limits. See also the
[held-chart identities](../../lean/Asymptotics/Families/NIGBoundaryHeldChart.lean).
In particular the singly held normal fit has unrestricted $M,s$.
The doubly held normal fit keeps the relation $M=\mu+\beta s^2$.

## Estimator and likelihood laws

Write $X_i=(X_i^{\rm orig}-M_0)/s_0$. With probabilists' Hermite
polynomials define
$$
 S(x)=(H_1(x),H_2(x),H_3(x)/2,H_4(x)/8)^T,\qquad
 I=\operatorname{diag}(1,2,3/2,3/8),\qquad
 Z_n=n^{-1/2}\sum_i S(X_i).
$$
Put $J=P^TIP$, $Z\sim N(0,I)$ and let
$$
 v(z)=\arg\max_{v_B\ge0}\{v^TP^T z-v^TJv/2\}.
$$
Thus $v$ is the projection of $J^{-1}P^T z$ in the metric $J$.
For explicit evaluation write $P=(P_0,p)$, separating its final
column, and let
$$
 b=(P_0^T I P_0)^{-1}P_0^T I p,\qquad
 a=p-P_0b,\qquad j=a^T I a>0 .
$$
Then
$$
 v_B(z)=\frac{(a^T z)_+}{j},\qquad
 v_0(z)=(P_0^T I P_0)^{-1}P_0^T z-bv_B(z).
                                                               \tag{2}
$$
For example $j=3/8$ in the free fit and $j=3K^2/2+3/8$ holding
only $\mu$. With both held it is
$3K^2/2+3/8+K^6/(1+2K^2)$. These formulas include zero held tilt.

**Theorem.** With probability tending to one there is a unique
global maximizing law. Jointly, for total log likelihood $L$,
$$
 \begin{aligned}
 Z_n&\Rightarrow Z,\qquad
 \sqrt n\,\hat y=v(Z_n)+o_p(1),\\
 \sqrt n\,(\hat c,\hat d,\hat A,\hat B)&\Rightarrow
 (C,D,U,V)=P v(Z),\\
 2(L_{\max}-L_{\rm truth})&=v(Z_n)^TJv(Z_n)+o_p(1).
 \end{aligned}                                                \tag{3}
$$
With probability tending to one the exact optimum has $\hat B>0$
iff $a^T Z_n>0$. On the other sign it selects the normal if $\mu$
is held. In the all-free case it selects the inverse Gaussian of
orientation $\operatorname{sign}(Z_{n,3})$ with probability tending
to one on that event. Here $Z_{n,3}$ is the third component.
This gives the table by independence of the Gaussian components
and also proves joint convergence of the selection indicators.

For $L_N$ the best normal log likelihood under the same holds,
twice the gain over this normal has limit
$$
 2(L_{\max}-L_N)\Rightarrow
 \frac{(a^T Z)_+^2}{j}+
 \begin{cases}
 Z_3^2/(3/2),&\text{all free},\\
 0,&\mu\text{ held}.
 \end{cases}                                                  \tag{4}
$$
This gives equal weights on $\chi^2_1,\chi^2_2$ with all coefficients
free and on a point mass at zero and $\chi^2_1$ with either hold
pattern. Over specified truth the degrees of freedom are instead
$\dim(y)-1$ and $\dim(y)$, with equal weights.

### Physical coefficients and triangle

All conversions below are joint with (3) and with the corresponding
indicators. For the [shape triangle](../../roadmap/2026-11-30-gh-family.md#geometry-shape-triangle)
use $\xi=\sqrt{T/(1+T)}$, $\chi=A/\sqrt{1+T}$. Then
$$
 (\sqrt n\,\hat\chi,n^{1/4}\hat\xi)\Rightarrow(U,\sqrt V).
$$
On the finite branch condition the limit on $V>0$. In the three
rows
$$
 (n^{-1/4}\hat\alpha,n^{-1/4}\hat\delta,
   \hat\eta/\sqrt n,n^{1/4}\hat w)
 \Rightarrow
 (1/(s_0\sqrt V),s_0/\sqrt V,1/V,U/\sqrt V).
                                                               \tag{5}
$$
With all coefficients free $(\hat\beta,\hat\mu)$ tends in law
to $(U/(s_0 V), M_0-s_0 U/V)$. These two raw coefficients can
remain random even as the fitted law converges to the true normal.
When only $\mu$ is held, $U=KV$ and
$$
 \sqrt n\,(s_0\hat\beta-K)\Rightarrow C-2K D+K^3 V.
$$
Indeed $A=kB+k^3 B^2+O(B^3)$ uniformly for bounded $k$.
This tilt formula also holds unconditionally if on the normal
face the tilt is defined by the limiting ratio $(\hat M-\mu)/\hat s^2$.
When both are held the corresponding fluctuation is identically
zero by the relation in $P$.

On the inverse Gaussian branch of the free fit condition on $V=0$,
where $U\ne0$ almost surely. Then $\hat\eta/n\Rightarrow1/U^2$,
$\sqrt n\,\hat\xi\Rightarrow|U|$, and the fitted threshold divided
by $\sqrt n$ tends in law to $-s_0/U$. The inverse Gaussian mean
distance divided by $\sqrt n$ and its shape divided by $n^{3/2}$
have respective limits $s_0/|U|$ and $s_0/|U|^3$. All these claims
follow by (1) or the exact side formulas, restricting first away
from zero denominators and then removing the restriction.

## Proof of localization and selection

### 1. The exact density, including the pole

For $z=(x-c)e^{-d}$ define
$$
 D_z=(1+Az)^2+Bz^2,\qquad
 J_1(t)=E\sqrt{1+tG/2},\quad G\sim\operatorname{Gamma}(3/2,1)
$$
in rate convention. The exact log density of $X_i$ is
$$
 -\tfrac12\log(2\pi)-d-\tfrac34\log D_z
 -\frac{z^2}{\sqrt{D_z}+1+Az}
 +\log J_1(B/\sqrt{D_z}).                                     \tag{6}
$$
For $B>0$ this is the [rationalized formula](../../lean/Asymptotics/Families/NIGBoundaryNormalSeam.lean)
obtained by substituting (1) into the NIG density. In detail
$\alpha\sqrt{\delta^2+(X^{\rm orig}-\mu)^2}=\sqrt{D_z}/B$
and the natural exponent is
$-(\sqrt{D_z}-1-Az)/B$. The normalized Bessel function
$e^r\sqrt{2r/\pi}\,K_1(r)=J_1(1/r)$ follows by substituting
$u=r(v-1)$ in $K_1(r)=r\int_1^\infty e^{-rv}\sqrt{v^2-1}\,dv$.
At $B=0$ use (6) only for $1+Az>0$, and take minus infinity
otherwise. This gives the stated inverse Gaussian law by substitution,
and at $A=0$ the normal.

The first three derivatives of $J_1$ are uniformly bounded for
$t\ge0$ by differentiation under the gamma expectation. Since
$J_1\ge1$, the same holds for the derivatives of its log. In
particular
$$
 \log J_1(t)=3t/8-3t^2/16+O(t^3)
$$
at zero, using the first two gamma moments. All derivatives at
zero needed below are from the right.

### 2. A one-sided bound before knowing the rate

Let $H(x)$ denote the full four-coordinate Hessian of (6) at zero.
Its score there is $S(x)$. To verify the information directly, at
$c=d=0$ the coefficients of $A,B$ are $H_3(x)/2,H_4(x)/8$.
The coefficients of $A^2,AB,B^2$ are respectively
$$
 \tfrac34 x^2-\tfrac12 x^4,\qquad
 \tfrac32 x^3-\tfrac38 x^5-\tfrac38 x,\qquad
 \tfrac38 x^4-\tfrac1{16}x^6-\tfrac3{16}x^2-\tfrac3{16}.
$$
Their normal expectations are $-3/4,0,-3/16$. The nuisance
derivatives of the first-order shape polynomials are their
$x$ derivatives multiplied by $-1$ or $-x$, of zero expectation
by Hermite orthogonality. The ordinary Gaussian block gives
$E H=-I$, and all entries are polynomials.

Write $r=\|y\|$ and use the exact chart maps above. At zero the
reduced score is $P^TS$ and its Hessian is
$$
 H_y(x)=P^TH(x)P+\sum_i S_i(x)\nabla^2\Phi_i(0).
$$
In particular $E H_y=-J$. There are constants $C_1,m$ such that,
uniformly for all sufficiently small $r$ with $B\ge0$ and **all**
real $x$, the one-observation log gain $\ell(x;y)-\ell(x;0)$
is bounded above by
$$
 y^TP^TS(x)+\tfrac12y^TH_y(x)y+C_1r^3(1+|x|)^m.              \tag{7}
$$
We prove this even when the trial approaches an inverse Gaussian
threshold in the sample.

First take $r(1+|x|)^2\le\epsilon$ for a sufficiently small fixed
$\epsilon$. Along the segment from zero, $|Az|+Bz^2$ is uniformly
small since $\Phi$ is smooth. Thus $D_z$ and the rationalized
denominator are bounded away from zero. The first three derivatives
of (6) in $y$ are bounded by a polynomial in $1+|x|$ by step 1.
Taylor's theorem gives an absolute remainder as in (7), also
giving a Hessian error at most $C_1r(1+|x|)^m$ on this region.

On its complement it suffices to bound the **positive** part of
the log gain polynomially. For $B>0$, completing the square gives
$D_z\ge B/T$, so $B/\sqrt{D_z}\le\sqrt{BT}\le T$. The Bessel
term is therefore bounded, also on the feasible part of $B=0$.
If $D_z\ge1/4$, the log density is bounded above by a constant.
If $D_z<1/4$, then $|Az|>1/2$ and $|z|\ge1$ in our sufficiently
small neighborhood, while $0<\sqrt{D_z}+1+Az\le2\sqrt{D_z}$
on the feasible part. Therefore
$$
 -\tfrac34\log D_z-\frac{z^2}{\sqrt{D_z}+1+Az}
 \le -\tfrac34\log D_z-\frac1{2\sqrt{D_z}}
$$
is bounded above even at arbitrarily small $D_z$. Infeasible
trials satisfy the upper bound automatically. This bounds the
log gain above by $C_2(1+x^2)$. The linear and quadratic terms
in (7) are polynomially bounded too. Multiplying a suitable such
bound by $r^3(1+|x|)^6/\epsilon^3\ge1$ proves (7) on the remaining
region. No absolute Taylor bound near the pole is needed.

### 3. From consistency to rate and the fitted face

The multivariate CLT gives $Z_n\Rightarrow Z$ by orthogonality.
Summing (7), the LLN gives the upper bound
$$
 \sqrt n\, y^TP^T Z_n-\tfrac n2 y^T(J+o_p(1))y+O_p(n r^3)
$$
simultaneously for nearby trials. All closed maximizers are consistent
by the global argument. Comparing to truth and using positive
definiteness now forces $\sqrt n\|\hat y\|=O_p(1)$ uniformly over
those maximizers.

On each fixed box in $v=\sqrt n\,y$, all observations satisfy the
small-product condition of step 2 with probability tending to one
since $\max_i|X_i|=O_p(\sqrt{\log n})$. The box intersected with
$v_B\ge0$ is feasible, including on the side. The Hessian bound
there and the polynomial LLN give uniform convergence of the
Hessian in $v$ to $-J$. Thus the total contrast on this box is
$$
 v^TP^TZ_n-\tfrac12 v^TJv+o_p(1)
$$
with uniform gradient error $o_p(1)$ as well. Strict concavity
on these boxes and tightness give uniqueness with probability
tending to one. The maximizer of the quadratic is (2). Its loss
at any feasible point is bounded below by a positive constant
times squared distance from that maximizer, by the half-space
optimality inequality. Comparing on sufficiently large boxes
gives (3), using the orthogonality of the projection residual
to the projected vector for the value formula.

To see exact selection use coordinates $(v_0+bv_B,v_B)$ in which
the quadratic has no mixed block. In the last direction the
derivative is $a^T Z_n-jv_B+o_p(1)$ uniformly on every bounded
box including its lower face. Whenever $a^T Z_n$ is separated
from zero on the negative side, reducing a positive $v_B$ to zero
at fixed transformed first coordinates improves the fit. A positive
sign separated from zero gives an inward improvement at zero.
The discarded probability vanishes by tightness and the continuous
Gaussian limit. This proves the exact indicator assertion. In the
free fit $U=Z_3/(3/2)$, nonzero almost surely, proving the orientation
claim. The best normal fit obeys the same expansion on the subspace
$B=A=0$, with consistency also following directly from ordinary
normal likelihood (on the doubly held curve use $M=\mu+\beta s^2$).
Subtracting the optimized quadratics gives (4). All statements
concern exact likelihood maxima and do not certify a numerical fit.
