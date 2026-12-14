# Skew-Student fits at skew-normal truth with holds

[Review list](review.csv) · [Closure](shapes.md#st) ·
[All-free proof](../evaluations/2026-12-14-st-global.md) ·
[All-free symmetry](../evaluations/2026-12-14-st-normal.md)

For iid skew-normal data with finite slant, fit the
[Azzalini skew-Student](../../../univariateML-cpp/include/cppunivariate/distributions/st/README.md)
with free $\nu\ge1$. Write $t=1/\nu$ and include $t=0$ (skew-normal)
in the global maximization. Hold any nonempty subset of
$(\xi,\omega,\alpha)$ at truth. These are location, positive scale
and slant. This covers the four review rows holding $\alpha$,
$\omega$, $\xi$ or $(\alpha,\xi)$, and the three additional mathematical
slices holding $\omega$ and at least one other coordinate.

**With scale alone held at symmetric truth**, the probability of
selecting $t=0$ tends to
$$
 \frac14+\frac{\arctan(\sqrt3/2)}{2\pi}\simeq 0.364.
$$
The slant can have a fourth-root fluctuation, a root-$n$ fluctuation
or be exactly zero, on three events of positive limiting probability.
In every other held case the exact skew-normal probability tends to
one half. The results below are joint and apply to every measurable
global choice. Uniqueness holds with probability tending to one.
On exact skew-normal selection the ordinary maximum is unattained,
except possibly on events of vanishing probability.

## Global comparison on a held slice

Intersect the [compactified likelihood](../evaluations/2026-12-14-st-global.md#global-comparison)
with the physical holds. In particular allow infinite slant only when
slant is free. Use the full one-sided density at support contact
if location is free. The outward location perturbation in the cited
proof attains this envelope with scale fixed too. If location is
held, the data almost surely avoid that location, and fixed-location
slant approximation suffices. Finite slant and $t=0$ are approached
by varying df alone. Thus every relevant closed value is approachable.

The cited bound $C/\{\omega(1+|x-\xi|/\omega)^2\}$ confines upper
level sets for distinct samples of size at least three. Its empirical
version confines all competitors within $o(n)$ total log likelihood
of truth or better to a deterministic compact set eventually almost
surely. The bounds are simultaneous over the larger family and
compare to the same feasible truth on every slice. Upper
semicontinuity, compact-section selection and the empirical
Portmanteau argument of that proof therefore give attainment,
measurability and strong consistency in direct coordinates, also
for the restricted skew-normal fit. In particular infinite slants
and $t=1$ are eventually excluded. Define estimates arbitrarily
on exceptional samples.

## Regular cases

Use this argument if $\alpha_0\ne0$, or if location or slant is
held. Keep only the free entries of $\theta=(\xi,\omega,\alpha,t)$
in the order shown. At truth set $z=(x-\xi_0)/\omega_0$,
$y=\alpha_0 z$, $R=\phi(y)/\Phi(y)$ and take the corresponding
entries of
$$
 S=\left(
 \frac{z-\alpha_0 R}{\omega_0},\
 \frac{z^2-1-yR}{\omega_0},\
 zR,\
 \frac{z^4-2z^2-1+yR(1-2z^2-y^2)}4
 \right)^T .
$$
Let $I=E SS^T$, $K=I^{-1}$, $G_n=n^{-1/2}\sum_i S_i$,
$U_n=KG_n$, with $j$ the index of $t$. Then $U_n\Rightarrow N(0,K)$
and
$$
\begin{aligned}
 \sqrt n(\hat\theta-\theta_0)
   &=U_n-\frac{K_{:j}}{K_{jj}}\min(U_{n,j},0)+o_P(1),\\
 2(L_*-L_{\rm SN})&=\frac{(U_{n,j})_+^2}{K_{jj}}+o_P(1),\\
 \mathbf1_{\{\hat t=0\}}&=\mathbf1_{\{U_{n,j}<0\}}+o_P(1),
\end{aligned}
$$
where $L_*,L_{\rm SN}$ denote the maximum total log likelihoods
in the full slice and on its $t=0$ face. For the restricted fit
replace the minimum in the first line by $U_{n,j}$.

Indeed the [direct score proof](../evaluations/2026-12-14-st-global.md#nonzero-slant)
gives full rank away from symmetry. At zero slant the first and
third scores are proportional to $z$, the second is quadratic
and the last quartic. Deleting either the first or third gives
full rank on any remaining subset. The
[derivative bounds](../evaluations/2026-12-14-st-normal.md#smoothness-in-direct-coordinates)
give the score identities, CLT and uniform negative definiteness of
the average Hessian on a sufficiently small fixed half-box with
probability tending to one. By consistency and comparison with truth,
strict concavity gives uniqueness and the quadratic upper bound gives
root-$n$ tightness. On bounded scaled sets the gain is the quadratic
$h^TG_n-h^TIh/2$ with $o_P(1)$ error also in first derivatives.
Completing squares gives the projection formulas by strict quadratic
separation. At the restricted optimum the inward scaled derivative
is $U_{n,j}/K_{jj}+o_P(1)$. Its sign gives the exact decision
by concavity and the Gaussian limit has no tie.

## Held scale at normal truth

Now hold only $\omega=\omega_0$ and take $\alpha_0=0$.
For $Y_i=(X_i-\xi_0)/\omega_0$ use the probabilists' Hermite
polynomials $H_1=y$, $H_2=y^2-1$, $H_3=y^3-3y$,
$H_4=y^4-6y^2+3$. Let
$$
 Z_{j,n}=\frac1{\sqrt{n j!}}\sum_i H_j(Y_i)
 \quad (j=1,\dots,4),\qquad
 X=Z_{2,n}/\sqrt2,\qquad Y=\sqrt{2/3}\,Z_{4,n}.
$$
Here $X,Y$ without observation indices are score summaries.
The four $Z_{j,n}$ have independent standard normal limits. For
constants and coordinates put
$$
 b=\sqrt{2/\pi},\quad c=b^2/2,\quad k=b(2b^2-1),\qquad
 \delta=\alpha/\sqrt{1+\alpha^2},\qquad
 m=(\xi-\xi_0)/\omega_0+b\delta.
$$
The first identifiable scale perturbation is $t-c\delta^2$.
The parameter $t$ can offset lost scale from skewness, at the
cost of changing the fourth Hermite coefficient.

Define $T,Q$ as the unique minimizer over $T,Q\ge0$ of
$$
 F(T,Q)=2(T-Q-X)^2+\tfrac32(T-Y)^2.
$$
In particular $Q=(T-X)_+$ and
$$
 T=\begin{cases}
 0 & 2X_++3Y/2\le0,\\
 Y & Y>X,\ Y>0,\\
 (4X+3Y)/7 & \text{otherwise}.
 \end{cases}                                                   \tag{1}
$$
Up to events of vanishing probability, any equality on a dividing
line can be ignored. The joint laws are
$$
\begin{aligned}
 \sqrt n\,\hat m&=Z_{1,n}+o_P(1),\qquad
 \sqrt n\,\hat t=T+o_P(1),\\
 n^{1/4}\hat\alpha
   &=\operatorname{sign}(Z_{3,n})\sqrt{Q/c}+o_P(1),\\
 \mathbf1_{\{\hat t=0\}}&=\mathbf1_{\{T=0\}}+o_P(1),\\
 2(L_*-L_{\rm SN})&=F(0,(-X)_+)-F(T,Q)+o_P(1).
\end{aligned}                                                   \tag{2}
$$
For the restricted fit put $T=0,Q=(-X)_+$ in the first two lines.
Recover location from $(\hat\xi-\xi_0)/\omega_0=\hat m-b\hat\delta$.
For the finite branch in either theorem, $\hat\nu/\sqrt n$ converges
conditionally to the reciprocal of the positive limit for
$\sqrt n\,\hat t$.

There are two refinements on the event $Q=0$, which has positive
limiting probability. If $T=0$ too, $\hat\alpha=0$ exactly with
probability tending to one on that event. Otherwise $0<T<X$ and
$$
 \sqrt n\,\hat\alpha
    =\frac{bT\sqrt6\,Z_{3,n}}{8c(X-T)}+o_P(1) .                 \tag{3}
$$
The corresponding zero-slant choice is exact on the restricted fit
when $X>0$, up to vanishing error probability. The exact selection
probability in the introduction follows from (1). In the limiting
$(Z_2,Z_4)$ plane take the negative quadrant together with the wedge
$Z_2>0,\ Z_4\le-2 Z_2/\sqrt3$.

### Expansion and localization

Set $m=\epsilon^2 M$, $\delta=\epsilon D$, $t=\epsilon^2 A$
with bounded $h=(M,D,A)$, $A\ge0$. Use the single-observation
log ratio to truth. Through degree five in $\epsilon$ it is
$$
 \epsilon^2 P_h+\epsilon^3 C_h+\epsilon^4 R_h+\epsilon^5 B_h
       +O(\epsilon^6 C_0(Y_i)),
$$
where $C_0$ is a polynomial envelope and, evaluating the polynomials
at $Y_i$,
$$
 \begin{aligned}
 P_h&=M H_1+(A-cD^2)H_2+\tfrac A4 H_4,\\
 C_h&=\tfrac{kD^3}6 H_3+bAD\big(\tfrac12H_3+\tfrac34 H_1\big).
 \end{aligned}                                                   \tag{4}
$$
All coefficients are polynomials in $h$ with square-integrable
random coefficients. The expansion is uniform also through two
derivatives in $h$ by the direct derivative bounds, since the
inverse transformation uses only smooth functions of $\delta$
near zero.

To verify (4), use the
[centered chart](../evaluations/2026-12-14-st-normal.md#expansion-and-localization)
with $v=t+\tfrac12\log(1-b^2\delta^2)$ when scale is held.
At $\delta=0$ the scores in $m,v,t$ in that chart are
$H_1,H_2,H_4/4$. The linear and quadratic pure slant coefficients
vanish and the cubic is $kH_3/6$. The first slant derivative at
$t=\delta=0$ vanishes identically for every $m,v$, so there is no
mixed term with $m$ or $v$ at degree three. The
[mixed slant and tail derivative](../evaluations/2026-12-14-st-normal.md#first-correction-to-the-face-score)
is $b(y^3/2-3y/4)$. Substituting
$v=\epsilon^2(A-cD^2)+O(\epsilon^4)$ gives the display.

Differentiation of the normalized density through degree five,
justified by the integrable density bounds in the same proof, gives
$E P_h=E C_h=0$, $E R_h=-E P_h^2/2$ and $E B_h=-E P_h C_h$.
Orthogonality yields
$$
 E P_h^2=M^2+2(A-cD^2)^2+\tfrac32 A^2.
$$
For a nearby trial other than truth set
$r=\max(|m|,\delta^2,t)$ and $\epsilon=\sqrt r$. Then $h$ belongs
to the compact set $\max(|M|,D^2,A)=1$, on which the last display
has strictly positive minimum. All centered coefficient sums are
uniformly $O_P(\sqrt n)$ by their finite polynomial representations.
Thus for some $d>0$ the total log gain is bounded above by
$$
 O_P(\sqrt n)\,r-dnr^2+O_P(n)\,r^{5/2}.
$$
The random bounds are simultaneous over the neighborhood. Consistency
and nonnegative gain give $r=O_P(n^{-1/2})$ for every maximizer of
both problems.

### Resolving the sign and exact contact

Take $\epsilon=n^{-1/4}$ and write
$\mathcal G_n f=n^{-1/2}\sum_i(f(Y_i)-E f)$. Uniformly on fixed
bounded boxes, the total gain is
$$
 \mathcal G_n P_h-\tfrac12 E P_h^2+
 \epsilon\{\mathcal G_n C_h-E P_h C_h\}+O_P(\epsilon^2),           \tag{5}
$$
again through two derivatives. The leading term differs by a random
constant from $-\{(M-Z_{1,n})^2+F(A,cD^2)\}/2$. Its negative
quadratic in $(M,A,cD^2)$ gives strict separation from the optimizer.
The quadratic optima are tight and feasible for large $n$ with
arbitrarily high probability. Thus all global optima satisfy
$(M,A,cD^2)=(Z_{1,n},T,Q)+o_P(1)$ in the full problem, and the
corresponding restricted statement holds. This gives the gain formula.

In what follows one may first restrict the four standardized scores
to a fixed bounded set away from $Z_{3,n}=0$ and the lines
$X=0,Y=0,Y=X,4X+3Y=0$. The excluded probability can be made
arbitrarily small by joint Gaussian convergence. All strict
inequalities used to choose a branch then have a fixed margin.

For $Q>0$ reflect $D$ to $-D$ at any putative maximizer. The leading
term is unchanged. The coefficient of $\epsilon$ changes sign and,
at that maximizer, equals
$$
 D\left(\frac{kD^2}6+\frac{b A}2\right)\sqrt6\, Z_{3,n}+o_P(1).
$$
Indeed the $H_1$ contribution involves $Z_{1,n}-M=o_P(1)$.
Since $k>0$, comparison with the reflected point forces the sign
in (2). On this chosen side use $(M,A,cD^2)$ as smooth coordinates
on a box separated from $D=0$. The expansion with derivatives makes
the exact objective strictly concave there with probability tending
to one. When $Q=0$ we have $T<X$. Work instead near $D=0$.
The second derivative of the leading term in $D$ at the optimizer
is $-4c(X-T)<0$, with zero mixed entries in the $D$ row.
The remaining block is negative definite. A small convex box
therefore gives strict concavity in $(M,A,D)$ as well. These
arguments give uniqueness since all maximizers lie in the same
box. They apply to the restricted fit too, deleting $A$.

If $T>0$ the full optimum has positive $A$ by convergence. When
$T=0$, the leading inward derivative at the optimizer is
$2X_++3Y/2<0$. By the uniform expansion and localization the same
strict sign holds at every full optimum, forcing exact $A=0$.
This proves the indicator in (2). On this face the exact derivative
in $D$ vanishes at $D=0$ for every $M$ by the centering in $m$.
When $Q=0$ as well, local strict concavity therefore forces exact
zero slant. For $Q=0,T>0$ the first derivative equation from (5) is
$$
 0=4cD(A-cD^2-X)
      +\epsilon\{bT\sqrt6\,Z_{3,n}/2+o_P(1)\}.
$$
Here the odd correction again loses its $H_1$ term at the optimum.
Since $A-cD^2-X$ stays away from zero, division gives (3) using
$\alpha=\delta/\sqrt{1-\delta^2}$. Removing the score margins
proves the joint claims.
