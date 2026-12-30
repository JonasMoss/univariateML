# Estimator limits below the FKML contact edges

[Issue #114](https://github.com/JonasMoss/univariateML/issues/114).
Written proof, extending the ordinary Tukey
[regular argument](../evaluations/2026-12-13-tukey-regular.md) and
[two-endpoint experiment](../evaluations/2026-12-13-tukey-joint.md).
Use the iid model, conventions, fitted square and strong consistency in
[theory.md](theory.md). Truth is fixed. Both true shapes are **strictly
below one**. The log likelihood here is the sum. First we prove the
result when fast endpoints move freely. The last section handles every
remaining nonempty subset of the four FKML coordinates.

The [prefix uniqueness theorem](selection.md#uniqueness-for-every-mask)
independently gives almost sure eventual uniqueness and exact agreement
of all global choices in every case here. See the [comparison with the
estimator laws](selection.md#comparison-below-contact).

## Coordinates and scope

Call a side fast if its true shape $t$ is at least $1/2$. On each fast
side put $d=\sigma_0/t$ (a **fixed** normalizer) and let $h$ be the
outward endpoint displacement divided by $d$. Thus a left endpoint
moves from $L_0$ to $L_0-d_Lh_L$ and a right endpoint from $R_0$ to
$R_0+d_Rh_R$. Use these local charts.

* With no fast sides allow any nonempty subset of free FKML coordinates
  and take $w$ to be those coordinates.
* With one fast side and both location and scale free, replace location
  by $h$. Take $w$ to be scale and the free shapes.
* With two fast sides and both location and scale free, replace location
  and scale by $(h_L,h_R)$. Take $w$ to be the free shapes. For endpoints
  $L,R$, recover $\sigma=ab(R-L)/(a+b)$ and $\mu=(aL+bR)/(a+b)$.

Shapes held at truth can be omitted in all three cases. The charts
are smooth with nonsingular Jacobians near truth. Empty blocks below
contribute zero. For $w$ use the cone $C$ requiring nonnegative increments
of every free shape at $-1$, with all other increments unrestricted.
Let $S$ be the $w$ score at fixed fast endpoints and $I=E_0 SS^T$.
For quantile velocity $V$ the score at $Q(u)$ is $-(V/Q')'(u)$.
Write $Z\sim N(0,I)$ and
$v=\arg\max_{c\in C}(Z^Tc-c^TIc/2)$.

## Result

A global maximizer exists almost surely eventually and is unique with
probability tending to one. For any measurable global choice the joint limit is

$$
\left(\sqrt n(\hat w-w_0), (r_j\hat h_j)_j,
  2(\ell_{\max}-\ell_0)\right)
\Rightarrow
\left(v,(H_j)_j,v^TIv+2\sum_j F_j(H_j)\right).
$$

Here $j$ ranges over fast sides, $H_j$ maximizes $F_j$, and the processes
and $Z$ are mutually independent.

* At $t=1/2$, $r=\sqrt{n\log n}$ and $F(z)=Gz-z^2/2$ for
  $G\sim N(0,1)$, so $H=G$.
* At $1/2<t<1$, $r=n^t$, $\alpha=1/t$, $\beta=\alpha-1$.
  Take a Poisson process $P$ on $(0,\infty)$ with intensity
  $\nu(dy)=\alpha y^{\alpha-1}dy$, $A=\min P$, and
  $D_*=\int y^{-1}(P-\nu)(dy)$, compensated in $L^1$ at zero
  and $L^2$ at infinity. For $z>-A$ use
  $$
  F(z)=\beta\left(zD_*+\sum_{y\in P}
           [\log(1+z/y)-z/y]\right).
  $$
  Elsewhere $F=-\infty$. The sum converges locally uniformly with
  two derivatives since $\sum_{y>1}y^{-2}<\infty$ almost surely.
  The derivative of $F$ decreases from positive infinity to negative infinity,
  using $\sum_{y>1}1/y=\infty$ by compensation. Thus $H$ is unique.

For example at $(a,b)=(0.6,0.9)$ the physical endpoint errors have
different rates $n^{0.6},n^{0.9}$ and the two free shapes retain a
joint root-$n$ Gaussian law.

For $a,b<1/2$, [the regular location calculation](../../lean/Asymptotics/Families/FKMLRegularLocation.lean)
in Lean covers the whole lower square, including either shape at $-1$.
Write $D(u)=u^{a-1}+(1-u)^{b-1}$. For a location shift in true scale
units the CDF displacement is $-1/D(u)$. Its derivative $S_\mu$ has
one term bounded in absolute value by $(1-a)u^{-a}$ and the other by
$(1-b)(1-u)^{-b}$. Both bounds are square integrable. The integral
of the score up to $p$ is $-1/D(p)$ for every interior $p$, so the
score cannot vanish almost everywhere. The displacement tends to zero
at both ends, giving mean zero. The theorem `locationScore_clt` proves

$$
n^{-1/2}\sum_{i=1}^n S_\mu(U_i)
\Rightarrow N(0,I_{\mu\mu}),\qquad
0<I_{\mu\mu}=\int_0^1 S_\mu(u)^2\,du<\infty.
$$

The [location and log-scale calculation](../../lean/Asymptotics/Families/FKMLRegularScale.lean)
extends this to every fixed projection of those two scores. For the
standardized quantile $q$ the log-scale displacement is $-q/D$ and its
derivative is $S_{\log\sigma}=q S_\mu-1$. To control an unbounded left
tail write $T_a(u)=(1-u^a)/a$ with $T_0(u)=-\log u$ in this calculation.
The identity $T_a(u)u^{-a}=T_{-a}(u)$ bounds its own score term in
$L^2$. The other tail obeys $T_b(1-u)\le u(1-u)^{b-1}$ by the mean
value theorem, so its contribution to the left term stays bounded.
Reflect to control the right term. The radial bound $q^2\le 32D$ makes
the log-scale displacement vanish at both ends, giving mean zero.

For $S=x S_\mu+y S_{\log\sigma}$, the integral up to $p$ equals
$-(x+yq(p))/D(p)$. If $S$ vanished almost everywhere, two distinct
quantiles would force $x=y=0$. Thus the two-dimensional information
block is positive definite (`projection_information_pos`). Lean proves
the Gaussian limit for every such normalized score sum at truth
(`projection_clt`), even when the observations lack a finite mean.

### Four regular scores in Lean

The [shape calculation](../../lean/Asymptotics/Families/FKMLRegularShape.lean)
uses the quantile velocity

$$
V_a(p)=\int_1^p u^{a-1}\log u\,du,\qquad V_0(p)=\tfrac12(\log p)^2.
$$

It differentiates the left quantile term in shape under the integral,
including at zero. The right velocity is $-V_b(1-p)$. Differentiating
$-V_a/D$ in probability gives the left score. Reflection gives the
right score. For the singular term at the left end,
$|V_a(p)|p^{-a}\le |\log p|T_{-a}(p)\le Kp^{-c}$ for some
$\max(a,0)<c<1/2$. The opposite contribution is bounded by
$(1-b)|\log p|$. These bounds give square integrability and the
vanishing endpoint displacements give centering.

The [information proof](../../lean/Asymptotics/Families/FKMLRegularInformation.lean)
uses standardized location, log scale, left shape and right shape, in that
order. A zero-variance projection forces its integrated score to vanish,
so $x+yq(p)+zV_a(p)-wV_b(1-p)=0$ on the whole open interval. Differentiate
in $p$ and divide by $p^{a-1}$. The right contribution vanishes at zero,
forcing $y+z\log p\to0$ and hence $z=y=0$. Reflection gives $w=0$ and the
original identity gives $x=0$.

For $a,b\in[-1,1/2)$, `information_posDef`, `vector_clt` and
`inverse_clt` therefore give, for the iid quantile sample,

$$
I\succ0,\qquad Z_n=n^{-1/2}\sum_i S(U_i)\Rightarrow N_4(0,I),
\qquad I^{-1}Z_n\Rightarrow N_4(0,I^{-1}).
$$

### Fixed observations and moving supports in Lean

The [likelihood proof](../../lean/Asymptotics/Families/FKMLRegularLikelihood.lean)
uses the parameter change
$(\mu+\sigma h_0,\sigma e^{h_1},a+h_2,b+h_3)$ and holds each
observation $Q_0(u_i)$ fixed. The analytic inverse of the quantile
moves with $h$. Its derivative contributes the probability displacement
in the score. The divided difference of the exponential keeps this
argument valid at either zero shape.

For every finite sample with $0<u_i<1$, the extended log likelihood
is finite in a neighborhood of zero and `sample_taylor` gives

$$
\ell_n(h)-\ell_n(0)
=\langle\textstyle\sum_i S(u_i),h\rangle+B_n(h,h)+O_n(\|h\|^3).
$$

Here $B_n$ is bilinear. Both the neighborhood and the remainder constant
may depend on the whole sample. In the [window proof](../../lean/Asymptotics/Families/FKMLRegularWindow.lean),
`sample_gradient` identifies the actual gradient and `gradient_clt`
gives its joint Gaussian limit after division by $\sqrt n$.

For any true side $t<1/2$, put
$G_t(p)=2p^{-t}+T_{-t}(p)=(2+T_t(p))p^{-t}$, with the positive tail
convention above. This function is square integrable. The simultaneous
support conditions follow if $\|h\|G_a(u_i)<1$ and
$\|h\|G_b(1-u_i)<1$ for every observation. The strong law applied to
squares implies that both sample maxima are $o(\sqrt n)$ almost surely.
Thus `all_regular_windows` gives a single probability-one event on which,
for every fixed $R>0$, eventually all admissible trials with
$\|h\|\le R/\sqrt n$ have positive likelihood. This includes perturbations
that create finite endpoints at either logarithmic shape.

**Full regular expansion verified in Lean.** For positive scale and
$a,b\in[-1,1/2)$ the [expansion proof](../../lean/Asymptotics/Families/FKMLRegularExpansion.lean)
establishes `regular_hessian_integrable` and `regular_expansion`.
On a single probability-one event, for every $R>0$,

$$
\sup_{\|h\|\le R/\sqrt n}
\left|\ell_n(h)-\ell_n(0)-\left\langle\sum_{i=1}^n S(u_i),h\right\rangle
-\frac n2\langle Hh,h\rangle\right|\longrightarrow0,
\qquad H=\int_0^1 D_h^2 L(0,u)\,du.
$$

This covers the entire sample including both tails. The result is
pointwise in the true shapes. The mean Hessian is integrable in
operator norm and equals minus the Fisher information.

### Information identity and local asymptotic normality

The [Bartlett identity](../../lean/Asymptotics/Families/FKMLRegularBartlett.lean)
`information_identity` establishes $H=-I$ for the full four-dimensional
operator, including the mixed entries. The theorem `fisher_expansion`
therefore gives, almost surely and uniformly on every bounded set of $v$,

$$
\ell_n(v/\sqrt n)-\ell_n(0)
=\langle\Delta_n,v\rangle-\tfrac12\langle Iv,v\rangle+o(1),
\qquad \Delta_n=n^{-1/2}\sum_i S(u_i).
$$

The score CLT gives $\Delta_n\Rightarrow N(0,I)$. At a true shape of
$-1$ these derivatives are taken in the ambient chart. Local alternatives
in the fitted model must respect the lower bound.

Moving support makes the boundary terms important. For a direction $v$,
define $G(t,p)$ by $Q_{tv}(G(t,p))=Q_0(p)$ near $t=0$. The
[transport proof](../../lean/Asymptotics/Families/FKMLRegularFlux.lean)
shows $\partial_p G=\exp(L(tv,p)-L(0,p))$. Analyticity permits commuting
the probability derivative with the two directional derivatives. Thus
$A_v(p)=\partial_t^2G(0,p)$ satisfies

$$
A_v'(p)=\langle H(p)v,v\rangle+\langle S(p),v\rangle^2.
$$

For any $\max(0,a,b)<c<1/2$, the inverse remainder bound implies
$|A_v(p)|\le34\|v\|^2 m^{1-2c}$ near either end, where
$m=\min(p,1-p)$. Both limits vanish since $1-2c>0$. Integration
therefore gives the directional identity, and symmetry plus polarization
gives the operator equality. This proof does not require a common support
for nearby parameters.

### Global root-n localization (verified in Lean)

Fix a true chart $q=(m,\sigma,a,b)$ with $\sigma>0$ and
$a,b\in[-1,1/2)$. For a competitor $z$, write
$h=((m_z-m)/\sigma,\log(\sigma_z/\sigma),a_z-a,b_z-b)$.
The [global comparison](../../lean/Asymptotics/Families/FKMLRegularGlobal.lean)
`global_radius` gives a deterministic $k>0$ such that, almost surely for
all sufficiently large $n$, **every** admissible $z$ satisfying
$\ell_n(z)\ge\ell_n(q)$ obeys

$$
k\sqrt n\,\|h\|\le\|\Delta_n\|.
$$

The comparison uses the extended physical log likelihood for observations
$X_i=Q_q(U_i)$ with iid uniform $U_i$. The theorem `physical_law` identifies
the sampling law. The pathwise bound is simultaneous over competitors.
By the score CLT, `restricted_mle_localization` gives
$\sqrt n\,h=O_P(1)$ for every almost-everywhere measurable selection that
eventually maximizes over the domain intersected with a fixed set containing
truth. This covers all 15 nonempty free-coordinate patterns with correctly
specified holds, even if the maximum is tied.

The proof needs an upper bound beyond the windows where the two-sided
Taylor estimate holds. A zero likelihood cannot compete. For positive
likelihood and $\|h\|\le1$, the scale bound on density gives
$L(h,p)-L(0,p)\le2(1+|\log\min(p,1-p)|)$. Outside the Taylor radius,
$\|h\|w(p)\ge1$. Increasing the power in $w$ slightly while keeping it
below $1/2$ absorbs the logarithm. The squared score is integrable as well.
This gives the [one-sided tail bound](../../lean/Asymptotics/Families/FKMLRegularUpper.lean)
`upper_tails` throughout the unit ball. Combining it with the central
expansion and positive definite information gives the
[local penalty](../../lean/Asymptotics/Families/FKMLRegularLocalize.lean)
$\ell_n(z)-\ell_n(q)\le\sqrt n\langle\Delta_n,h\rangle-nk\|h\|^2$
in a fixed neighborhood, eventually almost surely. Strong global exclusion
handles its complement.

### Regular joint MLE law (verified in Lean)

Fix $-1\le a,b<1/2$. In the coordinates of the expansion, let $C$ be the
[cone](../../lean/Asymptotics/Families/FKMLRegularCone.lean) of displacements
with zero in each held coordinate and a nonnegative entry for each free
shape equal to $-1$ at truth. Every feasible displacement belongs to $C$.
Conversely, every bounded portion of $C$ gives feasible perturbations
after division by $\sqrt n$ for all sufficiently large $n$.

Write $I$ for the full Fisher information in these coordinates and put
$T(z)=\arg\max_{v\in C}\{z^\top v-v^\top I v/2\}$. For any a.e. measurable
selection that almost surely eventually maximizes the global likelihood
with correctly specified holds, [`regular_mle`](../../lean/Asymptotics/Families/FKMLRegularMLE.lean)
proves both

$$
\sqrt n\,\hat h_n - T(\Delta_n) \to_P 0,
\qquad \sqrt n\,\hat h_n \Rightarrow T(Z),\quad Z\sim N_4(0,I).
$$

Localization and score tightness put both candidates in a common bounded
window with arbitrarily high probability. There the uniform expansion
bounds their quadratic objective gap. Positive curvature bounds the squared
distance by a constant times that gap. This works for all 15 choices of
free coordinates and does not require uniqueness of the sample maximum.

For all coordinates free and both shapes strictly above $-1$, `interior_mle`
gives $N_4(0,I^{-1})$ directly. At a lower boundary, $T$ projects $I^{-1}Z$
onto $C$ in the Fisher metric. Correlation can move other coordinates too.

### Central and tail estimates for the expansion

The [central expansion](../../lean/Asymptotics/Families/FKMLRegularCentral.lean)
controls the total approximation error for observations in any fixed compact
set $K\subset(0,1)$ of true quantile probabilities. Write $L(h,u)$ for one
log density and $H_K=\int_K D_h^2 L(0,u)\,du$. For each such $K$,
`central_windows` proves almost surely, for every $R>0$,

$$
\sup_{\|h\|\le R/\sqrt n}
\left|\sum_{i:u_i\in K}
  [L(h,u_i)-L(0,u_i)-\langle S(u_i),h\rangle]
  -\frac n2\langle H_K h,h\rangle\right|\longrightarrow 0.
$$

Joint analyticity gives a common neighborhood by compactness. The strong
law controls the empirical Hessian at zero. The factor $n$ counts the
whole sample because the integral already includes the mass of $K$.
This step works for any positive scale, even outside the regular region.

The [tail proof](../../lean/Asymptotics/Families/FKMLRegularTail.lean)
gives two different conclusions. First, for $a,b<1/2$, put
$W(u)=|G_a(u)|+|G_b(1-u)|$. On a single probability-one event,
`shrinking_energy` gives

$$
\frac1n\sum_{i:u_i\notin[t_n,1-t_n]}W(u_i)^2\longrightarrow0
$$

for every $t_n\to0$, including cutoffs selected from the sample.
This controls the support guards. A separate estimate is needed to
control the actual change in log density.

Second, let $D(h,u)=L(h,u)-L(0,u)-\langle S(u),h\rangle$.
The intermediate theorem `full_windows` assumes an integrable Hessian at zero and
measurable functions $w\in L^2$, $0\le B\in L^1$ such that

$$
\|h\|\,|w(u)|<1\quad\Longrightarrow\quad
|D(h,u)|\le \|h\|^2 B(u)\qquad (0<u<1).
$$

Under these assumptions, for each fixed $R,\varepsilon>0$, almost surely
for all sufficiently large $n$,

$$
\sup_{\|h\|\le R/\sqrt n}\left|\sum_{i=1}^n D(h,u_i)
-\frac n2\langle Hh,h\rangle\right|\le\varepsilon,
\qquad H=\int_0^1 D_h^2 L(0,u)\,du.
$$

The proof subtracts each score before bounding the absolute tail error.
The central and tail scores can have nonzero means that cancel only in
the full sample.

### One-observation Taylor bound and integrability

The [Lean Taylor proof](../../lean/Asymptotics/Families/FKMLRegularTaylor.lean)
gives a sharper reduction. For any positive scale and $0<u<1$,
`observation_taylor` proves

$$
D(h,u)=\tfrac12\langle H(u)h,h\rangle+o(\|h\|^2),
\qquad H(u)=D_h^2 L(0,u).
$$

For fixed $u$, take $h=tv$ and let $t\downarrow0$. Any local bound
$|D(h,u)|\le B(u)\|h\|^2$ implies
$|\langle H(u)v,v\rangle|\le2B(u)\|v\|^2$. Symmetry and the Rayleigh
quotient give $\|H(u)\|\le2B(u)$, so an integrable scalar bound also
proves Hessian integrability (`TailBound.integrable`). The neighborhood
can depend arbitrarily on $u$ for this implication.

For the stochastic expansion, `core_taylor` and `patch_tails` handle
any fixed compact middle interval. The theorem `power_tail_windows`
therefore needs just the displayed bound on $D$ near the two ends with
$w(u)=c(u^{-\alpha}+(1-u)^{-\beta})$ and $B=w^2$, where
$\alpha,\beta<1/2$. It proves both integrability and the expansion.
Lean also verifies a moving-shape estimate for the quantile itself.
For $|x\log p|\le1$, `velocity_shape_deriv` and `moving_acceleration` give

$$
|\partial_a^2 T_{a+x}(p)|\le |\log p|^3(1+e\,p^a).
$$

This holds through shape zero.

#### Inverse displacement (verified in Lean)

The [inverse proof](../../lean/Asymptotics/Families/FKMLRegularInverse.lean)
holds the observation fixed. Let $p$ be the true left probability,
$u$ the probability of that observation under the perturbed parameters,
and $r=\|h\|$. For $a<1$ and $\alpha>\max(0,a)$, `inverse_left`
proves that for each $\varepsilon>0$ and all sufficiently small $p>0$,
simultaneously for all $r\le p^\alpha$, there is an interior solution with

$$
\max\{|\log u-\log p|,|\log(1-u)-\log(1-p)|\}
\le \varepsilon\,r/p^\alpha.
$$

Positive scale makes the solution unique by strict monotonicity.
The theorem `inverse_right` gives the same conclusion with true probability
$1-p$ and $\alpha>\max(0,b)$ for $b<1$. All four coordinates may move.

In standardized units, the forward error at $p$ is bounded by
$r[1+C_a(p)+C_b(1-p)]$ where
$C_a(p)=2(1+|\log p|)|\log p|(1+p^a)$. Multiplication of the bracket
by $p^{\alpha-a}$ gives a quantity tending to zero. On $[p/2,2p]$
the trial quantile derivative is at least $e^{-1}2^{a-1}p^{a-1}$
for sufficiently small $p$. These bounds bracket the inverse and
give $|u-p|\le\varepsilon p\,r/p^\alpha$ (`left_trial`).

The theorem `inverseAt.log_bound` transfers the two log bounds to log
density. With $B$ denoting the displayed upper bound, the absolute change
is at most $|h_1|$ plus the larger of
$|a+h_2-1|B+|h_2\log p|$ and $|b+h_3-1|B+|h_3\log(1-p)|$.

#### Quadratic tail remainder (verified in Lean)

The [remainder proof](../../lean/Asymptotics/Families/FKMLRegularRemainder.lean)
uses differences of the quantile equation. It avoids differentiating
the inverse twice. Choose $\max(0,a,b)<\alpha<1/2$, write
$m=\min(p,1-p)$, $E=\|h\|/m^\alpha$ and let $D_0=Q'(p)$.
For sufficiently small $m$ and $E\le 1/100$, the inverse log changes
are bounded by $E$, and the forward error bound above is at most
$E m D_0$. The following estimates explain the constants in the proof.

1. At fixed probability, integrate $|e^z-1-z|\le z^2$ with
   $z=h_1+h_2\log t$ on the left and $z=h_1+h_3\log t$ on the right.
   This bounds the combined remainder by $E^2 m D_0$.
2. Between $p$ and $u$, each scaled slope changes by at most $8E$
   times its original value. Since $|u-p|\le2Em$, moving the inverse
   adds at most $16E^2mD_0$ to the error. Dividing by $D_0$ gives
   $|u-p-d|\le17E^2m$, where $d$ is the linear inverse displacement.
3. Each unscaled slope term has relative error at most $53E^2$ after
   subtracting its linear part. Taking the logarithm of the sum adds
   at most $128E^2$. The linear part of the log density equals the
   score contribution, giving $|D(h,p)|\le181E^2$.

Consequently `quadratic_tails` works with
$w(p)=100(p^{-\alpha}+(1-p)^{-\alpha})$ and $B=w^2$ near either
endpoint. The condition $\|h\|w(p)<1$ implies $E<1/100$.
The proof of `regular_envelopes` adds constants for the compact middle
interval, preserving $w\in L^2$ and $B\in L^1$. These estimates discharge
all analytic hypotheses of `full_windows`.

#### Alternative proof by implicit differentiation (on paper)

Fix true shapes $a,b<1/2$. Choose $\max(a,0)<\alpha<1/2$ and
$\max(b,0)<\beta<1/2$. At the left end write $p=u$, $s=p^\alpha$,
$h=sz$, $v=pe^y$ and $Q_{a,b}(v)=T_b(1-v)-T_a(v)$, with
$T_a(v)=\int_v^1 t^{a-1}\,dt$. Use the scaled inverse equation

$$
F_p(z,y)=p^{-a}\{sz_0+e^{sz_1}Q_{a+sz_2,b+sz_3}(v)-Q_{a,b}(p)\}=0.
$$

On $\|z\|,|y|\le1$ and for sufficiently small $p$, the derivative

$$
\partial_yF_p=e^{sz_1}\left[
 e^{ay+sz_2(\log p+y)}+p^{-a}v(1-v)^{b+sz_3-1}\right]
$$

is bounded below by a positive constant independent of $p$. It and its
first derivatives are bounded above in absolute value, since
$s|\log p|$ is bounded, $v\asymp p$, and $1-a>0$.
For the remaining derivatives use, for $0\le j\le2$,

$$
|\partial_A^j T_A(v)|\le
 C(1+|\log p|^{j+1})(1+p^a),\qquad A=a+sz_2.
$$

Indeed $t^{sz_2}$ stays bounded on $[v,1]$ and the substitution
$t=e^{-r}$ bounds the integral by its interval length times the
maximum of $r^j e^{-ar}$ there. This covers $a=0$ as well.
The opposite tail and its shape derivatives are bounded since
$1-v$ stays away from zero. Each first or second pure $z$ derivative
(including mixed coordinates) contains at least one factor $s$.
Thus their bounds involve at most
$C(p^{\alpha-a}+p^\alpha)(1+|\log p|^3)$, uniformly bounded.

Since $F_p(0,0)=0$, the bound on $\partial_z F_p$ and the lower bound
on $\partial_y F_p$ give opposite signs at $y=\pm1$ for $\|z\|\le r$
with one $r>0$ independent of $p$. The unique root $y_p(z)$ stays inside
the interval. Implicit differentiation gives uniformly bounded first and
second derivatives, dividing by $\partial_y F_p$ at each step.

Up to a constant independent of $z$, the log density there is

$$
-sz_1-\log\left[
 e^{(a-1)y+sz_2(\log p+y)}
 +p^{1-a}(1-pe^y)^{b+sz_3-1}\right],\qquad y=y_p(z).
$$

The first summand inside the logarithm is uniformly positive. Both
summands and their first two derivatives are bounded by the preceding
estimates. Taylor's theorem in $z$ now gives
$|D(h,p)|\le C p^{-2\alpha}\|h\|^2$ for $\|h\|\le r p^\alpha$.
Reflection exchanges the shapes and reverses the location shift,
preserving the norm. This gives the right bound with $1-p,\beta$.
Choose $c$ at least both reciprocal radii and both square roots of the
remainder constants to obtain the hypothesis of `power_tail_windows`.

See the [Lean results and residual test](fractional_lean.md) for the
precise scope of the machine-checked fractional endpoint laws. The
[score argument](fractional_lean.md#from-the-four-parameter-likelihood-to-independent-endpoint-limits)
allows both shapes to vary and avoids a separate fitted clearance estimate.
Lean now proves the [local chart conditions](fractional_lean.md#how-lean-discharges-regularchart)
and the [global four-coordinate law and gain expansion](fractional_lean.md#joint-law-and-likelihood-gain)
for both shapes strictly between one half and one. The [likelihood-ratio
limit](fractional_lean.md#likelihood-ratio-limit) compares the global
fit to truth and includes the two independent optimized Poisson gains.
In a [shape profile](fractional_lean.md#shape-profiles-and-confidence-sets)
both fits optimize the endpoints, so these terms cancel. Lean verifies
the resulting chi-square laws for affine shape restrictions through truth.
With [location or scale held](fractional_lean.md#fixed-location-and-scale)
and both shapes free, the same cancellation gives one degree of freedom
for a single hold and two for both. Holding both accelerates the shape
rates to $n^t$ and $n^r$ respectively. With
[combined holds](fractional_lean.md#combined-physical-and-shape-holds)
the chi-square law survives when one physical coordinate and one shape
are free. If only one coordinate is free, the restricted fit loses part
of the endpoint gain and the likelihood ratio retains a Poisson term.

## Proof

### Local bounds

Work on a small fixed chart box around truth, allowing smooth extension
through $-1$. Constants are uniform after shrinking the box.

Call a side slow when its true shape is below $1/2$. On a slow side let $p$ be the corresponding tail probability and $t'$
the trial shape. Choose $0<B<1/2$ above its positive part. At fixed
interior data, through order $k=1,2$, derivatives of $\log p$ and
$\log f$ are bounded by

$$
 C(1+|\log p|)^K p^{-kB}.
$$

Indeed in $s=\log p$ the absolute quantile derivative is comparable
to $p^{t'}$, its next derivative is $O(p^{t'})$, and its parameter
derivatives cost only logarithms. The quantile itself and its first
two parameter derivatives are bounded by a log polynomial times
$\max(1,p^{t'})$ by integrating the powers. Implicit differentiation
twice gives the bound for $s$. Apply the chain rule to $-\log(\sigma D)$,
whose derivatives at fixed $s$ and in $s$ cost only log polynomials.
On compact interior intervals use smoothness.

On a fast side let $y$ be the inward distance from the true endpoint in
units $d$, and $x=y+h$. Near this edge the single-observation log density
has the exact form

$$
 l=\beta(t')\log x + B_0(\theta)+R(x,\theta),\qquad
 \beta(t')=1/t'-1,
 \quad |\partial_x^k\partial_\theta^m R|\le C x^{\eta-k},
 \quad k+m\le2,
$$

for some $\eta>0$ and smooth $B_0$, where parameter derivatives on
the right keep $x$ fixed. Indeed
$d\,x=(\sigma/t')p^{t'}[1+p^{1-t'}J(p,\theta)]$
where the left side is the physical distance to the fitted endpoint.
The opposite Box–Cox term divided by $p$ is smooth at zero, so $J$
is smooth. Likewise $Q'=\sigma p^{t'-1}[1+p^{1-t'}K_0(p,\theta)]$
with smooth $K_0$. Taking logs, the corrections and their first two
derivatives in $(\log p,\theta)$ are $O(p^{1-t'}(1+|\log p|^2))$.
Since $\partial\log x/\partial\log p$ is bounded away from zero,
implicit differentiation in $(\log x,\theta)$ costs at most further
log powers. Substitution into $-\log Q'$ proves the assertion with
any sufficiently small $0<\eta<\inf\beta(t')$. At truth
$P_0(y\le s)\sim s^{1/t}$ and its density is asymptotic to
$t^{-1}s^{1/t-1}$.

These bounds justify mean zero for all scores and $E_0 l_{ww}=-I$.
In detail, interior density derivatives in the required directions
are integrable uniformly in probability tails, by the slow bound
with $2B<1$ and by $x^{\beta(t')}$ times log powers for $w$ derivatives
at fast edges. A first $h$ derivative costs at most one extra inverse
distance, still integrable. Hence the extended derivatives are continuous
in $L^1$ by truncation to interior probability intervals. Integrate
along coordinate segments and apply Fubini. At boundary crossings the
density vanishes, as do first $w$ derivatives at moving slow edges
since $1-t'-B>0$. Fast edges stay fixed in $w$ directions. Endpoint
formulas are rational along segments, so crossings are finite unless
identical. Differentiating the unit integral gives the identities.

No nonzero full score direction vanishes identically. Otherwise
$V/Q'$ is constant and tends to zero at the edges by the quantile
bounds and $t'<1$. Differentiating $V=0$ gives
$0=(\dot\sigma/\sigma)D+\dot a u^{a-1}\log u+
\dot b(1-u)^{b-1}\log(1-u)$. Divide by $u^{a-1}$ at zero to
recover $\dot a=\dot\sigma=0$, then $\dot b=\dot\mu=0$.
Thus $I$ is positive definite and the full score outer product has
positive definite integral on a sufficiently large compact interior interval.

### Preliminary localization and concavity

By [theory.md](theory.md), eventually the superlevel set of truth is
confined to a compact box and shrinks to truth. The fitted parameter
restrictions are relatively closed, so upper semicontinuity gives
attainment there. To sharpen the confinement, the density extended by
zero is locally Hölder in parameters with integrable envelope
$g(x)$ and some exponent $\gamma>0$. On fast edges this follows from
$f=O(x^{\beta(t')})$, $\|\nabla f\|=O(x^{\beta(t')-1})$
by splitting distances at twice the displacement size, with
$0<\gamma<\min(1,\inf\beta(t'))$. On slow edges use the first
derivative bound $Cp^{1-t'-B}$ times log powers. For positive slow
truth this is bounded on a bounded tail region. For nonpositive truth
shrink the box so $\max(0,-\inf t')<A<1-\sup t'-B$.
Then the absolute observation is at most $Cp^{-A}$ and the derivative
is bounded by an integrable power of absolute distance. Zero extension
preserves the bound by continuity at crossings.

On the compact interior interval above, Taylor expansion of the density
root gives a squared Hellinger lower bound $c\|\theta-\theta_0\|^2$.
Cover the local box by polynomially many balls of radius $n^{-4/\gamma}$.
The envelope $f_{\rm centre}+Cn^{-4}g$ in a ball has affinity with
truth at most $1-c'\|\theta_{\rm centre}-\theta_0\|^2+O(n^{-2})$
by Cauchy–Schwarz. Markov on the square root likelihood ratio raises
this bound to power $n$. A union bound thus confines all maximizers to
a ball of radius $M\sqrt{\log n/n}$ with high probability for large $M$.

On this ball the slow tails remain interior with high probability.
Both true probability tails of every observation exceed $1/(n\log n)$ with high probability.
Before any slow tail changes by a factor two, the derivative bound on
its logarithm limits the change in log probability to
$O(\sqrt{\log n/n}(n\log n)^B(1+\log n)^K)=o(1)$.
Thus slow-side Hessians have an integrable true envelope on the ball.
The remaining support restrictions are linear $y_i+h>0$ at fast edges.

The summed Hessian is strictly negative definite uniformly on this
convex feasible neighborhood with high probability. To see this, first
omit fast tails $y<\epsilon$. For fixed $\epsilon$, the average
remaining Hessian converges uniformly to its truncated true expectation
by interior continuity and slow-tail domination. As $\epsilon$ decreases,
its $ww$ block tends to $-I$, cross blocks stay bounded (at worst
$O(1/y)$), and each fast diagonal tends to $-\infty$ by the
$-\beta/y^2$ leading term. On the omitted tails the **upper** Hessian
bound is a constant times the identity, uniformly even arbitrarily
close to contact. Indeed the own $hh$ entry is at most $-c/x^2$,
its mixed entries are $O(1/x)$, and the remaining block is bounded
above since $\beta''(t')\log x\le0$ and shape is a coordinate.
Complete the square. The omitted fraction tends to zero as
$\epsilon\downarrow0$, proving strict negativity by choosing a small
fixed cutoff. This also proves high-probability uniqueness.

### Local experiment

Write $z_j=r_jh_j$, $c=\sqrt n(w-w_0)$. We show joint convergence
of the log likelihood increments to
$Z^Tc-c^TIc/2+\sum_jF_j(z_j)$, locally uniformly on the strict
limiting domain. For fractional sides this means bounded sets staying
a positive distance from the random boundary, with convergence jointly
with the scaled sample gaps. The details below also give the independence
in the theorem.

First consider the linear score terms. Use $Y=ry$ for each fast side.
For a fractional side, the points $Y_i$ have a Poisson limit with
intensity $\nu$ by the multinomial rare-event limit on bounded
intervals. The two tails are disjoint there, so the limits are independent.
The score at truth is $\beta/y+O(1+y^{-1+\eta})$ close to this
edge, with finite second moment away from it (at another fast edge
only the smooth coefficients vary). Center each part. On $Y\le T$
the normalized residual tends to zero in $L^1$ for fixed $T$, by
integrating the displayed bound against the tail density. The contribution
of $Y<\delta$ to the normalized leading term is bounded in $L^1$ by
$C\delta^{\alpha-1}$. On $Y>T$ the centered normalized score sum has
variance at most $CT^{\alpha-2}+O(n/r^2)$ by integration up to fixed
small physical distance and the second moment on the rest. Thus the
normalized score tends to $\beta D_*$ jointly with the point process
and its minimum.

At a critical side the leading score is $1/y$. Restrict that pole to
a fixed small neighborhood and $y\ge1/r$. The omitted smaller region
has probability $O(n/r^2)$ of any hit and normalized expected pole
sum of that same order. The centered residual is negligible in $L^2$
by the positive exponent $\eta$. The truncated centered pole sum divided
by $r$ has variance asymptotic to $2n\log r/r^2\to1$. The contribution
to the variance from $1/r\le y\le C/r$ vanishes for each fixed $C$,
giving Lindeberg. Cross covariances between critical terms vanish
by disjoint truncation neighborhoods and finite first moments.
Cross covariances with the ordinary normalized $w$ score vanish since
$S=O(1+|\log y|)$ there. The vector CLT therefore gives independent
critical normals and $Z$. For independence from the fractional point
processes, include counts in finitely many bounded fractional intervals
in the characteristic function. On their union (probability $O(1/n)$)
a single normalized summand of the central limit theorem tends to zero in the sense that
$n$ times its expected absolute size there is $o(1)$, by Cauchy–Schwarz
and integrability of $\|S\|^2$, with the critical poles absent there.
Thus in the single-draw characteristic function the mixed product of
the two exponential increments is $o(1/n)$. Taking the $n$th power
gives independence. Truncation as above completes the joint score limit.

**One critical side and one fractional side (all 15 global laws in Lean in both orientations at standardized truth).**
Read the uniform quantile from the critical end and write $c=1/2$ and
$c<t<1$ for the two shapes. The endpoint units are the respective true
half-widths $\sigma/c$ and $\sigma/t$. The [joint score law](../../lean/Asymptotics/Families/FKMLTransitionScore.lean)
gives a standard normal $G$ at the critical end and an independent
Gaussian shape score $Z$ with covariance $J$, the fixed-endpoint information.

The critical pole has infinite second moment. On each fixed fractional
window the fractional gap is eventually at most $1/2$. The two gaps
sum to at least one, so the critical reciprocal gap is at most two there.
The [window estimate](../../lean/Asymptotics/Families/FKMLTransitionWindow.lean)
uses this local bound to control the contribution of the critical
score to the characteristic function. The window has bounded expected
count, and the shape score is square integrable. This gives joint
convergence for every finite list of fractional likelihood evaluations
and the two Gaussian blocks. The [optimizer transfer](../../lean/Asymptotics/Families/FKMLTransitionPeak.lean)
then gives independence of the limiting fractional optimizer and gain
from $(G,Z)$.

Write $a$ for location velocity in scale units, $b$ for relative scale
velocity, and $v$ for the ordinary shape velocities. The endpoint map is
$$
 (a,b,v)\mapsto (b-ca-v_0/c,\ b+ta-v_1/t).
$$
Set held velocities to zero. In all eleven patterns with at least two
free parameters, [full_ends](../../lean/Asymptotics/Families/FKMLTransitionDirections.lean)
proves that every endpoint pair is attainable. Let $C$ be the subspace
of shape velocities attainable with zero endpoint motion and let $V$
minimize $q(v)=v^\top Jv/2-Z^\top v$ on $C$.

For the [separated criterion](../../lean/Asymptotics/Families/FKMLTransitionOracle.lean)
the endpoint maximizers in units $\sqrt{n\log n}$ and $n^t$ converge
jointly with the projected shape fit and gain to
$$
 ((G,U),V,\ G^2/2+H(U)-q(V)),
$$
where $H$ is the compensated Poisson log likelihood of exponent $1/t$
and $U$ its maximizer. This criterion uses true gaps, centering and
information.

For all eleven patterns the [inverse chart](../../lean/Asymptotics/Families/FKMLTransitionChart.lean)
turns these directions into physical parameters at true location one and
scale $c$. Given endpoint coordinates $(x,y)$ and $v\in C$, the
[trial](../../lean/Asymptotics/Families/FKMLTransitionTrial.lean) respects
the holds and realizes endpoint shifts $x/\sqrt{n\log n}$ and $y/n^t$
exactly. Its shape errors multiplied by $\sqrt n$ converge to $v$
uniformly over bounded sets. The correction in these shape coordinates
has contributions of orders $1/\sqrt{\log n}$ and $n^{1/2-t}$.

Applying this construction to the separated optimizer gives a
[physical candidate](../../lean/Asymptotics/Families/FKMLTransitionCandidate.lean)
with joint parameter limit $((G,U),V)$. With probability tending to one,
every observation lies strictly inside its support. Its finite log likelihood
then bounds the held maximum from below.

The [fractional loss bound](../../lean/Asymptotics/Families/FKMLTransitionLoss.lean)
uses the nearest observation. Write $D$ for its scaled gap plus the
fractional root. Moving at least $\delta$ from that root costs at least
$(1/t-1)(\delta/(D+\delta))^2/4$ in the fractional criterion.
Since $D$ is tight, this and the critical and shape losses give
[uniform separation](../../lean/Asymptotics/Families/FKMLTransitionSeparation.lean).
Every feasible family within $o_P(1)$ of the separated maximum lies
within $o_P(1)$ of the separated optimizer, even without a preliminary
bound on its coordinates.

Lean also proves [existence, consistency and feasibility](../../lean/Asymptotics/Families/FKMLTransitionFit.lean)
for the held global fits. Write $F$ for the separated criterion,
$p$ for its optimizer, $x$ for the exact trial coordinates of a global
maximizer, and $L$ for the physical log likelihood gain over truth.
For all eleven patterns Lean proves the
[lower bound](../../lean/Asymptotics/Families/FKMLTransitionLower.lean)
$$
 L(\mathrm{trial}(p))\ge F(p)-o_P(1).
$$
For a gap $d$ and an outward shift $h$ write
$P(d,h)=h/d-\log(1+h/d)$. Integrating the
[score error](../../lean/Asymptotics/Families/FKMLTransitionSlope.lean)
along the shift gives a [correction bound](../../lean/Asymptotics/Families/FKMLTransitionCorrection.lean)
by an arbitrarily small multiple of the weighted penalty $P$ plus a
quadratic error with integrable coefficient. At the separated optimum
the total weighted penalty is tight and both shifts are $o_P(n^{-1/2})$.
This makes the [fixed-shape gain error](../../lean/Asymptotics/Families/FKMLTransitionWindowGain.lean)
vanish in probability. For moving shapes the
[score estimate](../../lean/Asymptotics/Families/FKMLTransitionClearance.lean)
retains the log penalty even at arbitrarily small positive fitted gaps.
Its contribution to the [shape expansion](../../lean/Asymptotics/Families/FKMLTransitionPath.lean)
is negligible at the candidate by the
[penalty comparison](../../lean/Asymptotics/Families/FKMLTransitionPenalty.lean).

At the [global fit](../../lean/Asymptotics/Families/FKMLTransitionCompetitive.lean)
the likelihood gain is nonnegative. The [quadratic bound](../../lean/Asymptotics/Families/FKMLTransitionQuadratic.lean)
shows that the gap penalties dominate any fixed multiple of $n$ times
the squared total absolute endpoint shift in a sufficiently small neighborhood.
The [linear loss](../../lean/Asymptotics/Families/FKMLTransitionLinear.lean)
controls the sum of the absolute rescaled endpoint shifts. Completing
the square in the shape term then gives [simultaneous tightness](../../lean/Asymptotics/Families/FKMLTransitionAbsorb.lean)
of these shifts, the weighted penalty and the rescaled shape error.
The same two expansions used at the candidate now apply at the global fit,
giving the upper bound
$$
 L(\mathrm{trial}(x))\le \tfrac12(F(p)+F(x))+o_P(1).
$$
Global optimality forces $F(p)-F(x)=o_P(1)$. The
[transfer theorem](../../lean/Asymptotics/Families/FKMLTransitionCompare.lean)
therefore gives the [global MLE law](../../lean/Asymptotics/Families/FKMLTransitionGlobal.lean)
for all eleven patterns at $(\mu,\sigma,a,b)=(1,c,c,t)$,
$$
 ((\sqrt{n\log n}\,D_c,n^t D_t),\sqrt n((\widehat c,\widehat t)-(c,t)))
 \Rightarrow ((G,U),V).
$$
Lean proves existence and the same limit for every measurable fit that
maximizes the held likelihood almost surely for every $n\ge 3$.
For $(\mu,\sigma,a,b)=(1,c,t,c)$ the
[reflection](../../lean/Asymptotics/Families/FKMLTransitionReflect.lean)
$x\mapsto 2-x$ sends each parameter vector to $(2-\mu,\sigma,b,a)$.
It preserves the density even at an included support endpoint, and maps
the held maximizers exactly onto those of the reflected sample.
The [critical-right limit](../../lean/Asymptotics/Families/FKMLTransitionRight.lean)
reports both endpoint and shape errors in critical-first order.

For all eleven patterns in either orientation, the same convergence holds
[jointly with the gain](../../lean/Asymptotics/Families/FKMLTransitionRatio.lean).
Writing $\ell_n$ for the physical log likelihood, the
[likelihood-ratio statistic](../../lean/Asymptotics/Families/FKMLTransitionTotal.lean)
has limit
$$
 2\{\ell_n(\widehat\theta)-\ell_n(\theta_0)\}
 \Rightarrow G^2+2H(U)-2q(V).
$$
The same $G,U,V$ occur in the estimator limit. The comparison is with
the true parameter vector.

**One free parameter and twice the gain.** At the same standardized
truth, write $s=1$ for a right fractional endpoint and $s=-1$ for a left
one. For each of the four fits, the two entries in the last column are
the [joint limit](../../lean/Asymptotics/Families/FKMLTransitionOneRatio.lean)
of the displayed error and $2\{\ell_n(\widehat\theta)-\ell_n(\theta_0)\}$.
The remaining parameters are held at truth.

| Free parameter | Scaled error | Joint limit |
|---|---|---|
| Location | $n^t(\widehat\mu-1)$ | $(scU/t,2H(U))$ |
| Scale | $n^t(\widehat\sigma-c)$ | $(cU,2H(U))$ |
| Fractional shape | $n^t(\widehat t-t)$ | $(-tU,2H(U))$ |
| Critical shape | $\sqrt{n\log n}(\widehat c-c)$ | $(-cG,G^2)$ |

Each fit lies on a [line](../../lean/Asymptotics/Families/FKMLTransitionLine.lean)
in the two-endpoint chart. For the first three rows, a bounded fractional
shift in rescaled units induces a critical shift proportional to
$\sqrt{n\log n}/n^t$, which vanishes. Its [likelihood contribution](../../lean/Asymptotics/Families/FKMLTransitionScalar.lean)
vanishes uniformly on bounded windows. For the critical shape alone, the
fractional shift is exactly zero. The [likelihood comparison](../../lean/Asymptotics/Families/FKMLTransitionOneGain.lean)
applies at both the actual fit and a trial built from the active endpoint
optimum. To [prove convergence of the optimizer](../../lean/Asymptotics/Families/FKMLTransitionOneTrack.lean),
fill the unused endpoint with its own optimum in both separated criteria.
Its gain cancels, so the joint separation bound applies to the active
endpoint alone.

When only the fractional shape varies, every measurable eventual
[global MLE](../../lean/Asymptotics/Families/FKMLTransitionFast.lean)
satisfies
$$
 n^t(\widehat t_n-t)\Rightarrow -tU.
$$
This holds in both orientations. The score for the free shape splits
into an endpoint score and a score with both endpoints fixed. After
subtracting the centered fractional pole, the remaining sum is
$o_P(n^t)$ even when the opposite shape equals $1/2$. The fitted
endpoint shift in units of $\sigma/t$ is $t/\widehat t_n-1$, giving
the factor $-t$ by consistency.

When only the critical shape varies, the [global MLE](../../lean/Asymptotics/Families/FKMLTransitionCritical.lean)
in either orientation satisfies
$$
 \sqrt{n\log n}\,(\widehat c_n-c)\Rightarrow -G/2.
$$
The opposite endpoint stays fixed. After subtracting the centered critical
pole, the score has finite variance, so its sum is negligible at the
critical rate. The fitted outward displacement tracks the standardized
reciprocal-gap sum. Converting this displacement back to a shape error
gives the factor $-1/2$.

For the [location-only and scale-only global fits](../../lean/Asymptotics/Families/FKMLTransitionLinked.lean),
let $s=1$ for a right fractional endpoint and $s=-1$ for a left one.
The two limits, stated separately, are
$$
 n^t s\,\frac{t(\widehat\mu_n-\mu)}{\sigma}\Rightarrow U,
 \qquad
 n^t\left(\frac{\widehat\sigma_n}{\sigma}-1\right)\Rightarrow U.
$$
In endpoint units, a fractional displacement $h$ moves the critical end
by $-ch/t$ for location and by $h$ for scale. Subtracting [both inverse
gaps](../../lean/Asymptotics/Families/FKMLTransitionDrift.lean) controls the
[score error](../../lean/Asymptotics/Families/FKMLTransitionPair.lean) even
near a support boundary. At the fractional pole root the critical pole
sum is negligible on the $n^t$ scale. [Monotonicity](../../lean/Asymptotics/Families/FKMLTransitionBalance.lean)
then bounds the fitted fractional score, giving the [optimizer limit](../../lean/Asymptotics/Families/FKMLTransitionTransfer.lean)
without a preliminary rate assumption. The same proof works for any
smaller shape in $[1/2,t)$.
When location and scale vary together with both shapes held, let $D_c,D_t$
be the fitted outward endpoint displacements divided by $\sigma/c,\sigma/t$
respectively. In either orientation, every measurable eventual
[global MLE](../../lean/Asymptotics/Families/FKMLTransitionFixed.lean) satisfies
$$
 (\sqrt{n\log n}\,D_c,\ n^t D_t)\Rightarrow (G,U).
$$
The two limits are independent. Each [endpoint score](../../lean/Asymptotics/Families/FKMLTransitionEndpoint.lean)
cancels the singular term at the opposite end. On the event
$|D_c|\le |D_t|$, the [fractional estimate](../../lean/Asymptotics/Families/FKMLTransitionFastControl.lean)
controls $n^t D_t$. This suffices for the [critical estimate](../../lean/Asymptotics/Families/FKMLTransitionCriticalControl.lean)
on the whole sample space. The resulting critical rate then gives the
[unconditional joint limit](../../lean/Asymptotics/Families/FKMLTransitionJoint.lean).

**Two critical sides (all 15 global laws in Lean).**
At $(1/2,1/2)$ the [joint score theorem](../../lean/Asymptotics/Families/FKMLDoubleJoint.lean)
uses the same sample for both centered poles and the fixed-endpoint shape
score. The limiting pole scores are independent standard normals, independent
of the Gaussian shape vector. The endpoint rate is $\sqrt{n\log n}$ and the
shape rate is $\sqrt n$.

Write $a$ for the location velocity in scale units, $b$ for relative scale
velocity and $x$ for the two shape velocities. Set held velocities to zero.
The [endpoint subspace](../../lean/Asymptotics/Families/FKMLDoubleProjection.lean)
is the image of $(a,b,x)\mapsto (b-a/2-2x_0,b+a/2-2x_1)$.
The shape subspace consists of the $x$ attainable when this image is zero.
Project the pole scores orthogonally onto the first subspace and minimize
the shape quadratic on the second. The limiting gain is the sum of the two
optimized gains.

The finite comparison criterion adds the two exact centered pole gains
defined below and subtracts the shape quadratic. For all 15 fits,
[comparison_limit](../../lean/Asymptotics/Families/FKMLDoubleLimit.lean)
gives the joint optimizer and gain law under a relative error bound.
[Global separation](../../lean/Asymptotics/Families/FKMLDoublePeak.lean)
makes a separate tightness assumption unnecessary. In the 11 fits with at
least two parameters free, [oracleFit_limit](../../lean/Asymptotics/Families/FKMLDoubleOracle.lean)
applies directly to the two reciprocal roots and the fitted shape vector.

**Actual likelihood with both shapes held at one half.**
Write $d=1+\sqrt p-\sqrt{1-p}$ for the left gap in units of twice the
true scale. The [span-scaled endpoint score](../../lean/Asymptotics/Families/FKMLDoubleSmooth.lean)
equals $2/d+r(d-1)$, where $r(x)=-3+(1-x)x/(2-x^2)$ is bounded by 5
in absolute value and 7-Lipschitz on $[-1,1]$. For strictly feasible
outward displacements $h,k$ with $D=|h|+|k|\le1$, the
[one-observation gain](../../lean/Asymptotics/Families/FKMLDoubleGain.lean)
differs from the two centered pole gains plus the linear smooth scores
by at most $32D^2$. No minimum fitted clearance enters the bound.

For every $\epsilon>0$, [sample_bound](../../lean/Asymptotics/Families/FKMLDoubleSample.lean)
bounds the absolute difference between the actual sample gain and the two
centered pole gains by $\epsilon R_n D+32nD^2$ simultaneously over these
shifts with high probability, where $R_n=\sqrt{n\log n}$. Thus on every
bounded window in $e=R_n(h,k)$, the gain is uniformly
$e^\top G_n-\|e\|^2/2+o_P(1)$ for the two critical scores $G_n$.

**Global fits with fixed shapes (three fits).**
The [standardized log density](../../lean/Asymptotics/Families/FKMLDoubleConcave.lean)
is concave on the open support. Along a ray from the truth, shrinking
$(h,k)$ to $(th,tk)$ for $0<t\le1$ gives a convex combination in inverse
scale and location divided by scale. The weight of the original fit is
$t(2+k+h)/(2+tk+th)$, common to every observation. Thus
[shrinking preserves a nonnegative gain](../../lean/Asymptotics/Families/FKMLDoubleRay.lean).
When $\|G_n\|\le R$, the quadratic approximation with error below one
rules out nonnegative gain on the sphere of radius $2R+2$. Any more
distant competitive fit would shrink onto that sphere. This proves
[tightness](../../lean/Asymptotics/Families/FKMLDoubleTight.lean)
without assuming a rate for the maximizer.

The [global MLE theorem](../../lean/Asymptotics/Families/FKMLDoubleMLE.lean)
applies to any measurable maximizer of the extended physical likelihood.
In left gap units the truth is $(\mu,\sigma)=(1,1/2)$ and the scaled
endpoint errors are $R_n(2\hat\sigma-\hat\mu,\hat\mu+2\hat\sigma-2)$.
Their limit is the projection of two independent standard normals onto
the line spanned by $(-1,1)$ for location only, the line spanned by
$(1,1)$ for scale only, or the full plane for both free. The joint
log likelihood gain tends to half the squared length of the projection.

**Moving shapes (12 fits).**
The [exact coordinates](../../lean/Asymptotics/Families/FKMLDoubleDirections.lean)
also work when one or both shapes move. For positive fitted shapes $a,b$
and scale $s$, put
$$
 y=(s(a-1/2)/a,\ s(b-1/2)/b),\qquad
 d=(s/a-\mu,\ \mu+s/b-2).
$$
Then $d_0=2s-1-(\mu-1)-2y_0$ and
$d_1=2s-1+(\mu-1)-2y_1$. These are exact linear relations, and each
held shape sets the corresponding component of $y$ to zero. Choose a
linear map $L$ assigning to each allowed endpoint displacement $d$ one
compatible $y$. The residual $y-Ld$ lies in the shape subspace with
endpoints fixed.

The [trial construction](../../lean/Asymptotics/Families/FKMLDoubleTrial.lean)
inverts the coordinates $(e,x)=(R_nd,\sqrt n(y-Ld))$. Uniformly on
bounded sets of admissible $(e,x)$ it preserves every hold, realizes
$e$ exactly and gives $\sqrt n(a-1/2,b-1/2)=x+o(1)$.
With high probability all these trials have finite likelihood.
[moving_window](../../lean/Asymptotics/Families/FKMLDoubleMoving.lean)
splits their actual gain into the fixed-shape endpoint gain and the
integral of the shape score with the fitted endpoints fixed.

Lean proves [uniform_scores](../../lean/Asymptotics/Families/FKMLDoubleUniform.lean)
for every hold pattern. On each bounded trial set, uniformly in the
fraction $u\in[0,1]$ of the fitted shape segment, the normalized shape
score is $Z_n-uJ\sqrt n(a-1/2,b-1/2)+o_P(1)$.
With high probability each trial gap stays above half its original
value. An [integrable envelope](../../lean/Asymptotics/Families/FKMLDoubleEnvelope.lean)
then bounds the average effect of [moving the endpoints](../../lean/Asymptotics/Families/FKMLDoubleMovement.lean)
on the normalized score by $O_P(1/\sqrt{\log n})$. Uniform Hessian
control along the shape segment gives the linear term.

For each hold pattern, [exists_fit](../../lean/Asymptotics/Families/FKMLDoubleLocalization.lean)
gives a measurable, strongly consistent global maximizer from sample
size three. For any such measurable global fit, consistency in probability
follows from maximization alone.

To localize the shapes, compare the fit $(e,x)$ with the trial $(e,0)$.
Their endpoints agree exactly, so the endpoint gain cancels. For bounded
$e$ and shapes near truth, [relative_scores](../../lean/Asymptotics/Families/FKMLDoubleUniform.lean)
bounds the score error by $\epsilon+\eta\|v\|$ for
$v=\sqrt n(a-1/2,b-1/2)$ and arbitrarily small $\epsilon,\eta>0$.
Positive curvature of $J$ then [bounds the shape error](../../lean/Asymptotics/Families/FKMLDoubleLocal.lean)
and hence $x$ whenever the scores are bounded.

**Endpoint tightness with moving shapes.**
For an original gap $d>0$ and feasible outward shift $h>-d$, put
$\ell(d,h)=h/d-\log(1+h/d)$. Let $P_n$ sum these losses over the left
and right gaps with their respective shifts $h,k$, and put $D=|h|+|k|$.
The [one-sided bounds](../../lean/Asymptotics/Families/FKMLDoublePenalty.lean)
use $(h/(d+|h|))^2\le 4\ell(d,h)$. By restricting the sum to a fixed
band of true gaps near zero, $P_n$ dominates any fixed multiple of
$nD^2$ on a sufficiently small neighborhood, eventually almost surely.
Concavity also extends the critical-window approximation to a linear
loss outside that window.

If either gap moves by more than half its true size, the
[score bound](../../lean/Asymptotics/Families/FKMLDoubleClearance.lean)
retains $\ell$ explicitly. This controls the logarithm even as a
fitted gap approaches zero. Summing and [integrating along the shape
segment](../../lean/Asymptotics/Families/FKMLDoublePath.lean) gives
a contribution at most $126\|v\|P_n/\sqrt n$ from these losses.
Consistency makes this at most $P_n/2$ with probability tending to one.
On bounded score events, completing the square in $v$ bounds the full
shape gain by $K+KnD^2+P_n/2$ for a fixed $K$.

The [endpoint comparison](../../lean/Asymptotics/Families/FKMLDoubleAbsorb.lean)
uses another quarter of $P_n$ for the quadratic errors. The remaining
quarter controls $R_nD$, proving endpoint tightness. Thus
[global_mle and exists_global_mle](../../lean/Asymptotics/Families/FKMLDoubleGlobal.lean)
give the projected joint law of endpoint errors, ordinary shape errors
and log likelihood gain for all 15 fits. The first applies to any
measurable global maximizing sequence from sample size three. The second
supplies a strongly consistent such sequence.

**One critical side and one regular side (all 15 global laws in Lean).**
Orient the probability coordinate from the critical end. Write $r$ for
the opposite shape in $[-1,1/2)$ and $D_i$ for the corresponding critical
gaps in units of twice the true scale. Put $R_n=\sqrt{n\log n}$ and
$G_n=R_n^{-1}\sum_i(D_i^{-1}-E[D_i^{-1}])$. For the centered pole criterion

$$
 L_n(z)=zG_n+\sum_i\left[\log(1+z/(R_nD_i))-z/(R_nD_i)\right],
$$

[global_loss](../../lean/Asymptotics/Families/FKMLCriticalPeak.lean)
shows that for every fixed $\delta>0$, with probability tending to one
$G_n$ is feasible and every feasible $|z-G_n|\ge\delta$ satisfies
$L_n(G_n)-L_n(z)\ge\delta|z-G_n|/4$. Concavity extends the local expansion
to this global inequality. The [exact pole maximizer and gain](../../lean/Asymptotics/Families/FKMLCriticalOracle.lean)
converge jointly to $(G,G^2/2)$ for a standard normal $G$.

The three scores for log scale and the two shapes keep the critical
endpoint fixed. [Their information](../../lean/Asymptotics/Families/FKMLMixedScore.lean)
is positive definite even at $r=-1$. Each projection times $p^{1/4}$
tends to zero at the critical end, so its product with the inverse gap
is [absolutely integrable](../../lean/Asymptotics/Families/FKMLCriticalCross.lean).
The [joint score law](../../lean/Asymptotics/Families/FKMLCriticalJoint.lean)
gives independence of $G$ and the limiting three-dimensional Gaussian score.

With scale and both shapes held at truth, every measurable eventual
[global location MLE](../../lean/Asymptotics/Families/FKMLCriticalLocation.lean)
satisfies
$$
  R_n\,\frac{\epsilon(\widehat\mu_n-\mu)}{2\sigma}=G_n+o_P(1),
  \qquad \epsilon=-1\text{ on the left},\quad \epsilon=+1\text{ on the right}.
$$
Thus the limit is standard normal, jointly independent of the limiting
regular score vector. This includes $r=-1$. The theorem
`exists_location_limit` supplies a strongly consistent measurable selection
that maximizes the likelihood for every $n\ge3$ almost surely.

The [joint theorem](../../lean/Asymptotics/Families/FKMLCriticalHeld.lean)
`regime_limit` covers all 15 nonempty choices of free parameters in both
orientations. Write $E$ for the critical endpoint and $\Delta E$ for its
fitted displacement, positive outwards. Write $t=1/2$ for the critical
shape. Let $a=1$ if location, scale or the critical shape is free and
$a=0$ otherwise. For every measurable eventual global maximizer with
the specified holds,
$$
 \left(R_n\frac{\Delta E}{2\sigma},
 \sqrt n\left(\log(\widehat\sigma/\sigma),\widehat t-t,\widehat r-r\right)\right)
 \Rightarrow (aG,Y).
$$
Here $G$ is standard normal, independent of $Y$. With $I$ the information
of the three endpoint-preserving scores and $Z\sim N(0,I)$, $Y$ minimizes
$y^\top I y/2-Z^\top y$ over the allowed directions. Held coordinates
vanish and $y_r\ge0$ when $r=-1$. Holding location adds the constraint
$y_t=y_{\log\sigma}/2$. Thus when just scale or just the critical shape
is free, its root-n error vanishes and the endpoint gives its faster law.
The theorem `exists_regime_limit` supplies a strongly consistent measurable
maximizing selection for each fit.

The [comparison](../../lean/Asymptotics/Families/FKMLCriticalMulti.lean)
uses the location-only maximum as a stationary reference. The
[endpoint loss](../../lean/Asymptotics/Families/FKMLCriticalCharge.lean)
separates every competing shift outside a fixed critical window around
the reference. The [likelihood bound](../../lean/Asymptotics/Families/FKMLMultiSum.lean)
combines this loss with the quadratic cost in the central coordinates.
Its [curvature estimate](../../lean/Asymptotics/Families/FKMLMultiPenalty.lean)
allows the fitted shape to cross $1/2$ in either direction.

With location held, the [trial construction](../../lean/Asymptotics/Families/FKMLCriticalHeldChart.lean)
matches the reference endpoint by changing scale when available or
the critical shape otherwise. For normalized outward shift $b$, the
exact relation is $\widehat\sigma/\sigma=(1+b)\widehat t/t$.
The [quadratic comparison](../../lean/Asymptotics/Families/FKMLCriticalHeldCost.lean)
controls the error from replacing this curved constraint by its tangent.
If only the opposite shape is free, the endpoint is fixed and the
reference score term vanishes because the two shifts coincide.

**One fractional side and one regular side (verified in Lean).**
Orient the quantile from the fractional endpoint, with shape
$t\in(1/2,1)$ there and $r\in[-1,1/2)$ opposite. Holding the left endpoint
$m-\sigma/t$ fixed gives the three scores for log scale, $t$ and $r$

$$
S=(S_{\log\sigma}+S_m/t,\ S_t-S_m/t^2,\ S_r),
$$

where $S_m$ uses standardized location. The two corrections cancel
the singular location term. In particular, the coefficient of $S_m$
in the adjusted shape score is $p^t(\log p/t-1/t^2)$.
[`moments`](../../lean/Asymptotics/Families/FKMLMixedScore.lean)
proves square integrability, centering and positive-definite covariance
$I$ even at $r=-1$. Reflection exchanges the physical left and right shapes.

For any fixed finite list of endpoint trials, `left_joint` and `right_joint`
give joint convergence of the fractional model's feasibility and log
likelihood records and $n^{-1/2}\sum_i S_i$. The limit records share
one Poisson process of exponent $1/t$, independent of $N_3(0,I)$.
The [record proof](../../lean/Asymptotics/Families/FKMLMixedRecords.lean)
first restricts to a rare window and then removes the cutoff.

**Optimizing the mixed experiment (verified in Lean).**
Let $F_n$ denote the compensated power criterion, $H_n$ its score root
and $\Delta_n=n^{-1/2}\sum_i S_i$. The [peak theorems](../../lean/Asymptotics/Families/FKMLMixedPeak.lean)
`left_peak` and `right_peak` give

$$
((H_n,F_n(H_n)),\Delta_n)\Rightarrow ((H,F(H)),Z).
$$

Here $H$ maximizes the Poisson log criterion $F$. The pair $(H,F(H))$
is independent of $Z\sim N_3(0,I)$. The same conclusion holds for any
a.e. measurable shift $Y_n$ feasible with probability tending to one
and satisfying $F_n'(Y_n)=o_P(1)$. Indeed, subtracting $F_n'(Y_n)x$
from $F_n(x)$ makes $Y_n$ a maximizer by concavity. At every fixed
trial $x$ the likelihood ratio changes by a factor converging to one.
The random-domain argmax theorem gives tightness of the shift, so
the correction at the maximum also vanishes. No preliminary tightness
assumption on $Y_n$ is needed for this transfer.

The [optimizer theorems](../../lean/Asymptotics/Families/FKMLMixedOptimizer.lean)
`left_report` and `right_report` retain the joint limit of the endpoint,
the constrained Gaussian optimizer and the total gain for all choices
of holds in this separated experiment. Write $(x,y,z)$ for oriented
standardized location, log scale and fast shape increments. The endpoint
differential is $y-tx-z/t$. It can move precisely when at least one of
these three parameters is free. Otherwise the endpoint and its gain are
zero. On the root-$n$ scale this differential vanishes. Holding location
therefore imposes $ty=z$. Held central coordinates vanish, and a free
slow shape at $-1$ has nonnegative increment. The central optimizer
maximizes $Z^\top v-v^\top I v/2$ over this cone.

**Conditional reduction for mixed fits with free location.**
For either orientation, [`joint_mle`](../../lean/Asymptotics/Families/FKMLMixedJoint.lean)
covers the eight choices with location free and any subset of scale and
shapes held at truth. Assume an a.e. measurable selection that almost
surely eventually maximizes the extended likelihood. With the two
estimates below, its scaled outward endpoint displacement $Y_n=n^t\hat h$
and root-$n$ log scale and shape increments $U_n$ satisfy
$(Y_n,U_n)\Rightarrow(H,T(Z))$, where $T$ is the constrained Gaussian
optimizer above. The endpoint and central limit are independent.
The theorem does not assume tightness of either scaled estimate.

Here is how the two analytic hypotheses enter.

1. **Change in the regular part of the endpoint score.** Write $g$ for
   the gap in units $d=\sigma/t$, $\beta=1/t-1$ and $A$ for the score
   of a unit outward shift at fixed scale and shapes. Put
   $R=A-\beta/g$ and $R_c=R+\beta E(1/g)$ at truth.
   [`remainder_moment`](../../lean/Asymptotics/Families/FKMLMixedResidual.lean)
   proves $ER_c=0$ and a finite moment of some order $q>1/t$.
   The bounds at the fast and slow ends are respectively
   $O(p^{1-2t})$ and $O((1-p)^{-1/2})$. Consequently
   $n^{-t}\sum_i R_{c,i}=o_P(1)$, including when $r=-1$.
   Consistency, strict support and location stationarity give the
   [exact identity](../../lean/Asymptotics/Families/FKMLMixedStationary.lean)
   eventually almost surely

   $$
   F_n'(Y_n)+n^{-t}\sum_i R_{c,i}+
   n^{-t}\sum_i\left(\frac{d\beta}{\hat d\hat\beta}\hat R_i-R_i\right)=0.
   $$

   Hats evaluate the score at the fitted parameters and fitted quantile
   probabilities. [`SmallDrift`](../../lean/Asymptotics/Families/FKMLMixedGlobal.lean)
   requires that the last sum including its scaling tends to zero in
   probability. This alone suffices for the global endpoint limit jointly
   with the central score.
2. **Central comparison at the fitted endpoint.** Write
   $B_n(v)=v^\top I v/2-\Delta_n^\top v$.
   [`CentralBound`](../../lean/Asymptotics/Families/FKMLMixedJoint.lean)
   requires finite log likelihoods and the one-sided bound
   $\ell_n(\hat q)-\ell_n(q_v)\le B_n(v)-B_n(U_n)+
   \epsilon(1+\|U_n\|^2)$ with probability tending to one, for each
   $\epsilon>0$ uniformly over bounded admissible trials $v$ sharing
   the fitted endpoint. [`recover`](../../lean/Asymptotics/Families/FKMLMixedRecovery.lean)
   proves every bounded cone point can be realized by such a parameter
   for large $n$. Choose location last to preserve the endpoint.
   Optimality and positive curvature then give $U_n-T(\Delta_n)=o_P(1)$.

**Location only, throughout the mixed regime.** For $1/2<t<1$ and
$-1\le r<1/2$, in either orientation,
[`location_small_drift` and `location_peak`](../../lean/Asymptotics/Families/FKMLMixedLocation.lean)
prove the endpoint law for a measurable, almost surely eventually global
MLE with scale and both shapes held at truth. There is no central parameter
left to fit. The limit includes the compensated power gain and the
independent Gaussian central score.

Write $D_n$ for the last scaled sum in the score identity. For each
$\epsilon>0$ the [signed drift bound](../../lean/Asymptotics/Families/FKMLMixedDrift.lean)
holds almost surely eventually,

$$
D_n\le\epsilon |F_n'(Y_n)-F_n'(0)|.
$$

The same bound holds for $-D_n$ when $r\le0$. For $0<r<1/2$, it holds
on $Y_n\le L$ for each fixed $L>0$. Only shifts toward the second
endpoint need this restriction.

To see why, the derivative of $R$ in gap units near the fractional end
is bounded in absolute value by $C_\epsilon+\epsilon\beta/g^2$.
At a finite opposite end, [nonpositive curvature](../../lean/Asymptotics/Families/FKMLMixedCurvature.lean)
bounds the derivative from above. For the other direction the error
can grow like $(1-p)^{-2r}$. This weight is integrable. The sample
maximum of $(1-p)^{-r}$ is almost surely $o(\sqrt n)$, so shifts up to
$L n^{-t}$ toward that end eventually preserve at least half of every
opposite gap. This lets us use the weight at truth along the whole segment.

After integration the linear error sums to $O(n|\hat h|)$ almost surely.
All pole changes have the same sign. For small fixed $c$, eventually at
least $nc/2$ observations have oriented probability below $c$. Their
original and fitted gaps are at most $3c^t$ and $4c^t$ by consistency.
Their pole changes alone therefore sum in absolute value to at least
$\beta n|\hat h|c^{1-2t}/24$. Since $1-2t<0$, this absorbs the linear
error with arbitrarily small relative cost.

To establish the upper bound on $Y_n$ without assuming its rate, take
$Z_n=\max(Y_n,H_n)$, where $H_n$ is the exact pole root. Then
$F_n'(Z_n)\le0$. When $Y_n>H_n$, the signed bound, the score identity
and tightness of $F_n'(0)$ give $F_n'(Z_n)=o_P(1)$. Otherwise the score
is zero. The approximate-root theorem makes $Z_n$ tight. This controls
$Y_n$ from above, so the reverse drift bound now applies with arbitrarily
high probability. The score identity gives $D_n=o_P(1)$ and hence the
endpoint limit for $Y_n$ itself.

**Location and scale free, both endpoints finite.** For $0<r<1/2<t<1$
in either orientation, [`scale_control` and `scale_tight`](../../lean/Asymptotics/Families/FKMLMixedScale.lean)
prove that every measurable, almost surely eventually global fit with
both shapes held at truth satisfies

$$
\sqrt n\,|\hat\sigma/\sigma-1|
\le |\Delta_{n,\log\sigma}|+o_P(1).
$$

Here $\Delta_{n,\log\sigma}$ is the normalized scale score at truth
with the fractional endpoint fixed. The relative and log-scale errors
agree to first order by `log_scale_equivalent`.

The proof chooses a location-only reference fit at the true scale.
Write $g_i$ for its fitted gaps and $y_i=k g_i+c$ for the joint fit's
gaps, each in its own units, with $k=\sigma/\hat\sigma$.
The shift score $A$ decreases with gap, so
$\sum_i(y_i-g_i)(A(y_i)-A(g_i))\le0$. Both location score sums vanish.
The scale score $S(g)=-1-gA(g)$ sums to zero at the joint fit.
Substitution gives the finite-sample comparison

$$
(k-1)\left[n(k-1)+k\sum_i S(g_i)\right]\le0,
\qquad n|1/k-1|\le\left|\sum_i S(g_i)\right|.
$$

The pole cancels in $S$. An integrable bound on its increments and
the location-only rate $O_P(n^{-t})$ make replacing the reference gaps
by the true gaps cost $o_P(\sqrt n)$ in the sum. This proves root-$n$
localization of scale without an assumed rate for the joint endpoint.

[**Endpoint limit with scale fitted**](../../lean/Asymptotics/Families/FKMLMixedScalePeak.lean).
In the same finite mixed region, `scale_peak` proves convergence of the
global fit's scaled endpoint shift and compensated power gain jointly
with the independent Gaussian score at truth. In particular,
`scale_small_drift` discharges the first hypothesis of `joint_mle`.
The fitted scale can be handled directly through its score equation.

Write $b$ and $h$ for the reference and joint endpoint shifts in true
gap units, $\rho=\hat\sigma/\sigma$, and $L=1+t/r$. If $g$ is a true gap,
the two fitted gaps are $g+b$ and $y=(g+h)/\rho$. Both lie in $(0,L)$.
The shift score decreases strictly, and both fitted score sums vanish.
Thus the gaps cannot be strictly ordered across the sample. Since
$y-(g+b)=h-b-(\rho-1)y$, this gives

$$
|h-b|\le L|\rho-1|,\qquad |y-g|\le |b|+2L|\rho-1|.
$$

The right side is $O_P(n^{-1/2})$ uniformly over observations. On a fixed
root-$n$ window, the opposite gap is therefore protected by the same
maximum bound used for the reference fit. For any small $k>0$, the
single-observation score error is bounded by

$$
k\,|\beta/(g+h)-\beta/g|+C n^{-1/2} W_k(p),
\qquad E W_k(p)<\infty.
$$

Here the error is $A(y)-[A(g)+\beta/(g+h)-\beta/g]$ and $C$ depends on
the window. The second term sums to $o_P(n^t)$. The reciprocal changes
all have the same sign, so the fitted equation absorbs the first term
using tightness of the true pole score. This yields `scale_accurate`,
without imposing a minimum fitted gap at the fractional end.

[**Joint endpoint and log-scale law**](../../lean/Asymptotics/Families/FKMLMixedScaleJoint.lean).
With $0<r<1/2<t<1$ and both shapes held at truth, let
$J=E[S(g)^2]$. For any measurable sequence of eventual global fits,
`scale_joint` gives

$$
(n^t h,\sqrt n\log\rho)\Rightarrow (H_{1/t}, Z/J),
\qquad Z\sim N(0,J),\quad Z\perp H_{1/t},
$$

where $H_{1/t}$ is the Poisson root. Thus the limiting variance of the
second coordinate is $1/J$. This covers either orientation.

The [information identity](../../lean/Asymptotics/Families/FKMLMixedScaleInfo.lean)
is $E[g S'(g)]=J>0$. Integration by parts uses $S/(1+cS^2)$ to control
the boundary terms, then dominated convergence lets $c$ decrease to zero.
On bounded windows for both rescaled errors, $y-g=h-(\rho-1)y$ and
$\sqrt n h=o(1)$. The opposite endpoint bound allows an integrable
envelope for the linearization error with arbitrarily small mean.
Summing and using $\sum_i S(y_i)=0$ gives `scale_linear`,

$$
\Delta_{n,\log\sigma}-J\sqrt n(\rho-1)=o_P(1).
$$

Tightness removes the window restriction. The joint law now follows from
`scale_peak` and first-order equivalence of relative and log-scale errors.

**Scale alone, both endpoints finite.**
For $0<r<1/2<t<1$, with location and both shapes held at truth,
[`held_scale_limit`](../../lean/Asymptotics/Families/FKMLMixedHeldPole.lean)
proves in either orientation that

$$
n^t(\hat\sigma/\sigma-1)\Rightarrow H_{1/t}.
$$

Holding location makes the relative scale error exactly the outward
endpoint shift $h$. This removes the Gaussian scale direction. In true
gap units a fitted gap is $y=(g+h)/(1+h)$.
[Scale stationarity](../../lean/Asymptotics/Families/FKMLMixedHeldScale.lean)
sets the sum of $A(y)+S(y)$ to zero. Subtract the corresponding score
at truth and the pole change $D=\beta/(g+h)-\beta/g$.
[The remaining error](../../lean/Asymptotics/Families/FKMLMixedHeldBound.lean)
is bounded by $k|D|+|h|W_k(p)$ for arbitrarily small $k>0$ with
$E W_k<\infty$. For $h<0$ this uses clearance at the opposite end.
Feasibility gives $-h<\min_i g_i$, so tightness of the scaled minimum
and $r<1/2$ provide that clearance with high probability.

The common sign of the pole changes and `pole_dominates` absorb the
summed error into an arbitrarily small multiple of the total pole change.
The centered remainder and central scale score are negligible on the
$n^t$ scale. This yields the fitted pole equation to $o_P(1)$ after
normalization, without assuming a rate.

**Both scale laws, throughout the mixed regime.**
For $-1\le r<1/2<t<1$ in either orientation,
[mixed_held_scale_limit](../../lean/Asymptotics/Families/FKMLScaleOnly.lean)
and [mixed_scale_joint](../../lean/Asymptotics/Families/FKMLScaleUnboundedJoint.lean)
give the preceding limits for any measurable fit that almost surely
eventually maximizes the likelihood with both shapes fixed at truth.
If location is held too, $n^t(\rho-1)$ converges to $H_{1/t}$. If
location is free, $(n^t h,\sqrt n\log\rho)$ converges to the independent
pair $(H_{1/t},Z/J)$. The distinction comes from whether location can
offset a change of scale at the fast endpoint.

For $-1\le r\le0$, the opposite end is unbounded. The key is to measure
the change from true gap $g$ to fitted gap $y=(g+h)/\rho$ by
$|y-g|/(1+g)$. This stays small even for very large observations.
[Far-tail bounds](../../lean/Asymptotics/Families/FKMLScaleFar.lean)
give an [integrable weight](../../lean/Asymptotics/Families/FKMLScaleIncrement.lean)
for increments of $S$ in these units. Passing to the derivative gives
$E[(1+g)|S'(g)|]<\infty$ and hence the
[information identity](../../lean/Asymptotics/Families/FKMLScaleUnboundedInfo.lean)
even at $r=-1$, where the gap has infinite mean.

Write $z=\rho-1$. For sufficiently small $k>0$, the
[error after subtracting the pole change](../../lean/Asymptotics/Families/FKMLScaleUnboundedError.lean)
satisfies, for nearby fits,

$$
|A(y)-A(g)-D|+|S(y)-S(g)|
\le k|D|+(|h|+|z|)W_k(p),\qquad E W_k<\infty.
$$

With location held, $z=h$ and the scale-only absorption proof applies.
With location free, the [scale equation](../../lean/Asymptotics/Families/FKMLScaleLinear.lean)
gives, for each $\eta>0$ and some $M_\eta$, almost surely eventually,

$$
\left|\sum_i S(g_i)-nJz\right|\le n(M_\eta|h|+\eta|z|).
$$

First choose $\eta=J/2$. This bounds $n|z|$ by a constant times
$n|h|+|\sum_i S(g_i)|$. The central score sum is $O_P(\sqrt n)$.
The pole changes all have the same sign and dominate any fixed multiple
of $n|h|$ with high probability. This gives the
[endpoint law](../../lean/Asymptotics/Families/FKMLScaleUnboundedPeak.lean)
jointly with the central score, without presupposing either rate.
Now $\sqrt n h=o_P(1)$. Reapplying the scale equation with arbitrarily
small $\eta$ yields $\sqrt n\log\rho=\Delta_{n,\log\sigma}/J+o_P(1)$.

**Fast shape alone, throughout the mixed regime.**
For $-1\le r<1/2<t<1$, in either orientation, with location, scale
and the slow shape held at truth,
[`fast_shape_limit`](../../lean/Asymptotics/Families/FKMLFastLimit.lean)
proves the pointwise global MLE law

$$
n^t(\hat t-t)\Rightarrow -tH_{1/t}.
$$

The exact identity is $\hat t-t=-\hat t h$. The
[score decomposition](../../lean/Asymptotics/Families/FKMLMixedHeldFast.lean)
and the same absorption argument as for scale reduce the proof to
`FastEnvelope`. For each $k>0$ sufficiently small, the regular error
must be bounded by $k|D|+C_k|h|$ for nearby fits. Here $C_k$ can be
chosen independently of the observation.

To see the cancellation, fix the standardized observation $x$ and
vary the fast shape $a$. Let $p_a$ be its fitted probability and
$g_a=1+ax$. Write $S_a$ for the log likelihood derivative in $a$ at
fixed $x$, and $F(a)=-a^3 S_a/(1-a)$. The comparison pole is
$P(a)=a/g_a$, so $P'(a)=1/g_a^2$. The
[fixed-observation derivative](../../lean/Asymptotics/Families/FKMLFastDerivative.lean)
and [fast-end limits](../../lean/Asymptotics/Families/FKMLFastNear.lean)
give $g_a^2 F'(a)\to1$ jointly as $a\to t$ and $p_a\downarrow0$.
At the [opposite end](../../lean/Asymptotics/Families/FKMLFastFar.lean)
both $S_a$ and its derivative tend to zero. Thus
[compactness](../../lean/Asymptotics/Families/FKMLFastCompact.lean)
gives $|F'-P'|\le kP'+C$ uniformly in the probability.
[Comparison along the shape interval](../../lean/Asymptotics/Families/FKMLFastPath.lean)
yields the required bound since $|\hat t-t|\le |h|$.

**Slow shape alone, throughout the mixed regime.** For $-1\le r<1/2<t<1$
in either orientation, hold location, scale and the fast shape $t$ at truth.
Write $S_r$ for the slow shape score and $J_r=E[S_r^2]>0$. For any
measurable fit that almost surely eventually maximizes the likelihood,
[slow_shape_limit](../../lean/Asymptotics/Families/FKMLSlowLimit.lean) gives

$$
\sqrt n(\hat r-r)\Rightarrow
\begin{cases}
Z/J_r & r>-1,\\
\max(0,Z/J_r) & r=-1,
\end{cases}
\qquad Z\sim N(0,J_r).
$$

The [interior Gaussian law](../../lean/Asymptotics/Families/FKMLSlowNormal.lean)
has variance $1/J_r$. At $-1$ the limiting distribution has an
[atom of mass $1/2$ at zero](../../lean/Asymptotics/Families/FKMLSlowAtom.lean).
Weak convergence alone does not establish the probability of fitting
$r=-1$ exactly. The fast endpoint stays fixed when only $r$ varies,
so there is no Poisson term in this law.

Orient the fast end to the left. Near $p=0$ only the right tail changes
with $r$, and its quantile increment is bounded by a constant times
$p|x|$ for a small shape change $x$. The
[inverse bound](../../lean/Asymptotics/Families/FKMLSlowInverse.lean)
therefore works with a common exponent $\max(0,r)<c<1/2$ at both ends.
This yields a [quadratic error](../../lean/Asymptotics/Families/FKMLSlowTails.lean)
bounded on the tails by $x^2 W(p)^2$ for $|x|W(p)<1$, with
$W(p)=100(p^{-c}+(1-p)^{-c})$. Only the slow directional curvature
needs to be integrable. The [information identity](../../lean/Asymptotics/Families/FKMLSlowInfo.lean)
gives $E[\partial_r^2\ell]=-J_r$ since the probability flux tends to
zero at both ends. A separate [upper bound](../../lean/Asymptotics/Families/FKMLSlowUpper.lean)
covers positive-likelihood competitors outside the Taylor window.

Let $E_n(x)=\ell_n(r+x)-\ell_n(r)-x\sum_i S_r(p_i)+nJ_rx^2/2$.
For every $R,\epsilon>0$, the
[sample expansion](../../lean/Asymptotics/Families/FKMLSlowExpansion.lean)
gives a deterministic radius on which, almost surely eventually,

* $E_n(x)\le\epsilon n x^2$ for every admissible positive-likelihood competitor,
* $-E_n(x)\le\epsilon n x^2$ for $|x|\le R/\sqrt n$.

Consistency puts the fit in the first comparison. The
[support bound](../../lean/Asymptotics/Families/FKMLSlowWindow.lean)
keeps every bounded admissible trial in the second comparison feasible.
Together they yield the relative comparison with the
[projected Gaussian optimizer](../../lean/Asymptotics/Families/FKMLSlowOptimizer.lean)
without assuming a fitted rate. The pathwise form of this argument
(`SliceControl`) passes to high probability only for the measurable
comparison with the optimizer.

**Location and slow shape, throughout the mixed regime.** Hold scale
and the fast shape at truth. For $-1\le r<1/2<t<1$, in either orientation,
[location_slow_limit](../../lean/Asymptotics/Families/FKMLShiftLimit.lean)
proves that any measurable, almost surely eventually global fit satisfies

$$
\big(n^t h,\sqrt n(\hat r-r)\big)
\Rightarrow \big(H_{1/t},\Pi_r(Z/J_r)\big),\qquad
Z\sim N(0,J_r),\quad Z\perp H_{1/t}.
$$

Here $h$ is the outward displacement of the fast endpoint in units of
$\sigma/t$. The map $\Pi_r$ is the identity for $r>-1$ and the positive
part at $r=-1$. Estimating location leaves the slow shape's limit
unchanged. In the interior, `location_slow_interior` gives an independent
normal law with variance $1/J_r$. At the lower face, `location_slow_boundary`
gives the limiting probability of $A\times\{0\}$ as $P(H_{1/t}\in A)/2$.
This concerns the limiting law alone. Exact boundary selection by the
finite-sample fit requires a separate argument.

Reflect if necessary to put the fast end on the left. Write
$m=(\hat\mu-\mu)/\sigma$, so $h=-tm$, and let $b$ be the corresponding
error of a [location-only fit](../../lean/Asymptotics/Families/FKMLMixedLocation.lean).
Write $X=\sqrt n(\hat r-r)$ and
$Y=\Pi_r(\sum_i S_r(p_i)/(\sqrt n J_r))$.
The pair $(-tn^t b,Y)$ already has the desired joint limit. Compare
the fitted likelihood against a
[feasible trial](../../lean/Asymptotics/Families/FKMLShiftTrial.lean)
at location error $b$ and shape error $Y/\sqrt n$.

For each observation, subtract the log likelihood at the location-only
fit and its linear location term. The latter sums to zero by
[stationarity](../../lean/Asymptotics/Families/FKMLShiftStationary.lean).
Near the fast end, [negative curvature](../../lean/Asymptotics/Families/FKMLShiftPenalty.lean)
gives a penalty proportional to
$D_i=((m-b)/(g_i+|m|+|b|))^2$, where $g_i$ is the true standardized gap.
The [slow score](../../lean/Asymptotics/Families/FKMLShiftSlope.lean)
has bounded slope there. On a
[central interval](../../lean/Asymptotics/Families/FKMLShiftCore.lean),
use the slow information identity and bound the mixed term by a multiple
of $m^2$ plus an arbitrarily small multiple of the squared shape error.
At the [slow end](../../lean/Asymptotics/Families/FKMLShiftRight.lean)
a one-sided bound suffices for the fit, with a two-sided bound for the trial.

Since $2t>1$, a [fixed band near the fast end](../../lean/Asymptotics/Families/FKMLShiftCharge.lean)
makes $\sum_i D_i$ dominate any prescribed multiple of $n(m-b)^2$ for
sufficiently small errors, almost surely eventually. After absorbing this
term, [summation and optimality](../../lean/Asymptotics/Families/FKMLShiftSum.lean)
give, on bounded windows for $n^t b$ and $Y$, for any $\epsilon>0$,

$$
c\left((X-Y)^2+\sum_i D_i\right)
\le \epsilon(X^2+Y^2)+K_\epsilon n b^2.
$$

Since $nb^2=o_P(1)$ and $Y$ is tight, this forces $X-Y=o_P(1)$ and
$\sum_i D_i=o_P(1)$. The term at the smallest gap and tightness of
$n^t\min_i g_i$ then give
[$n^t(m-b)=o_P(1)$](../../lean/Asymptotics/Families/FKMLShiftClose.lean).
This [transfers the joint law](../../lean/Asymptotics/Families/FKMLShiftWeak.lean)
without assuming either fitted rate.

**Scale and slow shape, throughout the mixed regime.** Hold location
and the fast shape at truth. For $-1\le r<1/2<t<1$ in either orientation,
[scale_slow_limit](../../lean/Asymptotics/Families/FKMLStretchLimit.lean)
gives the following law for any measurable fit that almost surely
eventually maximizes the likelihood globally.

$$
\left(n^t\left(\frac{\hat\sigma}{\sigma}-1\right),\sqrt n(\hat r-r)\right)
\Rightarrow \left(H_{1/t},\Pi_r(Z/J_r)\right),\qquad
Z\sim N(0,J_r),\quad Z\perp H_{1/t}.
$$

The relative scale error is exactly the outward endpoint error in units
of $\sigma/t$. The same projection as above gives an atom of mass $1/2$
at zero when $r=-1$. The companion theorem
[exists_scale_slow_limit](../../lean/Asymptotics/Families/FKMLStretchLimit.lean)
provides a measurable, strongly consistent selector attaining the global
maximum almost surely for every $n\ge3$ and satisfying this law.

Let $m=\hat\sigma/\sigma-1$ and let $b$ be the relative error of the
[scale-only reference](../../lean/Asymptotics/Families/FKMLStretchPeak.lean).
For a true gap $g$, the gaps at those two scales are
$v=(g+m)/(1+m)$ and $u=(g+b)/(1+b)$. Their difference is exactly

$$
v-u=\frac{m-b}{1+m}(1-u).
$$

This identity keeps the singular term in the
[fast-end comparison](../../lean/Asymptotics/Families/FKMLStretchLeft.lean)
under control even when the reference gap is tiny. Write $A$ for the
log density derivative in the gap and $S_\sigma$ for the log-scale score.
Then $(1-u)A(u)=S_\sigma(u)+1$. The linear term in $S_\sigma(u)$ sums to
zero by [stationarity](../../lean/Asymptotics/Families/FKMLStretchStationary.lean).
The Jacobian contributes $-\log((1+m)/(1+b))$, which cancels the remaining
linear term up to a nonpositive error. The curvature penalty retains a
fixed positive multiple of $D_i$ with the new $m,b$.

Away from the fast end, the [log scale correction](../../lean/Asymptotics/Families/FKMLStretchCost.lean)
is bounded by $8(m^2+b^2)$ times the absolute score at truth. Its sum
is $O(n(m^2+b^2))$ almost surely. The
[reference score increments](../../lean/Asymptotics/Families/FKMLStretchReference.lean)
sum in absolute value to $O(n|b|)$ there, even for $r=-1$.
The [feasible trial](../../lean/Asymptotics/Families/FKMLStretchTrial.lean)
uses scale $\sigma(1+b)$ and shape $r+Y/\sqrt n$. The
[sample comparison](../../lean/Asymptotics/Families/FKMLStretchSum.lean)
now gives the same inequality for $X,Y,D_i$ as in the location proof.
Consequently $n^t(m-b)$ and $X-Y$ vanish in probability, with neither
fitted rate assumed.

**Both shapes, throughout the mixed regime.** Hold location and scale at
truth. Let $t$ be the fast shape and $r$ the slow shape. For
$-1\le r<1/2<t<1$ in either orientation,
[both_shapes_limit](../../lean/Asymptotics/Families/FKMLBothLimit.lean)
proves that every measurable fit that almost surely eventually maximizes
the likelihood globally satisfies

$$
\left(n^t(\hat t-t),\sqrt n(\hat r-r)\right)
\Rightarrow \left(-t H_{1/t},\Pi_r(Z/J_r)\right),\qquad
Z\sim N(0,J_r),\quad Z\perp H_{1/t}.
$$

Estimating both shapes together preserves both single-shape laws. In
particular, the slow limit has variance $1/J_r$ in the interior. At
$r=-1$ it has half its probability at zero and the other half on the
positive half-line. This describes the limit, with no claim about exact
boundary selection. The companion
[existence theorem](../../lean/Asymptotics/Families/FKMLBothLimit.lean)
supplies a measurable, strongly consistent estimator attaining the global
maximum almost surely for every $n\ge3$.

Orient the fast end to the left. Write $m=\hat t-t$ and let $b$ be the
fast-shape error of the [reference fit](../../lean/Asymptotics/Families/FKMLBothPeak.lean)
with $r$ held at truth. For a fixed standardized observation $z$ the
fast gap at shape $a$ is $g_a=1+az$. Near that endpoint, with the
opposite shape fixed, the [curvature limit](../../lean/Asymptotics/Families/FKMLFastNear.lean)
is
$$
g_a^2\,\partial_a^2\ell(a,r;z)\longrightarrow (t-1)/t^3<0
$$
as $a\to t$ and the corresponding probability decreases to zero.
On the segment joining $t+b$ to $t+m$, the gap is positive and at most
$g_t+2(|m|+|b|)$ for observations near the fast end. The
[tangent inequality](../../lean/Asymptotics/Families/FKMLBothPenalty.lean)
therefore retains a fixed multiple of
$D_i=((m-b)/(g_{t,i}+|m|+|b|))^2$. The summed tangent term is zero by
[reference stationarity](../../lean/Asymptotics/Families/FKMLBothStationary.lean).

The [slow score at a fixed observation](../../lean/Asymptotics/Families/FKMLBothSlope.lean)
changes by at most $C|m|$ near that end. The
[slow Taylor bound](../../lean/Asymptotics/Families/FKMLBothNear.lean)
is uniform over a neighborhood of the fast shape. Together they bound
the cost of changing the slow shape by $x$, after removing its linear
term at truth, by a constant times $m^2+x^2$. Away from the fast end,
the [fast score increment](../../lean/Asymptotics/Families/FKMLBothReference.lean)
at the reference is bounded by $C_d|b|$ for true probabilities above
any fixed $d>0$.

Compare to the [feasible pair](../../lean/Asymptotics/Families/FKMLBothTrial.lean)
$(t+b,r+Y/\sqrt n)$ with $Y$ as in the location proof.
The [summed bound](../../lean/Asymptotics/Families/FKMLBothSum.lean) gives
the same inequality for $X,Y,D_i$ as above. This forces
$n^t(m-b)=o_P(1)$ and $X-Y=o_P(1)$ without assuming either fitted
rate. The exact relation $\hat t-t=-\hat t h$ between shape and outward
endpoint displacement explains the minus sign and the factor $t$.

**Fast shape with either location or scale, throughout the mixed regime.**
Fix the opposite shape $-1\le r<1/2$ and let $1/2<t<1$ be the fast shape.
Write $h$ for the outward displacement of the fast endpoint divided by
$\sigma/t$. For either choice of the fast end and either row below,
[pivot_limit](../../lean/Asymptotics/Families/FKMLPivotLimit.lean) gives

$$
   \left(n^t\hat h,\sqrt n(\hat t-t)\right)
   \Rightarrow (H_{1/t},G),\qquad
   G\sim N(0,1/J),\quad G\perp H_{1/t}.
$$

This holds for every measurable fit that almost surely eventually maximizes
the likelihood globally. The same file proves that a measurable strongly
consistent choice exists and attains the maximum almost surely at every
$n\ge3$. The theorem includes $r=-1$. Since $r$ stays fixed, its constraint
does not truncate the Gaussian.

For the table, reflect a fast right end to the left and write $\mu_*$ for
the oriented location, equal to $\mu$ for a fast left end and $-\mu$ for a
fast right end. In these coordinates $S_\mu$ is the score for location in
scale units, $S_\sigma$ the log-scale score and $S_t$ the ordinary fast-shape
score. The [information](../../lean/Asymptotics/Families/FKMLPivotVariance.lean)
is $J=E[S^2]>0$ for the indicated tangent score $S$. The last column holds
[jointly](../../lean/Asymptotics/Families/FKMLPivotLimit.lean) with the
endpoint and shape law above.

| Free parameters | Tangent score $S$ | Other root-$n$ error and limit |
|---|---|---|
| Location and fast shape | $S_t-S_\mu/t^2$ | $\sqrt n(\hat\mu_*-\mu_*)/\sigma\Rightarrow-G/t^2$ |
| Scale and fast shape | $S_t+S_\sigma/t$ | $\sqrt n(\hat\sigma/\sigma-1)\Rightarrow G/t$ |

In each fit the two parameter errors share a single Gaussian at the
root-$n$ scale. Their leading terms cancel in the endpoint. For example,
at $t=0.8$ a freely fitted location in the original scale units has
multiplier $-1.5625$ on the left and $+1.5625$ on the right. The relative
scale multiplier is $1.25$ on either side. The variance of $G$ depends on
which parameter is free.

To see the cancellation exactly, set $a=t+x$ and let $m$ denote the
candidate outward displacement. The [coordinate maps](../../lean/Asymptotics/Families/FKMLPivotBasic.lean)
are
$$
  \frac{\mu_*'-\mu_*}{\sigma}=-\frac{m}{t}+\frac1a-\frac1t
  \quad\text{at fixed scale},\qquad
  \frac{\sigma'}{\sigma}=(1+m)\frac{a}{t}
  \quad\text{at fixed location}.
$$
For an observation with true normalized gap $g$, the new gap is
$(a/t)(g+m)$ or $(g+m)/(1+m)$ respectively. Both stay positive along a
shape change at fixed $m$ whenever $g+m>0$ and the chart remains local.

Use the [reference fit](../../lean/Asymptotics/Families/FKMLPivotPeak.lean)
with $t$ fixed and let $b$ be its displacement. With arbitrarily high
probability $g_i+b\ge c g_i$ for all observations, for some $c>0$.
The [clearance argument](../../lean/Asymptotics/Families/FKMLPivotWeakLimit.lean)
uses the nearest gap. When $b<0$, all changes in the reciprocal gaps have
the same sign. The nearest change is bounded by the sum, controlled by
the pole scores at truth and at the reference. Tightness of the scaled
minimum then gives the relative bound.

Near the fast end, first [vary the shape](../../lean/Asymptotics/Families/FKMLPivotPath.lean)
at displacement $b$. Then move the endpoint at shape $a$. A
[uniform curvature estimate](../../lean/Asymptotics/Families/FKMLPivotPenalty.lean)
retains a positive multiple of
$D_i=((m-b)/(g_i+|m|+|b|))^2$ for every positive competing gap.
The [error bound](../../lean/Asymptotics/Families/FKMLPivotLeft.lean) has
integrable envelope $C_c p^{-t}$ multiplying $m^2+b^2+x^2$, where $p$
is the true probability measured from the fast end.
On the central interval the [integrated tangent Hessian](../../lean/Asymptotics/Families/FKMLPivotInfo.lean)
tends to $-J$ as the interval expands. The nonlinear coordinate correction
multiplies a [centered nuisance score](../../lean/Asymptotics/Families/FKMLPivotReference.lean).

Compare to the [feasible trial](../../lean/Asymptotics/Families/FKMLPivotTrial.lean)
with endpoint $b$ and shape increment $Y/\sqrt n$, where
$Y=\sum_i S_i/(\sqrt n J)$. The
[summed bound](../../lean/Asymptotics/Families/FKMLPivotSum.lean) controls
$(\sqrt n x-Y)^2+\sum_i D_i$. It forces $n^t(\hat h-b)=o_P(1)$ and
$\sqrt n(\hat t-t)-Y=o_P(1)$ without assuming either fitted rate.

**Four triples and the full fit.** Lean now covers **15/15 global
estimator laws in both mixed regions**. For $-1\le r<1/2<t<1$,
[FKMLMultiReport](../../lean/Asymptotics/Families/FKMLMultiReport.lean)
proves the five remaining laws for any measurable sequence that almost
surely eventually maximizes the likelihood. It also constructs a strongly
consistent measurable selection attaining the maximum for every $n\ge3$
almost surely. The holds are fixed at truth.

Let $H$ be the fractional Poisson root and let $V=T(Z)$ be the independent
information-metric projection described above. The endpoint error uses
the outward sign and unit $\sigma/t$. With location oriented toward the
right in the reflected chart, the joint limit in physical coordinates is
$$
\left(n^t\hat h,\sqrt n\frac{\hat\mu_*-\mu_*}{\sigma},
\sqrt n\left(\frac{\hat\sigma}{\sigma}-1\right),
\sqrt n(\hat t-t),\sqrt n(\hat r-r)\right)
\Rightarrow \left(H,\frac{V_0-V_1/t}{t},V_0,V_1,V_2\right).
$$
Here $\mu_*=\mu$ for a fast left end and $\mu_*=-\mu$ for a fast
right end. Holding location gives $t V_0=V_1$. Holding scale, fast
shape or slow shape sets the corresponding $V_i$ to zero. At $r=-1$
a free slow shape adds $V_2\ge0$ to the projection constraints.

The [vector comparison](mixed/next-comparison.md) uses a location-only
reference when location is free and a scale-only reference otherwise.
The [normalized inverse](../../lean/Asymptotics/Families/FKMLMultiScoreInverse.lean)
isolates the singular log term. A [uniform Taylor estimate](../../lean/Asymptotics/Families/FKMLMultiTaylor.lean)
bounds the rest at the reference gap. The
[sample comparison](../../lean/Asymptotics/Families/FKMLMultiSum.lean)
then controls the sum of endpoint penalties and the central quadratic
loss simultaneously. Neither fitted rate is an input.

**Global mixed fits with location held.**
[held_joint and held_joint_control](../../lean/Asymptotics/Families/FKMLMixedHeld.lean)
cover the seven nonempty choices of free parameters among scale, fast
shape $t$ and slow shape $r$, in either orientation. The table distinguishes
the bounds used in each reduction from the status of the global law.

| Free parameters | Vanishing pole score | Quadratic comparison on the fitted endpoint | Global law in Lean |
|---|---|---|---|
| Scale | ✓ | | Proved |
| Fast shape | ✓ | | Proved |
| Slow shape | | ✓ | Proved |
| Scale and fast shape | ✓ | ✓ | [Proved by direct comparison](../../lean/Asymptotics/Families/FKMLPivotLimit.lean) |
| Scale and slow shape | ✓ | ✓ | [Proved by direct comparison](../../lean/Asymptotics/Families/FKMLStretchLimit.lean) |
| Both shapes | ✓ | ✓ | [Proved by direct comparison](../../lean/Asymptotics/Families/FKMLBothLimit.lean) |
| All three | ✓ | ✓ | [Proved by vector comparison](../../lean/Asymptotics/Families/FKMLMultiReport.lean) |

With location fixed, the oriented endpoint fixes $\sigma/t$. When
both scale and fast shape are free, put $u=\sqrt n(\hat t-t)$.
Otherwise put $u=0$. The exact central coordinates are
$(u/t,u,\sqrt n(\hat r-r))$. The first coordinate describes variation
along a fixed endpoint, rather than the full log-scale error.
Together with the endpoint these coordinates determine the fitted chart
whenever $n>0$ and the fitted fast shape is positive (`slice_injective`).

For a bounded trial $v$ in the cone, take $t'=t+v_1/\sqrt n$ and
$\sigma'=(\hat\sigma/\hat t)t'$ when both can vary. Otherwise keep
both at their fitted values. In either case take $r'=r+v_2/\sqrt n$.
This realizes every bounded trial exactly for all sufficiently large
$n$, including at $r=-1$ (`slice_recover`). Consistency and optimality
give eventual strict support. No fitted convergence rate is assumed.
The resulting conditional limit pairs the Poisson root (zero for a
fixed endpoint) with the independent Gaussian criterion optimizer.

Together with `joint_mle` for free location, this provides conditional
reductions for all 15 fits. Only the global laws with their analytic
hypotheses discharged count toward the atlas totals.

For the second-order increments work on bounded scaled boxes.
On a fractional side require $\min_i Y_i+z\ge\delta>0$.
When integrating along the segment from zero use clearance
$\min(\min_i Y_i,\delta)$, or a smaller positive rational clearance
on each limiting realization once the minima converge.
On a critical side $\min_i Y_i\to\infty$ in probability since
$n/r^2\to0$. Thus throughout the segments from truth the ratios
$(y_i+h)/y_i$ are bounded below by a positive constant, and above
by a tight random constant (the fractional minimum has positive limit
almost surely). The $ww$ Hessian divided by $n$ converges uniformly
to $-I$ by truncation and the integrable log envelope at fast edges.
Every mixed term involving a fast coordinate vanishes after scaling,
by the integrable $1/y$ bound on its own side and $\sqrt n/r\to0$.
This includes mixed derivatives between the two fast coordinates.

On each fast side subtract the exact pole curvature
$-\beta(t')/(y+h)^2$ in a fixed small neighborhood. The remaining
own curvature divided by $r^2$ and summed is negligible uniformly:
away from that edge use the integrable envelope, and near it bound by
$C(1+y^{-2+\eta})$ with a tight multiplier. On $y\ge\epsilon/r$
the expected normalized sum of this bound is at most
$$
 C\frac n{r^2}\left(1+\int_{\epsilon/r}^{1}y^{\alpha-3+\eta}dy\right)
 \longrightarrow0
$$
for each fixed $\epsilon>0$, and the chance of any smaller gap has
limsup at most $C\epsilon^\alpha$. Here $\alpha=2$ at criticality.

For the critical pole, $\sum_i Y_i^{-2}\to1$ in probability:
truncation at $Y=1$ has expectation asymptotic to $2n\log r/r^2$
and variance $O(n/r^2)$, with negligible probability of discarded
points. Bounded translations of $Y$ preserve this limit uniformly
since the minimum diverges. For the fractional pole,
$\sum_i(Y_i+z)^{-2}$ converges to $\sum_{y\in P}(y+z)^{-2}$
uniformly with the stated clearance. Above $T>2\sup|z|$ the expected
tail is bounded by $CT^{\alpha-2}+O(n/r^2)$, and below $T$ this
follows by point convergence and convergence of the minimum. The
poles outside the chosen physical neighborhoods are negligible by
$n/r^2\to0$. Coefficients $\beta(t')$ converge uniformly to their
true values. Integrating these Hessians twice along the segments
now gives exactly the claimed processes.

### From the local maximum to the global fit

For precision, couple the joint scores, fractional point measures
and minima, and the local uniform error bounds along a subsequence
with almost sure convergence by the Skorokhod representation theorem.
One may take countably many integer box sizes and positive rational
clearances (including smaller clearances for the segment to zero),
extending the translated pole sums continuously by replacing
denominators $Y+z$ by $\max(Y+z,\delta)$ for each clearance.
The preceding estimates give convergence in the corresponding spaces
of continuous functions on compact boxes. Include the indicators of
successful confinement and concavity, which tend to one. If needed,
one can recover the samples, hence the measurable maximizing choices,
via conditional sampling given these statistics.

For each limiting realization the unique maximizing point has strict
fractional clearance. Take an arbitrarily small closed ball about it
intersected with the fixed cone, remaining inside the strict support
domain. Eventually this lies in the feasible preliminary neighborhood
in scaled coordinates. On its spherical boundary the limiting value
is strictly smaller than at the center by compactness and uniqueness.
Uniform convergence preserves the gap. A global maximizer outside the
ball would contradict that gap by concavity along the line segment
from the center to the maximizer. Thus the maximizing choices converge
to the stated point, and local uniform convergence gives the value
limit. The quadratic part at its maximum equals $v^TIv/2$ by optimizing
on the ray through $v$. This proves the theorem.

## Extension to arbitrary FKML holds

Allow any nonempty subset of free coordinates, holding the rest at truth.
The distinction between FKML coordinates and median–IQR coordinates
matters here. Assume at least one fast side, since the regular case is
already covered.

### Recipe for the joint law

Take the local variables
$P=\sigma_0/\sigma$, $B=(\mu-\mu_0)/\sigma$, reciprocal trial
shapes $u_j=1/t'_j$ on fast sides and original trial shapes on slow
sides. Holds simply fix variables. Fast endpoint movements obey

$$
 k_L=P h_L=t_L(u_L-B)-P,\qquad
 k_R=P h_R=t_R(u_R+B)-P
$$

where each formula is used only on fast sides. These are linear forms
in the free increments from truth. Take a basis of the nonzero rows,
choosing rows in order of **decreasing rate** $r_j$ and skipping
dependent ones. Write $s_i=k_i$ for the selected rows and
$k_j=\sum_i M_{ji}s_i$ for all fast rows. Complete to linear coordinates
$(s,w')$ with any independent remaining variables, always retaining the
slow shapes when free. Here $w'$ denotes increments, so truth is zero.
For $z_i=r_i s_i$ define

$$
 b_j(z)=\sum_{i:r_i=r_j}M_{ji}z_i.
$$

Then under the same assumptions the preceding theorem holds with the
following replacements.

1. Use $\sqrt n\,w'$ for the regular block. Compute the information
   and cone projection for variations of $w'$ at fixed $s=0$.
2. The vector $(r_i\hat s_i)_i$ converges jointly to the unique maximizer
   $z_*$ of $\sum_j F_j(b_j(z))$. Each physical normalized displacement
   $r_j\hat h_j$ converges to $b_j(z_*)$. If this is zero because a
   slower row is linked to a faster one, use the exact row identity
   $P h_j=M_{ji}s_i$ for its faster rate. A zero row fixes the endpoint.
3. The contribution to twice the gain from fast endpoints is
   $2\sum_j F_j(b_j(z_*))$. Existence and uniqueness conclusions persist.

The objective is strictly concave on its finite domain since every
basis row occurs separately. Each univariate term is bounded above,
goes to negative infinity at a finite infeasible boundary and is
coercive at infinity on its domain. Thus the joint maximum exists with
strict clearance. For no basis rows use zero displacements and zero
endpoint gain.

For instance, with only location free and two unequal fast shapes,
the larger shape sets the rate for location. The slower edge makes no
first-order contribution to the likelihood gain. At equal fast shapes
the two row signs are opposite and the criterion becomes
$F_L(z)+F_R(-z)$ when the left row is selected.

### Proof

Confinement to the preliminary neighborhood, including the slow-side
interior assertion, transfers by the smooth chart change from the
all-free model. The common superlevel bound in that proof applies to
all points beating truth. Use a new ball enlarged by a fixed factor
as necessary. In these coordinates support requires only affine
inequalities $P y+k_j>0$ at fast edges. The slow restrictions
are inactive there with high probability apart from the parameter
cone at $-1$.

Concavity needs a separate check because of the chart change. In the
full space use $k_j$ and complementary linear coordinates. Each fast
edge expansion becomes

$$
 (u_j-1)\log(P y+k_j)+\widetilde B_0+
 R((P y+k_j)/P,\theta),
$$

with smooth $\widetilde B_0$. Write $q=P y+k_j$ and let $e$ be a
unit direction. Twice differentiating the first term gives
$-(u_j-1)(q_e/q)^2+2(u_j)_e q_e/q$. The absolute second derivative
of the remainder is bounded by
$C q^\eta[1+(q_e/q)^2]$ by the previous derivative bounds, since
$P$ is bounded away from zero and $P,q$ are affine. Hence the
directional curvature is bounded **above** by a uniform constant
even near contact, by completing the square. At truth the $k_j$
diagonal still has leading term $-\beta/y^2$, its mixed terms
are $O(1/y)$, and the complementary block has the information
identity since it fixes all fast endpoints at $k=0$. This follows
also by transforming the old fixed-endpoint block and using its
mean-zero score. Thus the same truncation proof gives strict
concavity on the full feasible ball, hence on every affine restriction.

Finally for bounded $z$ and $c=\sqrt n\, w'$ the full original
scaled chart coordinates satisfy uniformly

$$
 r_jh_j=P^{-1}\sum_i M_{ji}(r_j/r_i)z_i=b_j(z)+o(1),\qquad
 \sqrt n(w-w_0)=Jc+o(1).
$$

Indeed every nonzero coefficient uses a row of at least the same
rate by the basis order. All $s_i$ are $o(n^{-1/2})$. Here $J$ is
the Jacobian of the old full regular coordinates with respect to $w'$
at zero, of full column rank by chart invertibility and zero fast
movement for $s=0$. Thus the regular score limit is $J^TZ$ with
information $J^TIJ$, independent of the fast processes. Every bounded
box with strict limiting clearance maps inside the full domain with
positive clearance eventually under the previous coupling. The local
uniform convergence therefore gives the stated restricted criterion.
The small-ball concavity argument now applies in the new **linear**
coordinates, proving the extension.

## Optimized likelihoods in Lean

Use iid quantile samples at fixed truth. Compare fits with **true** held
values on the same observations. A gain is the optimized log total minus
the log total at truth. The ratio statistic for nested fits is twice the
difference of their gains.

* **Regular pair.** [FKMLRegularGain](../../lean/Asymptotics/Families/FKMLRegularGain.lean)
  allows arbitrary location, positive scale, both shapes in $[-1,1/2)$
  and any two hold masks, including the simple null. The selections
  must be a.e. measurable at each size and maximize almost surely
  eventually. Theorem `gain_eq_total` identifies the sum of real log
  differences with the difference of the extended totals almost surely
  eventually. The real log convention at zero only extends the statistic
  before this identity applies. Theorem `gain_expansion` approximates
  each gain by the negative minimum of the Gaussian quadratic on the
  corresponding cone, evaluated at the normalized score. Thus
  `joint_gains` uses one Gaussian vector with the information covariance
  for both cones and `ratio_law` gives twice the contrast. At a lower
  shape bound the projection can bind. No general Wilks conclusion is
  implicit in this statement.
* **Critical and regular.** With one shape $1/2$ and the other
  $r\in[-1,1/2)$, [FKMLCriticalRatio](../../lean/Asymptotics/Families/FKMLCriticalRatio.lean)
  proves `joint_gains` and `ratio_law` for any two masks in either
  orientation. Location and positive scale are arbitrary. Each choice
  must be a.e. measurable and maximize almost surely eventually.
  The flags specify location, scale, critical shape and regular shape.
  Write $G$ for a standard normal and $Z$ for an independent Gaussian
  with covariance equal to the slow information $J$. Let $v_f$ minimize
  $C_Z(v)=v^\top Jv/2-Z^\top v$ on the slow cone for mask $f$.
  Each gain converges to
  $\mathbf{1}_{\{f\ \mathrm{active}\}}G^2/2-C_Z(v_f)$, with the **same**
  $G,Z$ in both fits. The endpoint is active when location, scale or
  the critical shape can vary. Two active fits cancel the normal
  half-square exactly in the limit. The slow cone includes the lower
  bound at $r=-1$.

  The [shift proof](../../lean/Asymptotics/Families/FKMLCriticalGain.lean)
  keeps the exact log-gap remainder near the extreme observation.
  Comparing two charts at the [same displaced endpoint](../../lean/Asymptotics/Families/FKMLMixedGainCompare.lean)
  cancels the endpoint loss. The [fitted expansion](../../lean/Asymptotics/Families/FKMLCriticalGainFit.lean)
  then uses the common scores and the actual fitted coordinates.
  The proof couples these coordinates to both projections before
  taking the difference of the optimized log likelihoods.
* **Fractional and regular.** For either orientation with $1/2<t<1$
  and $-1\le r<1/2$, [FKMLMixedRatio](../../lean/Asymptotics/Families/FKMLMixedRatio.lean)
  gives physical `joint_gains` and `ratio_law` with the same choice
  requirements and flag order as the critical–regular case, replacing
  the critical shape by the fractional one. Replace $G^2/2$ in that
  formula by the maximum of the compensated Poisson log likelihood at
  exponent $1/t$. Use the slow information and cone at $(t,r)$. Both
  gains use the same peak and the same independent Gaussian vector.

  A single location-only maximum supplies the reference displacement.
  The [power expansion](../../lean/Asymptotics/Families/FKMLMixedGainPower.lean)
  keeps the logarithm of every gap. The
  [comparison](../../lean/Asymptotics/Families/FKMLMixedGainReference.lean)
  bounds the optimized physical gain from above by comparing it directly
  with the reference and from below by evaluating a feasible trial.
  At held location the trial adjusts scale, or the fractional shape if
  scale is held. The [clearance argument](../../lean/Asymptotics/Families/FKMLMixedGainPath.lean)
  uses the same sample minimum and inverse-gap score as the reference.
  With the endpoint fixed both comparisons take place at displacement zero.
* **Two fractional sides.** [FKMLJointLR](../../lean/Asymptotics/Families/FKMLJointLR.lean)
  gives `mle_gain` and `likelihood_ratio` against truth for the full fit
  with both shapes in $(1/2,1)$ in gap units. The
  [profile inventory](fractional_lean.md#shape-profiles-and-confidence-sets)
  covers the three shape restrictions, three physical restrictions, six
  crossed restrictions and two linked restrictions of the full fit.
  The comparisons use a common score and common endpoint paths.
* **Two critical sides.** At location one, scale $1/2$ and shapes
  $(1/2,1/2)$, use a.e. measurable choices maximizing for every $n\ge3$
  almost surely. For any two nonempty masks
  [FKMLDoubleRatio](../../lean/Asymptotics/Families/FKMLDoubleRatio.lean)
  proves the exact common-baseline identity `gain_control` with probability
  tending to one. Theorem `gain_difference` cancels this baseline in the
  extended log totals. Theorems `joint_gains` and `ratio_law` use a single
  pair of independent standard normal endpoint scores and the same
  independent Gaussian shape vector in both projections.
* **Critical and fractional.** With the same physical coefficients and
  choice requirements, set one shape to $1/2$ and the other to $t$ in
  $(1/2,1)$. The [total](../../lean/Asymptotics/Families/FKMLTransitionTotal.lean)
  and [singleton](../../lean/Asymptotics/Families/FKMLTransitionOneRatio.lean)
  laws compare with truth. [FKMLTransitionContrast](../../lean/Asymptotics/Families/FKMLTransitionContrast.lean)
  proves `joint_totals` and `contrast` for any two nonempty masks with
  critical left shape and `right_contrast` with critical right shape.
  Flags are location, scale, **fractional** shape, **critical** shape.
  Each total already includes the factor two. With at least two free
  coordinates both fits retain both endpoint gains, which then cancel.
  A singleton retains only the critical gain for the critical shape,
  or only the Poisson gain otherwise. All projections use the same
  peak, critical normal and vector of shape scores.
* **One free shape.** With location, positive scale and either shape
  $t\in[-1,1]$ held at truth, [FKMLShapeGain](../../lean/Asymptotics/Families/FKMLShapeGain.lean)
  proves `gain_law` for the remaining shape $r\in[-1,1/2)$. For an a.e.
  measurable choice maximizing almost surely eventually, the log gain
  over truth converges to $Z^2/(2J)$ if $r>-1$, and to
  $\max(0,Z)^2/(2J)$ if $r=-1$. Here $Z\sim N(0,J)$ and $J$ is the
  corresponding scalar information. The
  [relative bounds](selection.md#one-free-shape) control both gain and
  exact equality at the lower bound. The proof uses the same score for
  both, including when the opposite shape is critical or at contact.
* **Both shapes free at a single contact with location and scale held.**
  In either orientation, let the true shapes be $1$ and $r$ with
  $-1\le r<1$. The [physical fit](../../lean/Asymptotics/Families/FKMLContactShapeGain.lean)
  eventually agrees almost surely with the fit that holds the first
  shape at one and optimizes only $r$. The extra log likelihood is
  exactly zero from then on. When $r<1/2$, the gain over truth has the
  one-shape law above. Both conclusions are pointwise in the true parameters.
* **Location alone free at one contact.** In either orientation and
  any physical units, the [optimized gain](../../lean/Asymptotics/Families/FKMLContactLocationGain.lean)
  over truth tends to an exponential variable of mean one for every
  fixed $-1\le r<1$ opposite the contact. In true scale units let $m$
  be the minimum gap from the contact. The
  [log density increment](../../lean/Asymptotics/Families/FKMLContactLocationSlope.lean)
  is exactly $m$ times a location score at an intermediate probability,
  even for the observation at the fitted endpoint. The
  [uniform mean](../../lean/Asymptotics/Families/FKMLContactLocationMean.lean)
  tends to $1/2$ using an integrable power bound. Thus the
  [gain on that sample](../../lean/Asymptotics/Families/FKMLContactTranslationGain.lean)
  is $nm/2+o_P(1)$, where $nm$ tends to an exponential of rate $1/2$.
* **Scale alone and its contrast with location alone.** Fix the same
  shapes and use the same observations. The
  [scale-only gain](../../lean/Asymptotics/Families/FKMLContactScaleGain.lean)
  is also $nm/2+o_P(1)$. With high probability the scale in true
  scale units is $1-m$. For each observation the
  [log increment](../../lean/Asymptotics/Families/FKMLContactScaleSlope.lean)
  equals $\log(1-m)$ times a scale score at an intermediate scale.
  Cauchy's mean value theorem uses log absolute distance from the
  center. At the center the score is $-1$ and only the density
  normalizer changes. The [mean score](../../lean/Asymptotics/Families/FKMLContactScaleWindow.lean)
  tends to $-1/2$ even though the intermediate scales can differ.
  The [joint limit](../../lean/Asymptotics/Families/FKMLContactSharedGain.lean)
  in either orientation is $(E,E)$ for one mean-one exponential $E$.
  Twice the difference tends to zero in probability. This compares
  two nonnested fits and leaves their finer ordering open.
* **Single contact with regular opposite shape.** For $-1\le t<1/2$,
  any two correctly specified masks, including the simple null, have
  [joint physical gains and a ratio law](../../lean/Asymptotics/Families/FKMLContactVectorRatio.lean)
  in either orientation. The inputs are one mean-one exponential
  and one independent Gaussian three-vector. Every gain includes the
  improvement from projecting the score on its
  [cone](../../lean/Asymptotics/Families/FKMLContactGapVector.lean).
  Holding the contact shape fixes its increment at zero. Only a fit
  with free location or scale adds the exponential. It cancels from
  the contrast exactly when the masks agree on whether the endpoint
  can move.

  When both physical coefficients are held, the contact shape stays
  at one. Otherwise the [upper comparison](../../lean/Asymptotics/Families/FKMLContactGapVectorMax.lean)
  retreats to the minimum gap minus $n^{-9/8}$ in true scale units,
  with an allowance of order $n\,n^{-9/8}(2+|\log n^{-9/8}|)$.
  That point can violate the contact-shape hold by at most $2n^{-9/8}$.
  The [lower comparison](../../lean/Asymptotics/Families/FKMLContactVectorGainControl.lean)
  uses a feasible perturbation of the projection that respects every
  original hold. The [translated expansion](../../lean/Asymptotics/Families/FKMLContactVectorGain.lean)
  gives both bounds the same limit.
* **Single contact with critical or fractional opposite shape.** At
  $1/2\le t<1$ the [physical comparison](../../lean/Asymptotics/Families/FKMLContactFastGainFit.lean)
  covers every mask in either orientation. Write $R_n=\sqrt{n\log n}$
  at criticality and $R_n=n^t$ otherwise. In canonical coordinates let
  $H=t(\mu-1+\sigma/b)-1$ be the opposite displacement. The
  [two-sided retreat bound](../../lean/Asymptotics/Families/FKMLContactRetreat.lean)
  permits using shape $a$ on the retreated slice even when the original
  shape is held at one. For a fixed endpoint use the original fit.
  On every window $\sqrt n(|\sigma-1|+|a-1|)\le B$, $R_n|H|\le B$,
  the gain over truth is the sum of three terms up to an error bounded
  with high probability by $\varepsilon(1+|P_n(H)|)$ for every fixed
  $B,\varepsilon>0$.

  1. Half the $n$-scaled contact spacing when location or scale is free,
     zero otherwise.
  2. The [compensated log-gap objective](../../lean/Asymptotics/Families/FKMLContactPoleGain.lean)
     $P_n(H)$ at the opposite endpoint. The [integrated derivative bound](../../lean/Asymptotics/Families/FKMLContactPoleWindow.lean)
     permits arbitrarily small positive gaps.
  3. The [Gaussian quadratic](../../lean/Asymptotics/Families/FKMLContactGaussianGain.lean)
     at $\sqrt n(a-1,b_*-t)$, where $b_*=t\sigma/(1-t(\sigma/a-1))$.
     This returns the opposite endpoint to the translated support.
     The [translation alone](../../lean/Asymptotics/Families/FKMLContactTinyPole.lean)
     has vanishing opposite gain.

  The [fitted-coordinate transfer](../../lean/Asymptotics/Families/FKMLContactGainLimit.lean)
  applies on every filter where the spacing, shape pair, common score,
  scaled opposite displacement and pole gain converge. The fitted
  [shape projection](../../lean/Asymptotics/Families/FKMLContactGainShapes.lean)
  $x_f$ uses the same score $Z$ with covariance $I$ as the quadratic
  $Q_Z(x)=x^\top Z-x^\top I x/2$. When both shapes and at least one
  physical coefficient are free, maximize over $x_1\le0$, also imposing
  $x_2=-t^2x_1$ for held scale or $x_2=t x_1$ for held location.
  If both physical coefficients are free and just one shape is free,
  maximize along that coordinate axis with $x_1\le0$. In all other
  cases $x_f=0$.

  At $t=1/2$ the [joint gain and ratio laws](../../lean/Asymptotics/Families/FKMLContactCriticalRatio.lean)
  use independent $M\sim\mathrm{Exp}(1/2)$ (rate), $U\sim N(0,1)$
  and $Z\sim N(0,I)$ for every fit on the same sample. With $A_f$
  indicating free location or scale, the limiting gain is
  $A_f M/2+z_f U-z_f^2/2+Q_Z(x_f)$. The [critical shift](../../lean/Asymptotics/Families/FKMLContactCriticalEnd.lean)
  $z_f$ equals $U$ if the opposite shape is free or both location and
  scale are free. With opposite shape held and contact shape free, it
  equals $\max(0,U)$ for location alone and $\min(0,U)$ for scale alone.
  Otherwise it is zero. For any two masks the twice log likelihood
  difference is twice the difference of these gains. In particular,
  the spacing cancels when $A_f=A_g$.

  For $1/2<t<1$ the [joint fractional laws](../../lean/Asymptotics/Families/FKMLContactFractionalRatio.lean)
  replace $(U,z_f U-z_f^2/2)$ by a Poisson root and a selected height.
  Let $(R,H)$ denote the root and peak of the same compensated Poisson
  log likelihood of index $1/t$. The pair is independent of $(M,Z)$.
  Apply the critical shift rule to $R$ to get $z_f$. The gain is
  $A_f M/2+H\,1_{\{z_f\ne0\}}+Q_Z(x_f)$. In particular, when just
  location and contact shape are free the peak contributes for $R>0$.
  When just scale and contact shape are free it contributes for $R<0$.

  The [endpoint comparison](../../lean/Asymptotics/Families/FKMLContactFractionalEnd.lean)
  identifies the projected empirical root. To pass from displacement to
  [height](../../lean/Asymptotics/Families/FKMLContactFractionalHeight.lean),
  bound the change in score by its change between zero and the root
  and apply [two tangent inequalities](../../lean/Asymptotics/Families/FKMLContactPeakControl.lean).
  The [atomless root law](../../lean/Asymptotics/Families/FKMLContactRootAway.lean)
  makes the probability of the omitted near-zero region arbitrarily
  small. The [joint mapping](../../lean/Asymptotics/Families/FKMLContactPeakJoint.lean)
  uses one $(M,R,H,Z)$ for both masks. Twice the difference of the two
  gains is the ratio limit, with the two peak terms cancelling whenever
  the masks select the same side on that draw.

  Both faster endpoint laws assume a fixed truth, positive scale and
  correctly held coefficients. The two sequences can be any a.e.
  measurable, almost surely eventually global fits on the original
  sample. With a right contact, orient the shape flags as contact then
  opposite. The reported sample gains use physical units, including in
  the fully fixed case. See [#164](https://github.com/JonasMoss/univariateML/issues/164).

Run `bash dev/research/fkml/audit_gains.sh --packages=/workspace/lean-cloud/packages.json`
from the repository root, dropping the package override for local Lake.
At [c0edffc97](https://github.com/JonasMoss/univariateML/commit/c0edffc97d6e3a3cf99eb20ffa54f5d5d2ade680)
the [audit](audit_gains.sh) built `FKMLRegularGain`, `FKMLLinkedPhysical`,
`FKMLContactFractionalRatio` (including `FKMLContactCriticalRatio`,
`FKMLContactFastGainFit` and `FKMLContactVectorRatio`),
`FKMLContactSharedGain`, `FKMLContactShapeGain`, `FKMLCriticalRatio`, `FKMLMixedRatio` and
`FKMLTransitionContrast` including `FKMLLinkedCoverage`,
`FKMLDoubleTransfer` and `FKMLDoubleRatio`. All 363 [typed applications](gain_checks.py)
passed. They cover 15 proper regular restrictions, the same 15
restrictions in each critical–regular and fractional–regular orientation,
12 linked inversions,
234 single-contact applications (including 96 joint gains and 96 ratios
across the three opposite shape regimes and 32 window comparisons) and the 14 proper nonempty restrictions
against the full fit for each
of the double-critical and two critical–fractional orientations. The mask labels always
list location, scale, left shape and right shape. The transitive check
found 850 modules, 10,343 theorems and no axioms outside `propext`,
`Classical.choice` and `Quot.sound`.

## Selection at the lower bounds

In either chart the vector of exact lower-bound indicators for the
free shapes whose truths equal $-1$ converges jointly with the theorem
to the indicators $1_{\{v_j=0\}}$ of their projected Gaussian solution
(using the corresponding regular block). In particular one such constraint
alone binds with limiting probability one half. With two constraints the
joint weights depend on the information matrix.

Lean proves agreement with the projected sample decisions for
[regular pairs](selection.md#regular-lower-faces) and for a lower
bound [opposite a critical or fractional endpoint](selection.md#a-lower-bound-opposite-a-fast-endpoint).
These proofs compare feasible inward steps. The following argument
uses a smooth extension.

Indeed fix the projected active set. The solution on the other coordinates
is their inverse principal information matrix times the corresponding
score. At each active coordinate the residual gradient is a nonzero
linear functional of the Gaussian score (its own coefficient is one).
Outside a finite union of null hyperplanes all active residuals are
therefore strictly negative. Under the preceding coupling, positive
limiting coordinates force eventual slack. For a zero coordinate the
derivative at the fitted point in the scaled positive coordinate direction
must eventually be negative. To see this, take a sufficiently short
backward difference in the smooth extension beyond $-1$.
The limiting backward slope is strictly negative, uniform convergence
preserves this, and concavity bounds the derivative from above by that
slope. The local estimates and concavity proof apply on the enlarged ball
without the lower constraint. A slack optimum would have zero derivative,
proving eventual binding.

## Remaining cases

An endpoint shape exactly one changes the boundary density and invalidates
the uniform positive lower bound on $\beta$. Contact edges and the uniform
corner are treated in [the contact analysis](contact.md).
The leading edge expansion is only pointwise, as the
[drifting shape example](review.md#estimator-laws) shows. This result concerns exact global
optimization. The separate [generic uniqueness result](subsets.md#generic-uniqueness-in-lean)
uses a dimension threshold and allows a uniform interval. Neither argument
certifies a numerical search on a given sample.
