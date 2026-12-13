# Discretized gamma via a pointwise differential inequality

**Proved reduction.** The following sufficient condition for strict negative stationary curvature uses three positive reals (shape, a pivot and an evaluation point). It has no cell indices, no solved three-point weights and no distinguished bin width. The [kernel argument](2026-12-13-dgamma-large-shape.md) proves it for $a\ge21/4$ and settles uniqueness on all positive-count samples. The [interval arithmetic proof](2026-12-13-dgamma-uniqueness.md) completes the inequality for all smaller shapes and proves uniqueness with arbitrary zero fractions. A failed point would refute a sufficient condition, leaving the original uniqueness question open.

The [general curvature argument and counterexamples](2026-12-13-latent-curvature.md) explain why the correction needs structure specific to this family.

## Cumulative directions

Observe the count $k$ if the latent Gamma variable is in $[k,k+1)$. The parameters are shape and rate, both positive. At the fixed candidate, rescale the latent variable by the candidate rate. Write $Y$ for this rescaled variable with unit-rate gamma density $f$ of shape $a>0$, and $F$ for its CDF. Keep the rescaling fixed while taking derivatives. Along a direction with unit shape speed and relative rate speed $v>0$, the centered log-density score and its variance are
$$
s(y)=\log y-\psi(a)-v(y-a),\qquad V=\psi'(a)-2v+av^2 .
$$
Here $E\log Y=\psi(a)$ and $\operatorname{Cov}(\log Y,Y)=1$. For any positive-probability interval $I$, differentiation of its log probability twice on the straight parameter line gives $\operatorname{Var}_I(s)-V$. At a joint stationary histogram, weighted conditional means of $s$ and $Y-a$ vanish.

Put $A(y)=\int_0^y sf$. Since $s$ is strictly concave with negative infinite limits and mean zero, it has two roots, with $s$ positive between them. Thus $A$ has exactly one interior zero $c$, which is simple and has $s(c)>0$. Conversely, every $c>0$ arises from a unique $v>0$. Indeed
$$
 v=\frac{\int_0^c (\log y-\psi(a)) f(y)\,dy}{-c f(c)}.
$$
The denominator is $\int_0^c(y-a)f(y)\,dy$ by integration by parts. The numerator is negative since $\log$ is increasing.

Define
$$
g(y)=V-\lambda s(y)-\mu(y-a),\qquad
B(y)=\int_0^y (s^2-g)f .
$$
As for $A$, the values of $B$ vanish at both external endpoints. Choose
$$
 \mu=\frac{\int_0^c (s^2-V)f}{c f(c)},\qquad
 \lambda=\frac{V-s(c)^2-\mu(c-a)}{s(c)}.
$$
These force $B(c)=B'(c)=0$. This choice is **necessary** for a common affine correction satisfying $\operatorname{Var}_I(s)\le E_I g$ on every interval. Applying that bound to both half-lines with endpoint $y$ gives
$$
-\frac{A(y)^2}{1-F(y)}\le B(y)\le \frac{A(y)^2}{F(y)}.
$$
The bound forces second-order vanishing at the interior zero of $A$, hence both equations. The unique correction concerns a stronger problem than the original fixed grid.

## From points to all intervals

**Pointwise inequality.** Is
$$
\mathcal D(a,c,y)=g(y)-\left(s(y)-\frac{B(y)}{A(y)}\right)^2\ge0
$$
for all $a,c,y>0$ with $y\ne c$?

**Theorem.** For fixed $a,c$, nonnegativity implies $\operatorname{Var}_I(s)\le E_I g$ simultaneously for all positive-probability intervals $I$. The inequality is strict unless both endpoints belong to $\{0,c,+\infty\}$.

**Proof.** Regard all functions as functions of $q=F(y)$ and use dots for $q$ derivatives. Then $\dot A=s$ and $\dot B=s^2-g$. The ratio $\rho=B/A^2$ has a removable real analytic singularity at the pivot since $A$ has a simple zero and $B$ vanishes at least to second order. Direct differentiation gives
$$
\dot\rho+\rho^2=-\mathcal D/A^2.
$$
For an interval with CDF endpoints $0<l<r<1$, let $h$ be the linear interpolant between $A(l)$ and $A(r)$. Complete the square to get
$$
 \frac{(A(r)-A(l))^2}{r-l} -(B(r)-B(l))
 =
 \int_l^r \left[(\dot h-\rho h)^2-(\dot\rho+\rho^2)h^2\right]dq\ge0 .
$$
The left side is $(r-l)(E_I g-\operatorname{Var}_I(s))$. For exterior endpoints take limits of interior intervals using continuity of $A,B$ and bounded second moments. Equality even in the limit forces both nonnegative integrands to vanish on every compact interior subinterval by convergence of the interpolants there. If $h$ is not identically zero, analyticity forces $\dot\rho+\rho^2=0$ throughout $(0,1)$. This is impossible. Near either external endpoint $s^2-g$ is strictly positive, so $B$ is positive near $0$ and negative near $1$. A solution of the differential equation cannot cross zero by uniqueness. Therefore equality requires $h\equiv 0$, exactly the stated endpoint exception. $\square$

The proof by interpolation applies beyond gamma whenever the two cumulative functions have the indicated regularity and the score correction averages to zero at stationarity.

## Consequence for the count model

The relative rate speed $v=r'(a)/r(a)$ of the shape profile is positive by the rate comparison of TASK-243. Its second derivative at stationarity equals the weighted sum of the straight-line curvatures at this speed, since the rate score vanishes. The correction terms cancel by both stationarity equations. There is an occupied positive count for a sample of range at least two, whose interval has two positive finite endpoints. Strictness therefore applies to at least one term. With the inequality proved for all positive $a,c,y$, every stationary crossing of the shape profile is strictly downward. The two score tails from TASK-243 then imply a single stationary point and unique joint maximum throughout that sample regime.

The range cases, rate comparison and profile tails are in [TASK-243](2026-11-25-dgamma-math-report.md). Compare the earlier [three-cell reduction](2026-11-25-dgamma2-math-report.md), which is closer to a necessary condition.

## Numerical check

Running [gamma_riccati.py](2026-12-13-curvature/gamma_riccati.py) with Python 3 (NumPy and SciPy) gave strictly positive nominal margins at all 361,800 triples. Shapes were 0.2, 0.5, 1, 2, 5, 10, 30, 100 and 1,000. Both $\log(c/a)$ and $\log(y/a)$ ran in steps of 0.04 from −4 to 4, omitting the common diagonal. The cumulative integrals are divided by $yf(y)$ and computed in $\log(Y/a)$ using the tail away from its mode. Truncation is at a drop of 60 log units. The 256-node Gauss–Legendre run gave a minimum of about $1.53\times10^{-7}$ and the largest relative difference from the 128-node run was about $10^{-4}$. This is a floating-point diagnostic. Both runs share truncation and suffer cancellation near the diagonal and in the tails. Neither bounds the error or establishes positivity between grid points.
