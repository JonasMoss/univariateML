# Global search for the classical hyperbolic MLE

28 December 2026 · [#143](https://github.com/JonasMoss/univariateML/issues/143) ·
[Implementation](../../../univariateML-cpp/include/cppunivariate/distributions/hyperbolic/global.hpp)

The [likelihood analysis](2026-12-28-hyperbolic-theory.md) classifies
every escape and gives a sample on which a finite maximum must exist.
Here we locate the maximum, check uniqueness on that sample and give
a bounded search for arbitrary nonconstant finite samples. All four
coefficients are free. Bars denote empirical means and likelihoods
below are on the mean log scale.

The inequalities and isolation arguments are in real arithmetic.
Certification in the C++ code is conditional on the computed comparisons
and special function evaluations. It uses floating-point margins and
midpoint-radius expressions without directed rounding. The algorithm can
return an unresolved comparison or a budget stop. Neither establishes
nonexistence or uniqueness.

## Reduce to two closed rectangles

Use $z,\rho,v,m,J$ from the likelihood analysis. Write $V=kv$,
$c=Vm$, $y=Vx-c$, $\theta=k\rho$. The two charts both use
$0\le t\le1$ and $-1\le\rho\le1$.

| Chart | $z$ | $k$ | $L=k^2z$ | $C(t)$ |
|---|---|---|---|---|
| Laplace end | $t$ | $1$ | $t$ | $-\log(2J(t))$ |
| Normal end | $1/t^2$ | $t$ | $1$ | $-\log(2tJ(1/t^2))$ |

The negative log penalty $g$ from the first note satisfies

$$
 (y-\theta g)^2=2Lg+k^2g^2,\quad
 D=\sqrt{L^2+2L\theta y+k^2y^2},\quad
 g=\frac{y^2}{D+L+\theta y}.
$$

Use the rationalized difference if $L+\theta y<0$. For $L>0$,
$g_y=(y-\theta g)/D$ and $g_{yy}=L^2/D^3$. At $|\rho|=1$ restrict to
$L+\theta y>0$. For fixed shape the mean log likelihood

$$
 \ell=\log V+C(t)-\overline{g(Vx-c)}
$$

is strictly concave in $(V,c)$ on a convex domain. Its maximum exists
by the compactness bound from the first note, also on each open GIG
side since the likelihood vanishes at support contact. The mode lies
in the sample hull since $g_y$ has the sign of $y$. At $t=0$ use
the closed-form normal or the optimized knot likelihoods, including
shifted exponentials. Thus every competing maximum is represented.
In particular there is no finite cutoff on the Bessel argument or a
maximum allowed skewness.

## A bound valid across a whole rectangle

For every $u$ with $1-k\rho u\ge k|u|$,

$$
 g(y)\ \ge\ uy-L\phi(u,k,\rho),\qquad
 \phi=\frac{u^2}{1-k\rho u+\sqrt{(1-k\rho u)^2-k^2u^2}}.
$$

Indeed maximize $uy-g$ using $y=k\rho g\pm\sqrt{2Lg+k^2g^2}$
and $g\ge0$. Choose one slope per observation, clipping the slopes
of a central fit to the common domain of the rectangle, and balance
the positive and negative sums. With
$B=\overline{ux}-\max_{m\in[\min x,\max x]}m\bar u>0$, maximizing
$\log V-VB$ gives the profile upper bound

$$
 -1-\log B+C(t)+L\bar\phi.
$$

This is valid even when the central fit has not converged. The residual
term in $B$ accounts for imperfect centering of the slopes.

For fixed $u$, $\phi$ is convex separately in $k$ and $\rho$. One
proof is the semicircle integral
$\phi=(u^2/2)E[(1-ku(\rho+S))^{-1}]$ where $S$ has density
$2\sqrt{1-s^2}/\pi$ on $[-1,1]$. The identity follows by substituting
$s=\cos w$ and integrating, with endpoint values by continuity.
At the Laplace end $-\log J$ is convex since $J$ is positive concave.
It suffices to compare the four corners. At the normal end
$C(t)=A(t^2)$ where

$$
 A(p)=-\log\left(2\int_0^\infty e^{-q}\sqrt{2q+p q^2}\,dq\right).
$$

$A$ is decreasing and convex with $A'(0)=-3/8$. Its chord in $p$
exceeds $A$ and differs from the chord in $t$ by at most
$3(t_{\rm hi}-t_{\rm lo})^2/32$. Add that allowance to the corner
maximum. The same integral shows $A''$ decreases, by differentiating
three times. The analogous property holds for $-\log J$.

## Moving support lines for distant observations

A fixed slope near its admissible endpoint can give a loose bound.
For $|\rho|<1$ instead choose $w_i(\rho)\in[-1,1]$ affine in $\rho$
and support each $\sqrt{\delta^2+(x_i-\mu)^2}$ by
$w_i(x_i-\mu)+\delta\sqrt{1-w_i^2}$. With
$s=\sqrt{1-\rho^2}$, let $H=\overline{\sqrt{1-w^2}}$,
$e=\bar w-\rho$ and $B=\overline{(w-\rho)x}-|e|$.
Here $|m|\le1$ after standardizing the sample. Substituting
$\mu=m-z\rho/v$ and maximizing over $v$ gives, for $B>0$,

$$
 \ell\le -1+\log(s^2)-\log(2B)-\log J(z)
              +z(1-H/s+|e|/s^2).
$$

The implementation uses $w_i=(k y_i+\rho L)/D_i$ at the central
point and derivative $(1-w_i^2)/\overline{1-w^2}$ there to choose
an affine line. Any feasible lines work. If the lines leave the
unit interval this bound is discarded. The residual $|e|/s^2$ is
bounded by its numerator maximum divided by the minimum of $s^2$.

For each tilt use the two extreme $z$ values by convexity. In tilt,
$B$ and $H$ are concave. Bound $-\log B$ by its chord and $H$ below
by its nonnegative chord. Multiply that chord by the tangent to the
convex function $1/s$ for a lower bound on $H/s$. Finally
$(\log s^2)''\le-2$. These bounds give a quadratic whose maximum on
the tilt interval is elementary.

## Proving a maximum on the boundary

**Laplace end.** For fixed $\rho$, at the empirical quantile of order
$(1-\rho)/2$ choose $w_i$ equal to the signs of $x_i-\mu$ off the knot
and choose the common value at ties to make $\bar w=\rho$. If the
quantile stays at that knot for $l\le\rho\le h$, these directions give
the optimal Laplace profile at $z=0$ and

$$
 \frac{H}{s}=\sqrt{\frac{h-\rho}{1-\rho}\frac{\rho-l}{1+\rho}}.
$$

The two factors are monotone so use their separate minima. Take a
cancelled factor as one when $h=1$ or $l=-1$. The improvement on the
optimized Laplace value is bounded above by
$z-\log J(z)-z H/s$. The ratio $(z-\log J(z))/z$ is the average of
the increasing $K_0/K_1$ over $[0,z]$. A strict comparison with its
right endpoint can therefore exclude every positive $z$ in the cell.
Even across a quantile change the looser bound with $H=0$ holds.
The algorithm separately compares the optimized knot and endpoint laws.

**Normal end.** Reflection symmetry is checked by comparing the exact
high and low parts of paired sums. In standardized mean-zero,
variance-one units let $M=\max|x_i|$, $k_4=\overline{x^4}$.
Use $u_i=x_i-3t\rho(x_i^2-1)/2$ in the first bound. Symmetry gives
$\bar u=0$ and $\overline{ux}=1$. The average conjugate is even
in $t$. Expanding its integral gives the following upper bound on
the increment over the optimized normal value, for $t\le R=1/(8M)$,

$$
 \frac{t^2}{8}\{k_4-3+(9-5k_4)\rho^2\}+
 (1+8192 M^6)t^4.
$$

Indeed on the complex circle $|t|=R$ we have $|u|\le19M/16$.
The geometric series for the semicircle integral converges absolutely
there, even after replacing the coefficients in $u$ by their magnitudes.
The sum of absolute terms is below $2M^2$. The contribution of orders
four and higher is bounded by $2M^2(t/R)^4$. For $A$ use the quadratic
Taylor upper bound in $p$ with $A''(0)=3/8$. When $3/2<k_4<3$ the
leading coefficient is strictly negative uniformly in tilt. This
yields a computable exclusion interval adjacent to the normal edge.

**GIG sides.** The same interior equations in $(V,c,t)$ apply at
$\rho=\pm1$. In addition the derivative toward the interior must be
strictly negative throughout the local box. A threshold at an observation
is impossible for a positive GIG likelihood. The separate exponential
edge includes full threshold density.

## Local isolation and global comparison

Let $F=-\ell$, $q=(V,c,t,\rho)$ and let $H$ be its Hessian. The code
differentiates the implicit penalty equation twice and evaluates the
resulting expressions over a box about a Newton solution $q_0$.
For a free block $I$ let $P=H_{II}(q_0)^{-1}$. Positive definiteness
of this block at the center is checked by symmetric elimination.

For half widths $d_i$ the test is

$$
 |(P\nabla_I F(q_0))_i|+
 \sum_j \sup_{q\text{ in box}}
 |(\mathrm{Id}_{Ij}-P H_{Ij}(q))_i|d_j < (7/8)d_i.
$$

Here $\mathrm{Id}_{Ij}$ denotes column $j$ of the identity restricted
to the indicated rows. Entrywise interval bounds can replace the
suprema. First use $I=(V,c)$ with all four columns. The preconditioned
score map takes the nuisance box strictly into itself for every shape
pair and is a contraction in the weighted maximum norm. Its fixed point
is the unique nuisance optimum by strict concavity. Next use all four
rows and columns, or the three free rows and columns on a GIG side with
tilt fixed. The same argument gives a unique stationary point, and
the Hessian stays nonsingular throughout the box by the norm bound.
By continuity it remains positive definite. The whole profile rectangle
is thus dominated by that optimum. On a GIG side the separate derivative
sign excludes all inward displacements. A second, tighter contraction
encloses the finite solution after mapping to the four public coordinates.

For small cells one can also rule out a stationary point even when a
value comparison is inconclusive. Use the first contraction with shape
uncertainty, then let $\bar H$ denote the Hessian averaged along the
segment from the center to a possible optimum of the nuisance parameters.
For $I=(V,c)$ and $S=(t,\rho)$ the profile gradient there equals

$$
 \nabla_S F(q_0)-B\nabla_I F(q_0)
 +(\bar H_{SS}-B\bar H_{IS})\Delta q_S,\qquad
 B=\bar H_{SI}\bar H_{II}^{-1}.
$$

The component intervals of $H$ also enclose $\bar H$. A nonzero
radial derivative excludes a maximum, including at the chart seam.
For tilt, only discard a cell if the improving direction is feasible
even at a side. The test is disabled on cells containing $t=0$.

A priority queue starts with both rectangles. Each split replaces a
rectangle by two closed children. A discarded rectangle either cannot
contain a global maximum, is dominated by one of the explicit limits,
or is contained in the winning isolation region. The two explicit limits
are always retained in the comparison. A replacement of an isolated
incumbent requires strict improvement. An empty queue therefore proves
the selected outcome subject to the arithmetic qualification above.
A finite estimate requires a unique isolated optimum. Equal competing
interior maxima may prevent a decision. The algorithm makes no general
claim that the family has a unique maximum.

## Checks and limits

Run the [reference calculation](2026-12-28-hyperbolic-theory/global_check.py)
from the repository root with Python and mpmath.

~~~sh
python3 dev/research/evaluations/2026-12-28-hyperbolic-theory/global_check.py
~~~

The script solves the original scores independently at 60 digits. For
the one-sided case it differentiates the limiting density directly.
The [C++ tests](../../../univariateML-cpp/include/cppunivariate/distributions/hyperbolic/test.cpp)
compare the estimates and total log likelihoods.

| Sample | Solution | Total log likelihood |
|---|---|---:|
| [Symmetric witness](2026-12-28-hyperbolic-theory.md#a-proved-all-free-finite-attainment-example) | $(1.267172249,0,0.882493082,0)$ | $-334.022857845243$ |
| Same, replacing $+17.2$ by $+22$ | $(1.204080062,0.139832358,0.770642680,-0.233157581)$ | $-339.574329270154$ |
| Eleven observations in the reference script | Shifted GIG of index one with $(\mu,v,z)=(0.199467479,14.932164499,10.840045993)$ | $0.3091400384605$ |

These comparisons check numerical values independently of the global
argument. The tests also cover both orientations of the one-sided
limits, asymmetric and symmetric Laplace limits, the normal limit,
affine transformations, ties, exhausted work and an unsupported tolerance.
A fit uses at most $128\min(\mathrm{maxit},100000)$ cells. A budget
stop retains a candidate and likelihood bounds. The remaining hold
patterns and public registration are tracked by
[#143](https://github.com/JonasMoss/univariateML/issues/143).
