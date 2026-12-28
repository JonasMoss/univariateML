# Fitting the classical hyperbolic family with held parameters

28 December 2026 · [#143](https://github.com/JonasMoss/univariateML/issues/143) ·
[Family dossier](../../../univariateML-cpp/include/cppunivariate/distributions/hyperbolic/README.md)

Write $(a,b,d,m)=(\alpha,\beta,\delta,\mu)$. All comparisons below use
mean log likelihood in the same observation units. The unrestricted
problem has a separate [global search](2026-12-28-hyperbolic-global.md).
Holding a coefficient changes both the score equations and the boundary
models available to the fit.

## Decisions and evidence

The [likelihood analysis](2026-12-28-hyperbolic-theory.md) proves the direct
decisions. With $d,m$ held, strict concavity determines any free shapes.
With $a,b,d$ held, the location score decreases strictly. With $b=0$ and
$d$ held, the location root is independent of $a$. A fully specified
model only requires likelihood evaluation.

For constant data a free $a$ permits unbounded concentration when $b$
or $m$ is free or the held $m$ equals the observation. At fixed $a,d$
the optimal free $b,m$ are zero and the common observation. At fixed
$a$ and free $d$ the Laplace trace wins if the location can coincide
with the observation. When $m$ is fixed and all distances from it are
equal and positive, the joint free $a,d$ fit escapes to a normal,
while a free $d$ alone has a unique finite solution. Equal counts at
two levels and $b=0$ allow the same normal decision by symmetry.
With $a,b,d$ free, a compatible endpoint median gives the sharp
exponential bound.

The [remaining fits](../../../univariateML-cpp/include/cppunivariate/distributions/hyperbolic/held.hpp)
use numerical comparisons. They report an uncertified estimate with
unknown uniqueness, an uncertified limit, or a stop. An isolated local
maximum can coexist with another maximum outside the sampled region.

## Interior candidates

Center the data at the range midpoint and divide by the half-range.
Transform held coefficients along with the data. On each $(d,m)$
section solve the conditional shape scores. With $y=x-m$,
$R=\sqrt{d^2+y^2}$, $\gamma=\sqrt{a^2-b^2}$, $z=d\gamma$ and
$r=K_0(z)/K_1(z)$, the envelope scores are

$$
 L_{\log d}=d(\gamma r-ad\,\overline{1/R}),\qquad
 L_m=a\overline{y/R}-b .
$$

Sample free scales on a geometric grid about the root mean square
distance to a held location or the sample standard deviation.
For free location include the mean, offsets at several multiples of
that deviation, the best Laplace knot when available and the center
implied by a fixed tilt on the normal trace. Use the exact location
root when the two shapes are fixed or the tilt is zero. In one
dimension bisect observed downward score crossings. Refine these
proposals and the sampled local peaks by BFGS on the profile.
Each solve uses the shared iteration cap. The initial grid is limited
to 128 cells per permitted iteration.

Check a proposed interior solution in every free coordinate. The
two free shapes use $\log(a+b),\log(a-b)$. A single free $a$ uses
$\log(a-|b|)$, a single free $b$ uses the log ratio of rates. The other
coordinates are log scale and standardized location. Apply the chain
rule to the score and observed information in the two shape charts.
The shared Newton refinement requires positive definite information
and small undamped corrections, including a contraction check. Restore
held values from the original inputs and recompute the likelihood
using the public density. The best accepted candidate must match or
improve on the best sampled likelihood to within $10^{-11}$ per datum.

## Reachable limits

The [boundary routines](../../../univariateML-cpp/include/cppunivariate/distributions/hyperbolic/held_limits.hpp)
apply the [reachability conditions](2026-12-28-hyperbolic-theory.md#which-holds-permit-these-escapes).
A free scale permits the asymmetric Laplace trace with the same shape
holds. Its fitted location can be found by comparing data knots. At a
held location off the knots a small positive scale improves the trace.
A normal requires free $a$ and either free $d$ or both $b,m$ free.
If $b,m$ are both held, the limiting mean is $m+bH$, with variance

$$
 H=\frac{2\overline{y^2}}{1+\sqrt{1+4b^2\overline{y^2}}}.
$$

With only $m$ held, compare the shifted or reflected exponential at a
compatible threshold. If every observation is strictly on one side,
the index-one GIG at that threshold strictly improves the exponential.
Use the unique profiled root in the [trace calculation](2026-12-28-hyperbolic-theory.md#optimizing-the-traces).
If that improvement rounds away and no better solution is found, the
comparison is unresolved. The numerical margin is $10^{-11}$ per datum.
Proved exclusions take precedence over the margin.

## Reproduction

Run [held_check.py](2026-12-28-hyperbolic-theory/held_check.py) with Python
and mpmath. It checks the original scores at 55 decimal digits for
the fixed-scale example, the single free scale at equal radii and
the GIG with threshold $-0.1$ on $(0,0,0,1,3)$. These are local checks.
The [C++ tests](../../../univariateML-cpp/include/cppunivariate/distributions/hyperbolic/test.cpp)
also compare all 16 hold patterns against the independently refined
500-observation sample. Setting the holds to their unrestricted optima
makes the unrestricted solution feasible in every such submodel.
Separate tests move the holds away from that optimum and check the
reported limiting laws, the held values and the certification flags.
