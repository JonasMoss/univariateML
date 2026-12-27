# Comparing q-Gaussian likelihoods across shape

The [theory report](2026-11-12-qgauss-theory-report.md) gives the model,
the multiplicity tests for scale collapse and the cases where a support
endpoint can produce a spike. This note records the bounds used by the
[implementation](../../../univariateML-cpp/include/cppunivariate/distributions/qgauss)
for [#131](https://github.com/JonasMoss/univariateML/issues/131).

A fit can have an accurate local maximum without a completed global
comparison. In that case the fit reports an uncertified estimate with
unknown cardinality. The certificates use the same padded floating-point
calculations as the Student fitter. The arguments below concern exact
arithmetic. Transcendental evaluations and sums do not have directed
rounding guarantees.

## When scale is free

Write $P(\eta)$ for the profile log likelihood, $C(\eta)$ for the density
at zero at unit scale and $q_i=((x_i-\mu)/\sigma)^2$. On the bounded
branch set $m=-(1+\eta)/(2\eta)$ and $h=\sigma/\sqrt{-\eta}$.
The normalizer in the $h$ coordinate is $A(m)=-\log B(1/2,m+1)$.
The difference $P-nA$ is convex in $m$ since each feasible inverse
half-width and offset gives an affine function. On $[a,b]$,

$$
0<-A''(m)=\psi_1(m+1)-\psi_1(m+3/2)\le (1+a)^{-2}.
$$

Indeed, replacing the second trigamma argument by $m+2$ increases
the difference and the recurrence gives the bound. Thus the larger
of the two endpoint upper bounds plus $n(b-a)^2/[8(1+a)^2]$ covers
the whole interval. For positive shapes and fixed location the
[Student bound](2026-11-04-t-cert-report.md) in degrees of freedom
uses $n(b-a)^2/(8a^2)$. With both coefficients free the Student
fitter already covers the positive side, including its normal limit
and any scale-zero supremum.

For a bounded conditional fit, the loss curvature in the transformation
$z_i\mapsto(1+s)z_i+t$ is bounded below by $(1+\eta)X^\top X$,
where the columns of $X$ are the residuals $z_i$ and ones.
Omit the second column when location is held. A lower eigenvalue
bound $\lambda$ therefore gives a log likelihood correction of at
most $\|g\|^2/(2\lambda)$ from the conditional gradient $g$.
A verified conditional radius also gives a supporting tangent bound.
On the positive branch with location held the likelihood is concave
in log scale and the scale lies between the least and greatest absolute
residuals. The tangent bound applies on this log scale interval.

## The two ends of the bounded branch

For $a\le\eta\le0$, the ratio $\log(1+\eta q)/\eta$ is at least $q$.
Using the normal fit with scale $\sigma/\sqrt{1+a}$ gives

$$
P(\eta)\le P(0)+n\{\log C(a)-\log C(0)-\tfrac12\log(1+a)\}.
$$

For $0\le\eta\le b$ with location held, the same ratio is at least its
value at $b$. Let $w=1/(1+b)$ and $r=\min_i|x_i-\mu|>0$. Then

$$
P(\eta)\le wP(b)+n\{\log C(0)-w\log C(b)-(1-w)\log r\}.
$$

These bounds follow from decreasing $C$ and let the search approach
normality from either side. A sign test at zero cannot settle the
global comparison.

Near the uniform member take $0<m\le M$ and $d=2-2\log 2$.
For free location let $R$ be the range and $t=1-R/(2h)$. With
location held let $R_\mu$ be the greatest absolute residual and
$t=1-R_\mu^2/h^2$. The gain from the normalizer is at most $nmd$.
If $t$ exceeds $T=2Md$ for free location or $4Md$ for held location,
the loss from width alone exceeds this gain. Otherwise, for a point
with absolute standardized radius $y$ under the tightest uniform fit,
its radius under the proposed fit is at least
$\max(0,(1-T)y-T)$ for free location and $(1-T)y$ for held location.
This follows from the bound $ht$ on the displacement of the centre in
the free case. For each point left out of the
[extreme-point bound](2026-11-12-qgauss-theory-report.md#uniform-profile-cusp-and-an-explicit-certificate-bound),
add $m\log(1-z^2)$ using this lower radius $z$. This can exclude a
whole interval next to uniformity even when there are few exact ties.

## Separating nearby stationary points

Let $g$ and $H$ be the loss gradient and Hessian in relative location,
log scale and shape. The conditional equations have a unique solution
in the regions where the chord test is used. A lower bound on nuisance
curvature, times the radius of a ball, must exceed the centre gradient
norm plus the maximum change due to shape. This puts the conditional
root in the ball for every shape in the panel. Positive joint curvature
throughout a box containing that ball and the incumbent isolates the
incumbent there.

A second test handles very close objective values. Take a conditional fit
at the panel midpoint. Let $H$ now denote the mean Hessian along the
segment from this fit to any conditional root on the panel, partitioned
as $H=\left(\begin{smallmatrix}B&v\\v^\top&c\end{smallmatrix}\right)$,
and write $g=(u,s)$ for the gradient at the midpoint fit. Eliminating
the nuisance displacement gives the shape derivative at that root,

$$
s-v^\top B^{-1}u+(c-v^\top B^{-1}v)\Delta\eta .
$$

If the interval evaluation excludes zero, there is no stationary shape
in the panel. This retains the cancellation between scale and shape
when an observation lies very close to an endpoint.

## When scale is held

A feasible uniform interval solves the problem by the mode bound.
Otherwise cover location and shape jointly, omitting location if held.
The sample range contains all free location optima. On each box, bound
each penalty below by combining the smallest residual magnitude with
the smallest prefactor $1+\eta$ and the smallest ratio
$\log(1+\eta q)/(\eta q)$ at that residual. The small-degrees-of-freedom
bound excludes the unbounded shape tail. Use the gradient and curvature
bounds to reject boxes or isolate a local maximum. An exactly symmetric
sample permits reflection of the search and recovery of both maximizers
when the optimum is off centre.

## Reproducing the numerical checks

Run `just quality qgauss` for the symbolic density and multistart check,
`just golden-reference qgauss` for the independent local reference,
and `just dpqr-truth qgauss` to regenerate the probability table.
The [C++ tests](../../../univariateML-cpp/include/cppunivariate/distributions/qgauss/test.cpp)
exercise all eight hold subsets, the half-mass comparison, a separate
Student peak despite a negative normal score, and the steep bounded
profile with 80 equal probability bins.

The symmetric bounded example uses the following independent calculation
at 60 decimal digits. This checks a stationary point in the symmetric
submodel. The global comparison is tested separately.

```python
import mpmath as mp

mp.mp.dps = 60
x = list(range(1, 12)) + [16]

def ll(sigma, eta):
    h = sigma / mp.sqrt(-eta)
    m = -(1 + eta) / (2 * eta)
    return 2 * (m * sum(mp.log1p(-(v/h)**2) for v in x)
                - len(x) * mp.log(h * mp.beta(mp.mpf('.5'), m + 1)))

s, e = mp.findroot(lambda s, e: (mp.diff(lambda t: ll(t, e), s),
                                  mp.diff(lambda t: ll(s, t), e)),
                   (mp.mpf('10.66'), mp.mpf('-.366')))
print(*(mp.nstr(v, 20) for v in (s, e, ll(s, e))))
```

The estimates are $\sigma=10.662230167564368322$ and
$\eta=-0.36615529384218405686$, with log likelihood
$-82.991649178300308175$.
