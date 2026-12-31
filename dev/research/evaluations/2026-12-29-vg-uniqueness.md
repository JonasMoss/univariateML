# Generic uniqueness of variance-gamma fits

For [#151](https://github.com/JonasMoss/univariateML/issues/151).
Use the [finite-sample criteria](2026-12-29-vg-location.md) with
$p=\lambda>0$, $\alpha>|\beta|$, $r=\alpha-\beta$, $s=\alpha+\beta$,
$y=x-\mu$. This note addresses uniqueness **if a positive finite
maximum exists**, for almost every real sample at preassigned holds.
It makes no assertion about equality with an excluded face.

* For **held location**, with $j$ free coordinates, almost every
  sample with $n>2j$ has at most one finite maximizer.
* For **free location and held $p>1$**, the same conclusion holds.
  For $1/2<p<1$ use the earlier
  [knot comparison](2026-12-29-vg-location.md#almost-everywhere-uniqueness).
  It gives generic uniqueness from three distinct levels when one
  or both rates are held. With neither rate held the likelihood
  diverges at an extreme. With index free or at most one half it
  already diverges at a knot.
* For **free location and held $p=1$**, fixed rates give the empirical
  $r/(r+s)$ quantile set, and a free $\alpha$ with $\beta=0$ held
  gives the median set with its fitted rate. In the other rate fits
  there is generic uniqueness for $n\ge3$.

These bounds leave special samples and some small sizes outside the
claim. They do not replace the stronger direct results for individual
conditional fits. In particular the sample size seven suffices for
all the stated generic cases, retaining the specified intervals.

## Using equality of observation scores

Apply the [compact maximum argument](2026-12-29-sas-geometry.md#generic-uniqueness-for-larger-samples).
Under held location work away from observations equal to that location,
a null exception. For free location and $p>1$ the density is positive
and continuously differentiable through the knot. This follows from
the [central expansion](2026-12-29-vg-location.md#distances-between-nearby-laws):
the radial derivative tends to zero even when the second derivative
is singular. The observation derivatives are locally bounded uniformly
on compact parameter sets. Thus outside one null set two finite
optimizers would have the same observation score $D(x)=\partial_x\log f(x)$
at every observation.

Partition the line at the two locations. Off these knots each
difference is real analytic. Whenever the difference is not identically
zero on any of these intervals, its roots have finite multiplicities.
On a stratum of given multiplicities, use the implicit function
theorem on the derivative one order below each multiplicity. If an
observation is itself a knot, impose $x_i=\mu$ or $x_i=\mu'$ directly
instead. The samples are then covered by countably many images of
smooth graphs over pairs of parameters of dimension at most $2j$.
They have measure zero for $n>2j$. The remaining question is whether
an entire interval can have identical observation scores at distinct
parameters.

## Exterior intervals

On the right of both locations the Bessel expansion gives
$$
 D(x)=-r+(p-1)\left(\frac1y-\frac{p}{2\alpha y^2}
                           +\frac{p}{2\alpha^2 y^3}\right)+O(y^{-4}).
$$
Indeed the first two corrections to the radial Bessel factor after
the main exponential and power are $a/(2\alpha y)$ and
$a(a-2)/(8\alpha^2 y^2)$, $a=p(p-1)$. Expand their logarithm and
differentiate. Equality on any open subinterval gives equality up
to infinity, so $r,p$ agree. For $p\ne1$, after removing the
constant and dividing by $p-1$, the coefficients of $1/x^2$ and
$1/x^3$ are
$$
 b=\mu-p/(2\alpha),\qquad b^2+p(2-p)/(4\alpha^2).
$$
With held location the first recovers $\alpha$. With free location
the two recover $\alpha,\mu$ unless $p=2$. Reflection gives the
same conclusion on the left.

For held location and $p=1$ identical scores on the right only give
$r=r'$. If one rate coordinate is held, this suffices. Otherwise
a tied sample would have to lie entirely to the right, since the
distinct $s$ values give different positive scores on the left.
But on such a sample increasing $s$ at fixed $r$ strictly improves
the normalizing constant $rs/(r+s)$. Thus there is no such maximizing
pair, including when $p$ is estimated. The same argument covers the
opposite side.

## The exceptional shape two

With $p=2$ and free location the right score alone really can
coincide. Fix its recovered $r$ and $b=\mu-1/\alpha$. At $x\ge\mu$
the density and score are
$$
 f(x)=\frac{r^2}{4}(2-r/\alpha)^2 e^{r/\alpha}
          (x-b)e^{-r(x-b)},\qquad D(x)=-r+\frac1{x-b}.
$$
The density follows by convolving the two gamma densities of shape
two. At $x<\mu$ the score instead equals
$$
 -r+2\alpha-\frac{\alpha}{2-\alpha(x-b)}.
$$
For fixed $x,r,b$ this increases strictly with $\alpha$ until
$x\ge\mu$ (if that ever occurs), then stays constant. Its derivative
on the increasing part is $2-2/(2-\alpha(x-b))^2>0$. Therefore
two distinct fits with this same right score can agree at all data
only if all are in the common closed right half-line. There the
likelihoods differ strictly, since $(2-w)^2e^w$ decreases strictly
for $0<w=r/\alpha<2$. Reflection again handles the left side.

## Between the two locations

Here the index is held above one. The radial factor
$|y|^{p-1/2}K_{p-1/2}(\alpha |y|)$ satisfies
$h''-2(p-1)h'/y-\alpha^2 h=0$ by the modified Bessel equation.
Consequently
$$
 D'=\alpha^2-(D-\beta)^2+2(p-1)(D-\beta)/(x-\mu).
$$
If the two scores agree on the middle interval, subtract these
equations. The coefficient on $D$ is a nonzero rational function
because of the distinct poles. Thus the common score is rational
there. The same rational expression agrees with one score on its
whole right half-line and the other on its whole left half-line:
multiply through by its denominator and use analytic continuation
on each connected half-line. In particular it has finite limits at
both infinities, strictly negative on the right and strictly positive
on the left. A rational function cannot have two different finite
limits there. This exhausts the interval exceptions.

## Asymmetric Laplace

For $p=1$, up to the factor $n$ the objective is
$$
 \log\{rs/(r+s)\}-\alpha\overline{|x-\mu|}
                 +\beta(\bar x-\mu).
$$
At fixed location the log normalizer is strictly concave in the two
rates by its negative covariance Hessian (the two positive parts are
linearly independent modulo constants). The maximizing rates at
each knot, if finite, are unique and vary smoothly locally. With
both free an extreme knot has no finite rate optimum by the
one-sided argument above. On open intervals between knots the
profile is convex as a supremum of affine functions. A finite global
optimum there would require its chosen affine function to be
constant on the interval and optimal at both knots.

For fixed rates, maximizing the piecewise linear function gives
the specified quantile. For $\alpha$ free with held $\beta=0$ the
median set wins at every rate, and the rate is the inverse mean
absolute deviation there. Otherwise consider a tie of two optimized
knots $x_j<x_k$ on the distinct ordered data cell. Outside a null
set their derivatives in the data must agree. This follows from
differentiability almost everywhere of the maximum of the two
smooth profiled heights in neighborhoods where their optima exist.
Use a countable subcover. At a data point strictly between the knots
the derivatives have opposite signs. Thus tied knots would have to
be adjacent.

For $n\ge3$ there is at least one observation outside those two.
On their common left this forces $s=s'$, and on their common right
$r=r'$. With both rates free neither knot can be extreme, so both
equalities hold. With only one rate coordinate free either equality
already forces equal coefficients. A free $\beta$ now contradicts
its score equation since $\bar x-\mu$ differs between the two knots.
With only $\alpha$ free, equality of its score requires equal mean
absolute deviations. The nonzero held tilt then makes the two
heights different. This excludes a tie and hence an interior
plateau outside the specified cases.

## Check and scope

The [companion calculation](2026-12-29-vg-location.py) compares
the shape-two alias at fixed $r,b$ against the original Bessel
density and its differentiated log. This tests the exceptional
algebraic case. The null-set argument is a written proof awaiting
independent review. Exhaustive small-sample classification and
a numerical certificate for arbitrary fits remain outside this
result under [#151](https://github.com/JonasMoss/univariateML/issues/151).
