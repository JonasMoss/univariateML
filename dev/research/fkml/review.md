# FKML proof checks and scope limits

[Issue #114](https://github.com/JonasMoss/univariateML/issues/114).
This is a second examination of the written arguments. The held-center
likelihood comparison below is independent of the mixed-rate derivation.
The numerical checks exercise explicit examples and do not prove the
general statements. None of these checks certifies the numerical fitter.

## Conditional uniqueness

In the [dimension argument](subsets.md), a support contact does not allow
ordinary score differentiation in the data point at contact. It does
fix that level to one of at most four endpoint values for a fixed pair
of parameter vectors. Even if other levels are at contact, varying a
strictly interior level with the parameter vectors held fixed preserves
all those other factors. Thus those levels have the required isolated
score equalities.

To spell out the incidence step, intersect the set of maximizing pairs
and samples with the open differentiability cells of the optimized
value. Take the union over the finitely many cells. This is a definable
set, and its fiber over any distinct pair other than two uniforms is
finite. Its sample projection **covers** those open cells, so none can
exist above pair dimension $2d$. There is no need to select continuous
maximizing parameters. The result for nine levels with four free
coordinates is conditional on attainment. The threshold is sufficient.
It does not say all fits with at least nine distinct levels exist, nor
that eight levels can exhibit nonuniqueness on a positive-measure set.

Here are tests of stronger readings.

* Nine copies of zero and one copy each of $1,\ldots,8$ give nine
  distinct levels but unbounded all-free likelihood. Collapse at zero
  with $a=b=-1$ has exponent $8-9=-1$.
* With scale one and just the observation zero, set $\mu=1,a=1$.
  The left contact has density $1/2$ for **every** $b$ in the fitted
  square. A feasible uniform can tie a nonuniform at a single level.
* With scale one, location and both shapes free, any seven distinct
  levels strictly inside $(-1/2,1/2)$ give an interval of uniform
  winners. This is an open set, so the interval exception in the
  seven-level result is essential.
* On the unrestricted shape domain, $(1,1)$ and $(2,2)$ with respective
  scales one and two give identical uniforms. The divergent-power
  argument that separates nonconstant derivatives uses the fitted
  square explicitly.

## Collapse with the center held

For sample $(-1,0)$, $(a,b)=(-1,1)$ and scale $s$, the quantile is
$1+u-1/u$ before location and scale, and $g=u^2/(1+u^2)$.
As $s\downarrow0$, the likelihood tends to $(5-\sqrt5)/10$ at
$\mu=0$, but to $1/2$ along $\mu=-s$, which puts the tied level at
the upper endpoint. Thus the two critical ceilings cannot be
interchanged. The held-center argument in [subsets.md](subsets.md)
also simplifies the optimization of a free unoccupied side to the
single value one. The path check at $s=10^{-9}$ gives 0.2763932017
and 0.5000000000.

## Estimator laws

The [asymptotic argument](asymptotics.md) uses affine endpoint rows
after multiplying displacements by $P=\sigma_0/\sigma$. Direct
substitution of original physical endpoints checks 840 identities in
rational arithmetic, varying the free subset over all 15 possibilities
and the two true shapes over a seven-value grid. These are algebra
tests only. In particular the two rows can become dependent. With
location alone free and two unequal fast shapes, the displacements
are opposite in physical units and only the faster rate contributes
to the limiting likelihood. Maximizing two independent endpoint
processes in this case would violate the exact constraint.

Pointwise normalization need not approximate a shape near one well.
Take $b=1$, $0<a<1$, $p=1/n$ and unit scale. The left gap divided
by $p^a/a$ is exactly $1+a n^{a-1}$. At $a=0.99,n=10^6$ it is
1.862254. Along $a_n=1-1/\log n$ the ratio tends to $1+1/e$.
This counterexample to uniformity of the leading edge expansion
leaves the fixed-truth claims intact. No interchange of a limit in
shape with a limit in sample size is justified here.

## Uniform truth

See the [direct held-location proof](contact.md#direct-test-of-uniform-selection-at-held-location).
It compares a single asymmetric candidate with the **best** centered
uniform. It also distinguishes a root-$n$ projection onto zero from
a shape that actually equals one. With location held and scale free,
the exact uniform probability tends to zero with both shapes free,
one half with one free shape and one with neither. With both location
and scale free the analogous limits are about 0.13844, one half and
one. At held scale a feasible uniform always wins on these iid samples.
For held location and free scale and shapes, only one quarter of
samples asymptotically select the left shape exactly at one, another
quarter select only the right, and half select neither. This last
split also uses the local derivative argument in the contact note.

The executable uses 400 independent uniform samples at each size,
seed 114. It reflects the longer side to the left and computes the
candidate log likelihood by 53 bisections in probability coordinates.
The last column compares gain with $n|m_L-m_R|/2$.

| Sample size | Strict improvements | Median absolute error |
|---:|---:|---:|
| 64 | 398/400 | 0.060966 |
| 512 | 400/400 | 0.019008 |
| 4096 | 400/400 | 0.006244 |

An improvement excludes exact uniform for that sample, subject to
floating-point error. A failed challenge says nothing about global
optimality. The [score simulation](corner_check.py) for free location
and scale addresses the Gaussian quadrant only. It does not measure
the finite-sample global selection probability.

## Reproduce

From the repository root, with NumPy installed, run

```sh
OPENBLAS_NUM_THREADS=1 OMP_NUM_THREADS=1 nice -n 10 python3 dev/research/fkml/review.py
```
