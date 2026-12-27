# Standardized two-piece normal and generalized error fits

[Issue #90](https://github.com/JonasMoss/univariateML/issues/90) ·
[Header](skewged64.hpp) · [Checks](check_skewged64.py) ·
[Moment equations](../../../../univariateML-cpp/include/cppunivariate/distributions/sged/README.md#details)

A separate [Lean check](skew_gamma.md) verifies rounding of the standardized half-GED moment.

`snorm` holds skew $r>0$. `sged` also holds shape $p>0$.
Both fit public mean and SD, either jointly or holding one fixed.
Normal is the case $p=2$. The symmetric case delegates to the
[GED pilot](ged64.md). Lean replays held-SD and joint fits for
shape one and selected cases above one. Held-mean and subunit
asymmetric cases rely on Arb.

## Moving from the mode to the mean

Let $K=\sqrt{\Gamma(3/p)/\Gamma(1/p)}$,
$A=\Gamma(2/p)/\sqrt{\Gamma(1/p)\Gamma(3/p)}$,
$h=A(r-1/r)$ and $D=\sqrt{1+(1-A^2)(r-1/r)^2}$.
Write $w(y)=y/r$ for $y>0$ and $ry$ otherwise. For mode $u$ and
core scale $s$, the public mean and SD are $M=u+hs$ and $S=Ds$.
Up to constants the log likelihood is

$$
-n\log s-(K/s)^p L(u),\qquad L(u)=\sum_i |w(x_i-u)|^p.
$$

With free mean minimize $L$ even when SD is held. With free SD
and positive loss its unique optimum at that mode is
$s=K(pL/n)^{1/p}$. Zero loss permits divergence at vanishing scale.
The pilot encloses the public coefficients before rounding either.

* For $p>1$ the loss is strictly convex. The derivative divided by
  $p$ sums $r^p(u-x)^{p-1}$ on the left of the mode and
  $-r^{-p}(x-u)^{p-1}$ on the right. Bisect within the sample range.
* For $p=1$ the slope on a gap after observation $j$ has sign
  $jr^2-(n-j)$. At equality every point of the closed gap wins.
  The public shift for a joint fit simplifies to $(r-1/r)L/n$.
  For data 1 through 5 with $r=2$, the mode interval is $[1,2]$,
  $L=5$, and the maximizing means are $[2.5,3.5]$ at SD $\sqrt{17}/2$.
  `Multiple` with `interval=true` returns both rounded endpoints in
  `locations`, even if rounding merges them.
* For $0<p<1$ the loss is strictly concave between observations
  and improves towards the sample range from either side. Compare
  all distinct knots and defer if no strict winner can be proved
  for a nonsymmetric skew.

## Holding the public mean

For $p\ge1$ the log likelihood in inverse SD $b$ is strictly concave
by the term $n\log b$ and convexity of the loss of affine residuals.
Unless all observations equal the held mean, both tails lose.
At an SD midpoint $S$, put $d_i=KD(x_i-M)/S$, $z_i=d_i+Kh$.
The sign of optimal SD minus the midpoint equals the sign of

$$
-n+p\sum_i d_i w'(z_i)\operatorname{sign}(z_i)|w(z_i)|^{p-1}.
$$

This is minus the inverse SD score times $b$. An ambiguous side
at a cusp defers. Exact midpoint equality chooses the even word.
A positive SD rounded to zero has `in_domain=false`.

For nonunit skew the pilot can defer above 128 observations or at
4608 bits. Below shape one it defers held-mean fits and limits free
mean to 32 observations. Unsupported cases and unresolved rounding
cells do not produce estimates.

## Checks

From this directory with FLINT 3, GMP and Python mpmath installed

```sh
g++ -std=c++17 -O2 -Wall -Wextra -fno-fast-math -ffp-contract=off \
  check_skewged64.cpp -lflint -lgmp -o /tmp/skewged
python3 check_skewged64.py /tmp/skewged
python3 check_skewged64.py /tmp/skewged --campaign
```

Optimized and UBSan builds matched 104 fixed cases and certified all
240 seeded fits. Controls minimize loss at 320-bit precision and
differentiate the log density with the original GED normalization to
check joint SD. Held-mean checks use both SD cell boundaries.
The interval example above has a separate exact regression check.

### Shape-one Lean replay

With the [Lean environment](../README.md) active, use the same binary.

```sh
python3 sged_laplace.py /tmp/skewged
```

The [driver](sged_laplace.py) converts the input and squared skew to
exact rationals, proposes the two ranks bracketing $n/(1+r^2)$ and
checks the native status and interval flag. Lean verifies the full
optimal interval and both rounded public means. Joint fits also require
a positive optimum width and the rounded public SD. The
[proof](../../../research/arb-exponential-replay.md#shape-one-skew-ged)
allows nearest-even ties. Execution of C++, input conversion and flags
are external. This checker covers finite estimates at shape one with
mean free. It omits collapse, overflow and held-mean fits.

Optimized and UBSan runs each accepted 25 held-SD and 22 joint fits.
Nine had real intervals, including one whose two endpoints both
rounded to the same word. Two seeded means hit opposite midpoint
boundaries. Multiplying the raw loss sum by the skew difference before
division by sample size resolved both previous deferrals. Lean rejected
232 neighboring-word mutations and nine attempts to drop an interval
endpoint.

### Above shape one

With the [Lean environment](../README.md) active, run the following
from this directory after building the native pilot above.

```sh
g++ -std=c++17 -O2 -Wall -Wextra -fno-fast-math -ffp-contract=off \
  check_power_cut.cpp -lflint -lgmp -o /tmp/power90
python3 sged_power.py /tmp/skewged /tmp/power90
python3 sged_power.py /tmp/skewged /tmp/power90 --stress
python3 sged_power.py /tmp/skewged /tmp/power90 --campaign
```

The [driver](sged_power.py) bisects a numerical score to propose three
rational joins. [Lean](../../../lean/UnivariateML/Family/SGEDPowerCheck.lean)
checks the losses directly. Convexity and reflection give a lower bound
on the minimum loss, as detailed in the [proof notes](../../../research/arb-exponential-replay.md#skew-ged-above-shape-one).
Two shifted gamma ratios enclose the public shift and spread. At held SD
the checker recovers total width from spread. Joint replay bounds total
width by checking powers at both ends of a proposed interval. It checks
both public words using the full join and width enclosures.

The driver checks nonconstant samples, positive shape above one and
finite in-domain outputs. It needs nonzero residuals at all three
probes and strict separation of the loss bounds. Near a cut or beyond
the power witness range it can fail to certify a correct output.
The input conversion, skew-to-width-fraction conversion, status flags
and C++ execution are external. Held-mean fits use a different score.

The fixed and stress suites cover ten requests each, including adjacent
observations, repeated levels and shapes one binary64 step from two.
The campaign uses all 160 mean and joint requests in the seeded suite,
80 of them from the standardized skew normal. Across the three suites
Lean accepted 180 outcomes and rejected 270 changed output words and
15 altered probe, spread or width witnesses.
