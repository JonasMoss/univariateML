# Binary64 residual certificates

[AVX-512 optimization and paired timings](speed64.md) follow this scalar pilot.

[Native header](profile64.hpp) · [Checks and fallback](check64.py) ·
[Profile mathematics](../profiles.md) · [Rounding contract](../README.md)

This is a C++17 experiment for issues #94 and #97. It accepts finite
binary64 observations with both Weibull or Gumbel coefficients free, or
both Fréchet shape and scale free at a fixed binary64 threshold. The
threshold defaults to zero. It computes no likelihood value. The package
fitters and their accuracy contract are unchanged.

Call `profile64::fit(data, family, mu)` with a cppunivariate span and a
`profile32::Family`. The returned status uses the same enum as the binary32
pilot. Only on Certified are `first.hi` and `second.hi` the rounded pair
in the public order (Gumbel location and scale, otherwise shape and scale).
Each center is the exact sum of its two parts with the corresponding
absolute radius. Unresolved carries no rounding promise. The optional
Python driver retries that status at higher precision. Invalid data and
unbounded likelihood are separate outcomes.

## Why a correction is needed

A binary64 proposal alone need not be inside the correct rounding cell.
Use ordinary Newton iteration solely to choose a positive binary64 probe s.
Recompute the moments with double-double arithmetic. In the distance
notation of the [binary32 analysis](README.md), put $t_i=z_i/s$, and
let u be the true unnormalized scale divided by s. Use weights proportional
to $\exp(-t_i/u)$, with sum W before normalization, weighted mean E,
variance V and third central moment C of t. Define

$$
 F(u)=u-\bar t+E,\qquad H(u)=u\log(n/W).
$$

The maximum has $F(u)=0$. The same profile proof as for the interval
oracle applies without normalizing by the sample range. Here H uses
the opposite sign to L in that note. Differentiation gives

$$
 F'=1+V/u^2,\quad F''=C/u^4-2V/u^3,\qquad
 H'=\log(n/W)-E/u,\quad H''=-V/u^3.
$$

Evaluate everything at 1. A single reduction of t, weights and their first
two moments gives the correction $c=-F(1)/F'(1)$. Since $F'\ge1$,
$|u-1|\le |F(1)|$. Let R bound this residual and T bound the maximum t
with $T\ge1$. Require $R<10^{-8}$. Then $V\le T^2/4$, $|C|\le TV$,
and Taylor's theorem bounds $|u-1-c|$ by $T^3 R^2$ with room to spare.
The error in $H(1)+H'(1)c$ is at most $T^2R^2+17|u-1-c|$, since
$H'$ is a relative entropy bounded by $\log n<17$.
Thus both corrected coordinates have second-order truncation error.
There is no dependence on the accuracy of the proposal's library exp.

## Arithmetic assumptions and hand bounds

This analysis is separate from the Lean proof of the initial residual
inequality. The double-double kernels and error budget have not been
formally verified. Use nearest-even IEEE binary64, gradual underflow,
no reassociation or implicit contraction, correctly rounded operations,
explicit fused multiply-add, and exact normal power-of-two rescaling.
The header rejects fast math, non-nearest rounding, and SSE flush modes.

* Cap n at 2²⁴ and require each nonzero input and threshold magnitude
  between 2⁻²⁰⁰ and 2²⁰⁰. Nonzero sample gaps are at least 2⁻²⁵².
  TwoSum keeps both parts of differences, including the Fréchet anchor.
  The logarithm uses the original gap in its numerator. Positive gap/base
  ratios are between 2⁻⁴⁵³ and 2⁴⁵³. Require s between 2⁻¹²⁰ and 2²²⁰
  and computed maximum distance at most 255s. Thus t is below 256,
  and nonzero t exceeds 2⁻⁶⁷⁵. No relevant leading term overflows.
  Tiny squares or higher powers can underflow. An absolute underflow error
  below 2⁻¹⁰²² in these terms is negligible even relative to the smallest
  retained t. All exponential evaluations have absolute argument below 300.
* Write $p=2^{-53}$. TwoSum is an error-free decomposition and each
  renormalized low part has magnitude at most p times its high part.
  In a sum the high-part residual is exact and the two low-part additions
  cost less than $8p^2(|a|+|b|)$ in absolute error. In a product FMA
  recovers the high product residual. Rounding the cross products and
  adding them to it, plus the omitted low product, costs below $16p^2$
  relative. For division the high quotient has relative error below 4p.
  The fused remainder and low corrections incur less than $20p^2|a|$
  in numerator error. Using only the high denominator for the correction
  and rounding that correction keeps total relative error below $32p^2$.
  These bounds allow an additive underflow term as above.
* [Generated constants](tables64.hpp) have relative errors below 2⁻¹⁰⁵,
  checked by [Arb at 256 bits](tables64.py). For a gap/base ratio up to
  0.003, evaluate twice atanh of gap/(2 base + gap). Otherwise normalize
  1 + gap/base into [1,2] and select the nearest multiple of 1/128.
  A half-grid ambiguity in the high part is harmless. For a grid center
  c and normalized m, $|q|=|(m-c)/(m+c)|<0.002$. Twice atanh through
  degree nine has absolute tail below $2|q|^{11}/(11(1-q^2))$.
  The binary64 tail polynomial starting at degree five contributes less
  than $10^{-16}|q|^5$ (the 1/5 coefficient error and the final addition
  dominate, with the inner errors multiplied by q squared). For small increments these errors scale
  with the increment. In the grid branch, forming the ratio, subtracting
  c, dividing by m+c and evaluating the linear term cost below
  $6\cdot10^{-30}$ absolute, with the other DD operations bounded by
  $100p^2$ times the reduced log magnitude plus the magnitudes of the
  log constants. The grid branch has full log above 0.00299,
  with each reconstruction term nonnegative except possibly the series.
  Allow **4e−27 relative** for distances, including cancellation.
* Exponentials use a multiple of log(2)/128 and a table of 128 powers.
  The remainder r has magnitude below 0.00271. Its reduction error is
  below 3e−28 by the operation bounds. Degree eight has Taylor tail
  below $e^{|r|}|r|^9/9!$. The binary64 polynomial starting at degree
  four contributes below $10^{-16}|r|^4$. Including DD operations,
  table multiplication and scaling, allow **1e−26 relative**.
* **Moments.** Input transformation, reciprocal and product cost at most
  5e−27 relative in t. The weight perturbation is therefore bounded by
  $(6t+11)10^{-27}$ relative, including the exponential kernel. The
  reduction depth is at most 16 leaf operations plus 20 tree levels.
  Each positive reduction adds less than 1e−29 relative. Avoid multiplying
  the worst weight error by the largest t twice. Under the exact weights
  $P(t>y)\le\min(1,n\exp(-y))$ since at least one t is zero. Integrating
  gives $E\le\log n+1<18$ and $E[t^2]\le(\log n)^2+2\log n+2<313$.
  In fact $E\le\log n<17$ by nonnegative relative entropy. Thus the W
  error is below 1.15e−25 relative. The weighted first-moment numerator
  error divided by true W is at most $(6\cdot313+18\cdot17)10^{-27}$.
  Including denominator error gives absolute E error below 4.3e−24.
  Mean t costs below 1.4e−24 absolute. The DD residual error is below
  6e−24, and using just its high part is covered by
  $R=1.001|F_{hi}|+10^{-23}$. The second moment uses t below 256 and
  relative errors below 2e−24 for individual terms, apart from negligible
  underflow. The absolute slope error is below 1e−18. Multiplication by
  R below 1e−8 makes its effect on the Newton correction below 2e−26.
* **Reconstruction.** Use T = 1 + computed maximum distance divided by
  s. The added unit covers the distance and division errors. The code
  bounds the error of the corrected scale ratio by
  $d_u=2T^3R^2+10^{-23}$. The computed log(n/W) has absolute error
  below 3e−25 from the W bound, the subtraction and log evaluation.
  Allow $d_L=s(18d_u+T^2R^2+10^{-23})$ for the location correction,
  including the errors in H and its derivative. The slack covers rounding
  in the radius computations. The Gumbel sum includes another 1e−26
  times the anchor magnitude for cancellation. Otherwise propagate the
  errors through reciprocal and exponential with factor 1.1 when both
  errors are below 0.01 and the absolute exponent is below 299. Add
  1e−25 relative for exponential evaluation and product.
* **Rounding.** Require each high magnitude in [2⁻⁸⁰⁰, 2⁸⁰⁰]. Half
  gaps to the adjacent binary64 values are then exact. Compare the low
  part plus and minus the radius directly against these signed cuts.
  Both comparisons must be strict. Rounding an endpoint onto an exactly
  representable cut can cause a deferral, never a strict crossing.
  No deduction about exact midpoint impossibility is needed.

## Replay and performance

From this directory with python-flint 0.9.0, GCC and the package's Boost
headers available, use the commands below. Set BOOST_INCLUDE to the directory
containing boost/ if needed. The optional architecture flag permits
hardware FMA. The executable also accepts the original binary32 commands.

```sh
python3 tables64.py
sh build.sh /tmp/cr64 -march=native -DPROFILE64_SCALAR
python3 check64.py /tmp/cr64 2> /tmp/deferred64.jsonl
taskset -c 1 nice -n 10 /tmp/cr64 binary64 bench
```

The check prints every deferral as a replayable input on standard error.
The Python function `check64.fit64("frechet", [1., 2.], mu=-1.)` uses
/tmp/cr64 by default. It retries unresolved pairs with Arb starting at
192 bits, retaining any range or budget failure. The header has no
multiprecision dependency. The driver incurs process startup overhead.

| Family | Ordinary native | Large native | Stress native | Arb certified | Out of range |
|---|---:|---:|---:|---:|---:|
| Weibull | 400/400 | 2/2 | 63/87 | 24 | 0 |
| Gumbel | 400/400 | 2/2 | 63/89 | 26 | 0 |
| Fixed-threshold Fréchet | 400/400 | 2/2 | 65/91 | 24 | 2 |

Seed 9464 generated Gaussian and shifted lognormal observations at sizes
3, 10, 32 and 100. The large samples have 1,000 and 10,000 observations.
The stress samples include repeated extremes, adjacent values, cancellation
and very wide powers of two. Of 76 deferrals, 75 exceeded the input
magnitude limits. The remaining Gumbel fit had location near zero.
The native method matched both Arb output words and contained the Arb
intervals on all 1,397 certified pairs. Every native result certified on
reversed inputs also matched the same reference. Exact cell comparisons excluded
5,588 neighbouring proposals. Separately, 4,768 paired log and exponential
kernel checks exercised table transitions and random arguments. The
smallest positive subnormal is outside the kernel contract. A direct
log-increment test there underflowed. The public entry point routes it
to Arb, covered by a separate Fréchet regression.

These comparisons exercise the arithmetic. Both implementations share
the real profile argument. This sample does not establish a universal
certification rate or prove the implementation.

Median microseconds per fit on an Intel Xeon Platinum 8573C, GCC 14.2,
Boost 1.83, one CPU. The [benchmark](bench.cpp) uses seven batches on
one uniform sample per size (seed 94), 100000/n calls per batch for
each new method and 10000/n for the current package. All timed native
calls certified. Timings exclude the Python driver and fallback.

| Family | n | Ordinary Newton | With certificate | Ratio | Package |
|---|---:|---:|---:|---:|---:|
| Weibull | 10 | 1.204 | 4.557 | 3.78× | 161.137 |
| Gumbel | 10 | 1.119 | 3.498 | 3.13× | 117.267 |
| Fréchet | 10 | 1.352 | 4.530 | 3.35× | 40.578 |
| Weibull | 1,000 | 77.254 | 366.698 | 4.75× | 15748.475 |
| Gumbel | 1,000 | 88.860 | 258.101 | 2.90× | 14661.384 |
| Fréchet | 1,000 | 122.064 | 385.239 | 3.16× | 3311.356 |
| Weibull | 10,000 | 864.078 | 3938.858 | 4.56× | 160779.099 |
| Gumbel | 10,000 | 846.392 | 2803.258 | 3.31× | 142252.320 |
| Fréchet | 10,000 | 1268.281 | 4086.298 | 3.22× | 39254.985 |

Ratios compare with the same Newton routine using ordinary library
transforms and reconstruction. The existing package column includes
the log likelihood, a different solving algorithm and a relative tolerance
of 1e−10. It does not isolate the cost of rounding. Timing noise on shared
hardware and the absence of fallback costs limit these results.
