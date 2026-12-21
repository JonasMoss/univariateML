# Binary32 profile experiment

[Issue 94](https://github.com/JonasMoss/univariateML/issues/94) ·
[Header](profile32.hpp) · [Arbitrary-precision comparison](../profiles.md)

This is a C++17 research implementation for binary32 observations and
coefficients. Gumbel returns location and scale, Weibull shape and scale,
and Fréchet shape and scale at a held binary32 threshold. The threshold
defaults to zero. The header has no multiprecision dependency. Include
the project's C++ headers for the sample span.

Only use a pair when the status is Certified. Check in_domain separately
before using it as a model. A real positive scale can round to zero.
Unresolved requests refinement. Invalid and Unbounded are statistical
outcomes. Proposal is for benchmarking only. No log likelihood is returned.

## Arithmetic argument

The following is a hand analysis. The code and constants have no
machine-checked proof. Assume ordinary binary64 intermediate arithmetic,
round to nearest even, correctly rounded arithmetic and conversions,
gradual underflow, no reassociation or contraction, and exact power-of-two
scaling in range. The build disables fast math and contraction. The header
rejects unsupported rounding modes and checks the SSE denormal flags on
x86. Use at most 2²⁴ observations. Binary32 differences and ratios of
positive differences fit comfortably within binary64's normal exponent
range. All nonzero distances exceed 10⁻⁸⁵. A probe must lie between 10⁻¹¹⁰
and 10⁴⁰. Terms dropped by the exponential cutoff are bounded below.
Intermediate underflow in high powers of a tiny log argument contributes
less than 10⁻²⁹⁰ in absolute polynomial error, immaterial to these bounds.

Use the [same distances](../profiles.md#normalization) **without dividing
by D**. Let z denote a distance, a the anchor (minimum for Gumbel, maximum
for Weibull, minimum excess for Fréchet), and s the unnormalized scale
probe. Write W for the sum of exp(−z/s), E for the corresponding weighted
mean of z, and M for its ordinary mean. Set

$$
F(s)=s-M+E,\qquad L(s)=s\log(n/W).
$$

The Gumbel pair is $(a+L,s)$ at the root. The other pairs are
$(1/s,a\exp(\pm L))$, with minus for Weibull. Since
$F'=1+\operatorname{Var}_w(z)/s^2\ge1$, the root is within $|F(s)|$ of
the probe. Also $L'=\log(n/W)-E/s$ is the relative entropy of the weights
against the uniform law, in $[0,\log n]$. These bounds hold globally.
No accuracy assumption on Newton iteration or its library exp enters the
certificate. The verifier recomputes all three sums in one pass.

### Error budget

Let $u=2^{-53}$ and $\gamma_j=ju/(1-ju)$. Bounds below are rounded up.
The symbols used in the implemented radii denote computed quantities.

1. **Distance.** In the log1p arguments, subtraction of observations,
   subtraction of a threshold and division give relative error at most
   $\gamma_3$. Log1p has relative condition number at most one on the
   nonnegative half-line. Zero distance stays exact. For a small argument
   x use $z=x/(2+x)$ directly. Otherwise write the rounded $1+x=2^k m$
   with m between 0.70710 and 1.41422 and form $z=(m-1)/(m+1)$.
   The subtraction is exact by Sterbenz. In both branches $|z|<0.172$.
   Evaluate $2z\sum_{j=0}^{10}z^{2j}/(2j+1)$. The relative tail is below
   $0.172^{22}/(23(1-0.172^2))$. For the reduced logarithm, rounding z
   costs at most $\gamma_2$ amplified by less than 1.04. The squared
   argument contributes at most ten more roundings per term and Horner,
   coefficients and final product at most 22. All terms in the inner sum
   are positive. Thus 40u covers reduced evaluation. For k positive the
   reduced log magnitude is at most the full log, and k log 2 at most
   twice the full log. For k zero on the reduced branch the full log is
   above 0.33. The initial addition then costs at most 4u relative.
   Including reconstruction and initial ratios, use **1.4e−14 relative**
   for distances. Gumbel differences need only u.
2. **Exponentials.** For $|x|\le200$, reduction by the nearest multiple
   of the stored log 2 leaves $|r|<0.347$. The absolute reduction error
   is below 5e−14 from the rounded constant, product and subtraction.
   The degree-14 Taylor tail is bounded by
   $\exp(0.347)0.347^{15}/15!$. Coefficient and Horner error is at most
   $\gamma_{30}\exp(0.347)$ in absolute value. Scaling by a power of two
   is exact here. Use **1e−13 relative** for this exponential kernel.
   For weights with computed z/s at most 64, distance and division errors
   perturb the exponent by less than 9.1e−13. For discarded weights each
   true weight is below 2e−28. Their total is below 4e−21 and their first
   moment below 4e−21 M, with W at least one.
3. **Sums and residual.** The recursive tree has at most 20 splits plus
   16 leaf additions. Nonnegative sums cost at most $\gamma_{36}$.
   Including products and divisions, the mean error is below 2.2e−14 M,
   W error below 1.1e−12 W, and weighted mean error below
   2.3e−12 E + 5e−21 M. Allowing for residual cancellation, conversions
   to computed bounds and rounding the radius itself, use
   $d_s=|s-M+E|+4\cdot10^{-14}(s+M)+2.6\cdot10^{-12}E$.
4. **Location.** Evaluate log(n/W) as log1p((n−W)/W). The W perturbation
   costs less than 1.11e−12 absolute in the log. Kernel, ratio and product
   errors cost less than 3e−13 more since log n is below 17. Propagate
   $d_L=(1+\widehat{\log n})d_s+1.8\cdot10^{-12}s$.
   The spare unit covers errors in the Lipschitz constant and radius.
   For Gumbel the minimum is exact. Add 1e−15 times the absolute computed
   location for the final addition.
5. **Public coefficients.** Require $d_s/s<0.01$. For positive-data
   families also require $d_L<0.01$ and computed L at most 200.
   The factors $1/(1-d_s/s)$ and $(\exp(d_L)-1)/d_L$ are below 1.02
   (use the continuous limit at zero). Add 1e−15 relative to the reciprocal
   and 2e−13 relative to the exponential product for kernel, anchor and
   arithmetic errors. Move each binary64 endpoint one step outward, then
   require both finite binary32 conversions to agree, including zero sign.
   If an endpoint exceeds maximum finite binary32, defer to the oracle.

## Reproduce

Run here with GCC, Boost headers, python-flint 0.9.0 and mpmath 1.3.0.
Set BOOST_INCLUDE to the directory containing boost/ if outside /usr/include.

```sh
sh build.sh /tmp/profile32
python3 check.py /tmp/profile32
nice -n 10 /tmp/profile32 bench
```

The [driver](check.py) accepts a path to the executable. Its fit32 function
requires exactly representable inputs and invokes Arb on unresolved native
pairs. It compares exact rational enclosure endpoints to binary32 midpoints
by integer search, avoiding a second rounding through binary64. The native
header alone reports unresolved. The Python driver includes process overhead
and serves as a research reference.

## Pilot results

On CPython 3.12.14, seed 9401, all **1,400** native certificates agreed
with the Arb comparison for both words. Each native center ± radius
contained the corresponding Arb enclosure, checked by rational arithmetic.
The two procedures share the same likelihood reduction. See the
[separate joint-score comparisons](../profiles.md#reproduction-and-observations)
for the Arb method. The bounds above are hand analysis, not inferred from
the agreement counts.

| Family | Ordinary certified natively | Stress certified natively | Higher precision resolved | Outside binary32 range |
|---|---:|---:|---:|---:|
| Weibull | 400/400 | 64/67 | 3 | 0 |
| Gumbel | 399/400 | 68/69 | 2 | 0 |
| Fréchet | 400/400 | 69/71 | 0 | 2 |

Ordinary samples use sizes 3, 10, 32 and 100, with Gaussian or shifted
lognormal data. Stress inputs include repeated extremes, adjacent values,
subnormals, cancellation, large exponent spans and threshold subtraction.
The [seven native deferrals](fallback.jsonl) are replayed separately.
This corpus estimates no universal worst case or production fallback rate.

### Median microseconds per fit

[Benchmark](bench.cpp) on an Intel Xeon Platinum 8573C, one pinned CPU,
GCC 14.2, Boost 1.83 and the flags in build.sh. Seven batches per column
on one seeded uniform sample per size, repeated 100000/n times for the
proposal and native fit and 10000/n times for the package. Input conversion
for the package is outside the timer. Timing excludes process launch, the
Arb fallback and fixture recording. Each timed native fit certified.

| Family | n | Newton proposal | With certificate | Existing package |
|---|---:|---:|---:|---:|
| Weibull | 10 | 1.597 | 2.129 | 145.080 |
| Gumbel | 10 | 0.990 | 1.478 | 128.947 |
| Fréchet | 10 | 1.287 | 1.787 | 41.024 |
| Weibull | 1,000 | 77.085 | 105.188 | 15522.787 |
| Gumbel | 1,000 | 69.972 | 98.573 | 13874.360 |
| Fréchet | 1,000 | 107.876 | 131.171 | 3412.273 |
| Weibull | 10,000 | 879.443 | 1094.835 | 154439.076 |
| Gumbel | 10,000 | 663.260 | 1045.179 | 141694.060 |
| Fréchet | 10,000 | 1140.073 | 1512.862 | 37622.380 |

Use the Newton column to estimate verification overhead. It uses the
same transform and proposal with ordinary reconstruction. The package
column is context only. It calls the existing binary64 fitters at tolerance
1e−10 and iteration limit 100 on the same input values. Those calls include
log likelihood and use different algorithms, including repeated bisection
and extended precision. The native timings cover only the two binary32
coefficients. Small-sample timings are sensitive to load. A production
decision needs more samples, fallback-inclusive throughput and independent
review of the arithmetic assumptions.
