# Held-scale Student profiles

[Issue #162](https://github.com/JonasMoss/univariateML/issues/162)
concerns the free location and shape search in [lst](../../../univariateML-cpp/include/cppunivariate/distributions/lst/mle.hpp)
and [std](../../../univariateML-cpp/include/cppunivariate/distributions/std/mle.hpp).
The frozen samples have 500 observations each. Both fits spend most of
their time nominating a location at each proposed shape.

## Bound for the numerical search

At fixed $\nu$ let $s$ be the ordinary scale, either the held $\sigma$
or $\mathrm{sd}\sqrt{(\nu-2)/\nu}$ for held standard deviation. The
log density at an observation is

$$
 L_i(m)=c(\nu)-\log s-\frac{\nu+1}{2}
 \log\left(1+\frac{(x_i-m)^2}{\nu s^2}\right),
$$

where $c(\nu)$ is the unit-scale log density at zero. The penalty
increases with distance. For an interval $B=[a,b]$, write $p_i$ for
$x_i$ clamped to $B$. For every $m$ in $B$,

$$
 \sum_i L_i(m) \le \sum_i L_i(p_i).
$$

The right side allows a separate location for each observation.
A singleton interval recovers the ordinary point evaluation.

For a block of grid indices $i$ through $j$, take $a$ at $i-1$ and $b$
at $j+1$, clipping indices at the endpoints. Every golden-section
refinement started in the block stays in this interval. If the upper
bound loses to an evaluated midpoint, neither a grid point in the block
nor its refinement can win. Otherwise bisect the block, retaining the
midpoint in one child. Blocks of at most four surviving candidates go
directly to the original comparisons. The search keeps the original
indices, neighbors and traversal order. A skipped candidate may still
be evaluated as a neighbor of a surviving one. In particular the search
does not join disconnected pieces into a new refinement bracket.

The numerical comparison skips only when $U+E<V$, with $U$ the block
bound, $V$ the best midpoint so far, and

$$
 E=256\,\epsilon\,n\big(1+n(|\log s|+|c|)+|U|+|V|\big).
$$

Here $\epsilon$ is the binary64 machine epsilon. The common term
accounts for cancellation against the nonnegative penalties, whose
sum is bounded by $n(|\log s|+|c|)+|\ell|$ for either evaluation.
This is a practical allowance for the two sequential sums. The bound
is exact in real arithmetic. The implementation retains the original
scale reconstruction, term grouping and observation order. It keeps
uncertain comparisons and uses the full grid when the squared
standardized range overflows. The log-distance fallback is now
evaluated only when needed.

The solver budgets, face comparisons, coefficient refinement and
[global certificate](../../../univariateML-cpp/include/cppunivariate/distributions/lst/held_profile_certificate.hpp)
are unchanged. The latter works in the actual held coordinates,
including the shrinking ordinary scale as $\nu$ approaches two in `std`.
The golden held-sd estimate remains uncertified. The held-$\sigma$
estimate remains certified.

## Reproduction

The baseline `c5ec36236` has the same Student headers as the census
revision `bde100374`. The fitter change ends at `bbd05292f`.
The [driver](2026-12-29-student-held.cpp) records the full public
outcome, candidate intervals, limits and multiple maximizing points.
Default controls are `tol=1e-10` and `maxit=200`. Mask bits 1, 2 and 4
hold location, scale or standard deviation, and shape respectively.
The other cases specify their controls in the driver.

Run from the repository root. The recorded runs used Linux x86-64,
GCC 14.2, Boost 1.83, Python 3.12 and mpmath 1.3. Set `CPPFLAGS` for
a nonstandard Boost include directory and choose an available CPU.

```sh
e=dev/research/evaluations/2026-12-29-student-held
b=build/student-162/replay
mkdir -p "$b/base"
git archive c5ec36236 univariateML-cpp/include | tar -x -C "$b/base"
for version in old new; do
  include=univariateML-cpp/include
  if [ "$version" = old ]; then include="$b/base/$include"; fi
  for mode in native narrow; do
    flags=""
    if [ "$mode" = narrow ]; then
      flags="-DBOOST_MATH_NO_LONG_DOUBLE_MATH_FUNCTIONS -DCPPUNIV_NO_INT128"
    fi
    g++ -O2 -std=c++17 -I"$include" -IunivariateML-cpp/tests $CPPFLAGS $flags "$e.cpp" -o "$b/$version-$mode"
  done
done
for fit in new-native old-native old-narrow new-narrow; do
  taskset -c 4 "$b/$fit" > "$b/$fit.tsv"
done
python3 "$e.py" "$b"
```

The [checker](2026-12-29-student-held.py) defaults to the archived
files when called without a directory. It compares all non-timing columns
at 17 significant digits within each build. It independently solves
both held-scale score systems with 50-digit arithmetic, checks the
golden coefficients at the requested tolerance, and evaluates reported
log likelihoods to an absolute tolerance of $10^{-9}$. It checks
candidate likelihoods against their own intervals and both members
of the symmetric two-point solution. A stationary root comparison alone
cannot establish global optimality.
