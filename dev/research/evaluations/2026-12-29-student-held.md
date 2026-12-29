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

## Paired results

Each pair used the same binaries, worker, CPU affinity and frozen
observations. The binaries ran one at a time in the order above while
other builds shared the worker. Absolute times vary with load. The
following are wall seconds for mask 2, with ratios computed before
rounding.

| Build | Held | Baseline | Changed | Speedup | Certified in both |
|---|---|---:|---:|---:|---|
| Native | `std` sd | 31.22 | 1.87 | 16.69× | No |
| Native | `lst` scale | 29.34 | 2.13 | 13.78× | Yes |
| Narrow | `std` sd | 21.23 | 2.21 | 9.60× | No |
| Narrow | `lst` scale | 17.82 | 2.66 | 6.70× | Yes |

The [old native](2026-12-29-student-held-data/old-native.tsv) and
[new native](2026-12-29-student-held-data/new-native.tsv) runs took
63.35 and 7.02 seconds across all 16 golden fits. The corresponding
[old narrow](2026-12-29-student-held-data/old-narrow.tsv) and
[new narrow](2026-12-29-student-held-data/new-narrow.tsv) totals were
41.00 and 8.22 seconds. Each replay also includes 24 stress cases.

### Where time went

I timed mask 2 separately in instrumented copies of the native headers.
A scope timer using `std::clock()` on each entry and exit of
`lst_detail::conditional` includes the grid, all refinements and
likelihood evaluation. Another timer covers `held_profile::certify`.
These scopes do not overlap. I counted each invocation of the old
`ll` or new `envelope` lambda, including midpoint and block evaluations.
The table reports CPU seconds. Other work includes shape selection,
boundary checks, normal comparisons and local accuracy refinement.

| Fit | Conditional calls | Likelihood passes | Conditional | Certificate | Total |
|---|---:|---:|---:|---:|---:|
| `std` before | 111 | 755,288 | 33.759 | 0.00033 | 33.779 |
| `std` after | 111 | 71,229 | 1.726 | 0.00020 | 1.744 |
| `lst` before | 100 | 502,793 | 20.136 | 0.722 | 20.877 |
| `lst` after | 100 | 61,451 | 1.488 | 0.605 | 2.105 |

The certificate spent 13 work units in both `std` runs, stopping
before box exclusion. In both `lst` runs it spent 1,758 units, with
888 box likelihood checks and 837 box score checks. The change
saves full data passes in the numerical nomination. It leaves these
certification costs in place.

### Numerical checks

Both builds matched their respective baselines exactly on all 20
non-timing columns over 40 fits each. The cases include reflection,
separated equal maxima, a normal limit, the Cauchy restriction,
critical collapse at two degrees of freedom, extreme spread, short
budgets and a tolerance too small to represent. The independent
50-digit score roots for mask 2 were

| Fit | Location | Degrees of freedom |
|---|---:|---:|
| `std` | −0.006260315950917735 | 3.977666307023855 |
| `lst` | 0.07455070888521645 | 3.024242709426846 |

Per build, the checker verified 31 reported likelihoods with maximum
absolute error below $9.3\times10^{-12}$ and all 25 candidate
likelihood intervals. The [C++ regression](../../../univariateML-cpp/include/cppunivariate/distributions/lst/test.cpp)
also compares 120 combinations of sample, scale, shape and iteration
limit against the full grid with `LstCost`. It checks the winning
point and likelihood exactly when the search converges and the
iteration failure otherwise. Separate tests exercise the neighbor
extension, near ties and the overflow fallback.

### Common bindings and regression tests

The [baseline](2026-12-29-student-held-data/binding-old.tsv) and
[changed](2026-12-29-student-held-data/binding-new.tsv) binding censuses
took 12.01 and 1.74 seconds for held sd, and 8.92 and 2.07 seconds
for held ordinary scale. These ran separately from the pinned measurements.
All 16 masks reproduce the non-timing fields in the
[original repeat](https://github.com/JonasMoss/univariateML/blob/4d60cba4a3b0af18fe2843e5c329272e7f51fdf6/dev/research/evaluations/2026-12-29-nhyper-speed-data/student-repeat.tsv).
To repeat with the script from #123, continue from the commands above.

```sh
for version in old new; do
  ref=c5ec36236
  if [ "$version" = new ]; then ref=bbd05292f; fi
  dest="$b/binding-$version"
  mkdir -p "$dest"
  git archive "$ref" bindings/common univariateML-cpp/include univariateML-cpp/tests/json_loader.hpp | tar -x -C "$dest"
  git archive 4d60cba4 dev/validation/held-census.py | tar -x -C "$dest"
  (cd "$dest" && python3 dev/validation/held-census.py std lst) > "$dest.tsv"
done
python3 "$e.py" "$b"
```

Each of the native and narrow builds passed all 84 `lst` and 52 `std`
C++ cases. Both families passed `just quality std lst`. After `just regen`,
the full R tier filtered to `^dist-(std|lst)$` reported 846 passes with
no failures, warnings or skips. A temporary tree
incorporating the Student changes from #121 (`7317a11d4`) and #161
(`51373cad1`) reproduced all 40 native rows exactly apart from timing.
The branches remain separate.

### Seeded location stress check

The [stress driver](2026-12-29-student-held-data/stress.cpp) uses
`mt19937` with seed 162. It alternates rounded data, a remote observation,
a tightly concentrated subsample and ordinary data. The scale unit ranges
from $2^{-900}$ to $2^{900}$. Some samples have a large common shift.
Every sixth search has only one iteration. The status and hexadecimal
location, scale, degrees of freedom and log likelihood matched byte for
byte on 2,048 searches, including 1,464 successes and 584 iteration
failures. To replay with the baseline headers above, run

```sh
for version in old new; do
  include=univariateML-cpp/include
  if [ "$version" = old ]; then include="$b/base/$include"; fi
  g++ -O2 -std=c++17 -I"$include" $CPPFLAGS "$e-data/stress.cpp" -o "$b/stress-$version"
  "$b/stress-$version" > "$b/stress-$version.txt"
done
cmp "$b/stress-old.txt" "$b/stress-new.txt"
```
