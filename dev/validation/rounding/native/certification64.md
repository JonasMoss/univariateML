# Certified binary64 fits in C++17

[Shared entry points](fit64.hpp) · [Rounding arithmetic](certification64.hpp) ·
[Research contract](../README.md) · [Issue 90](https://github.com/JonasMoss/univariateML/issues/90)

The native pilot has one contract. A successful call returns each free
coefficient of the real global MLE rounded to binary64, nearest with ties
to even. It treats the original input and held words as exact. The
likelihood value and subsequent inference are outside this contract.
The installed package and R bindings retain their existing behaviour.

```cpp
#include "fit64.hpp"

const double sample[] = {1., 2., 3., 5., 7.};
const cppunivariate::span x{sample, 5};
const auto joint = certified64::fit(x, certified64::Family::Weibull);
const auto held = certified64::fit_held(x, certified64::Family::Weibull,
                                        certified64::Free::Shape, 1.25);
```

For seven Student scale configurations and joint Birnbaum–Saunders see the [rational searches](rational64.md).
For ten additional families see the [fixed-width exact fits](exact64.md).
Those calls also distinguish multiple maximizers, unattained limits and
overflow. Check `in_domain` before using rounded parameters.

Read `joint.coefficients` or `held.coefficients` only when present. Each is
an optional array, with two entries for a joint call and one for a held
call. The held example fits shape with scale fixed at 1.25.
The last optional argument of either call is a Fréchet threshold, default
zero. All other families require zero there.

| Family | Joint order | Allowed free coefficient in fit_held |
| --- | --- | --- |
| Weibull, Frechet, LogLogistic | shape, scale | Shape or Center (scale) |
| Gumbel, Logistic | location, scale | Center (location) or Spread (scale) |

Only `Status::Certified` carries coefficients. `Invalid` and `Unbounded`
describe the sample or model. `Unresolved` requests refinement on the
original inputs. This includes unsupported arithmetic and range guards.
See the [wide exponent retry](wide64.md) for joint fits.
The native entry points do not call Python. The existing validation
drivers can retry with Arb. An ordinary proposal only appears in benchmark
internals. There is no tolerance or accuracy mode on the common API.

## What a new family must establish

First establish the statistical outcome, including all competing peaks
and limiting models. For each public coefficient supply either a proven
enclosure or signs of the true coefficient minus both rounding cuts.
A well-converged optimizer alone supplies neither. For the current families
see the hand bounds for [profiles](binary64.md), [logistic](../logistic.md),
[log-logistic](../llogistic.md) and [held fits](../held.md).

* `inside({hi,lo}, radius)` checks the full closed interval
  hi + lo ± radius against the rounding cell of hi. The caller must
  already have included every error in the nonnegative radius.
* `cell(v).contains(lower,upper)` uses exact comparisons at the two cuts.
  `Equal` needs an equality proof. `Unknown` never certifies. The held
  pilot evaluates its signs only where both half-gaps are representable.

Each finite nonzero candidate has two signed gaps computed independently,
with a virtual neighbour at ±2^1024 for the largest magnitudes. At an
exact midpoint the low significand bit determines ownership. TwoSum
separates the rounded residual lo ± radius and its exact remainder.
When the rounded residual equals a representable cut, the remainder
settles the comparison. Otherwise monotonic rounding suffices.
At the smallest spacing the half-gap is unrepresentable. Every nonzero
exact sum of two binary64 values is at least one such spacing in magnitude,
so its sign suffices. For a zero high part, only the exact singleton zero
can pass this dyadic enclosure test, and its owner is +0.

Use round-to-nearest-even, gradual underflow, binary64 evaluation,
strict operation order and no implicit contraction. The code checks the
rounding mode, evaluation method and on SSE the MXCSR flags. Other targets
probe gradual underflow. The strict compiler flags below are still needed.
The double-double operations carry no automatic interval bounds. Correctness
depends on the family-specific analysis and these arithmetic assumptions.
These C++ checks have no machine-checked proof.

## Reproduce

From this directory, with C++17 and Python 3.10 or newer,

```sh
flags="-std=c++17 -O3 -fno-fast-math -ffp-contract=off -I../../../../univariateML-cpp/include"
g++ $flags check_certification64.cpp -o /tmp/cert64
python3 check_certification64.py /tmp/cert64
```

The [C++ checks](check_certification64.cpp) exercise the five joint and
ten held fits and verify that failures carry no coefficients.
The [Python test](check_certification64.py) compares 81,870 interval decisions
with the exact rational verifier across exponents −1074 through 1023,
including midpoint ownership, asymmetric gaps and signed zero. Run with
`-march=native` and again with `-DPROFILE64_SCALAR` for both kernel paths
on AVX-512 systems. The family drivers above check the arithmetic leading
to these intervals separately.
