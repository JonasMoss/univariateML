# How the native pilot certifies a fit

[Handbook](README.md) · [Roadmap](roadmap.md) ·
[Project tracker](https://github.com/JonasMoss/univariateML/issues/90) ·
[Research contract](../validation/rounding/README.md) ·
[Arithmetic](arithmetic.md)

The [C++17 pilot](../validation/rounding/native/fit64.hpp) certifies the
free coefficients of a global maximum for a specific family, fitting
domain and set of held parameters. Each successful coefficient is rounded
once to binary64, nearest with ties to even. The installed C++ and R
fitters retain their [existing accuracy contract](../design/accuracy-contract.md).
The pilot makes no rounding claim about the log likelihood, inference or
subsequent distribution evaluations.

## Calling the pilot

Include `fit64.hpp` from `dev/validation/rounding/native` and put
`univariateML-cpp/include` on the include path. For example, to fit
Weibull shape at a fixed scale of 1.25, use

```cpp
const double sample[] = {1., 2., 3., 5., 7.};
const cppunivariate::span x{sample, 5};
const auto result = certified64::fit_held(
    x, certified64::Family::Weibull, certified64::Free::Shape, 1.25);
```

`Free` names the coefficient to estimate. The number following it is
the value of the **other** coefficient. `fit(x, family)` estimates both.
Only Fréchet accepts a nonzero final threshold argument, always held.
The [profile API](../validation/rounding/native/certification64.md)
specifies public coefficient order. The [exact API](../validation/rounding/native/exact64.md)
adds dedicated calls for exponential, Rayleigh and count models. It takes
signed 64-bit count spans directly, preserving integers above $2^{53}$.
Real observations and real held parameters denote the exact values of
their binary64 words.

## From data to a certificate

The family argument establishes existence and global optimality on the
chosen domain. The numerical check then locates that optimum. For instance,
constant Weibull data give an unbounded joint likelihood, yet fixing
shape gives a unique scale. Recheck the statistical argument when changing
the hold, even if the numerical kernel is shared.

| Path | What determines the returned word |
| --- | --- |
| [Exact fits](../validation/rounding/native/exact64.hpp) | Directly select an observed minimum or compare an exact target with successive binary64 midpoints using integer arithmetic. |
| [Weibull, Gumbel and Fréchet](../validation/rounding/native/profile64.hpp) | A Newton proposal chooses a probe. Recomputed weighted moments bound a correction to the scalar profile root. Propagate the bounds to both public coefficients. |
| [Logistic and log-logistic](../validation/rounding/native/logistic64.hpp) | Bound the joint correction using the score, Hessian and a contraction check. For log-logistic, reconstruct shape and scale before testing either cell. Logistic location also has a symmetry check. |
| [Held profile fits](../validation/rounding/native/held64.hpp) | Test the signs at both cuts of a proposed word using the orientation of the conditional score. The loop tries at most 64 candidates. |

The two joint profile paths require **both** public cells to pass.
The common entry points discard diagnostic proposals on failure.
There is no accuracy switch. The [arithmetic notes](arithmetic.md)
identify the distinct assumptions behind each check.

## Reading a result

[`Result<N>`](../validation/rounding/native/result64.hpp) separates
`status`, optional `coefficients` and `in_domain`. Only `Certified` carries
an array. Check `in_domain` before using it as a distribution parameter.
For example, the exact normal MLE for $[0,2^{-1074}]$ has mean and sd
$2^{-1075}$. Both round to positive zero. The rounding is correct but a
zero sd is outside the model.

| Other status | Meaning in the current pilot |
| --- | --- |
| `Invalid` | Rejected input, hold or unsupported call combination. |
| `Unbounded` | The likelihood can increase without bound. |
| `Multiple` | All admissible free coefficients tie in the handled cases. The result carries no selected representative. |
| `Unattained` | The supremum lies outside the domain, as for zero total distance in the fixed-location discrete Laplace fit. |
| `OutOfRange` | The exact path found a coefficient that rounds to infinity. |
| `Unresolved` | A guard, environment check or numerical test prevented a decision. Preserve the original inputs for any retry. |

The [validation drivers](../validation/rounding/native/check64.py) can
retry with Arb in Python. There is no automatic arbitrary-precision retry
in the native API. The wider [research verifier](../validation/rounding/README.md#profile-verification)
also covers families without a shared C++ entry point.

## Before package integration

Document each supported domain and hold, check every public coefficient
after reconstruction, and retain inputs that force a guard or exact tie.
The [evaluation issue](https://github.com/JonasMoss/univariateML/issues/97)
requires independent checks and treats a single false acceptance as a blocker.
Integration also needs a mapping to the package's
[statistical outcomes](../../univariateML-cpp/include/cppunivariate/core/outcome.hpp)
that preserves nonattainment, multiplicity, unresolved checks and rounded
values outside the parameter domain.
