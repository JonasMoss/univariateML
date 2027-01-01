# Platform precision

Platforms differ in the width of `long double`, in their maths libraries and in how R
parses numbers. This note says where that mattered, what was done and how to reproduce
each effect on Linux. The hosted runs on Windows 2022, macOS 15 arm64 and Ubuntu 24.04 all
passed on 2027-01-01: [C++ tests at `f88ce8e0b`](https://github.com/JonasMoss/univariateML/actions/runs/53174435969)
and [R check at `0c484e0ce`](https://github.com/JonasMoss/univariateML/actions/runs/53162878960)
([#127](https://github.com/JonasMoss/univariateML/issues/127)).

## Windows maths library

MinGW's `lgamma` is wrong near 0, 1 and 2, and Microsoft's `exp` and `pow` have errors before
Windows 11 24H2. [`core/libm.hpp`](../../univariateML-cpp/include/cppunivariate/core/libm.hpp)
describes the errors and avoids them. `exp` is replaced only where a search or a
tail needs the smallest subnormal, so elsewhere a result of 4.9e-324 can still be
0 on those Windows versions. Boost.Math still calls the library directly.
MinGW also emulates `fma`, and the emulation is wrong for one product in ten. The
toolchain of R on Windows links it, while the hosted C++ run got the exact one from
Microsoft's library, so only the R tests failed (`betapr` and `gh`). `core/libm.hpp` now has
a correctly rounded version.
[How to imitate it on Linux](README.md#windows-maths-library).

## R without long double

R on arm64 macOS has no `long double`, and its parser then rounds decimals of more than
15 significant digits, or with a power of ten beyond 22, several times. `9e307` and
`1.189927540977816e82` come out one or two places off. A concentrated sample turns
that into a visible change of the estimate. The fits are right for the values they receive, but
49 R checks compared them with references for the intended values. `assemble_package.R` therefore
writes such literals in the tests as hexadecimal, which every R parses exactly.
Anyone who types 17-digit data into R on those machines meets the same
effect before the package sees the data; `jsonlite` and hexadecimal literals avoid it.
[`r-no-long-double.R`](r-no-long-double.R) runs the tests on Linux with that parser.

## Clang 19 on arm64

Clang 19 for arm64 miscompiles the second derivatives in
[`sstd/local_accuracy.hpp`](../../univariateML-cpp/include/cppunivariate/distributions/sstd/local_accuracy.hpp)
when its SLP vectorizer meets fused multiply-adds. The `st` Hessian then has a relative error of
1.5e-4, the same wrong digits as AppleClang 17 on macOS 15. Clang 18, Clang 20 and GCC 13 are correct, and
address and undefined-behaviour sanitizers find nothing. The products there are kept unfused under Clang.
Cross-compiling with `clang++-19 --target=aarch64-linux-gnu` and running under `qemu-aarch64-static`
reproduces the failure and the fix on Linux. It does not reproduce Apple's maths library.

## Tests that assumed too much

On macOS, five R checks of `burr` and `pareto4` met a tie at the Weibull seam that was reported
as a numerical failure when rounding let the search drift far enough. It now stays a tie.
The `nsbeta` golden was pinned tighter than the summation error of its log likelihood.
In the C++ tests, `sged` recovery relied on a residual rounding to exactly zero, and some
tests demanded more than rounding or the stopping rule allows.

## Double-width proxy

`just cpp-test-no-long-double` runs the C++ tests on Linux without `long double`. A successful
run on x86-64 cannot establish native arm64 results.

In the [earlier proxy study](../research/evaluations/2026-10-30-long-double-report.md),
the three Bhattacharjee coefficients differed from the native 80-bit
golden by at most 1.61e-8 relatively. The score norm was 5.73e-6 against
the family's 1e-3 gate. Those measurements cover one dataset. Current
C++ tests apply the separate coefficient check `kFitReferenceTol` as well
as the platform-specific `kBhattGoldenTol` in
[test_support.hpp](../../univariateML-cpp/tests/test_support.hpp).
The [R test](../../bindings/r/tests/testthat/test_golden_regression.R)
checks the coefficients at 1e-10 relatively in addition to the 2e-6
joint check that includes the log likelihood.

## Limits outside the tested range

For an underflowed gamma upper tail, the asymptotic helper returns NaN if its
remainder criterion cannot be met within one million terms. Platforms with a
wider exponent range may instead evaluate such a tail directly. The double-width
regression at shape `1e14`, argument `1e14 + 4e8` pins the NaN failure. There
is no uniform accuracy or availability guarantee outside the tested parameter grid.

Beta-coordinate quantile inversion reports NaN when it cannot represent a
finite logit bracket or reduce it to adjacent floating-point values within its
iteration budget. For example, log probability -1e308 and beta shape 1e-308
have a logit outside the finite double range. It does not return a capped
interior estimate in this case.
