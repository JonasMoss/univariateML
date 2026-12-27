# Binary64 constants for three skew families

[Issue #90](https://github.com/JonasMoss/univariateML/issues/90) ·
[Formulas](../../../research/arb-exponential-replay.md#skew-family-constants) ·
[Checker](../../../lean/UnivariateML/Family/SkewGammaCheck.lean)

From this directory with the [Lean environment](../README.md) active,
FLINT 3, GMP and mpmath installed, run

```sh
g++ -std=c++17 -O2 -Wall -Wextra -fno-fast-math -ffp-contract=off check_power_cut.cpp -lflint -lgmp -o /tmp/power90
python3 skew_gamma.py /tmp/power90
```

[The driver](skew_gamma.py) proposes words with 384-bit mpmath.
The C++ helper supplies logarithm witnesses. Lean checks the rational
shape, gamma ratios and both strict cut comparisons independently.
Six cases per family include binary64 π, the successor of two for
standardized skew Student and the normal shape for skew GED.

The 18 words passed. Lean rejected both adjacent words with their own
logarithm witnesses and a changed shape for each case, 54 rejections
in total. The checks cover standalone constants. Rational input decoding,
execution of the pilots and the propagation of these constants into
a fitted coefficient remain outside these proofs.
