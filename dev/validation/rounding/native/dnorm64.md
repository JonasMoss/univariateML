# Native joint discretized normal

[Issue 90](https://github.com/JonasMoss/univariateML/issues/90) · [C++ pilot](dnorm64.hpp) · [Driver](check_dnorm64.cpp) · [Comparison](check_dnorm64.py)

The research call `certified64::dnorm::fit` takes a span of signed 64-bit
integer observations and returns mean and standard deviation in that order.
An observation $k$ denotes the latent normal cell $[k,k+1)$. Empty samples
are invalid. Constant and adjacent-only samples have unattained suprema
at the point mass and shifted Bernoulli limits respectively. For range at
least two, the [real proof](../../../lean/UnivariateML/Family/Discrete3DNorm.lean)
gives a unique interior maximum.

## Certification

The pilot implements the [centered score and inclusion argument](../dnorm_joint.md#witness-and-replay)
with FLINT Arb balls. Endpoints are formed after conversion to Arb to
avoid signed overflow. Sorting and pairing opposite order statistics
tests reflection exactly by comparing integer distances to the sample
extrema. Under reflection symmetry the unique maximizing mean is
$(\min k + \max k + 1)/2$, so the final rounding check gets an exact
dyadic even at a midpoint tie. Every certified pair requires an interval
inclusion and successful rounding of both coordinates. The native
enclosures and rounding checks rely on FLINT and C++ arithmetic.
Lean covers the real likelihood argument.

For the interior case the pilot allows at most 4096 observations and 96
iterations at each of 128, 256, 512 and 1024 bits. An unresolved check
returns no coefficients. This is a standalone research dependency.
Installed fitters are unchanged.

## Reproduction

From this directory with FLINT 3 development files, python-flint and
mpmath available, run

```sh
g++ -std=c++17 -O2 -Wall -Wextra -fno-fast-math -ffp-contract=off \
  -I../../../../univariateML-cpp/include check_dnorm64.cpp -o /tmp/dnorm64 -lflint -lgmp
python3 check_dnorm64.py /tmp/dnorm64
python3 check_dnorm64.py /tmp/dnorm64 --campaign
```

With FLINT 3, the 25 fixed requests gave 19 certified pairs, four
unattained suprema, an invalid empty sample and a size deferral. They
exercise both directions of nearest-even ties, their negative reflections,
exact zero and the full signed 64-bit range. Five also matched a 256-bit
mpmath solution in the public parameters. All 120 seeded campaign results
matched the Python verifier, including 113 pairs and seven unattained
suprema. The Python verifier uses the same interval method. Run both
checks again with `-O1 -fsanitize=undefined -fno-sanitize-recover=all`
in place of `-O2` to reproduce the sanitizer check.
