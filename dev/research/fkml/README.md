# FKML research prototype

[Issue #114](https://github.com/JonasMoss/univariateML/issues/114) tracks integration.
This directory is standalone. It registers no family or R functions.

The shape pair lies in [−1, 1]². In [the quantile formula](theory.md),
sigma multiplies the standardized quantile. For the atlas, pass
`{0, 2}` to `cppunivariate::fkml::from_median_iqr` and use the returned
location and scale in `cppunivariate::distributions::qfkml`. Holding the
median or IQR while changing shape generally changes the FKML location or
scale. The conversion routines return an empty optional for invalid or
out-of-range results.

[Distribution functions](dpqr.hpp) invert the smaller tail in log probability
by bisection. The prototype uses extended-range long double. Its behaviour at
extreme arguments on systems where long double equals double remains untested.
[Sample decisions](sample.hpp) apply when all four parameters are free.
Only a balanced two-level sample returns a solved fit, represented by its
uniform endpoints. For other half ties the sufficient spacing check compares
the sample-span uniform with the [collapse ceiling](../evaluations/2026-11-25-gld2-math-report.md).
A failed check leaves the comparison open. Neither existence nor population
identification guarantees a unique finite-sample optimum.

## Reproduce from the repository root

Use C++17 with Boost.Math on the include path and Python with mpmath.

```sh
python3 dev/research/fkml/check.py
c++ -std=c++17 -O2 -Wall -Wextra -Werror -IunivariateML-cpp/include dev/research/fkml/sample_test.cpp -o /tmp/fkml-sample-test
/tmp/fkml-sample-test
```

The numerical check compares 514 cases with 80-digit calculations. It
re-inverts at the rounded observation before checking probabilities and
densities, and uses a fixed uniform draw for sampling. It checks the Tukey
diagonal, reflection, zero and near-zero shapes, both tails, endpoint
rounding and two log probabilities of −1000. Relative tolerance is 2e−12
with absolute tolerance 2e−13 except for ordinary probabilities and densities,
which use relative tolerance alone. These are regression checks, not error
certificates. The [written proofs](theory.md) cover identification,
consistency and sample extremes. Mixed-rate estimator laws remain open.
