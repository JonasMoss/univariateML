# Native joint discrete Weibull fit

[Issue 90](https://github.com/JonasMoss/univariateML/issues/90) ·
[C++ pilot](dweibull64.hpp) · [Shared inclusion and rounding](arb64.hpp) ·
[Driver](check_dweibull64.cpp) · [Comparison](check_dweibull64.py)

`certified64::dweibull::fit` takes a nonempty span of nonnegative int64
counts. Constant or adjacent counts give an unattained supremum. A larger
range gives a unique maximizer by
[the real likelihood theorem](../../../lean/UnivariateML/Family/DiscreteWeibull.lean).
For these interior fits the pilot accepts at most 4096 observations.

Each occupied cell contributes its multiplicity times the score and
negative Hessian in the [shifted chart](../dweibull_joint.md#checking-a-stationary-point).
Forming the right endpoint in Arb accommodates even the largest signed
count. Each precision from 128 through 1024 bits in powers of two allows
up to 96 damped Newton steps. Acceptance requires strict inclusion of
the score image under the Krawczyk test. The resulting box is mapped
back to $q=\exp(-\exp(u-\beta c))$ and $\beta$ before testing both
binary64 rounding cells. Coefficients are ordered as shape1 and shape2.
A real $q$ in the open unit interval can round to one. In this case
`in_domain` is false and both certified words are returned. Budget
exhaustion yields `Unresolved` without either word.

The numerical test relies on FLINT 3 Arb arithmetic. Lean proves the real
model result. The C++ interval calculations have no Lean replay.

## Reproduction

From this directory with FLINT 3, GMP and the Python validation dependencies
available, run the commands below. For a local FLINT prefix add the appropriate
include, library and runtime search paths.

```sh
g++ -std=c++17 -O2 -Wall -Wextra -fno-fast-math -ffp-contract=off \
  -I../../../../univariateML-cpp/include check_dweibull64.cpp \
  -lflint -lgmp -o /tmp/dweibull64
python3 check_dweibull64.py /tmp/dweibull64
python3 check_dweibull64.py /tmp/dweibull64 --campaign
```

The 20 requests gave 11 certified pairs, six unattained suprema and three
invalid inputs. The tests check the Python Arb records, compare six small
fits against 256-bit mpmath differentiation of the original log masses,
and exercise budget precedence on three additional requests. The seeded
campaign matched 114 certified pairs and six unattained outcomes. The same
checks pass with `-O1 -fsanitize=undefined -fno-sanitize-recover=all`
in place of `-O2`.
