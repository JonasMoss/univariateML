# Shared interval arithmetic for count models

[Issue 90](https://github.com/JonasMoss/univariateML/issues/90) ·
[Header](arb64.hpp) · [Tests](check_arb64.cpp)

These C++17 research pilots depend on FLINT 3 with Arb and a 64-bit
FLINT word. Arb encloses exact real quantities in midpoint-radius balls.
A scoped guard selects precision per thread. The installed library has
no new dependency.

The midpoint proposes a finite double. Form both neighboring cuts exactly
at 80 bits, substituting signed powers of two of magnitude $2^{1024}$
beyond the largest finite doubles. An even word owns its endpoints.
A zero word must also have the correct sign, with positive zero for
exact zero. Conversion of the center alone never certifies a coefficient.

## Joint inclusion

At a proposed point $(u,b)$ use local coordinates $(u+s,b(1+t))$.
Multiply the second score by $b$ and the cross and second diagonal
entries of the negative Hessian by $b$ and $b^2$. The factors are
constant across the test box. Let $C$ be a point approximation to the
inverse negative Hessian with verified positive determinant. For score
$g$ and negative Hessian enclosure $H(B)$ the map $x\mapsto x+Cg(x)$
sends a box $B$ centered at zero into

$$ Cg(0)+(I-CH(B))B. $$

The mean value formula gives this enclosure componentwise. Strict inclusion
gives a fixed point by Brouwer, hence a stationary point by invertibility.
The family argument must separately establish global optimality and
uniqueness. The returned image contains the stationary point. Damping
only affects subsequent proposals.

Run the boundary and inclusion tests from this directory with

```sh
g++ -std=c++17 -O1 -Wall -Wextra -fsanitize=undefined -fno-sanitize-recover=all \
  check_arb64.cpp -o /tmp/check_arb64 -lflint -lgmp
/tmp/check_arb64
```

Checked with FLINT 3.1.3. Tests cover subnormal and ordinary ties,
overflow, signed zero, overlapping cells and a singular Hessian.

## Exponential certificates

The [C++ producer](arb_replay.hpp) and [Python adapter](arb_replay.py)
feed [ArbReplay](../../../lean/UnivariateML/Generic/ArbReplay.lean).
The producer can run separately from the original fit. It takes an Arb
argument and emits eight decimal integers per exponential.

| Fields | Meaning |
| --- | --- |
| 1–2 | Reduction factor and Taylor term count |
| 3–5 | Lower mantissa, upper mantissa and shared binary exponent for the reduced exponential |
| 6–8 | The same three fields for the final exponential |

Each triple $(l,h,e)$ denotes $[l2^e,h2^e]$. Reduction factor zero
selects a checked negative-tail bound. In this mode field two selects
4096 bits if equal to 4096 and 1024 bits otherwise. The adapter caps the reduction
factor at 1025, the series length at 64 and the absolute exponent at 4096.
The producer uses 256-bit arithmetic and widens both intervals to allow
for the independent Taylor estimate and powering. Lean rechecks the
[enclosure inequalities](../../../research/arb-exponential-replay.md)
from the original rational argument. A narrower proposal may fail.

[The rational driver](check_power_cut.cpp) accepts `exp x`, `log x` or `power x y`
with integer or fraction arguments. It passes 384-bit Arb enclosures to
the producer. Lean verifies the original rational arguments. The 60-term
Taylor check and absolute log padding of $2^{-170}$ cover the adjacent
generalized gamma example in the [proof notes](../../../research/arb-exponential-replay.md#signed-location-cuts).

The first consumer is [shifted Gompertz](sgomp64.md). Its test executable
also accepts a row starting with `exp`, followed by a hexadecimal binary64
word for $b$ and one for each $x_i$. It emits proposals for $\exp(-b x_i)$
in input order. The `cut` mode replaces the rate with the exact midpoint
above the given word, including the overflow cut. The `power` mode takes
an exponent word followed by positive bases. Each base produces a
logarithm triple and two exponential witnesses for its endpoints, then
two more for the ordered products with the exponent (35 integers total).
Positive exponential arguments must be below 1025 in this producer.

After building that executable following the linked instructions,
run the independent checks from this directory.

```sh
python3 check_arb_replay.py /tmp/sg90
```

Lean accepted 26 proposals and rejected 61 mutations.
Cases include positive arguments, subnormals, the negative-tail cutoff
and the next more negative binary64 number. The tests include logarithms and
powers of the smallest subnormal and largest finite binary64 values.
The checker does not verify arbitrary
Arb operations, a compiled fit, or the joint inclusion test above.
