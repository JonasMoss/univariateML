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
