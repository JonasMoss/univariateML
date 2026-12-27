# Skellam rates at exact binary64 cuts

[Issue #90](https://github.com/JonasMoss/univariateML/issues/90) ·
[Header](skellam64.hpp) · [Independent controls](check_skellam64.py)

Two calls hold either rate. A third fits both rates on samples with
one common absolute count, including unequal sign frequencies. General
joint fits defer. The pilot takes signed 64-bit observations. The
statistical results below have Lean proofs. The numerical comparisons
use FLINT Arb without Lean replay.

## One rate held

Orient the observations so the first rate $t$ is free, reflecting the
data when the first rate is held. At held rate $h>0$ write $q=th$ and
$k=|x|$. The unobserved number of Poisson pairs has conditional weights
proportional to $q^j/(j!(k+j)!)$. Its mean is

$$
F_k(q)=\sqrt q\, I_{k+1}(2\sqrt q)/I_k(2\sqrt q).
$$

Differentiating the series gives the log likelihood derivative times $t$

$$
\sum_i \max(x_i,0)+\sum_i F_{|x_i|}(th)-nt.
$$

At positive cuts this has the sign of the maximizing rate minus the
cut by strict concavity, even when zero maximizes. The
[held-rate theorems](../../../lean/UnivariateML/Family/Discrete4Skellam.lean)
cover both orientations. If $h=0$, require nonnegative oriented counts
and omit the paired terms. The sum of the integer counts needs at most
127 bits on a 64-bit machine, so the 160-bit accumulator is exact.

## Joint single-magnitude case

A constant $x$ gives the two rates $\max(x,0)$ and $\max(-x,0)$
by [constant_unique](../../../lean/UnivariateML/Family/Discrete4Skellam.lean).
Otherwise suppose both $k$ and $-k$ occur with $k>0$. For either rate
use the same orientation as above, with oriented empirical mean $d$.
At any maximum the opposite rate is $t-d$. Cuts at or below $d$ are
strictly below the maximizing rate. For $t>\max(0,d)$ use

$$
F_k(t(t-d))+(k+d)/2-t.
$$

This equals the profile flux divided by twice the positive radial
series in the [one-magnitude proof](../../../lean/UnivariateML/Family/Base7bSkellam.lean).
The product $t(t-d)$ increases strictly, the flux has one root by
`flux_root_unique`, and the expression is positive at the left limit
and eventually negative. Hence each rate can be rounded independently.
This avoids subtracting the empirical mean from a rounded estimate.

## Arithmetic and reproduction

Binary search compares the target to the midpoint above each proposed
nonnegative word, using a virtual $2^{1024}$ successor and even parity
for exact equality. Exponentially scaled Bessel functions cancel the
common exponential. Nonconstant joint and positive-held-rate requests
defer above absolute count 1024. Held positive rates admit up to 64
distinct magnitudes. Comparisons still ambiguous at 2560 bits defer.

From this directory with FLINT 3, GMP and Python mpmath available, run

```sh
g++ -std=c++17 -O2 -Wall -Wextra -fno-fast-math -ffp-contract=off \
  check_skellam64.cpp -lflint -lgmp -o /tmp/skellam90
python3 check_skellam64.py /tmp/skellam90
python3 check_skellam64.py /tmp/skellam90 --campaign
```

Optimized and UBSan builds each matched 57 fixed requests (40 certified,
11 invalid and six deferred) and certified all 240 seeded requests.
The controls use 320-bit hypergeometric evaluations, exact rational
boundary tests and signed Poisson checks. At the largest finite held
rate the controls use $0<\mathrm{Var}(J)=q-kF_k-F_k^2<F_k$ to bracket
the paired mean between positive quadratic roots. The variance identity
follows by shifting the weights one index. The upper variance inequality
follows because the law of the size-biased count minus one reweights
the original law by the strictly decreasing factor $1/(k+j+1)$.
