# Pareto II with threshold and one other coefficient held

[Issue 90](https://github.com/JonasMoss/univariateML/issues/90) ·
[Pilot](pareto264.hpp) · [Checks](check_pareto264.py) ·
[Lean](../../../lean/UnivariateML/Family/ParetoIICheck.lean)

For fixed finite threshold $m$, store positive differences $y_i=x_i-m$
in units of $2^{-1074}$. This handles opposite signs at maximum magnitude
and exact differences between adjacent doubles. Let $n$ count all data,
including threshold contacts, and $r$ count positive differences.

With scale $s$ fixed the fitted shape is $n/\sum_i\log(1+y_i/s)$.
If $r=0$ the log likelihood is unbounded. Otherwise use rational log
enclosures up to 3072 fractional bits and round both bounds.

With shape $k$ fixed compare the derivative in log scale

$$ D(c)=(k+1)\sum_{y_i>0} y_i/(y_i+c)-n $$

at positive rounding cuts. For $r>0$ this decreases strictly from
$A=(k+1)r-n$ to $-n$. As scale decreases to zero the log likelihood is
$A\log s$ plus a term with a finite limit. Negative $A$ gives an
unbounded likelihood, including the constant endpoint sample. Equality
gives a finite unattained supremum. For positive $A$ the unique zero
is the global maximizer. A directed grid comparison with exact rational
fallback resolves ties, including overflow. Both calls limit work to
4096 observations.

For strictly positive gaps, Lean transfers the likelihood to Lomax at
the reciprocal scale. It checks the free scale itself at the reciprocal
cuts. Rounding the rate before inversion can lose the last bit.
For $x=1+2^{-52}$, $m=s=1$ the fitted shape is just below
$2^{52}+1/2$. A 100-bit absolute log enclosure did not settle that
case. The replay uses 192 bits there.

Exact midpoint ties occur for the scale at normal words. With shape held at
one and a single observation, the fitted scale equals the excess, which lies
halfway between consecutive doubles for $x=1$ and threshold $-2^{-53}$ or
$-3\cdot2^{-53}$.

## Reproduction

Run from this directory with Boost headers and the rounding dependencies.
For UBSan replace `-O2` with `-O1 -fsanitize=undefined -fno-sanitize-recover=all`.

```sh
g++ -std=c++17 -O2 -Wall -Wextra -fno-fast-math -ffp-contract=off \
  -I../../../../univariateML-cpp/include \
  -isystem /workspace/.univariateML-env/library/BH/include \
  check_pareto264.cpp -o /tmp/p264
python3 check_pareto264.py /tmp/p264
python3 check_pareto264.py /tmp/p264 --campaign
cd ../../../lean
export LEAN_NUM_THREADS=1
lake --packages=/workspace/lean-cloud/packages.json build UnivariateML.Family.ParetoIICheck
lake --packages=/workspace/lean-cloud/packages.json env python3 \
  ../validation/rounding/native/check_pareto264.py /tmp/p264 --lean
```

The 47 fixed requests yielded 27 fits, 12 invalid requests, three unbounded
likelihoods, one unattained supremum, two overflows and two deferrals.
Lean accepted 19 fits and rejected 19 neighboring words. The 192 seeded
requests gave 181 fits and 11 overflows, checked with Arb for shape
and Python fractions for scale.
