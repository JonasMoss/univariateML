# Transformed gamma with scale free

[Issue 90](https://github.com/JonasMoss/univariateML/issues/90) ·
[C++ pilot](powergamma64.hpp) · [Driver](check_powergamma64.cpp) ·
[Checks](check_powergamma64.py) · [Recorded brackets](powergamma64.jsonl)

Call `certified64::powergamma::fit(xs, family, power, hold, fixed)` with
`Family::Transformed` or `Family::Inverse`. Use `Hold::Power` to fit
shape1 and scale together. Use `Hold::BothShapes` with shape1 in
`fixed` to fit only scale. The return order is shape1, shape2, scale.
Inputs and active holds must be positive and finite. An empty sample
is invalid. Constant data give an unbounded joint likelihood and a
unique scale when shape1 is fixed.

## Why the scale needs its own rounding check

Write s for the power, negated for the inverse family, and M for the
mean of x raised to s. The [profile theorem](../../../lean/UnivariateML/Family/PowerGammaProfile.lean)
transfers the gamma fit to the public scale exp((log M − log k)/s),
where k is the exact first shape. Its joint bracket uses the difference
between log M and the mean of s log x. The [Lean checker](../../../lean/UnivariateML/Family/PowerGammaCheck.lean)
carries the entire shape interval into the scale check.

The native pilot divides the observations by the largest observation
in the direct family or the smallest in the inverse family. The powered
ratios are at most one. The Jensen gap stays unchanged, and the scale
comparison uses log ratios to the same anchor. If a cut overlaps with
both shapes held and an integer power at most 16, an exact rational sum
decides the comparison, including equality.

The [exact checker](../../../lean/UnivariateML/Family/PowerGammaExact.lean)
verifies a proposed rational scale q by checking M = k times q raised
to the signed integer power. With h the smallest positive binary64
number, the test corpus includes exact scales 1.5h and 2.5h for both
families. All four round to 2h. The checker rejects an altered witness
that simply uses 2h as the exact scale.

The [gamma budgets](gamma64.md) and 4096 observation limit apply.
Extremely small powers can exhaust the search. The replay generator
uses direct exponential bounds and needs a sufficient Taylor budget.
The proofs establish the meaning of accepted witnesses. The compiled
search and success on all inputs are outside their scope.

Optimized and UBSan builds matched Arb on 78 requests. Lean accepted
22 finite fits and two unbounded cases and rejected 72 alterations.
The drivers checked 54 invalid requests. A separate comparison of 130
cases includes a scale overflow and overlaps the replay corpus on
adjacent observations and two midpoint tests.

## Reproduction

These per-input checks leave the installed fitters and U1 unchanged.
The campaign compares native outputs with Arb. Lean replay below uses
the recorded test corpus.

From this directory, using the cloud paths or local equivalents, run
the commands below. For UBSan replace `-O2` with
`-O1 -fsanitize=undefined -fno-sanitize-recover=all`.

```sh
g++ -std=c++17 -O2 -Wall -Wextra -fno-fast-math -ffp-contract=off \
  -I../../../../univariateML-cpp/include \
  -isystem /workspace/.univariateML-env/library/BH/include \
  check_powergamma64.cpp -o /tmp/powergamma64
python3 check_powergamma64.py /tmp/powergamma64 --output /tmp/powergamma64.jsonl
cmp powergamma64.jsonl /tmp/powergamma64.jsonl
python3 check_powergamma64.py /tmp/powergamma64 --campaign
cd ../../../lean
export LEAN_NUM_THREADS=1
lake --packages=/workspace/lean-cloud/packages.json build \
  UnivariateML.Family.PowerGammaExact
lake --packages=/workspace/lean-cloud/packages.json env python3 \
  ../validation/rounding/native/check_powergamma64.py /tmp/powergamma64 --lean
```
