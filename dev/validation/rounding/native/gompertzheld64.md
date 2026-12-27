# Conditional Gompertz fits

[Issue 90](https://github.com/JonasMoss/univariateML/issues/90) ·
[C++ pilot](gompertzheld64.hpp) · [Driver](check_gompertzheld64.cpp) ·
[Checks](check_gompertzheld64.py) · [Replay inputs](gompertzheld64.jsonl)

Fix the initial hazard at 2. The sample (1) has an unattained optimum
at the exponential limit. Adding the smallest positive binary64 value
h makes the initial score h − h² positive. The unique growth now rounds
to h. Lean checks both outcomes, including the strict score signs at
h/2 and 3h/2.

Call `certified64::gompertzheld::fit(xs, hold, fixed)` with
`Hold::A` for fixed hazard or `Hold::B` for fixed growth. Return order
is hazard a, growth b. Observations must be nonnegative and finite,
the sample nonempty and the fixed value positive and finite.

## Checks

* With [a held](../../../lean/UnivariateML/Family/GompertzGrowthCheck.lean),
  all zeros make every positive b optimal. Otherwise the sign of
  sum(x) − a sum(x²)/2 is decided exactly. A nonpositive value gives
  the unattained exponential limit. For a positive value use the
  strictly decreasing score and compare at binary64 midpoint cuts.
* With [b held](../../../lean/UnivariateML/Family/GompertzHazardCheck.lean),
  all zeros make the likelihood unbounded. Otherwise the optimum is
  n b divided by the sum of exp(bx) − 1.

Native code scales exponential sums by exp(−b max(x)). The growth
comparison also multiplies by b², with an integral bound near zero.
The pilots can defer after 5120 grid bits or above the 4096 observation
budget. Lean replay uses direct Taylor bounds and requires positive
growth probes. Extreme native successes can exceed this replay budget.

Optimized and UBSan builds matched Arb on 33 requests. Lean verified
ten finite fits, three exponential limits and the two all-zero outcomes.
It rejected 35 alterations. The drivers checked 18 invalid inputs.
The 88-case comparison campaign included two overflows and overlaps
the replay corpus on the subnormal example above.

## Reproduction

These per-input checks leave the installed fitters and U1 unchanged.
The campaign compares native outputs with the Python reference. Lean replay below uses
the recorded test corpus.

From this directory, using the cloud paths or local equivalents, run
the commands below. For UBSan replace `-O2` with
`-O1 -fsanitize=undefined -fno-sanitize-recover=all`.

```sh
g++ -std=c++17 -O2 -Wall -Wextra -fno-fast-math -ffp-contract=off \
  -I../../../../univariateML-cpp/include \
  -isystem /workspace/.univariateML-env/library/BH/include \
  check_gompertzheld64.cpp -o /tmp/gompertzheld64
python3 check_gompertzheld64.py /tmp/gompertzheld64 --output /tmp/gompertzheld64.jsonl
cmp gompertzheld64.jsonl /tmp/gompertzheld64.jsonl
python3 check_gompertzheld64.py /tmp/gompertzheld64 --campaign
cd ../../../lean
export LEAN_NUM_THREADS=1
lake --packages=/workspace/lean-cloud/packages.json build \
  UnivariateML.Family.GompertzGrowthCheck UnivariateML.Family.GompertzHazardCheck
lake --packages=/workspace/lean-cloud/packages.json env python3 \
  ../validation/rounding/native/check_gompertzheld64.py /tmp/gompertzheld64 --lean
```
