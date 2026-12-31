# Transformed gamma with scale and power fixed

[Issue 90](https://github.com/JonasMoss/univariateML/issues/90) ·
[C++ pilot](trgamma64.hpp) · [Driver](check_trgamma64.cpp) ·
[Checks](check_trgamma64.py) · [Recorded brackets](trgamma64.jsonl)

Call `certified64::trgamma::fit(xs, family, power, scale)` with
`Family::Transformed` or `Family::Inverse`. Return order is shape1,
shape2 (the held power), scale. The latter two words remain unchanged.
The sample must be nonempty. All observations and holds must be positive
and finite.

## Proof and limits

At the unique optimum the digamma of shape1 equals the mean of log(x/scale)
multiplied by the power for transformed gamma and by its negative for
inverse transformed gamma. Forming the ratio as an exact rational avoids
premature overflow or underflow. The [Lean proof](../../../lean/UnivariateML/Family/TrGammaCheck.lean)
uses the derivative of each public likelihood, strict digamma monotonicity
and two rational probes to place the optimum in one nearest-even cell or
above the finite rounding range.

The [gamma search](gamma64.md) can defer on unresolved signs, exhausted
precision or a bracket beyond its exponent range. The sample limit is
4096. This covers only the free first shape. See the [conditional
verifier](../conditional.md#fixed-powers) for other holds.

Optimized and UBSan builds matched Arb on 48 requests and 80 further
campaign fits. Lean accepted 14 finite results including two subnormals,
proved two overflows and rejected 64 alterations. The drivers checked
32 invalid requests.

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
  check_trgamma64.cpp -o /tmp/trgamma64
python3 check_trgamma64.py /tmp/trgamma64 --output /tmp/trgamma64.jsonl
cmp trgamma64.jsonl /tmp/trgamma64.jsonl
python3 check_trgamma64.py /tmp/trgamma64 --campaign
cd ../../../lean
export LEAN_NUM_THREADS=1
lake --packages=/workspace/lean-cloud/packages.json build \
  UnivariateML.Family.TrGammaCheck
lake --packages=/workspace/lean-cloud/packages.json env python3 \
  ../validation/rounding/native/check_trgamma64.py /tmp/trgamma64 --lean
```
