# Checked digamma enclosures

[Proof and error analysis](../../../research/digamma-bounds.md) ·
[C++17 header](digamma.hpp) · [Driver](check_digamma.cpp) ·
[Arb comparison and Lean replay](check_digamma.py)

Call `certified64::digamma::enclose(x, shifts, bits)` with a positive
Boost rational, 0 to 4,096 integer shifts and 16 to 4,096 fractional
bits. The shifted argument must be at least one. Violating these
preconditions gives an empty optional. The witness carries integer
bounds for the shifted log and the original digamma value, scaled by
$2^{\mathrm{bits}}$.

The pilot reuses the [integer logarithm](nbinom_cut.hpp). It computes
the two rational polynomial terms exactly, then rounds outward. Each
positive reciprocal in the shift sum is truncated separately, with
one grid unit allowed per term. The [Lean checker](../../../lean/UnivariateML/Family/DigammaBounds.lean)
verifies the log box and recomputes the shift sum exactly. It checks
containment in the proposed digamma box. This verifies a function
enclosure. A family-specific score and rounding proof must still link
it to a fitted coefficient.

## Reproduction

From this directory with python-flint and the cloud paths below or their
local equivalents, run the following commands. For UBSan replace `-O2`
with `-O1 -fsanitize=undefined -fno-sanitize-recover=all`.

```sh
g++ -std=c++17 -O2 -Wall -Wextra -isystem /workspace/.univariateML-env/library/BH/include \
  check_digamma.cpp -o /tmp/dig
cd ../../../lean
export LEAN_NUM_THREADS=1
lake --packages=/workspace/lean-cloud/packages.json build UnivariateML.Family.DigammaBounds
lake --packages=/workspace/lean-cloud/packages.json env python3 \
  ../validation/rounding/native/check_digamma.py /tmp/dig --lean
```

Optimized and UBSan builds passed 63 Arb comparisons and six rejection
tests. Inputs include the smallest positive binary64 value, the largest
finite one, $2^{1024}$, non-dyadic rationals and a midpoint just above
one. Lean accepted all 63 enclosures and rejected 126 alterations to
the output or log box. These tests exercise shifts through 256 and
precision through 192 bits.
