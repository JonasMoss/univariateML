# Burr and inverse Burr with first shape free

[Issue 90](https://github.com/JonasMoss/univariateML/issues/90) ·
[C++ pilot](burrrate64.hpp) · [Driver](check_burrrate64.cpp) ·
[Checks](check_burrrate64.py) · [Recorded intervals](burrrate64.jsonl)

Call `certified64::burrrate::fit(xs, family, power, scale)` with
`Family::Burr` or `Family::Inverse`. The public order is shape1, shape2,
scale. Both shape2 (power) and scale stay fixed. All inputs must be
positive and finite and the sample nonempty. Constant samples are valid.

## Reciprocal mean

Let r be x/scale in Burr and scale/x in inverse Burr. For held power p,
the unique first shape is the reciprocal mean of log(1 + r^p).
The [Lean checker](../../../lean/UnivariateML/Family/BurrRateCheck.lean)
uses the exact word ratio and verifies bounds on its log, the power
and the final log before taking a reciprocal. Its normalized likelihood
omits a term independent of shape1.

The native code reuses the [beta transformation](betatransfer64.md)
logarithms on grids of 160, 384 and 1280 bits. It can prove overflow
from a lower bound alone. In that case the recorded zero upper endpoint
indicates that no upper bound was needed. It defers on exhausted
precision and samples larger than 4096. Replay requires a Taylor budget
covering the scaled log ratios.

Optimized and UBSan builds matched Arb for 46 requests and 88 further
campaign cases. Lean accepted 14 finite fits and rejected 56 alterations.
The drivers checked 32 invalid requests. The comparison campaign included
two subnormal results and one overflow.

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
  check_burrrate64.cpp -o /tmp/burrrate64
python3 check_burrrate64.py /tmp/burrrate64 --output /tmp/burrrate64.jsonl
cmp burrrate64.jsonl /tmp/burrrate64.jsonl
python3 check_burrrate64.py /tmp/burrrate64 --campaign
cd ../../../lean
export LEAN_NUM_THREADS=1
lake --packages=/workspace/lean-cloud/packages.json build \
  UnivariateML.Family.BurrRateCheck
lake --packages=/workspace/lean-cloud/packages.json env python3 \
  ../validation/rounding/native/check_burrrate64.py /tmp/burrrate64 --lean
```
