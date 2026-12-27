# Beta shapes under five fixed transformations

[Issue 90](https://github.com/JonasMoss/univariateML/issues/90) ·
[C++ pilot](betatransfer64.hpp) · [Driver](check_betatransfer64.cpp) ·
[Checks](check_betatransfer64.py) · [Recorded rectangles](betatransfer64.jsonl)

Call `certified64::betatransfer::fit(xs, transform, hold, fixed)`.
The [map table](../beta_transfers.md) gives the required transform
parameters and support. Supply `Transform{family, lower, upper, scale, power}`.
Only active fields matter. Use `beta::Hold::Neither`, `First` or `Second`.

| Family | Fixed transformation | First and second shapes in the result |
| --- | --- | --- |
| BetaPrime | scale | shape1, shape2 |
| Nonstandard | lower, upper | shape1, shape2 |
| Generalized | scale, power (shape3) | shape1, shape2 |
| GB2 | scale, power (shape2) | shape3, shape1 |
| FPareto | lower, scale, power (shape2) | shape3, shape1 |

The driver accepts the public held name and emits both words in the
order above. A held shape remains exact. Joint constant samples are
unbounded. Constant samples still admit a fit with one shape fixed.

## Proof and limits

At fixed transform the log Jacobian is independent of the two shapes.
Use the [beta rectangle](beta64.md) with two mean log statistics. Native
code forms exact rational gaps, including gaps larger than any finite
double. For a positive power p and base y it bounds exp(−p |log y|)
on the beta score grid, using the smaller probability to avoid overflow.

[Lean](../../../lean/UnivariateML/Family/BetaTransferLogs.lean) starts
from the original binary64 words. It checks the transform domain, encloses
the power when needed and verifies log bounds for the transformed value
and its complement. The [shape checker](../../../lean/UnivariateML/Family/BetaTransferCheck.lean)
uses disjoint log boxes to establish joint nonconstancy. It checks the
shape-dependent likelihood. No conclusion extends to optimizing the
transform parameters.

The native code inherits the beta search limits. Extreme powers and
insufficiently separated log bounds can defer. The witness generator
also needs a Taylor budget covering the scaled log ratio and positive
lower bounds for both probabilities. A native success alone gives no
guarantee of replay within that budget.

Optimized and UBSan builds matched Arb on 80 requests. Lean accepted
32 finite pairs, including adjacent observations in all five models,
and five unbounded cases. It rejected 133 alterations. The drivers
checked 43 invalid requests. Both builds matched 141 reference fits
in the separate comparison campaign, including six wide-range samples.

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
  check_betatransfer64.cpp -o /tmp/betatransfer64
python3 check_betatransfer64.py /tmp/betatransfer64 --output /tmp/betatransfer64.jsonl
cmp betatransfer64.jsonl /tmp/betatransfer64.jsonl
python3 check_betatransfer64.py /tmp/betatransfer64 --campaign
cd ../../../lean
export LEAN_NUM_THREADS=1
lake --packages=/workspace/lean-cloud/packages.json build \
  UnivariateML.Family.BetaTransferCheck
lake --packages=/workspace/lean-cloud/packages.json env python3 \
  ../validation/rounding/native/check_betatransfer64.py /tmp/betatransfer64 --lean
```
