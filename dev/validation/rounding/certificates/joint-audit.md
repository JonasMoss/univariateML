# Native rounding and portable verification for five joint fits

[Rescaling follow-up](rescaling.md) · [Issue 90](https://github.com/JonasMoss/univariateML/issues/90) · [Results by family](joint-audit.csv) · [Earlier trial](improvements.md)

A native answer and a portable proof are separate milestones. The
[driver](check_joint_audit.py) reads the two proposed coefficient words
from the producer's optional `--audit-joint` diagnostics on stderr, even
if the witness builder deferred. This leaves the U1 stream unchanged.
The driver independently solves each problem with [Arb](campaign_arb.py)
and compares both words, including the words behind missing witnesses.
It also checks canonical encoding and binds each response to its original
request before replay in Lean. Only an accepted U1 record establishes
the portable result. The native error budgets are hand analyses.

## Results

The samples repeat the earlier trial. Seeds 2901 and 7319 each contribute
64 stress requests per family. The ordinary comparison also includes seed
9029. Counts refer to requests, including repeated stress cases. These
designed examples measure regression coverage and cannot estimate a
population success rate.

| Outcome on stress requests | Earlier trial | Revised |
|---|---:|---:|
| Native solver unresolved | 96 | 0 |
| Native answer, missing witness | 98 | 80 |
| Lean rejected the proposed witness | 65 | 0 |
| Lean accepted both coefficients | 381 | 560 |

All 960 ordinary requests passed in both versions. On stress inputs
the native solver recovered 80 extreme samples and 16 adjacent
log-logistic pairs. Every returned coefficient matched Arb bit for bit.
Lean retained the earlier approvals and accepted 179 additional pairs.
The remaining 80 samples span hundreds of binary exponents. Their native
answers have no portable witness. The current checker still needs bounds
in its supported range on the original scale or log scale.

The focused regression tests also check that changing one coefficient,
corrupting a face enclosure or downgrading a grid can invalidate a
certificate. Lean accepted 11 controls and rejected 33 altered records.

## How the fits changed

* For two adjacent positive observations the log-logistic scale is their
  geometric mean. It lies strictly below the arithmetic midpoint.
  The [native enclosure](../llogistic.md) bounds the tiny difference
  directly. This resolves both parities of the lower word.
* The [wide exponent retry](../native/wide64.md) splits log ratios into
  powers of two and significands. On the real line it normalizes the data,
  accounts for very small observations in the error budget and checks
  the rounding cells before restoring the exponent. The retry requires a
  zero Fréchet threshold and refuses shifts onto the subnormal grid.
* The [U1 settings](FORMAT.md) let the producer select finer boxes for
  nearly coincident observations and a wider exponential range for large
  log ratios. A shifted Fréchet sample can need both. The verifier checks
  the original words and threshold using the existing typed theorems.
  Fixed settings bound the work a record can request.

## Reproduce

Use the [producer build and Lean environment](README.md#reproduce) from
the repository root, Python 3.11 or later and python-flint 0.9.0.
The baseline revision adds the diagnostic channel to the producer from
the earlier trial. Use the historical producer at `8ab3443f2` for the revised side.
The script shares a Lean verdict only for byte-identical request and
response pairs.

```sh
dir=dev/validation/rounding/certificates
out=$(mktemp -d)
mkdir "$out/revised"
git archive 8ab3443f2 dev/validation/rounding univariateML-cpp/include | tar -x -C "$out/revised"
g++ -std=c++17 -O2 -fno-fast-math -ffp-contract=off -I"$out/revised/univariateML-cpp/include" \
  -isystem /workspace/.univariateML-env/library/BH/include \
  "$out/revised/$dir/produce.cpp" -o "$out/after"
git archive ba2cf7a9c dev/validation/rounding univariateML-cpp/include | tar -x -C "$out"
g++ -std=c++17 -O2 -fno-fast-math -ffp-contract=off -I"$out/univariateML-cpp/include" \
  -isystem /workspace/.univariateML-env/library/BH/include \
  "$out/$dir/produce.cpp" -o "$out/before"
nice -n 10 python3 "$dir/check_joint_audit.py" "$out/before" "$out/after" \
  "$out/results.csv" --jobs 4
diff -u "$dir/joint-audit.csv" "$out/results.csv"
nice -n 10 python3 "$dir/check_scalar_grids.py" "$out/after"
nice -n 10 python3 "$dir/check_rectangle_modes.py" "$out/after"
```
