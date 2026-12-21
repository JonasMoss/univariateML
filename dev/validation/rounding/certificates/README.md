# Checking a C++ fit independently in Lean

[U1 format](FORMAT.md) · [Proof inventory](../../../correct-rounding/proof-status.md)

Keep the original sample words. Send a copy to [produce.cpp](produce.cpp)
and give [Verify.lean](Verify.lean) the original request followed by the
producer's response. Only use the outcome in the accepted record. The
verifier reads data from stdin and never evaluates generated source.

* Joint normal replay recomputes the complete outcome in Lean. An accepted
  record can report invalid data, an unbounded likelihood or a rounded
  standard deviation of zero. Inspect the status and domain flag.
* Joint Weibull replay verifies that a unique global maximum exists and
  that both reported words round its coordinates to nearest, ties to even.
  The producer uses Boost.Multiprecision to propose rational bounds for
  logarithms and powers. It bisects the profile score inside the proposed
  shape cell for 84 steps and widens the two endpoints by 10,000 grid units.
  Lean checks the inequalities independently with exact rational arithmetic.
  The fixed grid, exponential range and native fitter can limit coverage.
  A deferred or rejected record leaves the result unverified.

The [soundness theorems](../../../lean/UnivariateML/Family/Certificate.lean)
start with typed data. They do not cover byte parsing, IO, compilation or
the native implementation. This is a validation executable. It adds no
dependency to the production fitter.

## Reproduce

From the repository root in the [cloud environment](../../../lean/README.md),
use C++17, Boost headers, Python 3.10 or later and Lean 4.36.0.

```sh
export LEAN_NUM_THREADS=1
python3 dev/tools/cloud-lean-check.py UnivariateML.Family.Certificate
export LEAN_PATH="$(cd dev/lean && lake --packages=/workspace/lean-cloud/packages.json env printenv LEAN_PATH)"
dir=dev/validation/rounding/certificates
g++ -std=c++17 -O2 -fno-fast-math -ffp-contract=off -IunivariateML-cpp/include \
  -isystem /workspace/.univariateML-env/library/BH/include "$dir/produce.cpp" -o /tmp/u-produce
python3 "$dir/test_wire.py"
python3 "$dir/check_bridge.py" /tmp/u-produce
```

For a single Weibull fit on 1, 2 and 3, the following prints `accept`.

```sh
request='U1 weibull 3 4607182418800017408 4611686018427387904 4613937818241073152'
{ printf '%s\n' "$request"; printf '%s\n' "$request" | /tmp/u-produce; } |
  (cd dev/lean && lean --run ../validation/rounding/certificates/Verify.lean)
```

For batches, alternate the original request and response for each sample,
close stdin and require exactly one verdict per pair and successful process
exit. [check_bridge.py](check_bridge.py) implements these checks.

## Recorded replay

The producer handled 27 requests and rejected 17 malformed inputs.
Lean accepted all 21 normal outcomes and four Weibull witnesses.
It rejected all 46 negative cases, including two deferrals, single-word
steps in either direction for each coefficient, false statuses, corrupted
boxes, a substituted sample with the same MLE and truncated input. A valid
pair after malformed records still passed.

One single-core cloud run took 0.072 s for production (6,277 output bytes),
7.178 s for the 25 valid pairs and 5.914 s for the 47 negative and recovery
pairs. Each batch includes process startup and Lean replay includes imports.
These timings do not estimate steady-state fit latency.
