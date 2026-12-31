# Yule–Simon shape

[Issue 90](https://github.com/JonasMoss/univariateML/issues/90) · [Test driver](check_yule64.cpp) · [Independent checks](check_yule64.py)

[Native pilot](yule64.hpp) · [Lean checker](../../../lean/UnivariateML/Family/YuleSimonCheck.lean) · [Corpus](yule64.jsonl)

For positive int64 counts, let $h_j$ count observations at least $j$.
The score times the shape $r$ is $n-\sum_{j\ge1} h_j r/(r+j)$.
It decreases strictly from $n$ to $n-\sum_i x_i$. All ones give a
supremum at infinity. Otherwise search the rounding cuts between
$2^{-64}$ and $2^{64}$ after checking both outside cuts.

At each cut, floor each weighted summand on a 112-bit fractional grid.
The total error is strictly less than one grid unit per term. On overlap,
binary splitting gives the exact rational sign, including equality.
An even word owns a midpoint. Counts above 4096 or failed outer brackets
defer. The Lean checker computes the two final comparisons independently.

The 21 requests include nine fits, four unattained suprema, six invalid
requests and two deferrals. Lean accepted the 13 positive checks and
rejected 22 alterations. All 82 seeded fits passed exact cut comparisons.

## Reproduction

From this directory, using the cloud paths or local equivalents, run
the commands below. For UBSan replace `-O2` with
`-O1 -fsanitize=undefined -fno-sanitize-recover=all`.

```sh
g++ -std=c++17 -O2 -Wall -Wextra -fno-fast-math -ffp-contract=off \
  -I../../../../univariateML-cpp/include \
  -isystem /workspace/.univariateML-env/library/BH/include \
  check_yule64.cpp -o /tmp/yule64
python3 check_yule64.py /tmp/yule64 --output /tmp/yule64.jsonl
cmp yule64.jsonl /tmp/yule64.jsonl
python3 check_yule64.py /tmp/yule64 --campaign
cd ../../../lean
export LEAN_NUM_THREADS=1
lake --packages=/workspace/lean-cloud/packages.json build \
  UnivariateML.Family.YuleSimonCheck
lake --packages=/workspace/lean-cloud/packages.json env python3 \
  ../validation/rounding/native/check_yule64.py /tmp/yule64 --lean
```
