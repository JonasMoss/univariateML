# Inverse Pareto with one parameter held

[Issue 90](https://github.com/JonasMoss/univariateML/issues/90) · [Test driver](check_invpareto64.cpp) · [Independent checks](check_invpareto64.py)

[Native pilot](invpareto64.hpp) · [Lean checker](../../../lean/UnivariateML/Family/InvParetoCheck.lean) · [Corpus](invpareto64.jsonl)

The reciprocal transformation adds a parameter-independent Jacobian
to the [Lomax likelihood](lomax64.md). Decode each positive finite
observation as an exact rational before reciprocation. With scale $s$
held the shape is $n/\sum_i\log(1+s/x_i)$. With shape $k$ held,
compare $(1+k)\sum_i x_i/(x_i+c)$ to $nk$ at scale cut $c$.
The latter comparison is rational, even at the overflow threshold.
For a single observation $2^{-52}$ with shape $2^{1023}$ the real
scale is $2^{-1075}$, which rounds to positive zero outside the domain.

The shared pilot allows 4096 observations and up to 3072 fractional
bits for logs. The 217 requests gave 178 fits, 17 overflows and 22
invalid inputs. Arb checked the shape enclosures independently and
Python fractions checked scale cuts. Lean accepted 86 finite scale
results and four small shape results. It rejected 94 altered words and
invalid log enclosures. Joint inverse Pareto remains outside this pilot.

## Reproduction

From this directory, using the cloud paths or local equivalents, run
the commands below. For UBSan replace `-O2` with
`-O1 -fsanitize=undefined -fno-sanitize-recover=all`.

```sh
g++ -std=c++17 -O2 -Wall -Wextra -fno-fast-math -ffp-contract=off \
  -I../../../../univariateML-cpp/include \
  -isystem /workspace/.univariateML-env/library/BH/include \
  check_invpareto64.cpp -o /tmp/invpareto64
python3 check_invpareto64.py /tmp/invpareto64 --output /tmp/invpareto64.jsonl
cmp invpareto64.jsonl /tmp/invpareto64.jsonl
cd ../../../lean
export LEAN_NUM_THREADS=1
lake --packages=/workspace/lean-cloud/packages.json build \
  UnivariateML.Family.InvParetoCheck
lake --packages=/workspace/lean-cloud/packages.json env python3 \
  ../validation/rounding/native/check_invpareto64.py /tmp/invpareto64 --lean
```
