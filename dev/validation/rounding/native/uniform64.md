# Exact continuous and discrete uniform endpoints

[Issue 90](https://github.com/JonasMoss/univariateML/issues/90) ·
[C++17 header](uniform64.hpp) · [Driver](check_uniform64.cpp) ·
[Comparison and replay](check_uniform64.py) ·
[Lean checks](../../../lean/UnivariateML/Family/UniformCheck.lean)

The `certified64::uniform` pilot takes a nonempty sample, a mask
(`Hold::Neither`, `Lower` or `Upper`) and the fixed endpoint, if any.
It returns the full pair in lower, upper order on success. Every free
endpoint is an observed extreme. The pilot never computes a width, so
opposite floating-point extremes and the full signed integer range work.

* `continuous` takes and returns raw binary64 words. The integer sort key
  reverses the order of negative magnitudes. Both signs of zero become
  +0, including in the returned held endpoint. Nonfinite observations or
  nonfinite active holds give `Invalid`. Equal candidate endpoints give
  `Unbounded` because the support can shrink to a point.
* `discrete` takes and returns signed 64-bit integers. A singleton
  interval is a valid fit. Preserving the integer type keeps adjacent
  endpoints distinct even above $2^{53}$.
* Both reject empty samples and report `Incompatible` if a hold
  excludes an observation. Only `Certified` carries endpoints.

## Evidence

Lean checks containment and attainment of each free endpoint. For the
continuous model, `Candidates.continuous` proves unique real optimality
and nearest-even rounding of both words. `Candidates.collapse` proves
unboundedness for compatible zero-width candidates with a free endpoint.
For the discrete model, `Bounds.discrete` characterizes the maximizer
over all integers. The two `Excludes` theorems show that every allowed
choice of the other endpoint gives likelihood zero. These results certify
individual decisions. Compiled execution, log likelihood rounding and
the installed package remain outside this pilot.

Optimized and UBSan runs matched the Python reference on all 273 requests.

| Model | Certified | Unbounded | Incompatible | Invalid |
| --- | ---: | ---: | ---: | ---: |
| Continuous | 84 | 6 | 36 | 18 |
| Discrete | 92 | 0 | 34 | 3 |

Lean replay checked all 252 non-invalid decisions and rejected 364
single-endpoint changes. For collapse the driver reconstructs the
zero-width candidate from the common observation. The 21 invalid cases
have Python comparison only.

## Reproduce

From this directory, with the cloud Lake override or its local equivalent,
run the following commands. For UBSan replace `-O2` with
`-O1 -fsanitize=undefined -fno-sanitize-recover=all`.

```sh
g++ -std=c++17 -O2 -Wall -Wextra -Werror -I../../../../univariateML-cpp/include \
  check_uniform64.cpp -o /tmp/check_uniform64
cd ../../../lean
export LEAN_NUM_THREADS=1
lake --packages=/workspace/lean-cloud/packages.json build UnivariateML.Family.UniformCheck
lake --packages=/workspace/lean-cloud/packages.json env python3 \
  ../validation/rounding/native/check_uniform64.py /tmp/check_uniform64 --lean
```
