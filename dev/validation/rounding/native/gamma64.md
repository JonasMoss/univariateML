# One shape bracket for four gamma families

[Issue 90](https://github.com/JonasMoss/univariateML/issues/90) ·
[C++17 pilot](gamma64.hpp) · [Driver](check_gamma64.cpp) ·
[Comparison and Lean replay](check_gamma64.py) · [Recorded words and brackets](gamma64.jsonl)

Two adjacent observations, $2$ and $2+2^{-51}$, exercise the main
difficulty in the joint inverse-gamma fit. The log of the transformed
mean nearly equals the mean of the transformed logs. The fitted shape
is large. Its bracket must locate both the shape and the rate in their
respective rounding cells. This sample used all three precision stages.

## Interface

Call `certified64::gamma::fit(xs, family, hold, fixed)`. The hold is
`Hold::Neither`, `Hold::Shape` or `Hold::Other`. The returned `pair`
uses the public order below, preserving any held word. Let $k$ be the
real shape and $m$ the arithmetic mean of the transformed values $y$.

| Family | Transform | Public coefficients | Optimal second coefficient at fixed shape |
| --- | --- | --- | --- |
| `Family::Gamma` | $x$ | shape, scale | $m/k$ |
| `Family::InvGamma` | $1/x$ | alpha, beta | $k/m$ |
| `Family::LogGamma` | $\log x$ | shapelog, ratelog | $k/m$ |
| `Family::Nakagami` | $x^2$ | shape, scale | $m$ |

Inputs and active holds must be positive and finite. Log-gamma requires
$x>1$. The Nakagami shape domain is the entire positive half-line. Empty
or invalid data give `Invalid`. Constant data give `Unbounded` jointly,
as does a held Nakagami scale equal to every squared observation. With
shape held, even constant data have a unique fit.

## Score and rounding

Write $L$ for the mean of $\log y$, $g(k)=\log k-\psi(k)$ and $b$
for a held second coefficient. The decreasing scores are

| Free shape case | Score |
| --- | --- |
| Joint | $g(k)-(\log m-L)$ |
| Gamma with scale held | $L-\log b-\psi(k)$ |
| Inverse gamma or log-gamma with rate held | $L+\log b-\psi(k)$ |
| Nakagami with scale held | $g(k)-(\log b-L+m/b-1)$ |

Holding Nakagami scale fixes the transformed mean. The corresponding
gamma rate still varies with shape. The [real proofs](../../../lean/UnivariateML/Family/GammaProfiles.lean)
use strict score signs to place the unique maximizer between two
positive probes and transfer optimality to the public coordinates.

The native pilot forms rational means exactly where possible. For
log-gamma it bounds both the first and second logarithms. It brackets
the root by searching exponents, then bisects within a binade. When a
sign is unresolved, it tries probes on both sides. It requires a strict
bracket and tests each public rounding cell using the full interval.
The second coefficient never uses a rounded shape as an intermediate.

| Fractional bits | Recurrence shift for small arguments | Bisection depth | Recorded results |
| ---: | ---: | ---: | ---: |
| 160 | 256 | 72 | 109 |
| 320 | 1,024 | 88 | 4 |
| 640 | 4,096 | 132 | 1 |

The shift is zero at arguments at least as large as the listed shift.
After input and collapse checks, samples above 4,096 observations defer.
Exhausting the precision budget gives `Unresolved`. Overflow of either
coordinate gives `OutOfRange` with no pair. A positive coefficient
rounding to +0 gives a certified pair with `in_domain == false`.

The [Lean checker](../../../lean/UnivariateML/Family/GammaCheck.lean)
uses the original words and native bracket. Python proposes fresh
log witnesses. Lean checks the interval endpoints and the
[digamma bounds](digamma.md), using the direct polynomial bounds on
$g$ for large shapes. It verifies nearest-even rounding, including
ties, or excludes every finite word for the coordinate marked by the
infinity sentinel. [Collapse proofs](../../../lean/UnivariateML/Family/GammaCollapse.lean)
handle the unbounded cases separately.

## Evidence

Optimized and UBSan builds agreed with the [Python oracle](../transformed_gamma.py)
on 188 requests. The driver also checked the sample cap and validation order.

| Family | Finite pair | Overflow | Unbounded | Invalid |
| --- | ---: | ---: | ---: | ---: |
| Gamma | 27 | 3 | 2 | 16 |
| Inverse gamma | 26 | 2 | 2 | 16 |
| Log-gamma | 26 | 2 | 2 | 17 |
| Nakagami | 25 | 3 | 3 | 16 |

Lean accepted 104 finite pairs, ten overflows (three shapes and seven
second coefficients) and nine unbounded cases. It rejected 219 altered
certificates. The 65 invalid requests were checked in C++ and Python.
The finite cases include six rounded zeros and two exact gamma scale
midpoints with opposite parity. No request in this corpus deferred.

These are per-input checks. The proofs leave compiled execution and
success within fixed budgets open. The installed fitters and the U1
certificate format are unchanged.

## Reproduction

From this directory, using the cloud paths or local equivalents, run
the commands below. For UBSan replace `-O2` with
`-O1 -fsanitize=undefined -fno-sanitize-recover=all`.

```sh
g++ -std=c++17 -O2 -Wall -Wextra -fno-fast-math -ffp-contract=off \
  -I../../../../univariateML-cpp/include \
  -isystem /workspace/.univariateML-env/library/BH/include \
  check_gamma64.cpp -o /tmp/g64
python3 check_gamma64.py /tmp/g64 --output /tmp/gamma64.jsonl
cmp gamma64.jsonl /tmp/gamma64.jsonl
cd ../../../lean
export LEAN_NUM_THREADS=1
lake --packages=/workspace/lean-cloud/packages.json build \
  UnivariateML.Family.GammaProfiles UnivariateML.Family.GammaCheck UnivariateML.Family.GammaCollapse
lake --packages=/workspace/lean-cloud/packages.json env python3 \
  ../validation/rounding/native/check_gamma64.py /tmp/g64 --lean
```
