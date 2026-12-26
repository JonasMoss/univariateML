# Native Kumaraswamy coefficients

[Issue 90](https://github.com/JonasMoss/univariateML/issues/90) ·
[C++17 header](kumar64.hpp) · [Driver](check_kumar64.cpp) ·
[Comparison and replay](check_kumar64.py) · [Exact inputs and results](kumar64.jsonl)

This validation pilot uses Boost.Multiprecision integers and the
[count pilot's logarithm bounds](nbinom_cut.hpp). Package dependencies,
fitters and likelihood values are unchanged.

## Interface and outcomes

Call `certified64::kumar::fit(xs)` for both free shapes, or supply
`Hold::A` or `Hold::B` and a positive finite held value. The optional
final argument points to a `Work` object for the last grid precision and
cumulative probe count. The shared [result](result64.hpp) contains both
words in (a,b) order on certification, including the original held word.

Input checks compare binary64 words directly. Empty samples and observations
outside (0,1) are invalid. A constant sample has unbounded joint likelihood
and still has a unique fit under either single hold. A positive optimum can
round to zero, giving `Certified` with `in_domain=false`. Overflow returns
`OutOfRange` with no coefficients. Budget exhaustion returns `Unresolved`
with no coefficients. Only the free coordinates are optimized.

## Why the comparisons work

The [profile argument](../../../research/joint-profiles.md#kumaraswamy)
gives strict concavity and a unique root on the joint interior and with b
held. For $u_i=-a\log x_i$, $q_i=\exp(-u_i)$, define

$$
T=\sum_i u_i, \qquad H=\sum_i u_i q_i/(1-q_i),\qquad
G=-\sum_i\log(1-q_i).
$$

The joint comparison is the sign of $(n-T)G+(n-G)H$, the profile
derivative multiplied by $aG>0$. Holding b gives $(n-T)+(b-1)H$ after
multiplication by $a$. Holding a needs only $n/G$. All comparisons
use the original decoded observations.

At precision p each integer represents a multiple of $2^{-p}$. The pilot
encloses $-\log x$ by the rational logarithm of the exact reciprocal.
For the exponential, halve the argument into [0,1], round down to the
grid, and sum the alternating series. The first term after the constant
is exact on that grid. In each subsequent term the previous error is
multiplied by at most 1/2 and truncation adds less than one unit. Hence
the term error stays below two units. The first computed zero bounds
the remaining alternating tail by two units. After j steps, $2j+1$
units also cover the argument rounding since the derivative magnitude
is at most one. Square outwards to undo the halvings. For $u\ge p$,
$0<\exp(-u)<2^{-p}$ gives a shortcut without any floating-point underflow.

The logarithm of the reciprocal of $1-q$ uses monotone endpoint
comparisons. For tiny q the inequalities $q\le-\log(1-q)\le q/(1-q)$
suffice. The code checks the denominator before division. Products of
signed intervals use all four corners. A score interval touching zero
causes a retry. The grids have 128, 256, 512, 1280 and 2304 fractional
bits with at most 2304 probes per grid. Each retry starts from scratch.

The search doubles the upper endpoint until the score is negative,
then bisects. A retained left endpoint must have strictly positive
score. Since $n/G$ increases with a, the upper bound on G at the left
endpoint gives a lower bound on b. That lower bound alone can settle
overflow. A finite joint answer requires both ends of the a bracket to
round alike and both outer bounds for b to round alike. The conversion
uses integer quotient and remainder with ties to even, including at
the normal/subnormal and finite/overflow transitions. No claim of
uniform termination with a certified result is made.

## Evidence

The optimized and UBSan builds produced identical rows and matched
the independent Python/Arb decisions and all returned words. The test
suite includes 32 random samples under each configuration, the six
[edge fixtures](../check_kumar.py), adjacent inputs, widely separated
inputs, constant data, invalid words and extreme positive holds.

| Held | Certified | Overflow | Invalid | Unbounded | Unresolved |
| --- | ---: | ---: | ---: | ---: | ---: |
| Neither | 63 | 27 | 7 | 1 | 0 |
| a | 47 | 4 | 4 | 0 | 0 |
| b | 51 | 0 | 4 | 0 | 0 |

Two certified first shapes rounded to zero with b held at the smallest
positive subnormal. Both were flagged outside the model domain.
For the joint sample with second observation 0.5 and first observation
`0x1.feccfad838426p-2`, b rounds to word `7fefffffffff95f1`. Incrementing
the first observation by one word gives overflow. The surrounding
16-case sweep split evenly between finite results and overflow.

The [Lean replay](../../../research/joint-profiles.md#lean-replay-for-both-shapes-and-each-hold)
uses the C++ words and fresh untrusted Python witnesses. It accepted
four joint pairs and ten held fits. It rejected 36 neighbouring free
words and six corrupted checks. This includes the one-step discrepancy
from plugging a rounded first shape into the second-shape formula.
The [Lean overflow replay](../../../research/joint-profiles.md#lean-overflow-replay)
independently checked all 31 overflows and both coefficients of nine
finite pairs near the transition. These are per-input certificates.
The C++ implementation itself remains outside the Lean proofs.

## Reproduce

Use the [Python environment](../README.md) with python-flint and mpmath.
From this directory with GCC and the cloud BH headers, run

```sh
g++ -std=c++17 -O2 -Wall -Wextra -fno-fast-math -ffp-contract=off \
  -I../../../../univariateML-cpp/include \
  -isystem /workspace/.univariateML-env/library/BH/include \
  check_kumar64.cpp -o /tmp/k64
python3 check_kumar64.py /tmp/k64 --output /tmp/k64.jsonl
cmp kumar64.jsonl /tmp/k64.jsonl
cd ../../../lean
export LEAN_NUM_THREADS=1
lake --packages=/workspace/lean-cloud/packages.json build UnivariateML.Family.KumaraswamyCheck
lake --packages=/workspace/lean-cloud/packages.json env python3 \
  ../validation/rounding/native/check_kumar64.py /tmp/k64 --lean
```

For UBSan replace `-O2` with
`-O1 -fsanitize=undefined -fno-sanitize-recover=all`. The driver reads
one line per case, starting with j, a or b, followed by the held word
(zero for j) and all observation words in hexadecimal. It prints status,
both words or dashes, the domain flag, grid precision and probe count.
