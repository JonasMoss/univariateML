# Held Lomax coefficients in binary64

[Issue 90](https://github.com/JonasMoss/univariateML/issues/90) ·
[C++17 header](lomax64.hpp) · [Test driver](check_lomax64.cpp) ·
[Python comparison and Lean replay](check_lomax64.py) · [Recorded words](lomax64.jsonl)

For one observation the optimal rate is $1/(\kappa x)$. Take
$\kappa=2^{1023}$ and $x=2^{52}$. The optimum is exactly $2^{-1075}$,
halfway between zero and the smallest positive subnormal. Nearest-even
gives **+0**. Moving the observation down one word gives the smallest
positive subnormal. Moving it up one word gives +0 again.

## What other ties can occur?

The [Lean divisibility proof](../../../lean/UnivariateML/Family/LomaxMidpoint.lean)
applies to any positive binary64 observations and held shape. Suppose
the optimal rate equals the upper midpoint of word $w$. Write that
midpoint as $DR/B$, with $D=2\,\mathrm{mantissa}(w)+1$ odd and $R,B$
powers of two. Write the shape and observations as $K/C$ and $X_i/C$
with $C$ another power of two. At the optimum the log-rate score vanishes,
so

$$
n=\sum_i (1+\kappa)\frac{\lambda x_i}{1+\lambda x_i}
 =\sum_i\frac{D(K+C)R X_i}{C(BC+DR X_i)}.
$$

Every denominator is coprime to $D$. Clearing denominators gives
$D\mid n$. For a normal lower word, $D\ge 2^{53}+1$. Thus for
$n\le 2^{53}$ **no midpoint above a normal word can be the optimum**,
including the overflow cut. The last subnormal has a different bound.
The divisibility test is necessary and allows the zero example above.

## Interface and evidence

Call `certified64::lomax::fit(xs, hold, fixed)` with the **held**
coefficient named by `Hold::Lambda` (rate) or `Hold::Kappa` (shape).
A certified result contains the free word only. A zero result has
`in_domain == false`. Empty samples and nonpositive or nonfinite inputs
are invalid. Constant samples are valid. Beyond 4,096 observations
the pilot defers after validation. Overflow has no finite result.

* With shape held, the log-rate score decreases strictly. Binary search
  compares it with zero at exact midpoints. If integer bounds overlap,
  a balanced sum of exact fractions decides the sign, including equality.
* With rate held, the shape is $n/\sum_i\log(1+\lambda x_i)$.
  Exact rational products avoid intermediate floating-point range loss.
  The pilot doubles log precision from 96 through 3,072 bits and defers
  if the bounds still give different rounded words.

The [Lean checks](../../../lean/UnivariateML/Family/LomaxHeldCheck.lean)
prove unique real optimality and nearest-even rounding for accepted finite
words. For overflow, they exclude every finite word using the score at the
last cut or the sufficient bound $\log(1+t)\le t$ for shape overflow.

The optimized and UBSan drivers matched the Python verifier on 217 requests.
There were 177 finite results (17 rounded to +0), 18 overflows, 22 invalid
inputs and no deferrals. A separate Fraction calculation checked all 99
valid fixed-shape requests at the returned cell or overflow cut.

Lean replay checks all 84 finite rates, four finite shapes with log boxes,
and all 18 overflows. It also tests 88 altered output words and four
corrupt log witnesses. Replay uses executable predicates with proved
soundness. The other 89 finite shapes have Python comparison only.
This pilot is separate from the installed fitters and the U1 format.
The proofs do not verify compiled execution or guarantee success within
budget. [Joint Lomax](../../../research/lomax-rounding.md) still requires
global likelihood comparisons.

## Reproduction

From this directory with the rounding validation dependencies available,
use the cloud include path and Lake package overrides below or their local
equivalents. For UBSan replace `-O2` with
`-O1 -fsanitize=undefined -fno-sanitize-recover=all`.

```sh
g++ -std=c++17 -O2 -Wall -Wextra -fno-fast-math -ffp-contract=off \
  -I../../../../univariateML-cpp/include \
  -isystem /workspace/.univariateML-env/library/BH/include \
  check_lomax64.cpp -o /tmp/lomax64
python3 check_lomax64.py /tmp/lomax64 --output /tmp/lomax64.jsonl
cmp lomax64.jsonl /tmp/lomax64.jsonl
cd ../../../lean
export LEAN_NUM_THREADS=1
lake --packages=/workspace/lean-cloud/packages.json build \
  UnivariateML.Family.LomaxHeldCheck UnivariateML.Family.LomaxMidpoint
lake --packages=/workspace/lean-cloud/packages.json env python3 \
  ../validation/rounding/native/check_lomax64.py /tmp/lomax64 --lean
```
