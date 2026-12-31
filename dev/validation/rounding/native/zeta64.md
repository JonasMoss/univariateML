# Untruncated Zeta exponent

[Issue 90](https://github.com/JonasMoss/univariateML/issues/90) · [Test driver](check_zeta64.cpp) · [Independent checks](check_zeta64.py)

[Native pilot](zeta64.hpp) · [Lean checker](../../../lean/UnivariateML/Family/ZetaCheck.lean) · [Corpus](zeta64.jsonl)

For positive int64 data and $s>1$, write $Z=\sum k^{-s}$,
$G=\sum k^{-s}\log k$. The decreasing model mean $G/Z$ crosses
the sample mean log exactly once unless all counts are one.
Compare $nG$ to $Z\sum_i\log x_i$ at binary64 midpoints. The pilot
requires a negative sign at 64 and at most $2^{20}$ observations for
interior fits. Any overlapping comparison defers.

## Two independent tail arguments

C++ encloses terms through 47 on a 160-bit fractional grid. For the
remaining sum starting at $N=48$, [Euler–Maclaurin](https://dlmf.nist.gov/2.10.i)
gives approximations $N^{-s}q$ and $N^{-s}(q\log N-q')$ where

$$q=\frac{N}{s-1}+\frac12+
\sum_{r=1}^{12}\frac{B_{2r}(s)_{2r-1}}{(2r)!N^{2r-1}}.$$

Here $(s)_j$ is the rising factorial. The [Fourier series](https://dlmf.nist.gov/24.8.i)
bounds the absolute periodic Bernoulli polynomial of order 24 by
$|B_{24}|$. Integrating $(s)_{24}x^{-s-24}$ from $N$ gives a mass
error bound equal to $N^{-s}$ times the absolute last term of $q$.
For the log moment the absolute derivative of order 24 is bounded by
the same integrand times $\log x+\sum_{i=0}^{23}1/(s+i)$.
Integration adds $1/(s+23)$ to $\log N$, so multiplying the mass
error bound by $\log N+25$ suffices. All polynomial arithmetic is rational.

Lean uses telescoping instead. At $s\ge j+2$ for positive integer $j$,
each series tail after $M$ terms is at most $M^{-j}$. This independent
check is useful at high exponents. It does not verify the compiled code
or the Euler–Maclaurin implementation.
Interior fits with a cut below three have no Lean replay, because the
bound needs $s\ge3$ (#90).

Arb checked both cuts on six fits and 40 seeded samples. Three invalid
inputs and an all-ones boundary complete the corpus. Lean accepted the
boundary and the fit for $2^{20}-1$ ones and one two using 25 terms.
It rejected an empty boundary and the next word.

## Reproduction

From this directory, using the cloud paths or local equivalents, run
the commands below. For UBSan replace `-O2` with
`-O1 -fsanitize=undefined -fno-sanitize-recover=all`.

```sh
g++ -std=c++17 -O2 -Wall -Wextra -fno-fast-math -ffp-contract=off \
  -I../../../../univariateML-cpp/include \
  -isystem /workspace/.univariateML-env/library/BH/include \
  check_zeta64.cpp -o /tmp/zeta64
python3 check_zeta64.py /tmp/zeta64 --output /tmp/zeta64.jsonl
cmp zeta64.jsonl /tmp/zeta64.jsonl
python3 check_zeta64.py /tmp/zeta64 --campaign
cd ../../../lean
export LEAN_NUM_THREADS=1
lake --packages=/workspace/lean-cloud/packages.json build \
  UnivariateML.Family.ZetaCheck
lake --packages=/workspace/lean-cloud/packages.json env python3 \
  ../validation/rounding/native/check_zeta64.py /tmp/zeta64 --lean
```
