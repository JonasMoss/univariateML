# CMB probability with size and dispersion held

[Issue 90](https://github.com/JonasMoss/univariateML/issues/90) ·
[Native fit](cmb64.hpp) · [Test driver](check_cmb64.cpp) · [Checks](check_cmb64.py)

The C++17 pilot accepts signed 64-bit counts in $[0,n]$, a held size
$n$ from 0 through 10,000,000 and any finite binary64 dispersion $\nu$.
For $m>0$ observations with sum $T$, the fitted probability belongs to
the closed interval $[0,1]$. At size zero every probability maximizes.
For positive size the two constant samples at the support endpoints
attain their respective endpoints. Both are valid fits.

## Interior comparison

The [fixed-size argument](../../../research/evaluations/2026-11-25-cmb-math-report.md#held-size)
uses the log odds as the natural parameter. At an interior probability
$p$, every support point has positive mass. The derivative of the mean
with respect to log odds is the strictly positive variance. The mean
increases from zero to $n$, so $0<T<mn$ gives one global maximum. By
reflection $2T=mn$ gives $p=1/2$. For size one or dispersion one the
solution is $T/(mn)$.

For all other interior cases, the sign of the optimum minus $p$ equals
the sign of the unnormalized logit score

$$
\sum_{j=0}^n (T-mj)\binom{n}{j}^{\nu}
\left(\frac{p}{1-p}\right)^j.
$$

Evaluate the full polynomial by Horner's method in FLINT 3 Arb at the
exact dyadic midpoint of two consecutive probability words. Its sign
discards one half of the word search. Only an exact zero ball allows
parity to select a side. On overlap retry at 160, 384 and 1152 bits
in order, then defer without reporting coefficients. This pilot uses
at most $2^{20}$ observations for a positive size. Its polynomial route
allows $n\le4096$ and $|\nu|\le65536$. Integer totals and twice the
capacity fit in signed 64 bits. Certification relies on Arb and the
mathematical argument above. This route has no Lean replay.

## Reproduction

From this directory with FLINT 3 development headers and mpmath installed,
run the following commands. Replace `-O2` by
`-O1 -fsanitize=undefined -fno-sanitize-recover=all` for UBSan.

```sh
g++ -std=c++17 -O2 -Wall -Wextra -fno-fast-math -ffp-contract=off \
  -I../../../../univariateML-cpp/include check_cmb64.cpp -o /tmp/cmb64 -lflint -lgmp
python3 check_cmb64.py /tmp/cmb64
python3 check_cmb64.py /tmp/cmb64 --campaign
```

Both builds passed 37 requests with 26 certified fits, eight invalid
requests, one nonunique fit and two budget deferrals. All 120 seeded
fits certified. The tests check the original unnormalized masses at
both cuts using rational arithmetic for small sizes and integer
dispersion, and 320-bit mpmath comparisons otherwise. Exact controls
include the Bernoulli, binomial and symmetry solutions. At size two,
sample $(0,1)$ and dispersion 1075, the score at $2^{-1075}$ is
negative by a tiny margin. The exact rational check confirms that the
positive maximizer rounds to zero. Neighboring dispersions and reflected
samples test both ends of the probability interval.
