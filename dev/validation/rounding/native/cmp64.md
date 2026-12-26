# CMP rate with dispersion held

[Issue 90](https://github.com/JonasMoss/univariateML/issues/90) ·
[Native pilot](cmp64.hpp) · [Driver](check_cmp64.cpp) · [Comparisons](check_cmp64.py)

`certified64::cmp::fit(xs, nu)` takes a nonempty span of nonnegative
int64 counts and a finite nonnegative binary64 dispersion. It returns
the nearest-even rate when certified. The real maximizer is unique by
[`Discrete4CMP.held_dispersion`](../../../lean/UnivariateML/Family/Discrete4CMP.lean).
The numerical check relies on FLINT Arb. Selected words also have an independent Lean check.

Let $n$ be the sample size and $S$ the sum. All zeros give rate zero.
At $\nu=0$ the geometric rate is $S/(S+n)$ and at $\nu=1$ the
Poisson rate is $S/n$. The pilot encloses these ratios and checks both
rounding cuts, allowing exact midpoint ties. A geometric rate rounding
to one has `in_domain=false` even though the real maximizer is below one.

## Infinite score comparison

For $S>0$ and $\nu>0$ the mean increases strictly with log rate, with
derivative equal to the variance. At each positive midpoint $c$ use
$w_k=c^k/(k!)^\nu$. The sign of
$\sum_{k\ge0}(nk-S)w_k$ is the sign of $c$ minus the maximizing rate.
Search nonnegative binary64 words up to the overflow sentinel.

After including $k$, set $d=nk-S$. If $d+n>0$, all remaining terms
are positive, so a positive partial sum settles the sign. For a negative
partial sum use the decreasing successive weight ratios. If
$q=c/(k+1)^\nu<1$, the omitted sum satisfies

$$
0<\sum_{j\ge1}(d+nj)w_{k+j}
\le w_k\sum_{j\ge1}(d+nj)q^j
= w_k\frac{q}{1-q}\left(d+\frac{n}{1-q}\right).
$$

A negative upper bound for the completed sum settles the opposite sign.
Overlap after the last trial at $k=4095$ defers the fit, including
possible exact midpoint equality. The pilot uses 256-bit Arb arithmetic
and limits the series route to $S/n\le1024$ and $\nu\le4096$.

## Reproduction

From this directory with FLINT 3, GMP and Python mpmath available, run

```sh
g++ -std=c++17 -O2 -Wall -Wextra -fno-fast-math -ffp-contract=off \
  -I../../../../univariateML-cpp/include check_cmp64.cpp -lflint -lgmp -o /tmp/cmp64
python3 check_cmp64.py /tmp/cmp64
```

The optimized build and a repeat replacing `-O2` with
`-O1 -fsanitize=undefined -fno-sanitize-recover=all` passed 32 requests
and 80 seeded fits. The requests included 23 certified rates, five
invalid inputs, three budget deferrals and one overflow. All seeded fits
certified. Python checked exact ratios with fractions, including ties,
and other cuts by independent 256-bit log-gamma sums with heuristic
truncation. The latter provide a numerical cross-check.

## Lean replay

[Checker](../../../lean/UnivariateML/Family/CMPCheck.lean) ·
[Generator](replay_conway.py)

For positive integer dispersion the checker sums the first $N$ weights
and first moments at each rate cut $c$. When $N\ge1$ and $4c\le(N+1)^\nu$,
the remaining weights have successive ratio at most one quarter, so
the first moments have ratio at most one half. Twice the first omitted
term bounds either tail. Strict comparisons certify the word. Exact
midpoints can defer. Separate theorems check zero counts and the
geometric rate, including a rounded one outside the geometric domain.
Eight native words passed and eight adjacent words failed.

Run from this directory after building the driver above.

```sh
cd ../../../lean
export LEAN_NUM_THREADS=1
lake --packages=/workspace/lean-cloud/packages.json build UnivariateML.Family.CMPCheck
lake --packages=/workspace/lean-cloud/packages.json env python3 \
  ../validation/rounding/native/replay_conway.py cmp /tmp/cmp64
```
