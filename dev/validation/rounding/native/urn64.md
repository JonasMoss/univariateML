# Exact integer winners for two urn laws

[Issue #90](https://github.com/JonasMoss/univariateML/issues/90) ·
[Header](urn64.hpp) · [Lean checker](../../../lean/UnivariateML/Family/UrnCheck.lean)

Write the parameters as marked count $m$, population $N$ and either
draws $k$ or stopping count $r$. Negative hypergeometric observations
are **total draws** including the last marked draw. The pilot returns
signed 64-bit triples. A finite list contains every maximizing triple.
For a ray the one stored triple is the first winner and every larger
population with the same other coordinates also wins.

## Six fixed-population fits

For each law hold $N$ and optionally one of the two remaining coordinates.
Enumerate the allowed counts and compare products by integer cross
multiplication. The ordinary and negative masses on support are

$$
\frac{\binom m x\binom{N-m}{k-x}}{\binom N k},
\qquad
\frac{\binom{x-1}{r-1}\binom{N-x}{m-r}}{\binom N m}.
$$

Stopping at zero gives a point mass at zero. Missing positive support
is invalid. Grids above $N=80$ or 128 observations defer.
Lean recomputes rational scores. Given a positive anchor,
`Accept.correct` proves membership in the submitted set equivalent
to being an allowed global maximum of the real likelihood. It covers
both omitted ties and spurious entries. It does not certify invalidity.

## Three unknown-population fits

Hold $m$ and $k$ or $r$. Start at $m+k-\min x$ or $m+\max x-r$.
With $t=N+1$, the factors in $L(N+1)/L(N)$ are respectively

$$
\frac{(t-m)(t-k)}{t(t-m-k+x)},\qquad
\frac{(t-m)(t-x)}{t(t-m-x+r)}.
$$

For positive held counts, once the product is at most one it stays
strictly below one at later populations. See
[population_single_crossing](../../../lean/UnivariateML/Family/Hypergeometric.lean)
and [white_single_crossing](../../../lean/UnivariateML/Family/NegHypergeometric.lean)
with failures $x-r$ and unmarked count $N-m$.
For ordinary data with a positive observation the product differs from
one by $-\sum x/t+O(t^{-2})$. For positive stopping count it is
$1-\sum_i r/t+O(t^{-2})$. A crossing therefore exists.
Binary search finds the first one, retaining both neighbors at equality.
If the first feasible point exceeds int64 or the ratio at its upper
limit is at least one, some winner is out of range. The pilot returns
overflow without a partial list. The search admits up to 128 observations.

For example $m=k=2^{27}$ and $x=1$ give equality at $t=2^{54}$.
Both $2^{54}-1$ and $2^{54}$ win, although binary64 conflates them.
All-zero ordinary data with positive counts approach a supremum at
infinity. A zero draw or marked count instead gives a ray for zero
data, as does a zero stopping count in the negative law.

For the negative law with only $m$ held and positive data, try
$1\le r\le\min(m,\min x)$. For each $r$ search from the first feasible
population through $\lfloor m\max x/r\rfloor$. Every subsequent step
strictly decreases the likelihood because $tr>mx$ for every observation.
The limits are 256 for both $m$ and the largest observation, 64 observations
and 4096 points total. Exceeding a budget defers the entire comparison.

[UrnPopulationCheck](../../../lean/UnivariateML/Family/UrnPopulationCheck.lean)
checks the first crossing by evaluating the proposed ratio and, when
feasible, the preceding ratio. This takes at most two ratio evaluations
even for the tie at $2^{54}$. For a free stop, the driver supplies one
first crossing per feasible stop. Lean checks each crossing, compares
rational likelihoods across all conditional winners and proves that the
submitted set contains exactly the global maximizers. For $m=3$ and
total draws $(3,5)$ the two winners $(N,r)=(6,2)$ and $(5,3)$ illustrate
why comparing across stops matters.

For all-zero observations Lean checks the first point of an infinite
ray or the absence of any finite maximizer. Parsing, invalidity,
overflow and resource deferrals remain outside these proofs.

## Reproduction

From this directory with Boost headers available and Lean configured as
in the [audit instructions](../README.md), run

```sh
g++ -std=c++17 -O2 -Wall -Wextra check_urn64.cpp -o /tmp/urn
python3 check_urn64.py /tmp/urn --lean
python3 check_urn64.py /tmp/urn --campaign --lean
```

The [control](check_urn64.py) uses falling factorials on small samples
and analytic large cases. Optimized and UBSan builds matched 45 fixed
and 519 campaign requests. The campaign had 159 unique, 44 finite multiple,
seven ray, one unattained, 305 invalid and three deferred results.
Lean accepted 28 fixed and 211 campaign outcomes, including every finite
winner set, ray and unattained result. It rejected 68 fixed and 485 campaign
alterations, including shifted crossings and omitted ties.
