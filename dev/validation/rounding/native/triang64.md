# Triangular fits with one free parameter

[Issue #90](https://github.com/JonasMoss/univariateML/issues/90) ·
[Header](triang64.hpp) · [Independent controls](check_triang64.py) ·
[Family dossier](../../../../univariateML-cpp/include/cppunivariate/distributions/triang/README.md#details)

The research pilot accepts finite binary64 observations, endpoints $a<b$
and mode $a\le c\le b$, with any two coefficients held. It uses Boost
integers on the grid $2^{-1075}$ so that inputs and binary64 midpoints
are exact. Samples above 64 observations defer. Empty samples, invalid
holds and incompatible support give `Invalid`. [Lean replay](../../../lean/UnivariateML/Family/TriangularCheck.lean)
covers all three fits.

## Free mode

An observed endpoint forces the mode to that endpoint. Observing both
makes positive likelihood impossible. Otherwise, for strictly interior
observations the log likelihood between distinct observations is a
constant minus $l\log(c-a)+r\log(b-c)$, with $l,r$ the counts to either
side. It is strictly convex there. It increases up to the first observation
and decreases after the last. Every winner is therefore observed.

For each distinct observation, compare the exact product of
$(x-a)/(c-a)$ for $x<c$ and $(b-x)/(b-c)$ for $x>c$ by cross
multiplication. An observation at the mode contributes one, including
at an endpoint. The omitted density factor $2/(b-a)$ is common to all
candidates. The returned list contains all winning words in increasing
order, with zero canonicalized to positive zero. For example, 1 and 3
both win for data $(1,3)$ on $[0,4]$.

## Free upper or lower endpoint

Reflect the lower-endpoint problem so only $b$ is free. Require $a\le c$,
every observation at least $a$, and $a=c$ if $a$ occurs. With no
observations above $c$, minimizing width gives $b=c$ when $a<c$.
If also $a=c$, every observation equals $a$ and the likelihood is
unbounded by width collapse.

Otherwise $b>\max x$ is required. Multiply the log-likelihood derivative
by $b-c$ to get

$$
\sum_{x>c}\frac{x-c}{b-x} - n\frac{b-c}{b-a}.
$$

The sum decreases strictly from infinity to zero while the subtracted
term is nondecreasing and tends to $n$. This identifies a unique global
maximum. Clear positive denominators to compare it with each rounding
cut, reversing the comparison for a reflected problem. Determine the
sign at zero and binary search the magnitude with nearest-even ties,
including the virtual successor $2^{1024}$ of the largest finite value.
An exact zero returns positive zero. A strictly negative target can round
to negative zero. Overflow returns `OutOfRange`.

Rounding preserves the parameter ordering in these fits. When a right
observation exists the rounded upper endpoint is at least that observation
and hence strictly above the mode. It may coincide with the largest
observation and give zero likelihood at the rounded coefficients.
In that case the word is certified with `in_domain=false`. For example
with $a=c=1$, two ones and the next binary64 above one, the optimal
upper endpoint exceeds the maximum by one third of an ulp.

## Lean replay

The driver passes the input words through the rational binary64 decoder.
For a mode, Lean checks that the decoded list is strictly increasing,
every entry is an observed value at the claimed height, and every
observation attaining that height is included. The knot theorem extends
this comparison to the full closed interval. The checker also requires
the canonical positive zero word.

For an endpoint, Lean starts with the positive global maximizer in width
coordinates. The score at each cut determines which side contains the
endpoint, including cuts outside the open support. Reflection negates
the cut and reverses the comparison before testing the original signed
word. The checker covers overflow in either direction. When all observations
equal the common held endpoint and mode, it proves unbounded likelihood.
Input validation, resource deferrals and the post-rounding support flag
remain outside these proofs.

## Reproduction

From this directory with Boost headers and Lean configured as in the
[audit instructions](../README.md), run

```sh
g++ -std=c++17 -O2 -Wall -Wextra check_triang64.cpp -o /tmp/triang64
python3 check_triang64.py /tmp/triang64 --lean
python3 check_triang64.py /tmp/triang64 --lean --campaign
```

The Python controls compare full rational densities at knots and endpoints,
or evaluate the unscaled log derivative at both cell boundaries in the
original coordinates. The 63 fixed requests include two exact halfway
examples with opposite parity, signed zero, extreme exponents and width
collapse. Optimized and UBSan runs each matched 34 unique results,
18 invalid, four overflow, three deferred, two multiple and two unbounded.
The 320 seeded requests gave 247 unique fits and 73 complete tied sets.

Lean accepted 42 fixed outcomes and all 320 seeded results. It rejected
59 fixed and 560 seeded mutations, including omitted winners, duplicates,
reversed lists, adjacent words and flipped zero signs. The fixed replay
includes all four overflows and both width collapses.
