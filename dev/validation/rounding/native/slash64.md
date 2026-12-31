# Slash scale, location and balanced pairs

[Issue #90](https://github.com/JonasMoss/univariateML/issues/90) ·
[Header](slash64.hpp) · [Controls](check_nigslash64.py)

The three research calls use the [signed midpoint search](arbsearch64.hpp)
and FLINT Arb without numerical Lean replay. They admit up to 128
observations and 4608 bits. Unresolved comparisons defer.

## Scale at held location

With $z=(x-\mu)/s$ and $t=z^2/2$, the log-scale score sums
$1-2t/(e^t-1)$, extended by $-1$ at zero. Each nonzero residual
contributes a strictly decreasing function of scale, tending from
one to minus one. For $k$ matches at the held location, the left
limit is $n-2k$. A strict minority gives a unique root. Equality
gives an unattained finite limit, and a majority gives divergence
since likelihood has order $s^{n-2k}$ at zero. For $t>4096$ the
omitted term is bounded by $4te^{-t}<2^{-5000}$.

## Location at held scale

Up to constant factors the kernel is
$\int_0^1\exp(-wz^2/2)\,dw$. For the normalized integrand as a
density on $w$, its log integral has first and second derivatives

$$
-z E[w],\qquad -E[w]+z^2\operatorname{Var}(w).
$$

Thus any optimum lies in the sample range. If the range is at most
the scale, every residual there has $|z|\le1$. The second derivative
is strictly negative since $\operatorname{Var}(w)<E[w]$. This supplies
a global check without needing estimated derivative bounds.
For asymmetric data compare the location score via
$\sum (1-t/(e^t-1))/z$, with zero contribution at zero. Reflection
symmetry gives the exact midrange. Wider samples defer because
separate global peaks are possible.

## Both free

For [two distinct levels with equal counts](../../../research/evaluations/2026-12-16-slash.md#the-balanced-pair)
the unique maximizing location is their midpoint. Compute it exactly
and solve the scale equation there before rounding either coordinate.
For $0$ and $2^{-1074}$ both words are positive zero. The real scale
is positive, so the result has `in_domain=false`. A strict majority
at an extreme gives divergence. The joint pilot defers other samples.

## Checks

Use the [shared reproduction commands](nig64.md#reproduction).
Slash contributes 42 fixed and 144 seeded cases. The checks use exact
rational midpoints and high-precision scores at both cell boundaries.
Optimized and UBSan builds matched the fixed checks and certified
all seeded fits.
