# Folded normal with one parent parameter held

[Issue #90](https://github.com/JonasMoss/univariateML/issues/90) ·
[Header](foldnorm64.hpp) · [Global theorems](../../../lean/UnivariateML/Family/FoldedNormal.lean)

`foldnorm::fit(xs, held, fixed)` takes nonnegative binary64 observations
and holds either the parent location $\mu\ge0$ or scale $\sigma>0$.
It rounds the other parameter to nearest, ties to even. The existing Lean
results identify the global fit. Numerical decisions use FLINT Arb with
no Lean replay. The joint problem can have competing global maxima and
is outside this pilot.

## Strict comparisons at a cut

For held scale, `heldScale_zero` settles the boundary exactly when
$\sum x_i^2\le n\sigma^2$. Otherwise `heldScale_positive` and
`locationScore_strictAnti` give the sign of the optimum minus a
positive cut $u$ as the sign of

$$
\sum_i x_i\tanh(x_i u/\sigma^2)-nu.
$$

If $\sum x_i\le nu$, this is strictly negative. There is a positive
observation and its hyperbolic tangent is strictly less than one.
This handles a sample mean exactly on a rounding cut even for tiny scale.

For held location put $B=\sum_i(x_i-\mu)^2$. A zero sum gives unbounded
likelihood by `heldLocation_unbounded`. Otherwise `heldLocation` and
`deriv_T_lower` identify the unique scale by a monotone variance equation.
At a scale cut $u>0$ the sign of the optimum minus the cut equals that of

$$
B-nu^2+4\sum_i\mu x_i\frac{q_i}{1+q_i},\qquad
q_i=\exp(-2\mu x_i/u^2).
$$

When $B=nu^2$, the sign is positive if any $\mu x_i>0$, zero otherwise.
This distinction changes an actual binary64 result. Hold $\mu=2^{-1022}$
and take three copies of $\mu$ and one $\mu+2^{-1074}$. The RMS residual
is exactly $2^{-1075}$. Even this tiny reflected component puts the
optimum strictly above that cut, so the answer is the least subnormal.
With $\mu=0$ the corresponding data give an exact tie and round to zero,
outside the domain of the scale. A rounded zero location remains legal.

## Arithmetic and checks

All inputs are on the $2^{-1074}$ lattice and cuts on $2^{-1075}$.
For at most 4096 observations, squared sums including cut comparisons
are below $2^{2060}$ on the $2^{-2150}$ lattice. Thus 4608 bits suffice
for the initial exact sums and any needed exact dyadic comparison.
Binary search uses consecutive nonnegative words with $2^{1024}$ as
the virtual neighbor of the largest finite value. Arb evaluates the
scores at 160, 384, 1280 or 4608 bits. Unresolved signs and oversized
samples defer. A zero sign selects the even word.

From this directory with FLINT 3, GMP and Python mpmath available, run

```sh
g++ -std=c++17 -O2 -Wall -Wextra -fno-fast-math -ffp-contract=off \
  check_foldnorm64.cpp -lflint -lgmp -o /tmp/foldnorm
python3 check_foldnorm64.py /tmp/foldnorm
python3 check_foldnorm64.py /tmp/foldnorm --campaign
```

The [control](check_foldnorm64.py) combines rational arithmetic and
high-precision posterior-weighted parent normal scores at both cell
boundaries. Optimized and UBSan builds matched 50 fixed requests
(28 certified, 16 invalid, four unbounded, two budget deferrals) and
240 seeded requests (239 certified and one unbounded). These comparisons
test the implementation and do not prove the Arb calls correct.
