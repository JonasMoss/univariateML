# Shifted Gompertz conditional and joint fits

[Issue #90](https://github.com/JonasMoss/univariateML/issues/90) ·
[Header](sgomp64.hpp) · [Controls](check_sgomp64.py) ·
[Family dossier](../../../../univariateML-cpp/include/cppunivariate/distributions/sgomp/README.md#details)

The research pilot takes a nonempty finite nonnegative binary64 sample.
Hold the rate $b>0$ or shape $\eta\ge0$ to estimate the other, or use
the restricted joint fit below. Existing Lean theorems
[held_rate_unique and held_shape_rate_unique](../../../lean/UnivariateML/Family/ShapeFacesShiftedGompertz.lean)
give conditional uniqueness. Lean checks the shape at held rate.
Rate and joint numerical replay remain open under #90.

## Comparing with positive cuts

Write $z_i=bx_i$, $v_i=e^{-z_i}$, $u_i=1-v_i$ and $d_i=1+\eta u_i$.
At a positive shape cut evaluate the shape score

$$
\sum_i (u_i/d_i-v_i).
$$

It decreases strictly when any observation is positive and has negative
limit. A nonpositive initial score selects zero. The sign at each
positive cut compares the optimum with the cut even in that boundary
case. For all zeros the maximum is also at zero.

For free rate the all-zero sample has unbounded likelihood. Otherwise
the rate log likelihood is strictly concave with negative infinite
limits at both ends. At a positive rate cut use the score times $b$,

$$
n-b\sum_i x_i+\eta\sum_i z_i v_i(1+1/d_i).
$$

The first two terms are exact with 4608 bits. The input sum on the
$2^{-1074}$ grid uses at most 2110 bits for 4096 observations. A midpoint
has at most 54 significant bits and the full product and subtraction
lie on the $2^{-2149}$ grid with magnitude below $2^{2061}$.
At shape zero this settles every comparison. At positive shape the
remaining sum is strictly positive, so even exact baseline equality
selects the upper side.

The search compares adjacent binary64 midpoints with ties to even,
using a virtual $2^{1024}$ successor for overflow. FLINT Arb encloses
both $v_i$ and $u_i$ directly via exp and expm1. Inconclusive comparisons
at 4608 bits or samples above 4096 observations defer.

## Joint fit for at least half zeros

Let $k$ observations be zero. For each $b>0$ the shape score at zero is
$n-2\sum_i v_i$. When $2k\ge n$ this is strictly negative since each
positive observation contributes a strictly positive exponential, and
for all zeros the score is $-n$. Thus the unique best shape for every
rate is zero. With positive exposure the unique joint fit in public order
is $(n/\sum_i x_i,0)$, certified using only exact dyadic comparisons.
For instance, $(0,1)$ gives $(2,0)$. Constant samples have unbounded
joint likelihood by the dossier argument. Other samples with fewer than
half zeros defer because distinct joint maxima are possible.

## Lean replay

The [driver](check_sgomp64.py) requests [exponential witnesses](arb64.md#exponential-certificates)
from the same executable after the fit. [Lean](../../../lean/UnivariateML/Family/ShiftedGompertzCheck.lean)
checks each proposal against the exact rational product of the original
data and rate for the shape fit. The rate fit uses separate proposals
at each binary64 cut. At shape zero no proposals are needed. The joint
checker verifies the zero count and both output words. For constant
joint data and all-zero data at held shape, Lean proves divergence
along an explicit path.
The [proof](../../../research/arb-exponential-replay.md) covers the zero
boundary and overflow. It requires strict signs at positive cuts. Input
conversion, invalidity and resource deferrals are outside this checker.

## Reproduction

From this directory with FLINT 3 (tested with 3.1.3), GMP, mpmath and [Lean](../README.md), run

```sh
g++ -std=c++17 -O2 -Wall -Wextra -fno-fast-math -ffp-contract=off \
  check_sgomp64.cpp -lflint -lgmp -o /tmp/sg90
python3 check_sgomp64.py /tmp/sg90 --lean
python3 check_sgomp64.py /tmp/sg90 --lean --campaign
```

Optimized and UBSan builds matched 61 fixed requests (26 certified,
19 invalid, eight overflow, five deferred and three unbounded) and
certified all 240 seeded requests. Python checks adjacent cell signs
using rational arithmetic and high-precision mpmath score evaluation.
The controls include rates on opposite sides of $\log 2$ for one unit
observation, shape overflow and the joint half-zero threshold.
Lean accepted all 37 fixed estimates, overflows and unbounded cases
and all 240 seeded estimates. It rejected 455 mutations of results,
constant data claims and exponential witnesses.
