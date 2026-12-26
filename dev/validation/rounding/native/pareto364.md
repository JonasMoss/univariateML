# Pareto III with a fixed minimum

[Issue 90](https://github.com/JonasMoss/univariateML/issues/90) ·
[Native pilot](pareto364.hpp) · [Driver](check_pareto364.cpp) ·
[Comparisons](check_pareto364.py)

`certified64::pareto3::fit(xs, mu)` returns shape and scale in that order.
The overload taking `Hold::Shape` or `Hold::Scale` and a positive held
value returns only the free coefficient. The pilot requires finite inputs
and strictly positive excesses $y_i=x_i-\mu$, matching the
[fit domain](../../../../univariateML-cpp/include/cppunivariate/distributions/pareto3/README.md#details).
The [real model results](../../../lean/UnivariateML/Family/Transfers3.lean)
give uniqueness and characterize the unbounded cases. Numerical checking
uses [FLINT Arb](arb64.md) without Lean replay.

A binary64 difference needs at most 2099 bits in units of $2^{-1074}$.
Use 4200 bits for the differences and their pairwise products, even when
an excess exceeds the largest finite double. For sorted excesses, if
all opposite products equal $P$, the log data are reflection symmetric.
At scale $\sqrt P$ the location score cancels in pairs for every shape.
This covers constant data with shape held, two-point joint fits and
exact midpoint ties in the scale.

## Joint shape and scale

Write $y_0$ for the least excess, $v_i=\log(y_i/y_0)$, $b$ for shape
and $u=b\log(\sigma/y_0)$ for scaled log scale. Evaluate small spacings
with $\log(1+(y_i-y_0)/y_0)$. With $t_i=\tanh((bv_i-u)/2)$ and
$d_i=(1-t_i^2)/2$, the score and negative Hessian are

$$
g=\begin{pmatrix}\sum t_i\\n/b-\sum v_i t_i\end{pmatrix},\qquad
H=\begin{pmatrix}
\sum d_i&-\sum v_i d_i\\
-\sum v_i d_i&n/b^2+\sum v_i^2d_i
\end{pmatrix}.
$$

The Hessian of the log likelihood is negative definite. For nonconstant
data the [shared inclusion test](arb64.md#joint-inclusion) therefore
certifies the global maximizer when it encloses a root. Map the entire
box back to $(b,y_0\exp(u/b))$ before checking binary64 cells. A constant
sample gives an unbounded likelihood as shape increases.

## One free coefficient

For fixed shape, the sum of the $t_i$ decreases strictly with scale.
For fixed scale $s$, the score in log shape is
$n-\sum_i r_i\tanh(r_i/2)$ where $r_i=b\log(y_i/s)$. This decreases
strictly from $n$ to negative infinity unless every $y_i=s$, in which
case the likelihood is unbounded. Compare signs at exact binary64
midpoints. Exact zero uses nearest-even parity. Overlap triggers another
precision or a deferral.

The pilot limits general fits to 4096 observations and tries 128, 256
and 512 bits with at most 96 Newton steps per joint attempt. A failed
check returns no words. The installed fitter and U1 remain unchanged.

## Reproduction

Run from this directory with FLINT 3 and mpmath available.

```sh
g++ -std=c++17 -O2 -Wall -Wextra -fno-fast-math -ffp-contract=off \
  -I../../../../univariateML-cpp/include check_pareto364.cpp -lflint -lgmp -o /tmp/p3check
python3 check_pareto364.py /tmp/p3check
python3 check_pareto364.py /tmp/p3check --campaign
```

The optimized build and the build replacing `-O2` with
`-O1 -fsanitize=undefined -fno-sanitize-recover=all` agreed on 58 fixed
requests and 120 seeded fits. The fixed requests gave 25 certified fits,
23 invalid requests, four overflows, three unbounded likelihoods and
three size deferrals. All 40 seeded fits per configuration certified.
Comparisons solve a normalized logistic location and spread system or
check held scores independently at 320 bits. Reflection cases use exact
fractions for the two squared scale cuts. Tests include both tie directions,
subnormal scale, extreme thresholds and excesses whose binary64 images
coincide.
