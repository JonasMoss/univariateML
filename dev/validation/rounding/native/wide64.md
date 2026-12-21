# Wide exponents for native joint fits

[Shared API](certification64.md) · [Residual bounds](binary64.md) ·
[Issue 90](https://github.com/JonasMoss/univariateML/issues/90)

The shared `certified64::fit` retries the five joint profiles if an input
magnitude triggers the exponent guard. Fréchet currently requires threshold
zero for this retry. Invalid, constant and oversized samples and unsupported
arithmetic retain their original outcomes. The following bounds are a
hand analysis under the original kernel assumptions. They establish no
portable Lean verdict.

## Positive samples

Write the high and low observations as binary significands times exact
powers of two. If the first significand is smaller, double it and decrement
the exponent difference. The log ratio becomes $k\log 2+\log(a/b)$
with $0\le k\le2097$ and $1\le b\le a<4$. This works even for subnormal
inputs and preserves adjacent gaps. The terms have the same sign.
The existing log increment bound, the table bound on log 2 and one
double-double multiply and add give relative error below $4.01\,10^{-27}$.
This still meets the profile budget of $5\,10^{-27}$ after division by
the trial scale. Use scalar reductions for these distances.

For [log-logistic](../llogistic.md) keep the existing contraction test.
When computed $|a|+D/S\le8$, the true predictors have magnitude below 9
and their errors are below $5\,10^{-26}$ by the distance and arithmetic
bounds. The exponential kernel costs $10^{-26}$ relative and the
logistic transform has derivative at most half in log units. Including
the double-double subtraction and division gives absolute T errors below
$10^{-25}$. Each $zT$ error is below $10^{-24}$.
The reduction depth is at most 36, contributing less than $10^{-28}$
absolute even to that product mean. Thus $(1+M)10^{-23}$ covers the
correction error including multiplication by the preconditioner with norm
at most M. Keep the original Hessian and defect budgets.

Reconstruct scale as a significand times a separate power of two.
Reduce the log offset by the nearest computed integer multiple of log 2
before exponentiating. For offsets below 1500 in magnitude the multiplier
is at most 2165, leaving a residual below 0.35 in magnitude. The product,
subtraction and log 2 error cost less than $10^{-26}$ absolute by the
kernel bounds. Including the exponential and significand multiplication
fits the reconstruction allowance of $10^{-25}$ relative. In the logistic
case require $S\le1500$. Even with correction error $E<10^{-8}$ the
log-scale perturbation $1.001SE$ still gives relative error below $1.2SE$.

## Real samples

Divide by the largest magnitude's binade power. Each scaled observation
smaller than $2^{-200}$ in magnitude is represented by zero with that
absolute error bound. The rest scale exactly. If any were clipped, reject
exact reflection shortcuts and require fitted scale at least $2^{-60}$
in normalized units. Both pilot corrections move the proposed scale by
less than a factor of two, so the trial scale exceeds $2^{-61}$.

For Gumbel the true minimum moves by at most $2^{-200}$. Taking distances
from this true minimum changes each standardized distance by less than
$2^{-138}$. With distances below 256, this adds less than $10^{-35}$ to
each of the mean distance and weighted moments through degree two
(use the relative weight change below $2^{-137}$). The residual and
slope bounds retain slack. The anchor change itself is below
$2^{-139}$ times the trial scale. For [logistic](../logistic.md) the
computed origin can remain fixed as an arbitrary coordinate choice.
Each predictor perturbation is then below $2^{-139}$. The bounds
$|T|\le1$, $|T'|\le1/2$, $|w'|\le1/4$ and $|z|<257$ give changes below
$10^{-35}$ in each score and Hessian entry. These perturbations fit
inside the existing residual and contraction margins. As an additional
guard, require both cells to pass again with doubled radii after clipping.

For all models, shifting a certified word and its two half gaps by the
same power of two preserves ties-to-even ownership in the normal interior.
Refuse any shifted coefficient reaching the smallest normal magnitude
or below, or overflowing. This avoids double rounding on a different grid.

## Checks

Run in this directory with Python 3.11+ and python-flint 0.9.0.

```sh
flags="-std=c++17 -O2 -march=native -fno-fast-math -ffp-contract=off -I../../../../univariateML-cpp/include"
g++ $flags check_wide64.cpp -o /tmp/wide64
python3 check_wide64.py /tmp/wide64
g++ $flags check_certification64.cpp -o /tmp/cert64
python3 check_certification64.py /tmp/cert64
```

The [driver](check_wide64.py) compares both words against independent Arb
solves. All 80 extreme requests on seeds 2901 and 7319 matched, along with
22 additional cases covering signed data, uniform rescaling, the smallest
subnormal and the largest finite word. These finite checks measure native
coverage only.
