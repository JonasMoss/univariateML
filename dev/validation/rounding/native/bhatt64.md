# Bhattacharjee conditional fits

[Issue #90](https://github.com/JonasMoss/univariateML/issues/90) ·
[Header](bhatt64.hpp) · [Checks](check_bhatt64.py) ·
[Family dossier](../../../../univariateML-cpp/include/cppunivariate/distributions/bhatt/README.md#details)

The model adds independent centered uniform noise of half-width $a\ge0$
to a normal variable with location $\mu$ and scale $\sigma>0$.
The three scalar calls take the two remaining parameters in public order
$(\mu,\sigma,a)$. The joint calls hold either $a$ or $\sigma$.
This C++17 pilot uses FLINT Arb without numerical Lean replay.

## Fixed physical half-width

At $a=0$ use the normal mean and RMS residual around the real sample
mean or held location. Zero RMS gives unbounded likelihood.

For $a>0$, each log density is the log of a standard normal interval
mass minus $\log(2a)$. The endpoints $l,r$ are
$(x-\mu\pm a)/\sigma$, with the minus sign for $l$.
The dossier proves concavity in $(-\mu/\sigma,1/\sigma)$ by Prékopa's
theorem. Each hold of location or scale imposes an affine constraint.
If scale is free and a closed interval of width $2a$ covers the sample
with compatible center, its limiting likelihood as scale vanishes
strictly dominates every finite fit, including the endpoint penalties
derived in the dossier. Return `Unattained`. Otherwise the optimum is
attained. Two distinct maximizing points would force constancy on their
segment by concavity and on the whole feasible line by analyticity.
A nonhorizontal line reaches inverse scale zero, where interval masses
vanish. Horizontal lines lose at infinite location. Thus a stationary
point identifies the unique maximum.

Write $p=\phi(l)/(\Phi(r)-\Phi(l))$ and similarly $q$ at $r$.
Location and scale scores times scale sum $p-q$ and $lp-rq$ respectively.
For the latter, each term equals the mean of $Z^2-1$ under the truncated
standard normal on $[l,r]$. Thus a gap
$\max |x-\mu|-a>\sqrt n\,\sigma$ certifies a positive score without
evaluating tiny tails. Both searches test dyadic rounding cuts directly,
including ties to even and overflow. Reflection symmetry gives the exact
location from the sample mean.

For joint fitting let $R=\max x-\min x$, $b=R/\sigma$ and
$u=(\min x-\mu)/\sigma$. Each interval endpoint has form $u+bL$
or $u+bU$ with $L,U=(x-\min x\pm a)/R$. For column vectors
$v=(1,L)$ and $w=(1,U)$ the score vector is $g=qw-pv$ and the negative
Hessian is $gg^T+rqww^T-lpvv^T$. A [Krawczyk inclusion](arb64.hpp)
must give both public rounding cells after mapping the same root box
back to location and scale. Symmetric samples instead use the scale
search at the exact midpoint.

## Fixed Gaussian scale and free width

The [normal domination argument](../../../../univariateML-cpp/include/cppunivariate/distributions/bhatt/README.md#details)
proves that $a=0$ wins uniquely if $\sum(x-\mu)^2\le n\sigma^2$.
For free location use the exact mean in this test. Above that bound
both calls defer. Dyadic sums and cleared second moments fit exactly
at 4608 bits since input magnitudes on the least subnormal grid use
at most 2098 bits and the sample size is at most 128.

## Validation

Empty samples and illegal inputs are invalid. Larger samples, unresolved
signs at 4608 bits or failed joint inclusion after 96 steps per precision
through 1280 bits defer. A positive scale rounding to zero returns
`in_domain=false`. With FLINT 3, GMP and mpmath installed, run here

```sh
g++ -std=c++17 -O2 -Wall -Wextra -fno-fast-math -ffp-contract=off \
  check_bhatt64.cpp -lflint -lgmp -o /tmp/bhatt90
python3 check_bhatt64.py /tmp/bhatt90
python3 check_bhatt64.py /tmp/bhatt90 --campaign
```

Optimized and UBSan runs matched 66 fixed requests (30 certified,
18 invalid, nine deferred, seven unattained, one unbounded and one
overflow) and certified all 200 seeded fits. Controls use exact rational
moments, 320-bit differentiation of the interval log likelihood at both
scalar cuts and joint numerical refinement initialized at the reported pair.
