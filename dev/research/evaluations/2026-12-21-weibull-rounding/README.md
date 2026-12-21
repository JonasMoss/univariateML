# Correct rounding for the Weibull and Gumbel fits

This is a research oracle for the two free coefficients, inspired by
[CR-MLE](https://github.com/JonasMoss/ai-misc/tree/main/correctly-rounded-mle).
The [package fitter](../../../../univariateML-cpp/include/cppunivariate/distributions/weibull/mle.hpp)
already uses Gumbel. To round correctly, enclose the transform of the original
binary64 sample and keep the whole root bracket through the inverse transform.
Even rounding the exact intermediate Gumbel MLE can lose the last bit.

| Family | $y_i$ | Returned pair from $(k,b)$ |
|---|---|---|
| Weibull | $\log x_i$ | $(k,\exp b)$ |
| Inverse Weibull | $-\log x_i$ | $(k,\exp(-b))$ |
| Fréchet with fixed $\mu$ | $-\log(x_i-\mu)$ | $(k,\exp(-b))$ |
| Gumbel | $-x_i$ | $(-b,1/k)$ |

Use finite data, strictly positive arguments for every log and at least two
distinct observations. Constant valid samples have unbounded likelihood
(take $b=y_1$ and $k\to\infty$). A free Fréchet threshold changes the problem.

## One bracket certifies both coefficients

Up to data constants the mean log likelihood is
$\log k + k(\bar y-b) - \operatorname{mean}\exp(k(y_i-b))$.
For each $k>0$ it is strictly concave in $b$ with maximum at
$b(k)=\log(\operatorname{mean}\exp(k y_i))/k$.
Put $M=\max y_i$, $D=M-\min y_i$, $d_i=(M-y_i)/D$, $t=kD$.
With weights proportional to $\exp(-td_i)$ the profile derivative in $t$ is

$$
S(t)=1/t-\bar d+E_t d,\qquad S'(t)=-1/t^2-\operatorname{Var}_t d<0.
$$

$S(1)>0$ since $\bar d<1$. At $t=2n^2$, $t\bar d\ge2n$ and
$t E_t d\le n/e$ by $u e^{-u}\le1/e$ and the weight of the maximum.
Hence the unique root is the global maximum. The log moment generating
function is strictly convex and vanishes at zero, so its secant slope
$b(k)$ increases strictly. Evaluate it at **both** bracket endpoints as
$M+D\log(\operatorname{mean}\exp(-td_i))/t$. This gives an enclosure even
when the shape and scale need very different numbers of bits.

[rounded.py](rounded.py) bisects using Arb ball signs, restarting at higher
precision on uncertainty. It accepts only when the two exact dyadic bounds
for each public coefficient round to identical finite binary64 bits under
CPython's nearest-even Fraction conversion. This trusts Arb and CPython.
A finite budget can raise an error. There is no package change, fast path,
log-likelihood rounding claim or formal verification.

## Can an exact rounding tie prevent termination?

**Weibull shape, unconditional.** For algebraic positive data, any positive
rational candidate $k$ gives algebraic normalized weights proportional to
$x_i^k$. The root equation would express $1/k$ as a linear form in logs of
algebraic numbers with algebraic coefficients. Baker's theorem makes a
nonzero such form transcendental. This also handles reciprocal data and
fixed algebraic threshold excesses. Thus dyadic bisection in *shape* can
always decide a midpoint. The prototype bisects in normalized $t$ instead.

**Weibull scale, conditional argument.** Assume [real Schanuel](../../transcendence/README.md)
(SC). Suppose the fitted scale $a$ is algebraic. Write $l_i=\log(x_i/a)$,
$u_i=k l_i$, $w_i=\exp u_i$. The original scores give

$$
\sum w_i=n,\qquad 1=\frac{1}{n}\sum (w_i-1)u_i.
$$

Choose a rational basis
of the $u_i$ from among them, of size $r>0$. Clear denominators in their
coordinates by dividing the basis by a common integer. The $w_i$ are
Laurent monomials in the exponentials of that rescaled basis. Their sum
is nonconstant (positive coefficients and at least one nonzero exponent).
Hence the field of weights has transcendence degree at most $r-1$.
The second equation is a nontrivial affine relation on the basis over that
field. Consequently the joint degree of $u,w$ is at most $2r-2$.

Now choose corresponding basis logs $L_j$ of the $l_i$. SC makes these
$r$ logs algebraically independent since their exponentials are algebraic.
The field of $l,u,w$ has degree at most $2r-1$ by adjoining $k$ to $u,w$.
SC applied to $l,u$ forces a nonzero intersection between the rational spans
of $L$ and $kL$. Thus $k=A(L)/B(L)$ for rational linear forms. They are
independent by the unconditional irrationality of shape. The intersection
has dimension exactly one. Indeed any second representation $C/E$ gives
the polynomial identity $AE=BC$ by independence of the logs, so coprimality
forces proportional representations. Hence $l,u$ have rank $2r-1$.
By homogeneity $k=A(kL)/B(kL)$ lies in the field of $u$, so all the $l_i$
do too. The bound $2r-2$ therefore contradicts SC at rank $2r-1$.
This proves conditional transcendence of scale, also for inverse Weibull
and fixed-threshold Fréchet by reciprocation. No SC assumption enters a
successful numerical certificate.

**Gumbel, unconditional for rational inputs.** A rational candidate for
$1/k$ makes the profile equation a linear combination of exponentials of
distinct algebraic numbers after grouping equal observations and clearing
the weight denominator. Its coefficient at the largest $y$ is proportional
to $1/k+\bar y-\max y$, which might vanish, but the coefficient at the
smallest is strictly positive. Lindemann–Weierstrass excludes equality.
For rational $b$, all $y_i-b$ are integer multiples of some rational $h>0$.
The first score makes $\exp(kh)$ algebraic by a nonconstant Laurent polynomial,
and the second then makes $1/k$ algebraic, contradicting Hermite–Lindemann.

The midpoint arguments concern the exact outputs. To guarantee progress
even for an exact internal score zero, a refinement algorithm can try two
distinct interior probes at increasing precision and use whichever sign
resolves first. The finite prototype can instead report an unresolved sign.

## Further candidates

[Logistic](../../../../univariateML-cpp/include/cppunivariate/distributions/logis/README.md)
and [log-logistic](../../../../univariateML-cpp/include/cppunivariate/distributions/llogis/README.md)
also have unique joint fits on nonconstant valid samples. In coordinates
$(a,c)=(\text{location}/\text{scale},1/\text{scale})$ the logistic objective
is $n\log c-2\sum\log(2\cosh((cx_i-a)/2))$. Strict concavity gives a
monotone profiled score in $c$ after solving the monotone location equation.
One needs an enclosure for the whole location curve over the surviving
interval. Exact ties are real here. For adjacent binary64 observations
1 and $1+2^{-52}$ symmetry forces the logistic location to their exact
midpoint, which rounds to 1. A symmetry check handles that case.

## Reproduce

In a Python environment with python-flint 0.9.0 and mpmath 1.3.0 run
`python3 check.py` here. [check.py](check.py) checks reversal on 102 samples,
including adjacent floats, repeated extremes and subnormals. It compares
98 pairs to a 320-bit joint Newton refinement seeded by the returned fit.
This is a numerical cross-check, with subnormal seeds skipped for refinement.
