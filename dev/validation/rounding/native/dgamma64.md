# Native joint discretized gamma rounding

[Issue 90](https://github.com/JonasMoss/univariateML/issues/90) ·
[Header](dgamma64.hpp) · [Driver](check_dgamma64.cpp) · [Checks](check_dgamma64.py)

The research function `certified64::dgamma::fit` takes a vector of
nonnegative signed 64-bit counts. A constant or adjacent sample has an
unattained supremum. For a range of at least two the
[computer-assisted uniqueness proof](../../../research/evaluations/2026-12-13-dgamma-uniqueness.md)
identifies the stationary point as the unique global maximum. The
[shared FLINT 3 wrapper](arb64.hpp) checks a Krawczyk inclusion and both
binary64 rounding cells, in shape and rate order. This trusts Arb and
the real uniqueness argument. No Lean checker covers these outputs.

## Derivatives on a cell

For ordinary counts the pilot ports the
[positive incomplete-gamma series](../dgamma_joint.md#endpoint-enclosures)
and its two differentiated tail bounds. For samples with minimum at
least $2^{32}$ the pilot instead bounds the conditional moments of the
latent complete-data scores. This avoids subtracting almost equal CDFs
and works even when the shape exceeds the series budget.

Write $c=x+1/2$, $v=y-c$, $u=v/c$, $L=\log(1+u)$ for a latent
observation $y$ in cell $x$. The ratio of the density at $y$ to that at
$c$ is $1+\delta=\exp((a-1)L-bv)$ at shape $a$ and rate $b$.
Enclose $\delta$ on $[-1/2,1/2]$ and require $1+\delta>0$ throughout.
Under this conditional density,

$$
E[v]=\frac{\int v\delta\,dv}{1+\int\delta\,dv},\qquad
|E[L]-E[v]/c|\le\frac{1}{4c^2}.
$$

The first identity uses cancellation of the integral of $v$ under
constant weight. The inequality uses $|\log(1+u)-u|\le u^2$ for
$|u|\le 1/2$. Bound the integrals by interval evaluation on the whole
unit cell. In coordinates $(a(1+s), b(1+t))$ the score is

$$
(a(\log(bc)-\psi(a)+E[L]),\quad a-b(c+E[v])) .
$$

Differentiating the conditional expectation adds the covariance of the
complete-data scores to the Hessian. The negative Hessian therefore has
entries $a^2(\psi'(a)-\operatorname{Var}(L))$,
$ab\operatorname{Cov}(L,v)-a$ and $a-b^2\operatorname{Var}(v)$.
The second moments lie in the corresponding ranges of $L^2,Lv,v^2$.
All bounds apply on the parameter box as well as at its center.

## Evidence and limits

The budget permits 256 distinct observations, 2048 series terms, and
48 Newton steps per starting point at 128, 256 and 512 bits. Moment
and unit-shape starts only propose points. Failure to isolate both
words returns `Unresolved` without coefficients.

With FLINT 3 development headers and the [Python dependencies](../README.md)
available, run from this directory

```sh
g++ -std=c++17 -O2 -Wall -Wextra -fno-fast-math -ffp-contract=off \
  check_dgamma64.cpp -lflint -lgmp -o /tmp/dgamma64
python3 check_dgamma64.py /tmp/dgamma64
python3 check_dgamma64.py /tmp/dgamma64 --campaign
```

Optimized and UBSan builds agreed on 19 requests. Nine pairs certified,
five suprema were unattained, three samples were invalid, and the pair
$[2^{62},2^{62}+2]$ and a 257-cell sample deferred. The driver compares
five fits to differentiated mpmath cell probabilities and checks
large-count fits with 256-bit Gauss–Legendre quadrature. These numerical
comparisons provide independent evidence. The certificates use the
interval bounds above.

In the seeded 90-sample campaign 84 pairs certified and six suprema
were unattained. Of these certifications, 83 matched Python Arb.
The conditional moment enclosure also certified the previously deferred
pair `[4583239879038509619, 4598342915216769006]`. Its shape and rate
words were `41168ea8470b1426` and `3d36a8f0b2b496c9`, both matching
the independent quadrature calculation.
