# Two Weibull extensions at fixed exponent or with a single free coefficient

[Issue #90](https://github.com/JonasMoss/univariateML/issues/90) ·
[Header](weibullextra64.hpp) · [Controls](check_weibullextra64.py)

For each of exponentiated Weibull and power generalized Weibull (PGW),
`joint` holds the exponent and returns scale and shape. The three
`scalar` calls hold the other two coefficients in public order
(scale $a$, shape $b$, exponent $c$). All inputs must be finite and
positive. This research pilot uses Arb without numerical Lean replay.

## Why one root suffices

Set $z=b\log(x/a)$ and $t=\exp z$. Up to data constants each log density
is $\log b+\log c+F(z)$. For exponentiated Weibull,

$$
F=z-t+(c-1)\log(1-e^{-t}),\quad
F'=1-t+(c-1)h,\quad -F''=t+(c-1)h(t+h-1),
$$

where $h=t/(e^t-1)$. Since $0<h<1$ and $0<t+h-1<t$
(use $1-e^{-t}<t$), curvature is strictly positive even for $c<1$.

For PGW set $p=t/(1+t)$ and $v=(1+t)^c-1$. Then

$$
F=z+(c-1)\log(1+t)-v,\quad F'=1-p-cpv,
\qquad -F''=p(1-p)(1+cv)+c^2p^2(1+v)>0.
$$

Take $A=\max x$, $u=b\log(A/a)$, so $z=u+b\log(x/A)$.
Strict concavity in $(u,b)$ follows from the curvature and $\log b$.
Both kernels decrease to minus infinity at least linearly in the
tails. As $b$ grows for nonconstant data the spread of $z$ grows
linearly, so the best likelihood tends to zero. As $b$ tends to zero
the bounded kernel and $\log b$ give the same conclusion. Escape
in $u$ at bounded positive shape also loses. Constant data allow
unbounded likelihood by keeping $z$ fixed and sending $b$ to infinity.

Holding scale restricts the chart to a line. The same tail argument
works whenever any observation differs from scale. Otherwise the
likelihood is unbounded. Holding shape leaves only the intercept free.
The scale and shape comparisons sum $-F'$ and $1+zF'$ respectively,
each a positive multiple of the corresponding derivative.

With only exponent free, the scores times $c$ per observation are
$1+c\log(1-e^{-t})$ and $1-w(e^w-1)$ respectively, with
$w=c\log(1+t)$. Each falls strictly from one to minus infinity.

See the existing [exponentiated Weibull](../../../research/evaluations/2026-11-25-expweibull-math-report.md)
and [PGW](../../../research/evaluations/2026-11-25-pgw-math-report.md)
analyses for the other holds and limiting models.

## Certifying words

The joint solver uses [Krawczyk inclusion](arb64.hpp) on the two
score components. Both rounding cells must contain the corresponding
images of the same root enclosure, including $a=A\exp(-u/b)$.
Each precision allows 100 damped steps, up to 1280 bits.

Scalar fits binary search the positive binary64 words using exact
dyadic midpoints up to the overflow cut. An exact zero selects the
even word. At ambiguous scale cuts the pilot can compare rationally
for integral $b,c\le8$ with at most 32 observations, requiring $c=1$
for exponentiated Weibull. For example, at $b=c=1$ the optimal scale
for two adjacent observations lies exactly halfway between them.

For $t>4096$, $h<2t e^{-t}<2^{-5000}$. For $t>1024$,
$|\log(1-e^{-t})|<2e^{-t}<2^{-1200}$. Symmetric balls enclosing
these tails avoid evaluating nested exponentials. An unresolved cut
at 4608 bits, a failed root enclosure or a sample above 128 can defer.
A positive coefficient rounding to zero gives `in_domain=false`.

## Reproduction

From this directory with Boost headers, FLINT 3, GMP and mpmath installed

```sh
g++ -std=c++17 -O2 -Wall -Wextra -fno-fast-math -ffp-contract=off \
  check_weibullextra64.cpp -lflint -lgmp -o /tmp/wextra
python3 check_weibullextra64.py /tmp/wextra
python3 check_weibullextra64.py /tmp/wextra --campaign
```

Optimized and UBSan builds matched 98 fixed requests and certified all
256 seeded fits. Controls use exact means for midpoint ties, numerical
differentiation of scalar log densities and a 320-bit joint solve in
rescaled coordinates initialized at the returned pair. These numerical
checks are regression evidence. The global argument and enclosures
supply the certification.
