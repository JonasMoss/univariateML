# Exact rational score cuts in C++17

[Native API](fit64.hpp) · [Implementation](rational64.hpp) ·
[Regression cases](test_rational64.cpp) · [Issue 90](https://github.com/JonasMoss/univariateML/issues/90)

Include `fit64.hpp` or `rational64.hpp`. In namespace `certified64`, `x`
is a nonempty `cppunivariate::span` of finite doubles. Holds are finite.
The following eight research configurations leave package fitters unchanged.

| Model | Call | Output |
|---|---|---|
| Cauchy | `student_scale(x,mu,1)` | scale |
| Half-Cauchy | `student_scale(x,mu,1,StudentLaw::Half)` | scale |
| Half-Cauchy | `half_student(x,1)` | minimum, scale |
| Location-scale Student | `student_scale(x,mu,nu)` | scale |
| Standardized Student | `student_scale(x,mu,nu,StudentLaw::Standardized)` | SD |
| Half-Student | `student_scale(x,mu,nu,StudentLaw::Half)` | scale |
| Half-Student | `half_student(x,nu)` | minimum, scale |
| Birnbaum–Saunders | `fatigue(x,mu)` | shape, scale |

The [shared result](result64.hpp) carries values only for `Certified`.
Rounding a positive coefficient to zero sets `in_domain=false`.
An overflow returns `OutOfRange` for the whole fit. Invalid inputs,
an unbounded likelihood and a finite unattained supremum have distinct
statuses. Unsupported arithmetic or an exceeded work bound returns
`Unresolved` with no values. Use the [usual arithmetic flags](certification64.md).

## Student

Require $\nu>0$ and for a public SD require $\nu>2$. Half laws allow the
threshold itself and reject smaller observations. When the threshold is free,
monotonicity for fixed scale gives the sample minimum. With $k$ observations
equal to the center, $\nu(n-k)-k$ negative gives unbounded likelihood and zero
gives an unattained supremum. In the positive case, set $B=\nu$ for scale or
$B=\nu-2$ for SD. With $r_i=(x_i-\mu)^2$ evaluate at each positive midpoint $c$

$$
(\nu+1)\sum_i\frac{r_i}{Bc^2+r_i}-n.
$$

Zero residuals may be skipped in this sum. Its sign compares the exact
coefficient to the midpoint by [StudentScaleCheck](../../../lean/UnivariateML/Family/StudentScaleCheck.lean).
The implementation accumulates a sum of fractions as a numerator and
positive denominator by cross multiplication.

## Joint Birnbaum–Saunders

Require $t_i=x_i-\mu>0$. Constant samples have unbounded likelihood.
The [shape elimination](../../../research/evaluations/2026-12-21-rounding-frontier/README.md#birnbaumsaunders-with-threshold-held)
and [Lean searches](../../../lean/UnivariateML/Family/FatigueSearch.lean)
justify independent shape and scale comparisons at the same maximum.
Here is the reduction to dyadic arithmetic used by this implementation.

Let $T=\prod t_i$, $S=\sum T/t_i$, $N=nT$, $K=T\sum t_i$.
Then $H=N/S$ and $AH=K/S$. Accumulate $\sum 1/(t_i+b)=p/q$ with
$q=\prod (t_i+b)$. The scale comparison has the sign of

$$
(Sb^2-2Nb+K)p+n(N-Sb)q.
$$

At shape cut $c$ set $r=Tc^2$, $M=N+nr/2$ and $E=M^2-KS$.
Then $m=M/S$ and $D=E/S^2$. If $E<0$ the shape exceeds the cut.
Otherwise set $z_i=St_i^2+2Mt_i+K$, $J=\prod z_i$,
$a=\sum t_i J/z_i$ and $b=\sum J/z_i$. In the conjugate product
formula, $mP-DV=(Ma+Kb)/J$ and $P-mV=Sa/J$. Thus multiplying
$u^2-Dv^2$ by $(SJ/n)^2>0$ gives the exact cut expression

$$
[r(Ma+Kb-nJ/2)]^2-E(ra-J)^2.
$$

All products and sums involving a quotient by a factor are accumulated
without division. On adding a new factor $z$ and summand $y/z$,
update the numerator to $az+yJ$ before replacing $J$ by $Jz$.

## Arithmetic and limits

The [word search](exact64.hpp) supplies integer upper midpoints in units
of $2^{-1075}$, including both range boundaries. It chooses the even word
on ties. Each search takes at most 63 comparisons. The dyadic accumulator
uses an integer exponent in units of 32 bits and signed magnitudes with
base $2^{32}$. A single schoolbook product plus limb and carry fits
in 64 unsigned bits. Addition uses a single carry bit. Subtraction
orders the magnitudes first and takes the low 32 bits after unsigned
subtraction, propagating a borrow.

The pilot classifies domain and statistical degeneracy first. For a
unique fit it allows at most 128 observations and reserves at most
4,096 limbs per operation, including space for a possible carry.
An exhausted operand propagates through all arithmetic and invalidates
the search. The cap can bind even for fewer than 128 observations.
Denominator growth is greatest for the joint shape test. To bound
the exponent, count binary64 factors including cuts and powers of two.
The largest degree is bounded by $2(n+5)^2$ in the squared shape
expression. Each factor has endpoints within 34 base-$2^{32}$ places
of zero. Even allowing another place per arithmetic operation along
a product path leaves ample room in a signed 32-bit exponent.
These are hand bounds. Lean does not verify the C++ arithmetic or control flow.

## Reproduce

Run here with assertions enabled.

```sh
g++ -std=c++17 -O2 -fno-fast-math -ffp-contract=off \
  -I../../../../univariateML-cpp/include test_rational64.cpp -o /tmp/r64
/tmp/r64
```

The tests cover the [Student examples](../StudentScaleChecks.lean),
scale ties, exact threshold subtraction, subnormals, overflow,
invalid and degenerate inputs, and budget exhaustion. The [Python
Birnbaum–Saunders control](../fatigue.py) evaluates the original
rational expressions with denominators intact.

## Cross-language checks

The [driver](compare_rational64.cpp) returns raw words. The [Python control](compare_rational64.py)
uses rational division for Student scores and the independent conjugate formula for
Birnbaum–Saunders. All 206 requests agreed, including 195 certified results,
four unattained suprema, three unbounded cases, two invalid inputs and two
overflows. The comparison includes domain flags for every returned vector.
Run from this directory with a C++17 compiler and Python 3.11.

```sh
g++ -std=c++17 -O2 -ffp-contract=off -I../../../../univariateML-cpp/include compare_rational64.cpp -o /tmp/compare-rational64
python3 compare_rational64.py /tmp/compare-rational64
```
