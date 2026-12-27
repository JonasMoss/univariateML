# Transformed fits and gamma scores

[Tracker #90](https://github.com/JonasMoss/univariateML/issues/90) ·
[Contract](README.md) · [Verifier](transformed.py) · [Fixtures](transformed.jsonl)

This Python experiment covers 24 configurations. For each row, estimate
both coefficients or supply one held value. Observation and parameter
words represent exact binary64 values. Only free coefficients are checked.

| Family | First | Second | Observation support |
|---|---|---|---|
| lnorm | meanlog | sdlog | positive |
| logitnorm | mu | sigma | strictly between zero and one |
| pareto | a | b | positive, at least b |
| power | alpha | beta | positive, at most alpha |
| gamma | shape | scale | positive |
| invgamma | alpha | beta | positive |
| lgamma | shapelog | ratelog | above one |
| naka | shape | scale | positive |

From this directory with python-flint 0.9.0 installed, for example,

```python
from transformed import verify, replay
from verifier import decode

r = verify([2., 3., 4.], "gamma")
assert r["decision"] == "certified" and r["candidate_in_domain"]
fit = {k:decode(c["candidate"]) for k,c in r["coefficients"].items()}
assert verify([2., 3., 4.], "gamma", candidate=fit)["decision"] == "certified"
replay(r)
r = verify([2., 3., 4.], "gamma", held={"shape": 2.}, candidate={"scale": 1.5})
assert r["decision"] == "certified"
```

The sample must be nonempty and finite. Held values must be finite and
positive except for the two unrestricted transformed normal locations.
Incompatible support is invalid input. Check the statistical outcome
before inspecting any rounding decision. Constant samples have unbounded
likelihood with both coefficients free. Conditional cases are given below.
The family dossiers give the global existence arguments.

## Normal transforms

[Normal engine](transformed_normal.py). Transform by log or log odds.
The change of variables adds a parameter-independent term. The free
location is the mean of the transformed data. Free spread is the root
mean squared distance from the exact fitted or held location. Centering
at a sample median keeps the spread calculation local. For $v>u$ the
log gap is $\log1p((v-u)/u)$. For log odds add
$\log1p((v-u)/(1-v))$. This retains information when rounded absolute
logs coincide.

The transformed sum is the log of a positive rational product P. If
$P=1$, use exact +0 for the free location. For log-normal data this
requires all inputs to be powers of two with exponents summing to zero,
since dyadic denominators cannot cancel odd numerator factors. For logit
data compare the two integer products from $x=p/q$ and odds $p/(q-p)$.
If $P\ne1$, the location cannot be a binary64 midpoint. Otherwise
exponentiating n times a nonzero algebraic number would give rational P,
contradicting Hermite–Lindemann.

With spread held, location is unique even on constant data. With location
held, spread collapses only when every transformed observation equals
that hold. By the same transcendence result a binary64 hold can equal
the log of a positive rational only at zero. This detects collapse at
all ones or all halves respectively. A hold equal to a rounded log may
still give a strictly positive spread.

## Pareto and power

[Endpoint engine](transformed_endpoint.py). For every positive shape the
optimal free endpoint is the sample minimum for Pareto and maximum for
power by monotonicity on the feasible set. This remains true when shape
is held and observations coincide. Use the exact endpoint b, held or
fitted. Write S for the sum of $\log(x_i/b)$ for Pareto or $\log(b/x_i)$
for power. Accumulate nonnegative log1p increments from rational gaps.
The shape-dependent log likelihood is $n\log k-kS$ up to a constant.
For $S=0$ a free shape diverges. Otherwise $k=n/S$ is the unique
maximizer. Since S is the log of a rational greater than one,
Hermite–Lindemann also excludes any algebraic shape, including midpoint
ties. Finite precision budgets can still run out.

## Four gamma fits

The [C++ pilot and Lean replay](native/gamma64.md) cover the twelve
joint and single-hold configurations below.

[Gamma engine](transformed_gamma.py). Let k be shape, m the arithmetic
mean of the transformed observations y, and L the mean of their logs.
The transformations have parameter-independent Jacobians.

| Family | y | Fitted second coefficient given k |
|---|---|---|
| gamma | $x$ | scale $m/k$ |
| invgamma | $1/x$ | rate $k/m$ |
| lgamma | $\log x$ | rate $k/m$ |
| naka | $x^2$ | gamma mean $m$ |

With shape held, these formulas are unique even on constant samples.
Use rational arithmetic whenever m is rational. With both parameters
free the profile equation is
$$
 g(k)=\log k-\psi(k)=\log m-L.
$$
The trigamma series gives $\psi'(k)=\sum_{j\ge0}(k+j)^{-2}>1/k$
by comparison with its integral. Thus g decreases strictly. Binet's
integral gives
$$
 g(k)=\frac1{2k}+2\int_0^\infty
 \frac{t}{(k^2+t^2)(e^{2\pi t}-1)}\,dt
 \quad\Longrightarrow\quad
 \frac1{2k}<g(k)<\frac1{2k}+\frac1{12k^2}.
$$
This proves the endpoint limits and often settles the sign without
subtracting nearly equal large logarithms and digamma values. Otherwise
use Arb log and digamma directly. For nonconstant data the right side
is positive by strict Jensen, and the profile score changes from positive
to negative at the unique root. For constant data the fitted gamma
density diverges with shape by Stirling's formula.

For Nakagami with scale c held the rate is $k/c$, so the right side
becomes $m/c-1+\log c-L$. Evaluate both this and the free-scale gap
by averaging $u-\log(1+u)$ with $u=y/c-1$, taking $c=m$ when free.
Use log1p near zero and the original ratio away from one. Interval
dependency can still require more precision for nearly constant data.
Each term is nonnegative and vanishes only at $y=c$. Exact squared
inputs decide this unbounded case. For the other three families
holding the second parameter fixes the rate r, reciprocal scale for
gamma. Solve $\psi(k)=L+\log r$. Digamma increases from negative to
positive infinity, giving one root for every valid sample.

For a positive public cut z, the profile shape score at $m/z$ gives
the **opposite** of the scale comparison for gamma. At $mz$ it gives
the rate comparison for inverse gamma and log-gamma directly. In
particular, a rounded shape never enters the other coefficient's test.

## Arithmetic and evidence

The [scalar search](held.py) bisects the ordered words at exact rounding
cuts for score targets. A supplied candidate needs only its two cuts
and the overflow test. Other coordinates use outward [Arb bounds](profiles.py)
or [exact rational checks](exact.py). Rebuild all targets from the original
words on retry, from 96 through 3072 bits by default. An unresolved
comparison stays inconclusive. If one coordinate provably overflows,
the joint result is out of range even if another remains unresolved.
A positive coordinate rounding to zero is certified with
`candidate_in_domain=False`. No general midpoint exclusion for spread
or digamma roots is assumed.

Run from this directory with Python 3.11+, python-flint 0.9.0 and mpmath.

```sh
python3 -m unittest discover -s . -p 'check_transformed_*.py'
python3 check_transformed.py
python3 check_held.py
```

The [cross-family check](check_transformed.py) independently evaluates
absolute logs and solves shape equations by high-precision bisection
on the real axis. All 192 ordinary cases agreed at 240-bit reference
precision and used 96-bit certificates. All 33 stress cases agreed
with 512-bit references, including six overflows. Of those 33, 21
used 96 bits, 11 used 192 and one needed 384. All 219 finite fits
passed reversed-input candidate checks and excluded 612 neighbouring
proposals. Fourteen saved records replay. Twelve module tests cover
[normal transforms](check_transformed_normal.py),
[endpoints](check_transformed_endpoint.py) and
[gamma scores](check_transformed_gamma.py).

The reference comparisons are numerical evidence. The certificates rely
on the written reductions, exact integer operations and Arb enclosures.
The implementation has no formal proof. Package and native fitters are
unchanged.
