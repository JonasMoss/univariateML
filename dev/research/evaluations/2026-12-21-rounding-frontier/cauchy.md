# Joint Cauchy rounding by rational disk certificates

[Python checker](../../../validation/rounding/cauchy.py) ·
[three-level formula](README.md#cauchy-with-exactly-three-distinct-levels) ·
[Lean existence and uniqueness](../../../lean/UnivariateML/Family/Cauchy.lean)

The disk test and the implication from stationarity to global optimality
below are hand proofs. The standard-library checker is a validation pilot.
It leaves the C++ fitter unchanged. It applies to joint fits only.

## Why a stationary point suffices

Suppose there are at least three distinct observations. At a stationary
point $(m,s)$ write $t_i=(x_i-m)/s$ and
$p_i=(2t_i,t_i^2-1)/(1+t_i^2)$. These are unit vectors. The two
log-likelihood scores multiplied by $s$ say $\sum_i p_i=0$.

A rival $(m+sa,sb)$ with $b>0$ gives the following ratio of the fitted
density to the rival density at observation $i$.

$$
\frac{(t_i-a)^2+b^2}{b(1+t_i^2)}=A+B\cdot p_i,
\quad A=\frac{1+a^2+b^2}{2b},
\quad B=\left(-\frac ab,\frac{1-a^2-b^2}{2b}\right).
$$

For a distinct rival, $L=|B|>0$ and $A^2-L^2=1$. On $[A-L,A+L]$
the logarithm lies above its chord. The mean argument is $A$, so the
mean log ratio is at least $\log((A-L)(A+L))/2=0$. Strict inequality
holds since only the two vectors $\pm B/L$ can reach the endpoints and
distinct observations give distinct vectors. This proves strict global
optimality directly.

## A disk containing a stationary point

Use center $z=m+is$, $s=\sqrt q>0$, and $0\le r\le1/3$. Put
$u_i=(x_i-z)/(x_i-\bar z)$, $U=\sum u_i$, $V=\sum u_i^2$.
Each $u_i$ has unit modulus. Its real and negative imaginary parts
are the second and first coordinates of $p_i$, respectively. Thus $U=0$
certifies the center. For $r>0$ the checker requires

$$
|U|+r|V|\le nr-2nr^2/(1-r).
$$

Move to $z'=(z-w\bar z)/(1-w)$ for $|w|\le r$. The new $u_i$ equal
$(u_i-w)/(1-\bar w u_i)$ times the common phase
$(1-\bar w)/(1-w)$. Dropping that phase, their sum is
$F(w)=U-nw+\bar w V+R(w)$. The remainder for each observation equals
$(\bar w u_i^2-w)\bar w u_i/(1-\bar w u_i)$, bounded in modulus by
$2r^2/(1-r)$. Therefore $w\mapsto w+F(w)/n$ maps the closed disk
continuously into itself. Brouwer gives a fixed point, hence a stationary
point. The displacement is at most $2sr/(1-r)$ and
$\Im z'=s(1-|w|^2)/|1-w|^2$ lies between $s(1-r)/(1+r)$ and
$s(1+r)/(1-r)$.

With rational $m,q,r$ both squared moduli are rational. For $X=|U|^2$,
$Y=r^2|V|^2$ and nonnegative right side $H$, the test reduces to
$G=H^2-X-Y\ge0$ and $G^2\ge4XY$. The checker compares both bounds for
each coefficient against its nearest-even cell, squaring only nonnegative
distances or cuts. At radius zero this verifies the three-level formula
by substitution into both scores, even when the scale is irrational.

## Reproduce

Run `python3 dev/validation/rounding/test_cauchy.py` from the repository
root. The test covers 3,885 strict three-level samples, extreme exponents,
atom classifications, a four-level exact score zero and a five-level disk
at three different scales. In Python from `dev/validation/rounding` use

```python
from cauchy import propose, replay, verify
replay(verify([1, 2, 4]))
x = [-2, -1, 1, 2, 3]
record = verify(x, propose(x, location=1, scale=1))
assert record["decision"] == "certified"
replay(record)
```

The optional proposal takes local Newton steps in the disk from a supplied
seed. Replay needs only the rational witness and the original binary64
words. The seed may fail or the disk may be too broad for a rounding cell,
especially near exact zero or a midpoint. The checker returns
`inconclusive` on a failed bound. Rational sums can have large denominators
as the number of distinct observations grows.
