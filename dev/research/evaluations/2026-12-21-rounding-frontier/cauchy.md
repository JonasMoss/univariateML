# Joint Cauchy rounding by rational disk certificates

[Python checker](../../../validation/rounding/cauchy.py) ·
[three-level formula](README.md#cauchy-with-exactly-three-distinct-levels) ·
[Lean existence and uniqueness](../../../lean/UnivariateML/Family/Cauchy.lean)

[CauchyChord](../../../lean/UnivariateML/Family/CauchyChord.lean)
proves that the two score equations suffice for global optimality on
any sample. For strict half-mass, `joint_of_moment_zero` proves uniqueness
from the two rational first-moment equalities with positive squared scale.
The standard-library checker is a validation pilot.
It leaves the C++ fitter unchanged. It applies to joint fits only.

## When an atom has at least half the mass

Before searching for a disk, count occurrences of each value, combining
both signs of zero. At location $a$ with count $m$, the log likelihood
as scale $s$ tends to zero is $(n-2m)\log s+O(1)$. A strict majority
therefore proves divergence.

For $2m=n$, the collapse value is a finite upper bound. By
`half_supremum` in [Cauchy](../../../lean/UnivariateML/Family/Cauchy.lean),
a maximizer $(u,s)$ must satisfy $(u-a)(u-b)+s^2=0$ for every observed
$b\ne a$. A single other level gives a semicircle of maximizers.
Two distinct other levels force $u=a$ and hence $s=0$, outside the
domain. The [word checks](../../../lean/UnivariateML/Family/CauchyDiskCheck.lean)
transfer rational equalities to decoded observations and prove the
three classifications without selecting coefficients.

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
distances or cuts. Lean's `disk_gap_iff` proves the two squaring steps.
The Python cell comparison for general rational squared scales remains outside Lean.
At radius zero this verifies the three-level formula
by substitution into both scores, even when the scale is irrational.

## A radial proof without a fixed point theorem

The [Lean radial bound](../../../lean/UnivariateML/Family/CauchyChord.lean)
handles the scalar step below. [CauchyDisk](../../../lean/UnivariateML/Family/CauchyDisk.lean)
now proves the reduction for every attained joint maximum using real
coordinates. The hypotheses are bounds $U,V$ on the two moment lengths,
$0\le U$, $0\le V\le n$, and the displayed disk test for a positive radius.
[CauchyDiskCheck](../../../lean/UnivariateML/Family/CauchyDiskCheck.lean)
checks these inequalities using original binary64 sample words, a rational
center $(m,s)$, rational radius $0<r<1$ and rational bounds $U,V$.
It also checks strict half-mass and both signed rounding cells. Its
`certified` theorem establishes the unique maximum and nearest-even
rounding of both coordinates. The Python checker allows a rational
squared scale even when its square root is irrational. That more general
representation remains outside the Lean word checker.

Under strict half-mass, take the attained maximum and write its disk
coordinate as $w=d e^{iθ}$, with $0≤d<1$. For each sample point set
$h_i=\Re(e^{-iθ}u_i)$. Then $\sum h_i≤|U|$ and
$2\sum(1-h_i^2)≥n-|V|$ by taking real parts of the rotated moments.
The zero scores at the maximum give $F(w)=0$. Taking the real part
after rotation by $-θ$ yields

$$
\sum h_i = \sum \frac{2d(1-h_i^2)}{1+d^2-2d h_i}.
$$

If $d>r>0$, bound the denominators above by $(1+d)^2$ and use the
increase of $d/(1+d)^2$ on $[0,1)$. This implies

$$
|U| ≥ \frac{r(n-|V|)}{(1+r)^2}
≥ (r-2r^2)(n-|V|)
> r(n-|V|)-\frac{2nr^2}{1-r},
$$

contradicting the certificate. Thus $d≤r$. Radius zero needs no radial
argument, since the two rational scores then vanish exactly.

In the real-coordinate proof take the proposed center $(m,s)$ and
the maximum $(l,t)$. With $a=(l-m)/s$, $b=t/s$ and the chord notation
above, let $D_i=A+B\cdot p_i$. Reversing the roles gives the same
constant $A$ and a new linear part. By the score equations at the
maximum, $\sum_i(D_i^{-1}-A)=0$. For $L=|B|>0$, set
$h_i=-B\cdot p_i/L$ and $d=L/(A+1)$. Substitution gives

$$
\frac{D_i^{-1}-A}{L}=h_i-\frac{2d(1-h_i^2)}{1+d^2-2dh_i}.
$$

The projected moment bounds follow by applying the two-dimensional
Cauchy–Schwarz inequality to the unit direction and its double angle.
Thus `Disk.localized` gives
$(l-m)^2+(t-s)^2\le r^2((l-m)^2+(t+s)^2)$, also immediate for $L=0$.
For $r<1$, `Disk.box` deduces both coordinate bounds used by the checker.

## Executable Lean example

[The five-level check](../../../validation/rounding/CauchyDiskChecks.lean)
uses observations −2, −1, 1, 2 and 3. It takes the center from the
Python proposal below, radius $2^{-122}$ and moment bounds $U=r,V=2$.
The location and scale words are `3ff274e89e587db4` and `3ff5bc029c33a365`.
A one-ulp change to either word or reducing the first moment bound to
zero causes rejection. No numerical optimizer runs inside the proof.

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

## C++ disk producer

The [U1 producer](../../../validation/rounding/certificates/cauchy.hpp)
classifies atoms of at least half the mass first. For the other samples
it starts from the median and upper median absolute deviation, solves the
linearized disk equation $nw-V\bar w=U$, and takes the tangent step
$2isw$. It limits the sum of absolute coordinate changes to half the
current scale and backtracks on likelihood ratios for large steps.
The iteration and stopping rule only supply a center.

The producer quantizes $m,s$ to a grid with denominator $D=10^{50}$
and recomputes the moments from the original binary64 values and the
quantized center. Integer arithmetic accumulates the first moment over
a common denominator and the second over its square. The integer square
root gives each Euclidean length rounded up in units of $1/D$ after
checking the squared inequality. Call the resulting integer bounds
$U_0,V_0$. The radius numerator is
$R=1+\lfloor 2U_0 D/(nD-V_0)\rfloor$ for a strictly positive denominator.
The producer checks $0<R<D$ and the exact disk inequality

$$
\big(R(nD-V_0)-U_0 D\big)(D-R) \ge 2nR^2 D.
$$

### Exact reflection and midpoint ties

The producer requires strict inclusion of the scale box in its proposed
rounding cell. For location it accepts either strict inclusion or a
reflection identity. For sorted observations, C++ checks by exact
rational arithmetic that each reversed pair has sum $x_1+x_n$.
It proposes the correctly rounded midpoint of the two extremes using
the integer mean routine.

Lean independently computes the rational sample mean $c$ and checks
that reflecting every observation about $c$ preserves the multiset.
Consequently $L(l,t)=L(2c-l,t)$. Uniqueness forces the maximizing
location to equal $c$, so Lean can check the singleton $[c,c]$ against
the proposed rounding cell. This gives positive zero for $[-1,0,1]$
and handles a location exactly halfway between two floating-point
numbers even when the disk itself straddles the rounding cut.

For example, four equally spaced levels $a,a+d,a+2d,a+3d$ with one
observation each have location $a+3d/2$. The centered distances are
$d/2$ and $3d/2$. The scale equation reduces to
$s^4=(d/2)^2(3d/2)^2$, giving $s=\sqrt 3\,d/2$. For $d=2^{-1074}$,
the location rounds down to $2d$ when $a=d$ and up to $4d$ when
$a=2d$. In both cases the scale rounds to $d$.

### Rescaling the center grid

If the ordinary grid fails, the producer selects a power of two
$F=2^e$ near $\max(|m|,s)$ from the Newton proposal, with
$-1074\le e\le 1023$. The `disk2` record represents the center by
$m=FM/D$ and $s=FS/D$ with signed integer $M$ and positive integer $S$.
For example, the default grid can erase a scale near $2^{-1000}$.
The rescaled grid preserves small distances between adjacent observations
near that binade.

The producer divides the original dyadic observations by $F$ in rational
arithmetic. With $t=x-m$, replacing $(t,s)$ by $(t/F,s/F)$ leaves
$(t-is)/(t+is)$ unchanged. Consequently the moment bounds and disk
radius retain the original denominator $D$. Lean reconstructs $m,s$ in
the original units before applying the same disk test to the original
sample. Both output words must pass their own rounding cuts there,
including when the scale is subnormal.

The [stress generator](../../../validation/rounding/certificates/stress_six.py)
uses 72 Cauchy triples $a,\operatorname{nextUp}(a),2a$. The original
grid succeeded on four. The fallback supplied the other 68. All 72
word pairs matched the independent three-level formula in
[cauchy.py](../../../validation/rounding/cauchy.py). Two examples at
the exponent limits use $[0,d,2d]$ with $d=2^{-1074}$, giving both
words equal to 1, and $[-b,0,b]$ with $b$ the largest finite binary64
value, giving positive zero and `7fe279a74590331c`. Their exact scales
are $d/\sqrt 3$ and $b/\sqrt 3$, respectively.

Grid limits, an unresolved cell, a failed refinement or a failed disk
test give `defer`. Only accept the result after independent
[U1 replay](../../../validation/rounding/certificates/README.md).
