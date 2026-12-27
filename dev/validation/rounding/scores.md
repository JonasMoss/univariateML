# Beta, logarithmic series and Zeta

[Tracker #90](https://github.com/JonasMoss/univariateML/issues/90) ·
[Rounding contract](README.md) · [Python API](transformed.py) ·
[Score reductions](score_models.py) · [Replay records](scores.jsonl)

These five configurations use python-flint 0.9.0. Run from this directory.

```python
from transformed import verify, replay
from verifier import decode

r = verify([.125, .25, .75], "beta", held={"shape2": 1.})
assert r["decision"] == "certified"
a = decode(r["coefficients"]["shape1"]["candidate"])
replay(r)
assert verify([1, 1], "zeta")["outcome"] == "unattained"
assert verify([2**60], "lgser")["candidate_in_domain"] is False
```

Omit held values for a joint beta fit. Pass a candidate dictionary
keyed by every free public name to check another solver. All-held
likelihood evaluation is out of scope. Rounding uses exact binary64
midpoints and nearest-even ownership. The verifier rebuilds enclosures
from the inputs at 96, 192, 384, 768, 1536 and 3072 bits by default.
An unresolved search or failed inclusion at all precisions reports
inconclusive. A finite MLE can round outside the parameter domain.
Check the statistical outcome, rounding decision and rounded domain
in that order.

## Beta

The [C++ pilot](native/beta64.md) uses a two-corner certificate with
Lean replay. The Python joint fit below provides an independent comparison.

Take nonempty binary64 inputs strictly between zero and one. Define
$u=\operatorname{mean}\log x$, $v=\operatorname{mean}\log(1-x)$,
using log1p on the original negative input for the second term.
For shapes a and b the negative mean log likelihood up to a constant is
$\log B(a,b)-au-bv$. Its Hessian is the positive definite covariance
matrix of the two log statistics. For nonconstant data strict Jensen
gives $e^u+e^v<1$, placing the statistic in the interior of the convex
support. The [family argument](../../../univariateML-cpp/include/cppunivariate/distributions/beta/README.md)
gives a unique attained maximum. For constant data, taking concentration
to infinity at the observed mean makes the density unbounded.

With `shape2` held at b, the score in `shape1` is
$\psi(a+b)-\psi(a)+u$. It decreases strictly from infinity to $u<0$
since trigamma decreases. Constant samples also have a unique solution.
Swap u and v to hold the first shape. When the hold is one, use
$\psi(a+1)-\psi(a)=1/a$ directly.

### Joint inclusion

The [joint engine](beta_joint.py) uses relative displacements t and w
around a positive dyadic probe, so the shapes are $a(1+t), b(1+w)$.
Put $D=\operatorname{diag}(a,b)$ and keep D fixed throughout the box.
The gradient at zero and Hessian at displaced shapes A and B are

$$
 G=D\binom{\psi(a)-\psi(a+b)-u}{\psi(b)-\psi(a+b)-v},\qquad
 H=D\left[\operatorname{diag}(\psi'(A),\psi'(B))
 -\psi'(A+B)\mathbf1\mathbf1^T\right]D.
$$

Evaluate trigamma as twice the second-order coefficient of the Arb
log-gamma series. Monotonicity gives an enclosure from the two interval
endpoints. Take C as the entrywise midpoint of an enclosed inverse at
the probe, checking positive determinant again after taking midpoints.
Put $d=-CG$. A damped iteration limits the relative probe movement to
one half for up to 96 steps. Neither the initial Stirling approximation
nor the probe iteration is a certificate.

For a correction bound below $2^{-32}$ try an outward radius
$R=2\|d\|_\infty+2^{-p}$ at p bits. This keeps the shapes positive.
On $X=[-R,R]^2$ require strict inclusion of
$K=d+(I-CH(X))X$ in X. By the integral mean value formula the continuous
preconditioned gradient step maps X into itself. Its fixed point is
stationary since C is nonsingular. Global uniqueness identifies the
fit. Map K back to the public shapes before testing either cell.

## Positive integer counts

Use positive Python integers to retain all count bits. Integer-valued
floats are accepted as supplied. A float cannot restore integer bits
already discarded by the caller. Empty, fractional or nonpositive samples
are invalid. For all ones both models have an unattained supremum at the
point mass on one. In all other cases a strictly monotone equation gives
the unique solution. The [scalar search](held.py) compares the true
parameter to dyadic cuts, or checks a proposed word directly.

* [Logarithmic series](score_lgser.py) has $0<\theta<1$. Its mean
  increases from one to infinity since the derivative in log parameter
  is the positive variance. At a cut c in the open interval, the root
  exceeds c exactly when
  $-\log(1-c)>nc/[(1-c)\sum x_i]$. Evaluate the right side as an
  exact rational before outward conversion. For rational c, equality
  would exponentiate a nonzero rational to the rational $1-c$,
  contradicting Hermite–Lindemann. Thus an interior midpoint tie is
  impossible. This does not imply any particular precision budget suffices.
* [Zeta](score_zeta.py) uses infinite support and $s>1$. The model mean
  of log X decreases from infinity to zero with derivative
  $-\operatorname{Var}_s(\log X)$. Compare
  $-n\zeta'(s)-\zeta(s)\sum\log x_i$ with zero using the first two
  coefficients of the Arb zeta series. Count repeated integers once
  with their multiplicities. For $s\ge4$,
  $E_s\log X\le\sum_{j\ge2}j^{1-s}\le2^{1-s}+2^{2-s}/(s-2)
  \le2^{2-s}$. At $s\ge\operatorname{bitlength}(n)+3$ this is
  less than $1/(2n)$, below the empirical log mean. This guard avoids
  evaluating zeta at enormous trial arguments. No general midpoint
  exclusion is assumed here.

See also the [native Zeta bounds and separate Lean replay](native/zeta64.md).

## Independent evidence

[Cross-checks](check_scores.py) use mpmath at 224 to 1536 bits.
For the first beta coordinate, write $U=-u,V=-v$. At a proposed cut a
compute $b=\psi^{-1}(\psi(a)+U-V)$ by scalar Newton iteration. Both
likelihood scores are then equal. If positive, increasing b to maximize
conditionally raises the first score, since its derivative in b is
positive. If negative, decreasing b lowers it. Thus the common sign
equals the sign of the profiled derivative, which by strict concavity
compares the maximizing first coordinate to a. Swap statistics for the
other coordinate. This independent calculation uses no matrix inverse.
Count checks use the mean on the negative log-complement scale and
mpmath's zeta derivative respectively.

Run with Python 3.11+, python-flint 0.9.0 and mpmath.

```sh
python3 -m unittest check_beta_joint check_score_lgser check_score_zeta
python3 check_scores.py
python3 check_transformed.py
```

The 120 ordinary fits certified at 96 bits. Among 15 stress cases, two
Zeta fits needed 192 bits and an adjacent beta sample needed 384.
The two smallest positive doubles required 3072 bits for a beta result
with a finite first word and an overflowing second shape. The other
11 stress cases certified at 96 bits. The 134 finite results excluded
324 wrong neighbours. Twelve records replay. These tests include two
pairs of consecutive count integers that coincide in binary64 but give
distinct rounded estimates. The logarithmic-series pair crosses the
rounding cut just below one.

These comparisons provide numerical evidence. The certificates rely on
the written reductions, exact integer operations and Arb enclosures.
Neither the Python implementation nor the special function arithmetic
has been formally verified here. Package fitters are unchanged.
