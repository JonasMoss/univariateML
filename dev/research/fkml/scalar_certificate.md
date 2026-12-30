# Scalar FKML coefficient certificates

[Issue #114](https://github.com/JonasMoss/univariateML/issues/114).
The [restricted fitter](../../../univariateML-cpp/include/cppunivariate/distributions/fkml/restricted.hpp) checks the nonuniform square
$0\le a,b\le1$ when both shapes and exactly one of location and scale
are held. The [certificate](../../../univariateML-cpp/include/cppunivariate/distributions/fkml/scalar_certificate.hpp) is sufficient. Failure
to enclose a sign, excessive likelihood error, limited arithmetic precision
or insufficient remaining work leaves the original candidate uncertified.
The uniform corner keeps its separate analytic treatment.

## Global bracket

Write $z=(x-\mu)/\sigma=q(u)$, $D=q'$, $H=1/D$.
The spatial log-density derivative in standardized units is

$$
g=H'(u)=\frac{(1-a)u^{a-2}-(1-b)(1-u)^{b-2}}{D(u)^2}.
$$

Omit a term with zero coefficient, including at a unit-shape endpoint.
The [strict concavity argument](../evaluations/2026-11-25-gld-math-report.md#3-fixed-shapes-and-the-shape-profile)
shows that $H$ is strictly concave away from the uniform shape pair.
Thus $g$ decreases and the log likelihood is strictly concave in free
location. For free scale use $A=1/\sigma$. The standardized observations
are affine in $A$ and $n\log A$ gives strict concavity. In either chart
the support restrictions form an interval.

The two scores oriented towards increasing public coefficients are
$S_\mu=\sigma\ell_\mu=-\sum g$ and
$S_\sigma=-A\ell_A=-\sum(1+zg)$. A numerical bisection proposes a
point $c$ and two bracketing values $l<c<r$. The proposal is disposable.
We check feasibility at $c$ and both ends using the integer tests in
[holds.hpp](../../../univariateML-cpp/include/cppunivariate/distributions/fkml/holds.hpp). Each feasible end must have a strictly positive
score on the left or a strictly negative score on the right. Infeasible
ends already bound the feasible interval because the centre is feasible.
This traps the unique global maximum, including a possible contact.

The distance bound $d=\max(c-l,r-c)$ must be at most
$\mathrm{tol}\min(1,\sigma)$ for location or $\mathrm{tol}\,l$ for scale.
Both imply the [coefficient contract](../../design/accuracy-contract.md).
A supporting tangent bounds the gain over the centre by
$|S_\mu|d/\sigma$ or $|S_\sigma|d/l$, respectively. The latter uses
$|A_*/A-1|=|c/\sigma_*-1|$. The entire resulting interval of possible
maximum log likelihoods must be within $9\times10^{-11}$ of the reported
value in absolute terms.

## Arithmetic

Assume IEEE binary floating point with gradual underflow, round to nearest,
ordinary operation ordering and no fast-math transformations. Require
at least 64 significand bits in long double. Every basic operation in an
interval bound widens outwards by a representable neighbour. Logarithms
use exact binary range reduction and the first 24 terms of
$-2\operatorname{atanh}((1-m)/(1+m))$ on $1/2\le m\le1$. The tail is
bounded by $2(1/3)^{49}/[49(1-1/9)]<10^{-23}$.

For $w=t\log u$, halve until $|w/2^j|\le1/2$. Compute
$(\exp(y)-1)/y$ at the reduced argument through degree 23. The remainder
is at most $2(1/2)^{24}/25!<10^{-29}$. Multiply by $(\log u)/2^j$
and recover $T_t(u)$ by iterating $T\mapsto T(2+tT)$. This avoids
division by a tiny shape. Extreme arguments outside the series
implementation's range may prevent certification.

The ordinary inverse supplies a guess for the smaller tail. In the
reflected chart swap the shapes, negate $z$ and reverse the resulting
spatial score. We independently check the quantile at both ends of a
probability bracket, allowing zero as a lower bound at shape one by
support feasibility. Monotonicity of $g$ bounds the score from those
two evaluations. Interval evaluation of $D$ over the bracket bounds
the log density. The library transcendental functions contribute guesses
and the reported likelihood only. Neither signs nor error bounds rely
on their rounding accuracy.

## Regression check

Run the [restricted tests](restricted_test.cpp) from the repository root.

```sh
c++ -std=c++17 -O2 -Wall -Wextra -Werror -IunivariateML-cpp/include dev/research/fkml/restricted_test.cpp -o /tmp/fkml-restricted
/tmp/fkml-restricted
```

The test crosses five shape values on each side with each scalar hold,
checks an independent logistic scale score and rejects an unattainably
narrow scale bracket. The 48 nonuniform cases on this small sample
certified at tolerance $10^{-10}$ with 64-bit significand long double.
This is a regression sample, not a uniform success guarantee.
