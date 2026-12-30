# Joint location and scale certificates for FKML

[Issue #114](https://github.com/JonasMoss/univariateML/issues/114).
Use [fit_restricted](../../../univariateML-cpp/include/cppunivariate/distributions/fkml/restricted.hpp) with both shapes held in $[0,1]$.
The [scalar proof](scalar_certificate.md) supplies the interval arithmetic,
its platform assumptions, the spatial score $g$ and strict log concavity
except at the uniform corner. The following checks are sufficient. Failure
leaves the candidate uncertified. No shape optimization is covered.

## Both shapes below one

Let $m,s$ be the proposed location and scale and $z_i=(x_i-m)/s$.
Use affine coordinates $r=s/\sigma-1$ and $t=(m-\mu)/\sigma$.
A trial has standardized observations $(1+r)z_i+t$. Its log likelihood
equals the sum of standardized log densities plus $n\log((1+r)/s)$.
The support constraints and $1+r>0$ give a convex domain. Strict
concavity gives uniqueness. Existence for a nonconstant sample follows
from [the collapse test](subsets.md) because neither tail is heavy.
At a probe $p=(r,t)$ the two score components are
$$
G_r=n/(1+r)+\sum_i z_i g((1+r)z_i+t),\qquad
G_t=\sum_i g((1+r)z_i+t).
$$

[The check](../../../univariateML-cpp/include/cppunivariate/distributions/fkml/joint_certificate.hpp) uses numerical Newton steps to propose
a center and a probe on either side along each inverse information column.
Only the verified interval scores affect the certificate. For the point
$d$ maximizing the likelihood the supporting tangent at each probe gives
$G\cdot d\ge G\cdot p$. Let $|d_i|=\|d\|_\infty$ and choose the probe
whose score component $G_i$ has sign opposite to $d_i$. Each of the four
choices of index and sign must pass
$$
M=|G_i|-|G_j|>0,\qquad G\cdot p+M R>0.
$$
Then $-M\|d\|_\infty\ge G\cdot d\ge G\cdot p>-M R$. Thus
$\|d\|_\infty<R$. The radius check ensures $R/(1-R)\le\mathrm{tol}$
and $sR/(1-R)\le\mathrm{tol}$. In particular
$|s-\sigma_*|/\sigma_*=|r_*|$ and
$|m-\mu_*|/\sigma_*=|t_*|$, and the location error is also at most
$\mathrm{tol}$ in absolute units. At the center the tangent bounds the
likelihood gain by $R(|G_r|+|G_t|)$. The interval from the center value
through this upper bound must lie within $9\cdot10^{-11}$ of the reported
log likelihood.

## Exactly one shape equal to one

Reflect if necessary so $a=1$, $b<1$. The standardized density decreases
strictly. Moving the location rightward up to $\mu=x_{(1)}+\sigma$
strictly improves every feasible noncontact fit. With $w_i=(x_i-x_{(1)})/\sigma$
the observations on this face have standardized positions $w_i-1$.
The log likelihood is strictly concave in $1/\sigma$, with scale score
$\sigma\ell_\sigma=-\sum_i[1+w_i g(w_i-1)]$.

[The contact check](../../../univariateML-cpp/include/cppunivariate/distributions/fkml/contact_certificate.hpp) brackets the scale by
opposite verified score signs at $l,h$. It encloses the exact location
by adding the anchor to $[l,h]$ before reflection. The reported location
can differ from the exact contact to keep all observations in support.
We verify feasibility by exact dyadic comparisons and both coefficient
errors against $\mathrm{tol}\min(1,l)$. The tangent at the proposed
scale on the exact contact face bounds the gain as in the scalar proof.
The reported log likelihood at the returned coefficients must satisfy
the same absolute error check against the resulting maximum enclosure.

When both shapes equal one, the tight uniform interval is the analytic
solution with both nuisance parameters free. Exact representability
of the returned coefficients is checked separately.

## Evidence

The [C++ grid](restricted_test.cpp) crosses $0,0.14,0.5,0.75,1$ with
itself on the sample $(-2,-1,-0.25,0,0.5,1,3)$. All 24 nonuniform pairs
certified on the test host at tolerance $10^{-10}$. The [mpmath replay](joint_check.py)
uses the same binary64 inputs, initializes from the fitted values, and
jointly solves the quantile and score equations at 60 decimal digits,
using numerical derivatives of the quantile. The maximum discrepancy
across scaled coefficients and absolute log likelihood was
$1.08\cdot10^{-15}$. These checks cover selected samples. Near an endpoint,
the interval calculations can be too wide to certify a fit.
