# Fixed-shape GED through the two-piece likelihood

For an ordinary GED with fixed shape $1/2<a\le1$, the moving cusp only
needs one asymptotic argument. The existing
[two-piece pullback theorem](../../../lean/Asymptotics/Families/SgedFixedPullback.lean)
already supplies it. The new [tied_mle_limit](../../../lean/Asymptotics/Families/GedFixedShapeJoint.lean)
restricts that experiment to the symmetric family. It works for any regular
submodel in the following sense.

## The theorem

Fix the truth $(\mu,w,a)$ with kernel width $w>0$. Write $r=(w/w')^a$
for the relative rate of a trial of width $w'$. The truth in this chart is
$(\mu,1)$. The trial log density is

$$
\ell_x(m,r)=-\log(2w\Gamma(1+1/a))+\frac{\log r}{a}
                -r\left|\frac{x-m}{w}\right|^a,\qquad r>0.
$$

* Observe IID draws from this truth on a probability space.
* Take an open set $D\subset\mathbb R^k$ with truth $t\in D$ and a
  measurable chart $f$ defined on $\mathbb R^k$. Require positive rate on
  $D$, $f(t)=(\mu,1)$ and an injective derivative $A=Df(t)$.
  A left inverse $g$ on the chart image of $D$ must be continuous at
  $(\mu,1)$. Differentiability elsewhere is unnecessary.
* The fitted criterion agrees with $\ell_x(f(u))$ for every $x$ and
  $u\in D$. A measurable estimator sequence belongs to $D$ and maximizes
  that criterion there with probability tending to one.

Then the estimator is consistent for $t$, and its root-$n$ error has a
centered normal limit with covariance $(A^\top J A)^{-1}$, where

$$
J=\operatorname{diag}\left(
\left(\frac a w\right)^2\frac{\Gamma((2a-1)/a)}{\Gamma(1/a)},\frac1a
\right).
$$

This is pointwise. The theorem assumes the maximization event and leaves
attainment open. The separate joint consistency result covers all $a>0$.
Shape estimation and the critical and subcritical regimes are outside this
reduction. For shapes above one the existing regular treatment stays in place.

## Why it works

At equal baseline widths the two-piece chart contains this model via
$T(m,r)=(m,r,r)$. Reading the first two coordinates gives a continuous
left inverse. The log likelihoods agree on the entire fitted domain,
so even a constrained maximizer can be used directly in the pullback
theorem. It need never maximize over unequal rates.

The join score equals the location score. Each half-rate score contributes
$1/(2a)$ minus its side's loss. Their sum is $1/a-| (x-\mu)/w |^a$.
The identities hold even at the chosen version of the join. Thus every
projection of the three-dimensional score along $TA$ equals the projection
of the joint GED score along $A$. Equality of variances and polarization
identify the information. The two reported specializations are immediate
from the coordinate line and the existing change of scale.

| Lean endpoint | Free coordinates | Information |
|---|---|---|
| [location_mle_limit and held_reported_mle_limit](../../../lean/Asymptotics/Families/GedCuspLocationLimit.lean) | Location | $J_{11}$ |
| [joint_rate_mle_limit](../../../lean/Asymptotics/Families/GedFixedShapeJoint.lean) | Location and rate | $J$ |
| [held_shape_reported_mle_limit](../../../lean/Asymptotics/Families/GedFixedShapeReported.lean) | Location and standard deviation $\sigma$ | $\operatorname{diag}(J_{11},a/\sigma^2)$ |

## What changed

The [scalar coordinates](../../../lean/Asymptotics/Families/GedCuspCoordinates.lean)
now sit below the two-piece proof. This breaks a potential import cycle.
The independent [square-root pilot](GedEfficiency.lean) imports those
coordinates and still checks the scalar result separately.

| Production code against ea2a97166 | Before | After |
|---|---:|---:|
| Location and shared scalar coordinates | 279 | 131 |
| Three former mean and shell modules | 368 | 10 |
| Joint chart and pullback | 196 | 256 |
| Joint moments, reported theorem and skew-GED tail | 555 | 555 |
| Additional umbrella import | 0 | 1 |
| **Total** | **1,398** | **953** |

This saves 445 nonblank, noncomment lines. The existing skew-GED pullback
was already in the umbrella. No credit is taken for shared path results or
for the independent research pilot. The old module paths remain importable.
The migration retires 18 auxiliary theorems and six definitions for the
separate modulus, contrast and shell arguments. External code that calls
those helpers would need adapting. The likelihood and limit statements
listed above are preserved.

Run `python3 -B frame/ged_audit.py` from `dev/research/regular-mle` for the
counts, exact retired names and source signature checks. The main
`lean_compression.py --check` keeps the original inventory frozen and
reports this migration separately. See [Lean checks](CheckGed.lean)
and [axioms](ged-axioms.txt).
