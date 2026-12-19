# The joint estimator law at the generalized beta ridge

[Coverage](README.md) · [Likelihood reduction](ridge.md) ·
[Extreme-value estimates](extremes.md) · [Written theorem](../evaluations/2026-12-13-genbeta-ridge.md#theorem)

## Result

Hold the upper endpoint $b$ fixed and fit all three shapes. At true
upper shape $q=1$, work with iid $Y_i=\lambda_0\log(b/X_i)$ having the
unit exponential law. The true product of the other two shapes is
$\lambda_0$. In these units $a$ is the power divided by $\lambda_0$,
$p$ is the lower shape and $\lambda=pa$ has truth one. The gain $D_n$
is the total fitted log likelihood minus the maximized log likelihood
on the ridge.

Write $L=\log n$, $\kappa^2=\zeta(2)/\zeta(3)-5/4$,
$b_L=\log(L\kappa/\pi)$ and $F(x)=\exp(-e^{-x})$.
For either $s\in\{-1,1\}$ and all real $x,r,z$,
[joint_limit](../../lean/Asymptotics/Families/GenBetaRidgeJoint.lean) proves
$$
\begin{aligned}
 P^*\big\{D_n-b_L\le x,\ \log\hat a/L\le r,
    s(\hat q-1)>0,\ \sqrt n(\hat\lambda-1)\le z\big\}
 \ \longrightarrow\
 F(x)\,\frac{\max(0,\min(1,r))}{2}\,\Phi(z).
\end{aligned}
$$
Here $\Phi$ is the standard normal CDF. The four limiting variables
are independent. The log gain has a standard Gumbel fluctuation,
the power exponent is uniform, the sign is fair and the product has
a standard Gaussian fluctuation. For example, a positive departure
with fitted power exponent at most $1/3$ accounts for one sixth of
the limiting mass at every pair of gain and product cutoffs.

The Lean statement uses outer probabilities of the intersection of
[fitted](../../lean/Asymptotics/Families/GenBetaRidgeMarkTransfer.lean)
with [chosen](../../lean/Asymptotics/Families/GenBetaRidgeExtend.lean).
It assumes almost everywhere measurable power and upper shape choices
and an ordinary maximizing triple with probability tending to one.
It covers any measurable maximizing choice, with arbitrary values on
exceptional samples. [Selection](ridge.md#selection-is-proved) supplies
existence and exclusion of both competing faces with high probability.
The joint theorem does not assert uniqueness or construct a selector.

For every $\delta>0$, with probability tending to one,
[exponents](../../lean/Asymptotics/Families/GenBetaRidgeExponents.lean)
gives both inequalities simultaneously for **all** winners,
$$
 \left|\frac{\log\hat p}{L}+\frac{\log\hat a}{L}\right|<\delta,\qquad
 \left|\frac{\log|\hat q-1|}{L}
       -\frac{\log\hat a/L-1}{2}\right|<\delta.
$$
Thus the three exponents in the order $a,p,|q-1|$ converge jointly
to $(U,-U,(U-1)/2)$ by the continuous mapping theorem and Slutsky's
lemma. The statistics are dependent through a single uniform variable.
This covers the explicit unit-shape row and the $q_0=1$ part of the
free-shape gamma row. The [other gamma truths](written.md#generalized-beta-at-gamma-truth)
use a different limiting experiment.

## How to identify the winning sign and location

Fix $0<r<1$ and one sign. Label its grid points in the first fraction
$r$ of the retained blocks as group A. Everything else belongs to B.
A single cut suffices because a joint CDF only asks whether the position
is below that cut. Let $p_A=r/2$.

1. [Two levels on one block](../../lean/Asymptotics/Families/GenBetaRidgeTwoLevel.lean)
   give the sum of the two one-sided intensities. Overlap is negligible
   by the opposite-sign bound at the smaller level. Taking products
   before and after the [cut](../../lean/Asymptotics/Families/GenBetaRidgeCut.lean)
   gives the independent [Gaussian block limit](../../lean/Asymptotics/Families/GenBetaRidgeRace.lean).
2. [Bulk comparison](../../lean/Asymptotics/Families/GenBetaRidgeBulkGrid.lean)
   adds the score $Z_n=\sum_i(1-Y_i)/\sqrt n$ to the signed grid.
   It is independent of the scan in the comparison Gaussian vector.
   [Decoupling](../../lean/Asymptotics/Families/GenBetaRidgeBulkSplit.lean)
   and [threshold transfer](../../lean/Asymptotics/Families/GenBetaRidgeContestLimit.lean)
   give the joint CDF at centered group levels $v,u$ and bulk cutoff $z$,
   $$
   R(v,u)\Phi(z),\qquad
   R(v,u)=\exp\{-p_A e^{-v}-(1-p_A)e^{-u}\}.
   $$
3. For $u<v$, consider A below $v$, B below $u$, and at least one
   point above an intermediate level $t\in(u,v)$. The likelihood
   comparison forces the fitted scan above a level strictly above $u$.
   [Interpolation and gap control](../../lean/Asymptotics/Families/GenBetaRidgeWitness.lean)
   then give a retained point of the fitted sign near the fitted position
   above $u$. It must belong to A. Moving the block cut slightly inward
   [forces the fitted mark](../../lean/Asymptotics/Families/GenBetaRidgeForce.lean).
   Moving it outward and exchanging levels works for the complement.
4. Send the auxiliary cut to $r$ and $t$ down to $u$. The resulting
   lower bound on the increment of the marked subdistribution is
   $(R(v,u)-F(u))\Phi(z)$. On short intervals this is asymptotic to
   $p_A(F(v)-F(u))\Phi(z)$. The [subdivision lemma](../../lean/Asymptotics/Basic/GumbelIncrement.lean)
   sums lower bounds. The [complementary inequality](../../lean/Asymptotics/Basic/WinnerCDF.lean)
   fixes the answer since both subdistributions sum to the total.
5. [Extend the location cut](../../lean/Asymptotics/Families/GenBetaRidgeExtend.lean)
   by monotonicity and disjointness of the signs. The uniform likelihood
   and coordinate errors then transfer the [retained mark law](../../lean/Asymptotics/Families/GenBetaRidgeWinnerMark.lean)
   to the actual gain and fitted product.

This argument uses a nearby high point and an arbitrarily small fixed
margin in the normalized position. The stronger shrinking diameter
statement for all near-maximizers in the [scan note](../evaluations/2026-12-13-genbeta-scan.md#statement)
and almost sure uniqueness remain written results. This pointwise law
does not establish uniform inference along drifting truths.

## Verification

The 21 modules below built with their imports. Importing all 21 together
and checking the axioms of the 37 public theorems reported only
`propext`, `Classical.choice` and `Quot.sound`. The aggregate import file was updated separately.

```sh
LEAN_NUM_THREADS=1 nice -n 10 taskset -c 0-3 python3 dev/tools/cloud-lean-check.py \
  Asymptotics.Basic.GumbelIncrement \
  Asymptotics.Basic.RaceMargin \
  Asymptotics.Basic.UniformMark \
  Asymptotics.Basic.WinnerCDF \
  Asymptotics.Families.GenBetaRidgeBulkGrid \
  Asymptotics.Families.GenBetaRidgeBulkSplit \
  Asymptotics.Families.GenBetaRidgeContest \
  Asymptotics.Families.GenBetaRidgeContestLimit \
  Asymptotics.Families.GenBetaRidgeCut \
  Asymptotics.Families.GenBetaRidgeExponents \
  Asymptotics.Families.GenBetaRidgeExtend \
  Asymptotics.Families.GenBetaRidgeForce \
  Asymptotics.Families.GenBetaRidgeJoint \
  Asymptotics.Families.GenBetaRidgeMarkMeasure \
  Asymptotics.Families.GenBetaRidgeMarkTransfer \
  Asymptotics.Families.GenBetaRidgeMarkedSet \
  Asymptotics.Families.GenBetaRidgeRace \
  Asymptotics.Families.GenBetaRidgeTag \
  Asymptotics.Families.GenBetaRidgeTwoLevel \
  Asymptotics.Families.GenBetaRidgeWinnerMark \
  Asymptotics.Families.GenBetaRidgeWitness
```
