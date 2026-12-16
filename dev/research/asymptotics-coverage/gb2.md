# Global MLEs on coordinate slices of GB2 and Feller–Pareto

[Pointwise map](README.md) · [GB2 dossier](../../../univariateML-cpp/include/cppunivariate/distributions/gb2/README.md) · [Feller–Pareto dossier](../../../univariateML-cpp/include/cppunivariate/distributions/fpareto/README.md)

**Result.** At any fixed positive finite GB2 truth, hold any proper subset
of the four coefficients at their true values. With probability tending to
one there is a unique finite global MLE, and every escaping path loses.
The free coefficients have the ordinary joint Gaussian limit with covariance
given by the inverse of the free block of information. The same result holds
for Feller–Pareto with its threshold held at truth. The proof works for all
15 nonempty free blocks, including the ones outside the inventory.

The key is to restrict a uniform likelihood gap. Consistency of the
unrestricted MLE alone would leave open the possibility of a distant
competitor that beats all fits under the restriction.

## A global restriction theorem

Let $L_n$ be total log likelihood, measurable in the sample and continuous on
an open set $D\subset\mathbb R^d$, with true parameter $\theta_0\in D$.
Suppose some deterministic compact $K\subset D$ containing $\theta_0$
and some $\delta>0$ satisfy, with probability tending to one,
$$
  L_n(\theta_0)-L_n(\theta)>n\delta
  \qquad(\theta\in D\setminus K).                                      \tag{1}
$$
Take a fixed relatively closed submodel $S\subset D$ containing $\theta_0$.
Enlarge $K$ by a closed ball about truth inside $D$ if necessary.

1. With probability tending to one the global maximum over $S$ is attained
   and all maximizers are in $K\cap S$. Every path leaving compact subsets
   of $S$ has log likelihood limsup at most $L_n(\theta_0)-n\delta$.
2. Any measurable global fit with $o_P(1)$ **total** log loss satisfies the
   same near-maximization condition on $K\cap S$ with probability tending
   to one. Thus a limit theorem for such compact fits applies unchanged.
3. If each compact subset of $D$ missing truth has a gap as in (1) on
   that subset, possibly with a different positive margin, then even
   $o_P(n)$ total loss gives consistency.

Indeed $K\cap S$ is compact and contains truth. Its maximum exists by
continuity, is at least the value at truth and dominates the entire
complement on (1). This also excludes any boundary value defined by
joint sample log likelihood limsup along an escaping sequence. For each fixed
$\epsilon>0$, a fit within $\epsilon$ of the supremum must lie in $K\cap S$
on (1) once $n\delta>\epsilon$. The compact and full suprema then agree.
For consistency outside a neighborhood of truth use (1) and the smaller
of its margin and the margin on the remaining compact complement in $K\cap S$.
A measurable exact fit on the high probability event can be chosen without
knowing truth. Exhaust $S$ by deterministic compact sets and select a maximizer
on the first whose maximum equals the countable supremum of compact maxima.
Compact maxima are measurable by a countable dense set, and compact maximizers
admit measurable selection by the measurable maximum theorem. Use a fixed
fallback if none attains.

**Regular affine restrictions.** Write
$\theta=\theta_0+A(u-u_0)$ with $A$ of full column rank and use the
entire intersection of this affine space with $D$. Assume both gap
conditions. For iid data assume the log density is twice continuously
differentiable near truth with integrably dominated Hessian, centered score
and nonsingular covariance $I=-E_{\theta_0}\nabla^2\ell_{\theta_0}$.
Set $J=A^\top I A$. Every measurable exact or $o_P(1)$ total-loss fit obeys
$$
  \sqrt n(\hat u-u_0)
    = J^{-1} A^\top n^{-1/2}\sum_{i=1}^n \nabla\ell_{\theta_0}(X_i)
      +o_P(1)
    \ \Rightarrow\ N(0,J^{-1}).                                         \tag{2}
$$

To see this, the uniform law of large numbers for the Hessian on a
sufficiently small closed ball follows by covering it with finitely many
balls of small expected oscillation, using continuity and domination.
Since $J$ is positive definite, with probability tending to one the
restricted Hessian of $L_n$ is bounded above by $-cn$ times the identity
there for a fixed $c>0$. By the gaps all global maximizers lie inside
this ball with probability tending to one. Strict concavity there gives
uniqueness. Expand the restricted score of the exact maximizer about
truth using the integrated Hessian, whose negative divided by $n$
converges in probability to $J$ by consistency and the uniform law.
The score CLT gives (2). Within the ball the log loss is at least $cn/2$
times squared distance from the maximizer, giving the same expansion for
near fits. For a coordinate inclusion $A$, invert the selected principal
block of $I$ **after** taking the block.

## Application to both families

Use $\mu=0$ for GB2 or the held threshold for Feller–Pareto.
The public coordinates
`shape1`, `shape2`, `shape3`, `scale` are $q,a,p,b$ respectively.
Use internal coordinates $\theta=(a,p,q,b)$ and $Y=\log(X-\mu)$, defined
almost surely. With $z=y-\log b$ the log density of $Y$ is
$$
 \ell_\theta(y)=\log a-\log B(p,q)+apz-(p+q)\log(1+e^{az}).
$$
The original log likelihood differs by $-\sum_i Y_i$ for **every**
candidate. In particular it has the same gaps and argmax, also with holds.

Here are the precise inputs under namespace `Asymptotics.GB2`.

* [GB2Regular.lean](../../lean/Asymptotics/Families/GB2Regular.lean)
  proves (1) in `confines` on the **whole** positive orthant. Its
  [exclusion argument](../evaluations/2026-12-05-asymp-written-report.md#5-gb2-interior--whole-domain-free-power-confinement)
  handles both extremes of power, small tail rates, an unbounded log-mode,
  simultaneous divergence of both beta shapes, and both gamma limits. The event is simultaneous over
  all parameters, so it applies to every indicated slice.
* [GB2LocalDerivatives.lean](../../lean/Asymptotics/Families/GB2LocalDerivatives.lean)
  gives the second gap in `compact_excludes`, the local hypotheses in
  `regularDensity`, `scoreMoments` and `mean_hessian`, and the threshold
  identity in `fellerPareto_log_excess_identity`. In particular the log-data
  tails are exponential and the derivatives have polynomial envelopes on
  interior compact sets. For computing $I$ use the covariance of the score
  $$
  \left(a^{-1}+zw,\quad \psi(p+q)-\psi(p)+\log v,\quad
  \psi(p+q)-\psi(q)+\log(1-v),\quad -aw/b\right)^\top ,
  $$
  where $v=(1+e^{-az})^{-1}$, $w=p-(p+q)v$ and $\psi$ is digamma.
* In the same file `CompactSlice.compact_slice_limit` already proves
  the compact-fit Gaussian limit for any injection of free coordinates.
  For the transfer in part 2 use the inverse image of the enlarged $K$
  under the coordinate inclusion. This is compact and contains free truth
  in its interior. [FiniteSlice.restrict](../../lean/Asymptotics/Confine/Slice.lean)
  formalizes this step for isometric charts. [GlobalSlice](../../lean/Asymptotics/Families/GB2GlobalSlice.lean)
  proves the physical limits for arbitrary coordinate injections, with
  [uniqueness](../../lean/Asymptotics/Families/GB2GlobalSliceUnique.lean)
  with probability tending to one.

## Matching the inventory

The table uses the exact held masks in [coverage.csv](coverage.csv).
The last column lists existing **GB2** global estimator theorems in the
namespace above. A dash in the Feller–Pareto column means no corresponding
interior row is inventoried. All five threshold translations use
`GlobalSlice.fellerPareto_limit`. The corresponding result at threshold
zero is `GlobalSlice.gb2_limit`.

| GB2 held | Feller–Pareto held | Free in CSV order | GB2 global evidence |
|---|---|---|---|
| all free | `min` | $b,q,a,p$ | `mle_limit` in [GB2Regular](../../lean/Asymptotics/Families/GB2Regular.lean) |
| `scale+shape2` | `min+scale+shape2` | $q,p$ | [HeldPowerScale.mle_limit](../../lean/Asymptotics/Families/GB2HeldPowerScale.lean) |
| `shape1+shape3` | `min+shape1+shape3` | $b,a$ | [HeldBetaShapes.mle_limit](../../lean/Asymptotics/Families/GB2HeldBetaShapes.lean) in order $a,b$ |
| `shape1` | `min+shape1` | $b,a,p$ | `GlobalSlice.gb2_limit` |
| `shape3` | `min+shape3` | $b,q,a$ | `GlobalSlice.gb2_limit` |
| `scale+shape1+shape2` | — | $p$ | [HeldPowerScale.held_shape1_mle_limit](../../lean/Asymptotics/Families/GB2HeldOneShape.lean) |
| `scale+shape2+shape3` | — | $q$ | [HeldPowerScale.held_shape3_mle_limit](../../lean/Asymptotics/Families/GB2HeldOneShape.lean) |

Permute the information matrix and fitted vector together when changing
order. In particular `HeldPowerScale.slice_mle_limit` varies only beta
shapes and cannot justify a free power and scale. All assertions here
concern the mathematical estimator at interior truth. Moving thresholds,
true boundary laws and numerical stopping decisions require separate arguments.

## A single active bound and skew Student

The restriction argument also works on a half-space. In the affine
theorem above let the fitting domain near truth be cut by
$u_j\ge u_{0,j}$ in free coordinates, with a smooth extension on both
sides. Require a strictly positive gap per observation outside every
fixed neighborhood of truth on the **permitted** slice, with probability
tending to one. In particular one need not control likelihood escapes
on the forbidden side. Intersect a small closed ball with the allowed
half-space to obtain attainment and localization as before.

Let $Z_n=J^{-1}A^\top n^{-1/2}\sum_i\nabla\ell_{\theta_0}(X_i)$.
On the ball, the negative Hessian bound implies that any trial matching
truth is within $O_P(n^{-1/2})$ of it, since the linear score term is
bounded by $O_P(\sqrt n)\|u-u_0\|$. The extended maximizer on the ball
is interior with high probability and has scaled error $Z_n+o_P(1)$.
Strict concavity makes the restricted maximum unique there. It equals
the extended maximum if feasible and otherwise lies on the bound.
Uniform Taylor expansion on bounded rescaled balls gives the
$J$-metric projection of $Z_n$ onto $h_j\ge0$ up to $o_P(1)$ by
strict quadratic separation. Jointly the exact selection indicator
differs from $1_{\{Z_{n,j}<0\}}$ with probability tending to zero
because the limiting Gaussian has no atom in that coordinate.
Thus the bound wins with limiting probability one half.

For [skew Student](../../../univariateML-cpp/include/cppunivariate/distributions/st/README.md)
apply this at a **finite** location, positive scale, finite slant and
$\nu=1$ with $\nu$ fitted. This includes zero slant. In the mapped
finite-parameter regimes the possible holds here are none, `alpha`,
`alpha+xi`, `omega` or `xi`. In order $(\xi,\omega,\alpha,\nu)$ use
the appropriate inclusion matrix and the last coordinate for the
active bound. The ingredients in namespace `Asymptotics.SkewStudentCDF`
apply at the bound itself.

* [SkewStudentClosure.excludes_outside_ball](../../lean/Asymptotics/Families/SkewStudentClosure.lean)
  gives the simultaneous gap over the fitted domain including $\nu=1$.
  A held slice through truth inherits the gap.
* [SkewStudentMoments](../../lean/Asymptotics/Families/SkewStudentMoments.lean)
  gives `localLikelihood`, `local_envelopes`, `scoreMoments`,
  `information_posDef` and `mean_hessian` on the open physical domain
  with positive scale and $\nu>0$. They give the differentiability,
  domination, score CLT and curvature used above, including on every
  coordinate slice.
* [SkewStudentBound](../../lean/Asymptotics/Families/SkewStudentBound.lean)
  proves `slice_bound` for any coordinate inclusion retaining $\nu$.
  The [formal proof](pointwise-tools.md#one-active-bound) uses the gradient
  at the fitted value. The theorem `slice_nu_selection` reads the decision
  in the original coordinate. For $\nu>1$, `slice_interior` combines the
  [interior law](../../lean/Asymptotics/Families/SkewStudentLimit.lean)
  with global attainment and uniqueness with probability tending to one.
  The ordinary law for held $\nu>0$ is unchanged.

| Held | Lean inclusion | Index of $\nu$ (zero based) |
|---|---|---:|
| None | Identity, also stated as `mle_bound` | 3 |
| $\alpha$ | `free_alpha` | 2 |
| $\alpha,\xi$ | `free_alpha_xi` | 1 |
| $\omega$ | `free_omega` | 2 |
| $\xi$ | `free_xi` | 2 |
