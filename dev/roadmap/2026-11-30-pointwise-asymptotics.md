# Pointwise asymptotics as a repository goal

**Current status, 2026-12-15.** See the [pointwise map](../research/asymptotics-coverage/README.md)
and [global verdicts](../research/asymptotics-coverage/global.csv). All 1,049 inventoried
rows have a classification for the ideal likelihood on their stated domains.
All 63 local Lean rows with global laws now have global proofs in Lean.
The remaining 122 locally labelled rows have unbounded likelihood. These
counts combine written proofs and existing Lean results. The earlier planning
notes below are historical.

**Probability laws, Level III.** The [closure chapters](../research/law-closure/README.md)
give written rules for the weak and Hellinger limits in all 496
nonempty free-coordinate subsets across 88 base dossiers. This includes
45 masks outside the 451 in the atlas. The audit found truths missing
from the original pointwise rows, including a
[face that always loses at positive count totals](../research/law-closure/levy.md).

The [22 estimator comparisons](../research/law-closure/README.md#the-22-estimator-comparisons)
from the initial closure review now have written arguments or an
explicit application of an earlier theorem. See the
[case list](../research/law-closure/review.csv) for the evidence.

All [45 additional masks](../research/law-closure/README.md#the-45-extra-slices)
now have global written pointwise results for the ordinary and
density-bearing closure truths, including all compatible counts.
The [118 cases](../research/law-closure/extra.csv) are indexed separately.

**Where to resume.** Check active bounds, aliases and exceptional
held values within the original 451 masks against the closure rules.
Keep generic modifiers separate. The [Lean inventory and reuse plan](2026-12-14-pointwise-lean.md)
identifies the first global transfer theorem and pinned upstream sources.
Proving transfer to the implemented fitters is a separate project.
The [geometry programme](../research/geometry/README.md) concerns
drifting truths and uniform inference.

## Idea

For every family, say what the MLE does as $n\to\infty$ when the truth sits at
each point of the closed model: interior, each face, each limit model. Two
ingredients, both needed:

1. **Model geometry.** The closure of the family (faces, limit models, blow-up
   points), the tangent cone at each boundary point, Hellinger and KL behaviour
   along each approach, rates. The NIG shape triangle
   ([NIG asymptotics](../research/nig-asymptotics.md)) is the worked example: regular
   interior, a cusp at the normal apex, regular one-sided side edges, a
   collapsed Cauchy edge with rate $n$, blow-up corners.
2. **How ML actually behaves.** Escape probabilities at each face, which limit
   model the fit reports, finite-$n$ constrained optima (for NIG, normal data
   are predicted to escape to the shifted inverse Gaussian edge, not to the
   normal), and agreement between the asymptotic picture and the outcome type.

This extends the interior classification in the
[inference plan](2026-10-30-inference-and-dqm.md#pointwise-interior-classification-2026-11-04)
to the boundary. Related reading: `local/literature/` (Self and Liang 1987,
Dacunha-Castelle and Gassiat 1997, Drton 2009, Battey slides 2026).

## Trigger to revisit

When the NIG fitter (TASK-601.3) lands: NIG is the pilot, because one closure
holds five boundary types.

## Verification

Per boundary type: a simulation of escape frequencies and LR distributions
against the predicted limit, then a written derivation, then Lean where cheap.

## Architecture sketch (2026-12-01, chat with Jonas)

Two new atlas questions per regime: **consistency**, and the **local type** at each
true point $\theta_0$.

- *Consistency* comes from the geometry already in the atlas: Wald's argument on
  the compactification (escapes, limit models). Families with atom collapse (NIG,
  t, threshold models) have infinite single-observation envelopes near the collapse
  boundary, so Wald fails as stated; use joint-likelihood arguments built on the
  mass bounds and escape theorems instead.
- *Local types*:
  - regular (interior, DQM, nonsingular information): $\sqrt n$, normal, efficient;
  - singular information (skew-normal at symmetry, rate $n^{1/6}$; probably the
    NIG normal apex): reparametrize, Rotnitzky–Cox–Bottai–Robins (2000);
  - boundary or face (truth is a limit model): cone-constrained limits
    (Chernoff, Self–Liang), possibly at slower rates;
  - nonregular support (endpoints, thresholds): rate $n$ or $n^{1/\alpha}$, Smith (1985).
  - Atoms (note 2026-12-01). A boundary member that is a point mass sorts by domination. In a discrete
    family (binomial or Poisson at $p=0$, geometric at $p=1$) the closed model stays dominated by counting
    measure, the likelihood is continuous on the closure and the MLE always exists there; but nearby members
    charge points the boundary member does not, so DQM fails at the face (even in $\sqrt p$ coordinates, where
    the Hellinger distance is linear) and the local experiment at $p=h/n$ is Poisson, not Gaussian. That is
    the nonregular-support type (support change, like the uniform endpoint), not a Self-Liang face. In a
    continuous family an atom limit (NIG, t, mixture collapse) leaves the dominated model, the likelihood is
    unbounded near it, and it is an existence failure rather than a local type: a true law with a density
    never sits there.

Regular case, routes compared:

- van der Vaart Thm 5.39 (DQM + local Lipschitz $\dot m\in L^2$ + consistency +
  nonsingular $I$) has the weakest hypotheses. Its proof needs bracketing ->
  Donsker -> stochastic equicontinuity -> argmax.
- Hjort–Pollard (1993, convexity) gains nothing locally over 5.39 (it needs
  second-derivative envelopes). It gains for globally concave families
  (consistency for free, minimal conditions), convex constraints (cone limits), and
  non-smooth convex cases with odd rates (Knight 1998). It needs only a pointwise
  LLN/CLT plus convex analysis, which makes it cheap in Lean.
- Boundary and singular points: epi-convergence (Geyer 1994; Knight), of which
  Hjort–Pollard is the convex special case.

Note that DQM + consistency alone does not give $\sqrt n$ efficiency: the LAN
remainder must be uniform over the random local parameter (stochastic
equicontinuity) and the MLE must be $\sqrt n$-tight. Given both, the argmax
theorem forces efficiency.

## Lean infrastructure available (checked 2026-12-01)

- Pinned Mathlib (fc4f59e5, 2026-11-16): i.i.d. CLT
  (`Probability/CentralLimitTheorem.lean`), Cramér–Wold, Lévy convergence,
  convergence in distribution, strong law.
- [junwei-lu/Lean-Asymptotic-Statistical-Theory](https://github.com/junwei-lu/Lean-Asymptotic-Statistical-Theory)
  (Lean v4.29.1; licence text unrecognized by GitHub): a port of much of van der
  Vaart (1998). Spot-checked sorry-free: `isPDonsker_of_finite_bracketing_entropy_integral`,
  `Donsker.lean`, `ParameterEstimation.lean`. Also DQM, the LAN expansion, Le Cam's
  first and third lemmas, multivariate CLT, Slutsky, Lem 19.24 and the
  convolution/LAM theorems. It works with measurable classes and measurable
  selection rather than outer measure; our classes $\{\log p_\theta:\theta\in K\}$,
  continuous in $\theta$, are pointwise-measurable, so we never need outer
  expectations. Paper: arXiv 2609.04481.
- [statopia/statlean4](https://github.com/statopia/statlean4) (no licence):
  bracketing entropy, Donsker, stochastic argmax and Skorokhod argmax, LAN, Le Cam's
  third lemma. Completeness not checked.
- facebookresearch/atlas-lean PR #712 (merged 2026-10-30): asymptotic normality of a
  consistent likelihood-equation root in one dimension (the Cramér route).

Plan when scheduled: port or re-prove the slice bracketing -> Donsker ->
equicontinuity -> argmax -> Thm 5.39 (vendoring needs the authors' licence; ask
Jonas before contacting them), plus Hjort–Pollard for the concave families.

## Rebuild behaviour (measured 2026-12-01)

In the `module` system a dependent module is replayed, not rebuilt, when only proof bodies or private declarations of
its imports change; it is rebuilt when a public statement or an `@[expose]`d definition changes. A no-op
`lake build` of the whole UnivariateML library (707 modules) takes 4 s. The asymptotics library is a second
`lean_lib` (`Asymptotics`) in the same package, built on its own with `lake build Asymptotics`.

## Singular points: machinery plan (2026-12-02)

Pilot: skew-normal $(\xi,\omega,\alpha)$ at $\alpha=0$ (information rank 2 of 3; Rotnitzky, Cox, Bottai and Robins 2000,
Bernoulli 6:243-284). Route: Azzalini's centred parametrization $(\mu,\sigma,\gamma_1)$ has nonsingular information
at $\gamma_1=0$; $\gamma_1\propto\alpha^3$ near 0. The 2026-11-30 sn-singular report found the centred log density $C^1$, Lipschitz
with an $L^2$ envelope and DQM, but not $C^2$ in the shape at 0, so the library's local route (Hessian envelope) does
not apply. Correction (2026-12-02 sn-ground report): the *score* is only Hölder-$1/3$ in $\gamma_1$ and not
$L^4$-Lipschitz at symmetry; there is no second shape derivative at any observation on the symmetry plane. Needed:

1. **Stochastic equicontinuity without $C^2$.** For the empirical process indexed by a compact $K\subset\mathbb R^d$,
   a moment bound $E\lvert G_n f_\theta-G_n f_{\theta'}\rvert^p\le M\lVert\theta-\theta'\rVert^q$ with $q>d$ gives
   $E\sup$ Hölder-ratio bounds by Kolmogorov-Chentsov chaining. Available: RemyDegenne/brownian-motion (Apache-2.0)
   `Continuity/KolmogorovChentsovInequality.lean` (`finite_kolmogorov_chentsov`, `countable_kolmogorov_chentsov`:
   $\int\sup_{s,t}d(X_s,X_t)^p/d(s,t)^{\beta p}\le M\cdot\mathrm{const}$ under `HasCoveringExponent`, which is in
   pinned Mathlib). The increment moments for i.i.d. sums at $p=4$ are elementary
   ($E(\sum Y_i)^4=nEY^4+3n(n-1)(EY^2)^2$), enough for $d\le3$; Rosenthal/Marcinkiewicz-Zygmund are not in Mathlib.
   This gives a "5.39-lite" local route: $C^1$ log density, consistency, nonsingular information, the expected
   criterion's quadratic expansion, and the *remainder* class $R_h=\ell_{\theta_0+h}-\ell_{\theta_0}-h^\top S_0$ with
   $\lvert R_h-R_{h'}\rvert\le B_r\lVert h-h'\rVert$, $B_r=\sup_{\lVert h\rVert\le r}\lVert S_{\theta_0+h}-S_0\rVert$,
   $\lVert B_r\rVert_4\to0$. Not a Lipschitz score, which fails for the skew-normal
   ([sn-ground](../research/evaluations/2026-12-02-sn-ground-report.md)).

   `Chaining.C1LocalLikelihood` needs more than item 1 states: the normalized remainder $r_h=R_h/\lVert h\rVert$ must be $L^4$-Lipschitz across radii, which is close to a $C^{1,1}$ condition. The centred skew-normal fails it. Along the shape axis $R_h\approx\frac{j}{24}H_4(y)t^4$ with $t\propto\gamma_1^{1/3}$, so $r_h\propto\lvert\gamma_1\rvert^{1/3}H_4(y)$ is only Hölder-$1/3$. Its fourth-moment increments have exponent $4/3$, while Kolmogorov-Chentsov in dimension three needs an exponent above three. The remedy is to chain $u\mapsto R_{ru}/r$ at fixed radius $r$ and sum over dyadic shells (`Chaining.ShellLocalLikelihood`).
2. **Transfer under a homeomorphism** (not a diffeomorphism): maximizers correspond; limits map by the continuous
   mapping theorem ($n^{1/6}\hat\alpha$ from $\sqrt n\hat\gamma_1$).
3. **Consistency** of the centred-coordinate MLE (block Wald on the skew-normal compactification; the half-normal
   escape in the atlas).
4. Later: the general rank-$(p-1)$ theorem of Rotnitzky et al., of which the pilot is an instance.

## State and plan (2026-12-04, chat with Jonas)

**State.** Coverage map after TASK-659 (classification of the unknown rows): 953 estimable rows, of which
regular 396, support-change 375, face-finite-information 67, singular 53, lattice-cell 28, nonsmooth-DQM 25,
unknown 7, incompatible 2. Lean: 91+ rows (all endpoint regimes with $\alpha\ge1$; GEV/GPD all free on
$-1<\xi\le-1/2$; triangular interior and both faces; plug-in pivot coverage in `Inference/`). Most of the exotic
theory is done; the bottleneck is volume, mainly regular rows.

**Local route for regular rows.** `WaldLocalLikelihood` needs consistency, $C^2$ in a ball with continuous and
integrably dominated Hessian (no third derivatives), the information identity, a score CLT and invertible
information. Positive definiteness: $v^\top Iv=\operatorname{Var}(v^\top\dot\ell)$, so linear independence of the
score coordinates modulo constants suffices (often by different growth in $x$), no polygamma determinants.
Where the Hessian envelope fails (heavy tails with shape terms) fall back to `Chaining/Local` (remainder-class
chaining, the "5.39-lite" route above). DQM itself was never built and is not needed.

**Consistency is the per-family cost.** `Confine` gives uniform exclusion then compact Wald; each family needs an
envelope per escape (shape to 0/infinity, scale to 0/infinity, paths to limit models). The existence proofs in
`dev/lean/UnivariateML/Family/` (AllFree*, AE*, BW1*, ...) already formalize the densities and the escape limits;
reuse them.

**Plan, regular first.**
1. Slice restriction: confinement, compact separation and the local route restrict to any closed held slice
   (principal submatrix of a positive definite information), so held regular rows follow from the all-free proof.
   Exceptions: families that are non-identifiable or unbounded with all free (e.g. nsbeta) need their own proof.
2. Regular all-free rows by clan, several families per job, sharing envelopes; use data-transform transfers
   (invburr from burr, invparalogis from paralogis, invtrgamma from trgamma, invpareto from lomax, frechet as
   inverse Weibull). Clans: Burr/Pareto; beta-prime/transformed gamma (with its 18 face rows, same envelopes);
   Weibull-type; skewed and heavy-tailed; discrete and assorted.
3. Held support-change rows can run in parallel (endpoint machinery is done); holding a parameter changes which
   combination moves the endpoint, so these are not plain restrictions.
4. Ranked cheap targets from the classification report: integer medians/extrema (5 rows), Gompertz exponential
   faces (2), finite-population cells, inverse-Burr held-scale power face.
