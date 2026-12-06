# TASK-633 — Binet seam and Student t normal face

2026-12-02; revised after coordinator review and the vendoring direction.

## Status

**Targets 1 and 2 are discharged. Target 3 is a conditional Student-t face
instance, with the stochastic and global obligations below explicitly left
open.** This supersedes the earlier partial report: there is no
`BinetFacts` predicate or analytic hypothesis on the Binet results.

All five Lean modules pass. No `sorry`, `admit`, `axiom`, or
`native_decide` in these files. No existing source edits, no board edits,
no commits. Only the requested umbrella imports were temporarily added
for the build, then removed. The coordinator can add the permanent
imports at integration.

## Vendoring

The sole vendored Lean module is
`Asymptotics/Vendor/BinetReal.lean` (370 lines). Its original Apache-2.0
copyright/license header is followed by repository, paths, commit and
modification notice. `Vendor/README.md` gives the source inventory;
`Vendor/LICENSE-Azurite` copies the upstream Apache license text.

From Azurite, commit `c14fba0e7824c1e9547f701d84a09a82236e1c4e`,
the real portion of DLMF §5.6 and §5.9 is extracted. Source files:

- `Azurite/Texts/DLMF/Chapter5/Section6.lean` (578 lines): real log-gamma
  recurrence, shift formula, Stirling remainder and recurrence, and
  `tendsto_stirlingMu`, via Mathlib's Bohr–Mollerup sequence and integer
  Stirling sequence.
- `Azurite/Texts/DLMF/Chapter5/Section9Binet.lean` (355 lines):
  real kernel bound, Fubini recurrence, real Laplace integral, periodic
  difference uniqueness, and `dlmf_5_9_10_2_real`. Changed the estimate
  of the real integral to a direct real norm-integral bound instead of
  the complex Laplace estimate, removed the complex-only declarations,
  qualified `Set.uIcc_of_le` and replaced the Azurite imports with narrow
  Mathlib imports.

No full Azurite import closure or Lake dependency. TauCeti's
`Stirling/Remainder.lean` was inspected but not needed. The supplied
repositories remain read-only. The vendored declaration of the real
Binet formula is proved, not stated axiomatically.

## Target 1 — unconditional reusable seam

`Special/Binet.lean` (730 lines).

Mathlib provides Gamma recurrence/Bohr–Mollerup, Stirling's factorial
asymptotic, Frullani's integral, analytic dslope and dominated integral
differentiation; before vendoring, no existing Binet formula was found
in Mathlib. The initial independent Frullani recurrence proof was
discarded in favor of the audited upstream real formula.

The extended kernel is analytic on the **whole real line**, not merely
the positive axis. To remove cancellation at zero, set
A = dslope exp 0, B = dslope A 0, C = dslope B 0. Then
r(t) = (B(t)/2 - C(t))/A(t), with A(0)=1, B(0)=1/2, C(0)=1/6 from
the exponential power series. A is nowhere zero. This gives the
assigned value 1/12 and analytic extension. The kernel is even;
its first derivative is odd and vanishes at 0; the second derivative
is even. On the positive tail write the kernel in terms of exp(-t),
(1-exp(-t))⁻¹ and t⁻¹, differentiate its explicit rational expression
twice, and prove the three functions tend to zero at infinity.
Compactness plus parity gives bounded r, r', r'' globally.

`weighted_deriv` (private) applies
`hasDerivAt_integral_of_dominated_loc_of_deriv_le` with majorants
M exp(-u) u^(k+1), integrable by the Gamma integral. The public
`transform_first` and `transform_second` are unconditional, with
`transform_zero` from the exponential integral. Substitution in the
vendored positive-real Binet formula proves `remainder_identity`.

The extension seam(a) = a transform(a) has first derivative 1/12 and
second derivative 0 at zero. The generalized-gamma remainder
R(1/Q²) is seam(Q²) for Q≠0, with first derivative 0 and second
derivative 1/6 at Q=0. In the GenGamma peak term the sign is negative,
so this supplies its missing −1/6 seam contribution. No existing
GenGamma file was modified.

The Student normalizer is represented exactly for τ>0 by
logQuot(τ)/2 - 1/2 + seam(2τ/(1+τ)) - seam(2τ), with
logQuot the analytic dslope extension of log(1+τ)/τ. Its assigned
value is 0, first derivative −1/4 and second derivative 0 at the
normal seam. There is also a uniform cubic error bound on [0,1].
The log quotient has a global nonnegative-argument polynomial bound
|logQuot(u) - (1-u/2+u²/3)| ≤ u³/4; no bounded-observation restriction
is needed.

## Target 2 — score, covariance and Hessian

`Face/StudentT.lean` (793 lines), `Face/StudentTSecond.lean` (258
lines), `Face/StudentTClosure.lean` (479 lines).

The closure domain is 0 ≤ τ ≤ 1 (the all-free lst ν≥1 restriction in
the dossier); τ=0 is the normal. The parameter coordinates are (m,η,τ)
with η=log ordinary scale. At the standard normal truth the log density
agrees on the whole domain with an ambient extension built from
tRatioExt and logQuot. Its within-domain Fréchet derivative is the
inner-product functional of the score

    (x, x²-1, (x⁴-2x²-1)/4).

The score covariance is proved entrywise by polynomial identities and
standard-normal moments via the mgf; all projection variances,
centering, measurability and square integrability then follow.
The Fisher operator is the matrix

    [[1,0,0],[0,2,2],[0,2,7/2]].

Positive definiteness, explicit inverse action, and the complete
`ScoreMoments` instance are proved. `normalizedScore_clt` identifies
the exact Gaussian score law, with no CLT assumption. The fitted
likelihood contrast is jointly measurable, including the total
extension outside the model (Gamma is measurable by differentiability
off a countable set of poles).

`StudentTSecond` proves the second directional derivative of the
ambient log density at zero and its integrable polynomial expression.
Its expectation is exactly minus the information quadratic form,
not merely a covariance definition. The deterministic
`logDensity_shape_remainder` bounds the quadratic shape approximation
uniformly over all observations and feasible τ by
τ³(C+z⁸/4+z⁶/6), where z is the standardized residual for the nuisance
coordinates. This incorporates the proved cubic normalizer remainder.
It does not, by itself, prove joint uniform LAN in all three
coordinates.

`StudentTClosure` proves exact affine location-scale standardization
to the standard normal truth, equality of transformed likelihoods
(up to the constant true log-scale), and the within-domain Fréchet
score at every normal truth (m₀,η₀,0). Its projection variance is the
transported information operator D I D, with D=diag(exp(-η₀),1,1).
The standardized population law really is N(0,1) for a N(m₀,exp(2η₀))
truth; this is a measure-map theorem.

## Target 3 — conditional face limit, ordinary scale, exact face frequency

The domain is closed and convex; its tangent cone at the normal truth
is the halfspace h₂≥0. The information is coercive with the explicit
constant 1/4. The exact optimizer of the quadratic criterion at
score z is

    (z₀, z₁/2 - T, T),  T = max(0, (2/3)(z₂-z₁)).

The generic `Face.local_mle_limit` is instantiated by
`mle_normal_face`. Its score-law and contrast-measurability hypotheses
are discharged. The conditional joint limit is no longer stated for
an unspecified Z: the canonical score is multivariateGaussian 0
informationMatrix. Location and shape coordinate limits follow by
continuous mapping. `ordinary_scale_limit` applies the delta method
to exp(η), so the limit is for ordinary scale itself, not only log scale.

The inferred latent variables V=z₁/2 ~ N(0,1/2) and
W=(2/3)(z₂-z₁) ~ N(0,2/3) are proved independent, by jointly Gaussian
uncorrelated projections. Thus ordinary scale has limit V-max(0,W).
`projected_logScale_nonnormal` proves genuine non-Gaussianity using
Mathlib's independent Gaussian residual characterization: if the
ordinary scale limit were Gaussian, its independent difference from V
would be Gaussian, whereas the censored W has an atom of mass exactly
1/2 and no Gaussian has that atom. Shape's limit atom is exactly 1/2.

The probability of the estimator being *exactly* on the face is distinct
from this weak-limit atom. `efficientStatistic_clt` identifies the
uncensored efficient statistic's Gaussian limit (variance 2/3).
`escape_probability_of_efficient_bridge` deduces P(τ̂=0)→1/2 from
asymptotic agreement of the exact face event with the nonpositive
efficient-statistic sign. The sign bridge is not proved: one needs
local strict concavity/optimizer localization and first-order
equivalence of the derivative at the normal restricted optimum
(sample excess kurtosis) to this efficient score, controlling near-zero
sign changes. The proof deliberately does not infer convergence of point
mass probabilities from weak convergence alone.

## Closed-model consistency and remaining hypotheses

`StudentTClosure` proves continuity on the closed domain, identification
of the normal log density (by observation derivatives), a common tail
bound

    -(1+τ) z² logQuot(τ z²)/2 ≤ -log(1+z²/2),

and an integrable uniform polynomial envelope C(R)(1+x²) for all
parameters of norm at most R. `compact_uniform_law` instantiates the
existing Banach-valued compact strong law. Thus the stochastic compact
comparison is proved. `consistent_of_localization_gap` gives
consistency under localization and population separation, and
`mle_normal_face_of_localization_gap` combines it with the cone limit.

The hypothesis accounting is now:

- `ScoreMoments`: all five fields discharged by `scoreMoments`, namely
  positive matrix, measurable score, square-integrable projections,
  centered projections and the variance identity.
- `Information`: symmetry, positive curvature and lower quadratic bound
  discharged by `positiveInformation`.
- `mle_normal_face`: `hmax` (maximization in probability, an estimator
  premise), `hcons` (closed-model consistency), `hexp` (uniform
  quadratic expansion on bounded local sets) and `hrel` (relative
  expansion on a fixed neighborhood) are the only hypotheses. The
  more explicit `mle_normal_face_of_localization_gap` replaces hcons
  by hloc and hgap, below.
- `hloc`: a fixed deterministic compact ball contains the maximizing
  sequence with probability tending to one. The needed tail bound is
  proved; the remaining step is the uniform empirical anti-concentration
  and fixed central mass argument excluding arbitrarily small/large
  scale and distant locations under normal truth. No compact escape
  localization theorem is claimed here.
- `hgap`: separated population log-likelihood maximizer on each compact
  set outside an ε-ball of the normal truth. Identifiability of the
  normal member, compact envelope, continuity and the compact ULLN
  are proved. The remaining population step is t density normalization
  (via Gamma/Beta integral) and strict KL separation, including the
  compactness argument. The identity-of-log-densities theorem alone
  does not prove this.
- `hexp`, `hrel`: the directional Hessian/expected-Hessian identities
  and a shape-uniform deterministic cubic remainder are proved, but
  a **joint** local remainder with an integrable envelope in both nuisance
  coordinates and shape, and its uniform empirical/Hessian LLN lift
  to these two stochastic expansion predicates, are not completed.
  Specifically, the expressions z²,z⁴,z⁶ in the shape polynomial must
  be jointly expanded in m and η with a uniform-in-x polynomial envelope,
  then the finite-dimensional polynomial Hessian averages controlled
  on the local and fixed-neighborhood scales. These remain explicit
  hypotheses, not implicit regularity assertions.
- `hbridge`: the asymptotically correct exact face sign criterion just
  described. The efficient-statistic CLT and mathematical cone-law
  probability are discharged independently.

These are deliberately conditional family results, not an unconditional
MLE existence/consistency/LAN theorem. Measurable existence of a full
closed-model maximizing sequence is not claimed. For the full estimator
limit the code uses standardized coordinates; the exact affine transport
lemmas apply to the likelihood and information at any normal truth,
but a separate estimator-sequence transport wrapper is not provided.
The std restriction τ≤1/2 and its population-SD coordinate are not a
separate Face instance here.

## Validation and timings

All stand-alone module checks were measured with
`/usr/bin/time -f '%e s %M KB'`, using exactly the prescribed
`/tmp/umvl-cpu/run nice -n 10 env LEAN_NUM_THREADS=1
/home/jonas/.elan/bin/lake env lean <file>` command from `dev/lean/`.
One Lean invocation at a time, no Mathlib rebuild/update or cache fetch.

| Module | Last successful standalone check | Peak RSS |
|---|---:|---:|
| Vendor/BinetReal.lean | 2.08 s | 1,658,740 KB |
| Special/Binet.lean | 3.13 s | 1,718,176 KB |
| Face/StudentT.lean | 4.27 s | 1,828,152 KB |
| Face/StudentTSecond.lean | 2.04 s | 1,750,484 KB |
| Face/StudentTClosure.lean | 3.66 s | 1,768,824 KB |

StudentT is the slowest and largest standalone module; earlier
successful iterative StudentT check 8.01 s, largest measured iterative
RSS 1,830,748 KB. Total new Lean source: 2,630 lines, of which
370 vendored.

**Final `lake build Asymptotics`: Build completed successfully (8338
jobs)**, 8.37 s, 1,605,336 KB wrapper-reported peak RSS. There are style
linter warnings but no errors. The five temporary public imports were
removed again, and `git diff --exit-code dev/lean/Asymptotics.lean`
returned zero. No shared Lean source change is required beyond the
coordinator's permanent imports.

## Public interface (Lean statements, copied)

The following are theorem statements without proof bodies, grouped by
module. Definitions used in the statements have their original namespaces.

### `Vendor/BinetReal.lean`

Namespace  `Azurite.DLMF`.

```lean
theorem log_Gamma_add_one {x : ℝ} (hx : 0 < x) :
    Real.log (Real.Gamma (x + 1)) = Real.log x + Real.log (Real.Gamma x)

theorem stirlingMu_sub {t : ℝ} (ht : 0 < t) : stirlingMu t - stirlingMu (t + 1) = stirlingG t

theorem log_Gamma_add_nat {x : ℝ} (hx : 0 < x) (N : ℕ) :
    Real.log (Real.Gamma (x + N)) = Real.log (Real.Gamma x) + ∑ k ∈ range N, Real.log (x + k)

theorem stirlingMu_add_nat_eq {x : ℝ} (hx : 0 < x) {N : ℕ} (hN : 1 ≤ N) :
    stirlingMu (x + N)
      = (Real.log (Real.Gamma x) - Real.BohrMollerup.logGammaSeq x N)
        + (Real.log (Stirling.stirlingSeq N) - 1 / 2 * Real.log π)
        + (-((N : ℝ) * Real.log (1 + x / N)) - (x + 1 / 2) * Real.log (1 + x / N) + x)

theorem tendsto_stirlingMu {x : ℝ} (hx : 0 < x) :
    Tendsto (fun N : ℕ => stirlingMu (x + N)) atTop (𝓝 0)

theorem integral_half_sub_mul_exp {t : ℝ} (ht : 0 < t) :
    ∫ u in (0 : ℝ)..1, (1 / 2 - u) * Real.exp (-(u * t)) =
      Real.exp (-t) / (2 * t) + Real.exp (-t) / t ^ 2 + 1 / (2 * t) - 1 / t ^ 2

theorem one_sub_exp_mul_binetPhi {t : ℝ} (ht : 0 < t) :
    (1 - Real.exp (-t)) * binetPhi t = ∫ u in (0 : ℝ)..1, (1 / 2 - u) * Real.exp (-(u * t))

theorem abs_exp_sub_exp_le {a b : ℝ} (ha : a ≤ 0) (hb : b ≤ 0) :
    |Real.exp a - Real.exp b| ≤ |a - b|

theorem abs_integral_half_sub_mul_exp_le {t : ℝ} (ht : 0 < t) :
    |∫ u in (0 : ℝ)..1, (1 / 2 - u) * Real.exp (-(u * t))| ≤ t / 4

theorem abs_binetPhi_le {t : ℝ} (ht : 0 < t) : |binetPhi t| ≤ 3

theorem continuousOn_binetPhi : ContinuousOn binetPhi (Ioi 0) := fun t ht => by
  have ht' : (0 : ℝ) < t := ht
  have he : Real.exp t - 1 ≠ 0 := (sub_pos.mpr (Real.one_lt_exp_iff.mpr ht')).ne'
  unfold binetPhi
  exact ((((continuousAt_const.div (Real.continuous_exp.continuousAt.sub continuousAt_const) he).sub
    (continuousAt_const.div continuousAt_id ht'.ne')).add continuousAt_const).div continuousAt_id
    ht'.ne').continuousWithinAt

noncomputable def binetJR (x : ℝ) : ℝ := ∫ t in Ioi (0 : ℝ), Real.exp (-(x * t)) * binetPhi t

theorem integrableOn_binetJR {x : ℝ} (hx : 0 < x) :
    IntegrableOn (fun t => Real.exp (-(x * t)) * binetPhi t) (Ioi 0)

theorem binetJR_sub {x : ℝ} (hx : 0 < x) : binetJR x - binetJR (x + 1) = stirlingG x

theorem norm_binetJR_le {x : ℝ} (hx : 0 < x) : ‖binetJR x‖ ≤ 3 / x

theorem tendsto_binetJR {x : ℝ} (hx : 0 < x) :
    Tendsto (fun N : ℕ => binetJR (x + N)) atTop (𝓝 0)

theorem binetJR_eq_stirlingMu {x : ℝ} (hx : 0 < x) : binetJR x = stirlingMu x

theorem dlmf_5_9_10_2_real {x : ℝ} (hx : 0 < x) :
    Real.log (Real.Gamma x) = (x - 1 / 2) * Real.log x - x + 1 / 2 * Real.log (2 * π) +
      ∫ t in Ioi (0 : ℝ), Real.exp (-(x * t)) * ((1 / (Real.exp t - 1) - 1 / t + 1 / 2) / t)
```

### `Special/Binet.lean`

Namespace  `Asymptotics.Binet`.

```lean
theorem kernel_analytic (t : ℝ) : AnalyticAt ℝ kernel t

theorem kernel_even (t : ℝ) : kernel (-t) = kernel t

theorem kernel_deriv_odd (t : ℝ) : deriv kernel (-t) = -deriv kernel t

theorem kernel_first_zero : deriv kernel 0 = 0

theorem kernel_second_even (t : ℝ) : deriv (deriv kernel) (-t) = deriv (deriv kernel) t

theorem kernel_limit : Tendsto kernel atTop (𝓝 0)

theorem kernel_deriv_limit : Tendsto (deriv kernel) atTop (𝓝 0)

theorem kernel_second_limit : Tendsto (deriv (deriv kernel)) atTop (𝓝 0)

theorem kernel_bounded : ∃ M : ℝ, 0 ≤ M ∧ ∀ t, ‖kernel t‖ ≤ M

theorem kernel_deriv_bounded : ∃ M : ℝ, 0 ≤ M ∧ ∀ t, ‖deriv kernel t‖ ≤ M

theorem kernel_second_bounded : ∃ M : ℝ, 0 ≤ M ∧ ∀ t, ‖deriv (deriv kernel) t‖ ≤ M

theorem transform_first (a : ℝ) :
    HasDerivAt transform
      (∫ u in Ioi (0 : ℝ), Real.exp (-u)*u*deriv kernel (a*u)) a

theorem transform_second (a : ℝ) :
    HasDerivAt (fun b ↦ ∫ u in Ioi (0 : ℝ), Real.exp (-u)*u*deriv kernel (b*u))
      (∫ u in Ioi (0 : ℝ), Real.exp (-u)*u^2*deriv (deriv kernel) (a*u)) a

theorem laplace_seam {x : ℝ} (hx : 0 < x) : laplace x = seam x⁻¹

theorem remainder_laplace {x : ℝ} (hx : 0 < x) : remainder x = laplace x

theorem remainder_identity {a : ℝ} (ha : 0 < a) : remainder a⁻¹ = seam a

theorem transform_zero : transform 0 = 1/12

theorem seam_zero : seam 0 = 0

theorem seam_first :
    HasDerivAt seam (1/12) 0

theorem seam_hasDeriv (a : ℝ) :
    HasDerivAt seam (transform a + a * transformFirst a) a

theorem seam_derivative (a : ℝ) :
    deriv seam a = transform a + a * transformFirst a

theorem seam_hasDeriv_deriv (a : ℝ) :
    HasDerivAt (deriv seam)
      (2*transformFirst a + a*(∫ u in Ioi (0 : ℝ),
        Real.exp (-u)*u^2*deriv (deriv kernel) (a*u))) a

theorem seam_second : HasDerivAt (deriv seam) 0 0

theorem gengamma_identity {q : ℝ} (hq : q ≠ 0) :
    remainder (1/q^2) = seam (q^2)

theorem gengamma_first :
    HasDerivAt (fun q : ℝ ↦ seam (q^2)) 0 0

theorem gengamma_second :
    HasDerivAt (deriv (fun q : ℝ ↦ seam (q^2))) (1/6) 0

theorem logQuot_formula {t : ℝ} (ht : t ≠ 0) :
    logQuot t = Real.log (1+t)/t

theorem logQuot_zero : logQuot 0 = 1

theorem logQuot_analytic {t : ℝ} (ht : -1 < t) : AnalyticAt ℝ logQuot t

theorem logQuot_first : HasDerivAt logQuot (-1/2) 0

theorem logQuot_second : HasDerivAt (deriv logQuot) (2/3) 0

theorem tRatio_identity {t : ℝ} (ht : 0 < t) :
    tRatio t = Real.log (1+t)/(2*t) - 1/2 +
      seam (2*t/(1+t)) - seam (2*t)

theorem logQuot_remainder_bound {t : ℝ} (ht : 0 ≤ t) :
    |logQuot t - (1-t/2+t^2/3)| ≤ t^3/4

theorem tRatioExt_identity {t : ℝ} (ht : 0 < t) : tRatioExt t = tRatio t

theorem tRatioExt_zero : tRatioExt 0 = 0

theorem tRatioExt_hasDeriv {t : ℝ} (ht : -1 < t) :
    HasDerivAt tRatioExt (deriv logQuot t/2 +
      deriv seam (2*t/(1+t))*(2/(1+t)^2) - deriv seam (2*t)*2) t

theorem tRatioExt_derivative {t : ℝ} (ht : -1 < t) :
    deriv tRatioExt t = deriv logQuot t/2 +
      deriv seam (2*t/(1+t))*(2/(1+t)^2) - deriv seam (2*t)*2

theorem tRatioExt_first : HasDerivAt tRatioExt (-1/4) 0

theorem tRatioExt_second : HasDerivAt (deriv tRatioExt) 0 0

theorem seam_cubic_bound :
    ∃ C : ℝ, 0 ≤ C ∧ ∀ a : ℝ, 0 ≤ a → |seam a-a/12| ≤ C*a^3

theorem tRatioExt_cubic_bound :
    ∃ C : ℝ, 0 ≤ C ∧ ∀ t ∈ Icc (0 : ℝ) 1, |tRatioExt t+t/4| ≤ C*t^3
```

### `Face/StudentT.lean`

Namespace  `Asymptotics.Face.StudentT`; V = `EuclideanSpace ℝ (Fin 3)`.

```lean
theorem axis_inner (i : Fin 3) (x : V) : ⟪axis i, x⟫ = x i

theorem logDensityExt_eq (x : ℝ) {p : V} (hp : p ∈ domain) :
    logDensityExt x p = logDensity x p

theorem logDensityExt_hasFDeriv (x : ℝ) :
    HasFDerivAt (logDensityExt x) (innerSL ℝ (score x)) (0 : V)

theorem logDensity_hasFDerivWithin (x : ℝ) :
    HasFDerivWithinAt (logDensity x) (innerSL ℝ (score x)) domain (0 : V)

theorem information_inner (x y : V) :
    ⟪information x, y⟫ =
      x 0*y 0 + 2*(x 1+x 2)*(y 1+y 2) + (3/2)*x 2*y 2

theorem domain_convex : Convex ℝ domain

theorem truth_mem : (0 : V) ∈ domain

theorem information_inverseScore (z : V) : information (inverseScore z) = z

theorem tangent_eq : tangent domain (0 : V) = {h : V | 0 ≤ ⟪axis 2,h⟫}

theorem projected_eq (z : V) :
    argmax (C := tangent domain (0 : V)) isClosed_closure (zero_mem_tangent domain 0 truth_mem) positiveInformation z =
      projected z

theorem mle_limit {Ω Ω' : Type*} [MeasurableSpace Ω] [MeasurableSpace Ω']
    {P : Measure Ω} {Q : Measure Ω'} [IsProbabilityMeasure P] [IsProbabilityMeasure Q]
    (sample : IIDSample P (gaussianReal 0 1)) {Z : Ω' → V}
    (hCLT : TendstoInDistribution (normalizedScore sample score) atTop Z (fun _ ↦ P) Q)
    (hexp : UniformExpansion P (localDomain domain 0) (contrast sample logDensity 0)
      information (normalizedScore sample score))
    (hrel : RelativeExpansion P (localDomain domain 0) (contrast sample logDensity 0)
      information (normalizedScore sample score) positiveInformation.curvature)
    (m : EstimatorSequence Ω V) (hmax : MaximizesInProbability sample logDensity domain m)
    (hcons : Consistent P m.estimate 0)
    (hℓm : ∀ n, AEMeasurable (fun ω ↦ sampleLogLikelihood sample logDensity n ω (m.estimate n ω) -
      sampleLogLikelihood sample logDensity n ω 0) P) :
    TendstoInDistribution (rootNError m.estimate 0) atTop (projected ∘ Z) (fun _ ↦ P) Q

theorem escape_probability {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (statistic : ℕ → Ω → ℝ)
    (m : EstimatorSequence Ω V) {v : ℝ≥0} (hv : v ≠ 0)
    (hCLT : TendstoInDistribution (statistic) atTop id
      (fun _ ↦ P) (gaussianReal 0 v))
    (hbridge : Tendsto (fun n ↦
        P {ω | ¬ (m.estimate n ω 2 = 0 ↔ statistic n ω ≤ 0)})
      atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {ω | m.estimate n ω 2 = 0}) atTop (𝓝 (1 / 2))

theorem gaussian_moment (n : ℕ) :
    (∫ y : ℝ, y^n ∂gaussianReal 0 1) = (normalMgfFactor n).eval 0

theorem gaussian_even_moments :
    (∫ y : ℝ, y^2 ∂gaussianReal 0 1) = 1 ∧
    (∫ y : ℝ, y^4 ∂gaussianReal 0 1) = 3 ∧
    (∫ y : ℝ, y^6 ∂gaussianReal 0 1) = 15 ∧
    (∫ y : ℝ, y^8 ∂gaussianReal 0 1) = 105

theorem gaussian_power_integrable (n : ℕ) :
    Integrable (fun y : ℝ ↦ y^n) (gaussianReal 0 1)

theorem score_mean (i : Fin 3) : (∫ y, score y i ∂gaussianReal 0 1) = 0

theorem score_memLp (i : Fin 3) :
    MemLp (fun x ↦ score x i) 2 (gaussianReal 0 1)

theorem score_covariance (i j : Fin 3) :
    cov[fun x ↦ score x i, fun x ↦ score x j; gaussianReal 0 1] =
      ⟪information (axis i), axis j⟫

theorem score_continuous : Continuous score

theorem projection_memLp (v : V) :
    MemLp (fun x ↦ ⟪score x, v⟫) 2 (gaussianReal 0 1)

theorem projection_mean (v : V) :
    (∫ x, ⟪score x,v⟫ ∂gaussianReal 0 1) = 0

theorem informationMatrix_entry (i j : Fin 3) :
    informationMatrix i j = ⟪information (axis i), axis j⟫

theorem informationMatrix_operator :
    Matrix.toEuclideanCLM (𝕜 := ℝ) informationMatrix = information

theorem informationMatrix_posDef : informationMatrix.PosDef

theorem projection_variance (v : V) :
    Var[fun x ↦ ⟪score x,v⟫; gaussianReal 0 1] = ⟪information v,v⟫

theorem scoreMoments : ScoreMoments (gaussianReal 0 1) score informationMatrix

theorem normalizedScore_clt {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (sample : IIDSample P (gaussianReal 0 1)) :
    TendstoInDistribution (normalizedScore sample score) atTop id (fun _ ↦ P)
      (multivariateGaussian 0 informationMatrix)

theorem mle_gaussian_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (sample : IIDSample P (gaussianReal 0 1))
    (hexp : UniformExpansion P (localDomain domain 0) (contrast sample logDensity 0)
      information (normalizedScore sample score))
    (hrel : RelativeExpansion P (localDomain domain 0) (contrast sample logDensity 0)
      information (normalizedScore sample score) positiveInformation.curvature)
    (m : EstimatorSequence Ω V) (hmax : MaximizesInProbability sample logDensity domain m)
    (hcons : Consistent P m.estimate 0)
    (hℓm : ∀ n, AEMeasurable (fun ω ↦ sampleLogLikelihood sample logDensity n ω (m.estimate n ω) -
      sampleLogLikelihood sample logDensity n ω 0) P) :
    TendstoInDistribution (rootNError m.estimate 0) atTop projected (fun _ ↦ P)
      (multivariateGaussian 0 informationMatrix)

theorem nuisanceAxis_inner (z : V) : ⟪nuisanceAxis,z⟫ = z 1/2

theorem shapeAxis_inner (z : V) : ⟪shapeAxis,z⟫ = (2/3)*(z 2-z 1)

theorem nuisance_gaussian :
    HasLaw (fun z : V ↦ z 1/2) (gaussianReal 0 (1/2)) gaussianScoreLaw

theorem shape_gaussian :
    HasLaw (fun z : V ↦ (2/3)*(z 2-z 1)) (gaussianReal 0 (2/3)) gaussianScoreLaw

theorem nuisance_shape_independent :
    IndepFun (fun z : V ↦ z 1/2) (fun z : V ↦ (2/3)*(z 2-z 1)) gaussianScoreLaw

theorem projected_shape_atom :
    (gaussianScoreLaw.map (fun z : V ↦ projected z 2)) {0} = 1/2

theorem projected_logScale_nonnormal :
    ¬ HasGaussianLaw (fun z : V ↦ projected z 1) gaussianScoreLaw

theorem shape_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {m : EstimatorSequence Ω V}
    (h : TendstoInDistribution (rootNError m.estimate 0) atTop projected (fun _ ↦ P)
      gaussianScoreLaw) :
    TendstoInDistribution (fun (n : ℕ) ω ↦ Real.sqrt (n : ℝ)*m.estimate n ω 2) atTop
      (fun z : V ↦ max 0 ((2/3)*(z 2-z 1))) (fun _ ↦ P) gaussianScoreLaw

theorem ordinary_scale_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {m : EstimatorSequence Ω V}
    (h : TendstoInDistribution (rootNError m.estimate 0) atTop projected (fun _ ↦ P)
      gaussianScoreLaw) :
    TendstoInDistribution
      (fun (n : ℕ) ω ↦ Real.sqrt (n : ℝ)*(Real.exp (m.estimate n ω 1)-1)) atTop
      (fun z : V ↦ z 1/2-max 0 ((2/3)*(z 2-z 1))) (fun _ ↦ P) gaussianScoreLaw

theorem location_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {m : EstimatorSequence Ω V}
    (h : TendstoInDistribution (rootNError m.estimate 0) atTop projected (fun _ ↦ P)
      gaussianScoreLaw) :
    TendstoInDistribution (fun (n : ℕ) ω ↦ Real.sqrt (n : ℝ)*m.estimate n ω 0) atTop
      (fun z : V ↦ z 0) (fun _ ↦ P) gaussianScoreLaw

theorem efficientStatistic_clt {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (sample : IIDSample P (gaussianReal 0 1)) :
    TendstoInDistribution (efficientStatistic sample) atTop id (fun _ ↦ P)
      (gaussianReal 0 (2/3))

theorem escape_probability_of_efficient_bridge {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] (sample : IIDSample P (gaussianReal 0 1))
    (m : EstimatorSequence Ω V)
    (hbridge : Tendsto (fun n ↦
        P {ω | ¬ (m.estimate n ω 2 = 0 ↔ efficientStatistic sample n ω ≤ 0)})
      atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {ω | m.estimate n ω 2 = 0}) atTop (𝓝 (1/2))

theorem logDensity_measurable : Measurable (fun q : ℝ × V ↦ logDensity q.1 q.2)

theorem fitted_contrast_measurable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (sample : IIDSample P (gaussianReal 0 1)) (m : EstimatorSequence Ω V) (n : ℕ) :
    AEMeasurable (fun ω ↦ sampleLogLikelihood sample logDensity n ω (m.estimate n ω) -
      sampleLogLikelihood sample logDensity n ω 0) P

theorem mle_normal_face {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (sample : IIDSample P (gaussianReal 0 1))
    (hexp : UniformExpansion P (localDomain domain 0) (contrast sample logDensity 0)
      information (normalizedScore sample score))
    (hrel : RelativeExpansion P (localDomain domain 0) (contrast sample logDensity 0)
      information (normalizedScore sample score) positiveInformation.curvature)
    (m : EstimatorSequence Ω V) (hmax : MaximizesInProbability sample logDensity domain m)
    (hcons : Consistent P m.estimate 0) :
    TendstoInDistribution (rootNError m.estimate 0) atTop projected (fun _ ↦ P)
      gaussianScoreLaw
```

### `Face/StudentTSecond.lean`

Namespace  `Asymptotics.Face.StudentT`; V = `EuclideanSpace ℝ (Fin 3)`.

```lean
theorem logDensityExt_second_directional (x : ℝ) (h : V) :
    HasDerivAt (deriv (fun t : ℝ ↦ logDensityExt x (t • h)))
      (hessianQuadratic x h) 0

theorem hessian_integrable (h : V) :
    Integrable (fun x ↦ hessianQuadratic x h) (gaussianReal 0 1)

theorem hessian_mean (h : V) :
    (∫ x, hessianQuadratic x h ∂gaussianReal 0 1) = -⟪information h,h⟫

theorem kernel_shape_remainder (z : ℝ) {t : ℝ} (ht : t ∈ Icc (0 : ℝ) 1) :
    |-(1+t)*z^2*Binet.logQuot (t*z^2)/2 -
      (-z^2/2+t*(z^4/4-z^2/2)+t^2*(z^4/4-z^6/6))| ≤
      t^3*(z^8/4+z^6/6)

theorem logDensity_shape_remainder :
    ∃ C : ℝ, 0 ≤ C ∧ ∀ (x : ℝ) (p : V), p ∈ domain →
      let z := (x-p 0)*Real.exp (-p 1)
      let t := p 2
      |logDensity x p -
        (-p 1-Real.log (2*Real.pi)/2-z^2/2+
          t*(z^4/4-z^2/2-1/4)+t^2*(z^4/4-z^6/6))| ≤
        t^3*(C+z^8/4+z^6/6)
```

### `Face/StudentTClosure.lean`

Namespace  `Asymptotics.Face.StudentT`; V = `EuclideanSpace ℝ (Fin 3)`.

```lean
theorem logDensity_continuousOn (x : ℝ) : ContinuousOn (logDensity x) domain

theorem observationScore_deriv (x : ℝ) {p : V} (hp : p ∈ domain) :
    HasDerivAt (fun u ↦ logDensity u p) (observationScore x p) x

theorem logDensity_normal_identifiable {p : V} (hp : p ∈ domain)
    (he : ∀ x : ℝ, logDensity x p = logDensity x 0) : p = 0

theorem standardize_truth (m η : ℝ) :
    standardizeParameter m η (normalTruth m η) = 0

theorem standardize_domain (m η : ℝ) (p : V) :
    standardizeParameter m η p ∈ domain ↔ p ∈ domain := Iff.rfl

theorem logDensity_standardize (m η x : ℝ) (p : V) :
    logDensity x p = logDensity (standardizeObservation m η x) (standardizeParameter m η p) - η

theorem normalLaw_standardize (m η : ℝ) :
    (normalLaw m η).map (standardizeObservation m η) = gaussianReal 0 1

theorem normalJacobian_inner (η : ℝ) (x y : V) :
    ⟪normalJacobian η x,y⟫ = Real.exp (-η)*x 0*y 0+x 1*y 1+x 2*y 2

theorem normalJacobian_symmetric (η : ℝ) (x y : V) :
    ⟪normalJacobian η x,y⟫ = ⟪x,normalJacobian η y⟫

theorem standardizeParameter_linear (m η : ℝ) (p : V) :
    standardizeParameter m η p = normalJacobian η (p-normalTruth m η)

theorem standardizeParameter_hasFDeriv (m η : ℝ) (p : V) :
    HasFDerivAt (standardizeParameter m η) (normalJacobian η) p

theorem logDensity_hasFDerivWithin_normal (m η x : ℝ) :
    HasFDerivWithinAt (logDensity x) (innerSL ℝ (scoreAtNormal m η x))
      domain (normalTruth m η)

theorem projection_variance_normal (m η : ℝ) (v : V) :
    Var[fun x ↦ ⟪scoreAtNormal m η x,v⟫; normalLaw m η] =
      ⟪informationAtNormal η v,v⟫

theorem logQuot_bounds {t : ℝ} (ht : 0 ≤ t) :
    0 ≤ Binet.logQuot t ∧ Binet.logQuot t ≤ 1

theorem kernel_tail_upper (z : ℝ) {t : ℝ} (ht : t ∈ Icc (0 : ℝ) 1) :
    -(1+t)*z^2*Binet.logQuot (t*z^2)/2 ≤ -Real.log (1+z^2/2)

theorem compact_logDensity_envelope (R : ℝ) (hR : 0 ≤ R) :
    ∃ C : ℝ, 0 ≤ C ∧ ∀ (x : ℝ) (p : V), p ∈ domain → ‖p‖ ≤ R →
      |logDensity x p| ≤ C*(1+x^2)

theorem domain_closed : IsClosed domain

theorem compact_uniform_law {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (sample : IIDSample P (gaussianReal 0 1))
    (R : ℝ) (hR : 0 ≤ R) :
    ∀ᵐ ω ∂P, ∀ ε > (0 : ℝ), ∀ᶠ n : ℕ in atTop,
      ∀ p : V, p ∈ domain → ‖p‖ ≤ R →
        |empiricalMean sample (fun x ↦ logDensity x p) n ω -
          (∫ x, logDensity x p ∂gaussianReal 0 1)| < ε

theorem consistent_of_localization_gap {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (sample : IIDSample P (gaussianReal 0 1))
    (m : EstimatorSequence Ω V) (hmax : MaximizesInProbability sample logDensity domain m)
    (R : ℝ) (hR : 0 ≤ R)
    (hloc : Tendsto (fun n ↦ P {ω | R < ‖m.estimate n ω‖}) atTop (𝓝 0))
    (hgap : ∀ ε > (0 : ℝ), ∃ δ > (0 : ℝ), ∀ p : V, p ∈ domain → ‖p‖ ≤ R → ε ≤ ‖p‖ →
      (∫ x, logDensity x p ∂gaussianReal 0 1)+δ ≤ (∫ x, logDensity x 0 ∂gaussianReal 0 1)) :
    Consistent P m.estimate 0

theorem mle_normal_face_of_localization_gap {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (sample : IIDSample P (gaussianReal 0 1))
    (m : EstimatorSequence Ω V) (hmax : MaximizesInProbability sample logDensity domain m)
    (R : ℝ) (hR : 0 ≤ R)
    (hloc : Tendsto (fun n ↦ P {ω | R < ‖m.estimate n ω‖}) atTop (𝓝 0))
    (hgap : ∀ ε > (0 : ℝ), ∃ δ > (0 : ℝ), ∀ p : V, p ∈ domain → ‖p‖ ≤ R → ε ≤ ‖p‖ →
      (∫ x, logDensity x p ∂gaussianReal 0 1)+δ ≤ (∫ x, logDensity x 0 ∂gaussianReal 0 1))
    (hexp : UniformExpansion P (localDomain domain 0) (contrast sample logDensity 0)
      information (normalizedScore sample score))
    (hrel : RelativeExpansion P (localDomain domain 0) (contrast sample logDensity 0)
      information (normalizedScore sample score) positiveInformation.curvature) :
    Consistent P m.estimate 0 ∧
    TendstoInDistribution (rootNError m.estimate 0) atTop projected (fun _ ↦ P)
      gaussianScoreLaw
```
