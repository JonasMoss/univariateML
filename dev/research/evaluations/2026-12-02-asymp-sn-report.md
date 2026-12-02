# TASK-638 — skew-normal symmetry in Lean

2026-12-02 · branch `codex/asymp-sn`

## Result

The generic shell route, its normal-location pilot, and the skew-normal
discharge through consistency and the centred and direct limits are implemented.
The main standardized theorem is
`Asymptotics.Singular.SkewNormal.mle_limit`. It needs only i.i.d. standard
normal observations and a measurable maximizing sequence in the actual open
centred parameter domain (with probability tending to one). It concludes
consistency, asymptotic linearity with the actual Hermite score, and efficiency.
`mle_centered_limit_affine` and `mle_direct_limit_affine` transport the
conclusions to arbitrary normal truth using proved affine equivariance.

No across-radius Lipschitz hypothesis, centred shape Hessian, DQM hypothesis,
assumed information identity, or assumed consistency is needed for the
standardized skew-normal endpoint.

## Files and proof route

| New module | Discharge |
|---|---|
| `Chaining/Shell.lean` | Generic shell structure, uniform KC fourth moment, dyadic peeling, quadratic comparison, asymptotic linearity and efficiency, C¹ score-envelope constructor; normal-location pilot. |
| `Singular/SkewNormal.lean` | Exact density, open domains, signed cubic and inverse chart, homeomorphism, density affine identity. |
| `Singular/SkewNormalMoments.lean` | Symmetry score and information, Gaussian polynomial moments, centred projections and covariance, positive definiteness. |
| `Singular/SkewNormalTaylor.lean` | Smooth auxiliary correction, third jet, removable quotients, actual Fréchet derivative and joint score continuity. |
| `Singular/SkewNormalRegularity.lean` | Mills bound, compact real derivative bounds, degree-six score envelope and its fourth moment. |
| `Singular/SkewNormalExpectation.lean` | Density normalization, density-ratio domination, expected criterion expansion, construction of the generic shell hypotheses. |
| `Singular/SkewNormalConsistency.lean` | Identifiability, strict expected gap, competitive confinement, compact Wald, consistency and unconditional standardized endpoint. |
| `Singular/SkewNormalLimit.lean` | Triangular inverse map, uniform compact convergence, nonstandard direct limit, affine transport to arbitrary normal truth. |

### Mapping to sn-ground and the coordinator review

**§1.** The chart uses exactly the auxiliary variable
$t=b\alpha/\sqrt{1+c\alpha^2}$, $\sigma=\omega/\sqrt{1+t^2}$,
$\mu=\xi+\sigma t$, and $\gamma_1=kt^3$. Its inverse is proved on the
open centred domain, with continuity in both directions. The density is the
actual skew-normal density, not an abstract model satisfying conditional
regularity assumptions. The score is proved by differentiating that density
in the chart. The standardized score moments are computed using Gaussian
even moments and symmetry for odd moments; the diagonal information is
positive definite. Affine transport establishes the covariance of the
centred limit at every positive truth scale.

**§2, removable singularity.** The joint auxiliary correction is smooth in
$(y,t)$ as long as $b^2-ct^2>0$. Direct real differentiation proves
$L(y,0)=L_t(y,0)=L_{tt}(y,0)=0$ and $L_{ttt}(y,0)=kH_3(y)$.
Taylor's theorem and continuity of the third derivative give continuous
extensions of both $L/t^3$ and $L_t/t^2$, jointly in $y,t$.
Factoring the centred correction by skewness proves the Fréchet derivative
at zero rather than differentiating the cube root there. Off zero the
ordinary chain rule applies. The resulting derivative and its continuous
score prove C¹ on the entire open centred domain.

**§2, envelope.** Real product differentiation, rather than complex
Cauchy estimates, is used on a fixed compact auxiliary interval
$|t|\le b/(2\sqrt c)$. The existing Mills asymptotic and compact continuity
give a global linear Mills bound; the derivative identity gives the next
two polynomial bounds. Affine dependence on $y$ gives bounds on the
first three derivatives of $z,u$. The third derivative of $L$ is therefore
bounded by $C(1+|y|)^6$. Taylor of $L_t$ controls the removable shape
derivative; the nuisance formula controls the other two derivatives.
The resulting local box has an envelope $C(1+|x|)^6$ and the Gaussian
24th moment proves its membership in $L^4$.

**§2, shell class and §4, generic localization.** The constructor
`shell_fields_of_score` uses the supremum of the score oscillation on a
radius-$r$ ball, with measurability from countable dense approximation.
It is dominated by twice the envelope, and dominated convergence proves
vanishing fourth-root moment as $r\downarrow0$. The segment mean-value
inequality gives the two-point shell inequality. Only directions on the
unit ball are chained, never different radii. The existing compact KC
machinery is used with a constant independent of radius and sample size.

The proof peels upward from radius $1/\sqrt n$, doubling and clipping at
a fixed small radius $\delta$. Fourth-moment Markov bounds and the
geometric sum show, with arbitrarily high probability uniformly in
positive $n$, that the stochastic sum remainder is at most
$\varepsilon(1+\|\sqrt n h\|^2)$ simultaneously for $\|h\|\le\delta$.
This relative bound is stronger than the needed bounded-$v$ uniform
expansion: on $\|v\|\le M$ the right side is at most
$\varepsilon(1+M^2)$. Adding the expected remainder gives a relative
quadratic comparison. Comparison to the unconstrained quadratic maximizer
and consistency gives asymptotic linearity directly (hence root-$n$
tightness), rather than requiring a separate localization theorem first.
The score need only be in $L^2$, plus the CLT or the proved score moments.
The normal-location pilot is rederived through this exact interface.

**§2, expected criterion.** An alternative normalization argument avoids
formalizing degree-six auxiliary expansions. Density normalization follows
from CDF reflection and the Gaussian integral. For the log contrast
$u=\ell_{\theta_0+h}-\ell_0$, $E e^u=1$ and
$e^u-1-u=q(u)u^2$, where $q$ extends continuously at zero with value
$1/2$ and $|q(u)|\le(1+e^u)/2$. On a sufficiently small ball the density
ratio is bounded by $4e^2 e^{7x^2/16}$, integrable against the normal
law times any polynomial. The envelope and pointwise Fréchet derivative
give dominated convergence for the difference between
$q(u)u^2/\|h\|^2$ and half the squared normalized score projection,
even with varying directions (using a pointwise norm bound on the
first-order error). Thus the second moment identity and normalization
give the full expected little-o expansion. No differentiation of an
undefined centred Hessian or expectation/derivative interchange is used.

**§3.** Confinement is proved in direct coordinates. Empirical mean and
second moment bounds hold with probability tending to one; the Gaussian
upper log bound excludes scale collapse, scale escape and location
escape uniformly over all competitive fits. Positive empirical
fractions on both wrong-side tails then exclude large absolute shape.
The resulting deterministic rectangle is compact and contained in the
open direct domain. Identifiability is proved directly: on the favourable
half-line the log-CDF tends to zero, so equality with the truth density
forces the quadratic log-density coefficients (scale and location)
to agree; then the CDF factor forces zero shape. This replaces the
moment-based identification in the groundwork. Normalization, strict
KL inequality and full support give the strict expected gap.
The compact Wald argument reuses the integrable neighborhood envelope
lemma in `Wald/`, with a finite subcover and the SLLN; the chart transports
the separation and consistency to centred coordinates. This route does
not need block Wald or the full weak closure.

**§4.** The standardized centred limit follows immediately by feeding
the constructed shell likelihood, information and consistency into the
generic theorem. The direct limit uses exact cube-root scaling and
rationalizes the square-root difference. The inverse triangular map is
continuous at the auxiliary scale zero uniformly over compact sets.
`direct_limit_of_centered` uses
`Chaining.Homeomorphism.scaled_homeomorph_limit`; the ambient-estimator
variant uses its underlying `scaled_map_limit`, with exact agreement even
for estimates outside the domain. The resulting limit is
$(-\omega_0 T,\omega_0T^2/2,T/b)$ with
$T=\operatorname{cbrt}(G/k)$, $G\sim N(0,6)$.
The arbitrary-truth proof normalizes the sample and parameter by
$(x-\xi_0)/\omega_0$ and $(\mu,\sigma,\gamma)\mapsto
((\mu-\xi_0)/\omega_0,\sigma/\omega_0,\gamma)$.
The exact parameter transformation commutes with the inverse chart;
the log likelihood changes by a constant independent of the parameter,
so the maximization property is preserved. The Gaussian law is
transported by the diagonal linear map and its covariance computed
explicitly.

No mathematical error in the cited groundwork was needed to be corrected.
The two alternate proofs (normalization for expected curvature and
half-line identification for consistency) discharge the same claims
without higher-order or population moment expansions.

## Scope, hypotheses, unfinished items

- The generic route assumes a positive-dimensional Euclidean parameter with
  dimension less than four, a probability law, i.i.d. data, consistency,
  the shell fields and mean expansion, and a CLT for the score mapped by
  inverse information (or `ScoreMoments` in the efficiency version).
  These are model hypotheses, not unproved claims in the generic theorem.
  All the model-specific hypotheses are discharged for the normal-location
  pilot and for the standardized skew-normal.
- The actual skew-normal endpoints quantify over every
  `EstimatorSequence` satisfying `MaximizesInProbability`: measurability
  and asymptotically successful exact maximization are supplied, not
  finite-sample uniqueness. A measurable selector and eventual attainment
  as separate existence statements are not formalized. Approximate
  maximization/deficit variants are not included.
- The score covariance identity is checked directly at the standardized
  truth. At arbitrary truth the centred efficient limit (and its exact
  information-inverse covariance) and direct joint limit are proved by
  affine transport; a separate arbitrary-location/scale `ScoreMoments`
  theorem and arbitrary-truth asymptotic linearity statement are not
  exported. Standardized asymptotic linearity is proved.
- The exact algebraic chart is implemented; the half-normal stochastic
  representation and the independent proof that the three chart coordinates
  equal population mean, sd and skewness are not formalized. Neither is
  used as a hypothesis. Higher auxiliary cumulants, fourth/fifth Taylor
  coefficients, failure of a centred shape Hessian, full weak closure,
  block envelopes at faces and explicit DQM are not formalized; they are
  not required by the selected proofs.
- Optional **target 6** (likelihood ratio with nuisance parameters free)
  is unfinished: the intended exact conclusion is
  $2(\ell_n(\hat\theta)-\ell_n(\hat\theta_{\gamma=0}))\Rightarrow\chi^2_1$
  for measurable maximizing sequences for the full and null models.
  It would require the constrained quadratic comparison and a limit for
  the maximized difference. No placeholder is exported for it.
- The direct theorem proves joint convergence of the three requested
  direct components. A separate six-dimensional joint theorem with the
  centred components, although implied by the same triangular mapping
  argument, is not exported.

## Public interface (selected principal statements, copied from the modules)

In the following declarations `V = EuclideanSpace ℝ (Fin 3)` for the
skew-normal namespace, `N0` (also `ν` in the moments module) is
`gaussianReal 0 1`. Bodies are omitted.

### `Chaining/Shell.lean`

```lean
@[expose] noncomputable def shellResidual {X : Type*} (ℓ : X → (EuclideanSpace ℝ (Fin d)) → ℝ)
    (score : X → (EuclideanSpace ℝ (Fin d))) (θ h : (EuclideanSpace ℝ (Fin d))) (x : X) : ℝ :=
  ℓ x (θ + h) - ℓ x θ - ⟪score x, h⟫

@[expose] noncomputable def shellClass {X : Type*} (ℓ : X → (EuclideanSpace ℝ (Fin d)) → ℝ)
    (score : X → (EuclideanSpace ℝ (Fin d))) (θ : (EuclideanSpace ℝ (Fin d))) (r : ℝ) (u : (Metric.closedBall (0 : (EuclideanSpace ℝ (Fin d))) 1)) (x : X) : ℝ :=
  shellResidual ℓ score θ (r • (u : (EuclideanSpace ℝ (Fin d)))) x / r

structure ShellLocalLikelihood {X : Type*} [MeasurableSpace X] (ν : Measure X)
    (p : InteriorPoint (EuclideanSpace ℝ (Fin d))) (ℓ : X → (EuclideanSpace ℝ (Fin d)) → ℝ) (score : X → (EuclideanSpace ℝ (Fin d)))
    (J : (EuclideanSpace ℝ (Fin d)) ≃L[ℝ] (EuclideanSpace ℝ (Fin d))) where
  radius : ℝ
  radius_pos : 0 < radius
  ball_subset : Metric.closedBall p.truth radius ⊆ p.domain
  measurable_score : Measurable score
  score_lp : MemLp score 2 ν
  centered : ∀ v : (EuclideanSpace ℝ (Fin d)), (∫ x, ⟪score x, v⟫ ∂ν) = 0
  lipschitz : ℝ → ℝ≥0
  bounded : ∃ L : ℝ≥0, ∀ r, 0 < r → r ≤ radius → lipschitz r ≤ L
  vanishing : Tendsto lipschitz (𝓝[>] 0) (𝓝 0)
  measurable_shell : ∀ r, 0 < r → r ≤ radius → ∀ u, Measurable (shellClass ℓ score p.truth r u)
  lp_shell : ∀ r, 0 < r → r ≤ radius → ∀ u, MemLp (shellClass ℓ score p.truth r u) 4 ν
  continuous_shell : ∀ r, 0 < r → r ≤ radius → ∀ x,
    Continuous (fun u ↦ shellClass ℓ score p.truth r u x)
  lip_shell : ∀ r, 0 < r → r ≤ radius → ∀ s t,
    (∫ x, (shellClass ℓ score p.truth r s x - shellClass ℓ score p.truth r t x)^4 ∂ν) ≤
      (lipschitz r : ℝ)^4 * dist s t ^ 4
  mean_expansion : ∀ ε > (0 : ℝ), ∃ δ > (0 : ℝ), ∀ h : (EuclideanSpace ℝ (Fin d)),
    ‖h‖ ≤ radius → ‖h‖ < δ →
    |(∫ x, shellResidual ℓ score p.truth h x ∂ν) + ⟪J h,h⟫ / 2| ≤ ε * ‖h‖^2
  symmetric : ∀ x y, ⟪J x, y⟫ = ⟪J y, x⟫
  positive : ∀ x, x ≠ 0 → 0 < ⟪J x,x⟫

theorem ShellLocalLikelihood.shell_moment (H : ShellLocalLikelihood ν p ℓ score J)
    (hd : 0 < d) (hd4 : d < 4) (sample : IIDSample P ν) :
    ∃ C : ℝ≥0∞, C < ∞ ∧ ∀ r, 0 < r → r ≤ H.radius → ∀ n,
    (∫⁻ w, ⨆ u : (Metric.closedBall (0 : (EuclideanSpace ℝ (Fin d))) 1), ENNReal.ofReal |empiricalProcess sample
      (shellClass ℓ score p.truth r) n u w| ^ (4 : ℕ) ∂P)
      ≤ C * (H.lipschitz r : ℝ≥0∞)^4

theorem ShellLocalLikelihood.peeling (H : ShellLocalLikelihood ν p ℓ score J)
    (hd : 0 < d) (hd4 : d < 4) (sample : IIDSample P ν)
    (ε : ℝ) (he : 0 < ε) (η : ℝ≥0∞) (hη : 0 < η) :
    ∃ δ > 0, δ ≤ H.radius ∧ ∀ n : ℕ, 0 < n →
      P {w | ¬ ∀ h : EuclideanSpace ℝ (Fin d), ‖h‖ ≤ δ →
        Real.sqrt (n : ℝ) * |empiricalProcess sample
          (shellResidual ℓ score p.truth) n h w| ≤
          ε * (1 + ‖Real.sqrt (n : ℝ) • h‖^2)} < η

theorem ShellLocalLikelihood.relative_expansion (_H : ShellLocalLikelihood ν p ℓ score J)
    (sample : IIDSample P ν) {n : ℕ} (hn : 0 < n) (w : Ω)
    (θ : EuclideanSpace ℝ (Fin d)) {ε : ℝ} (_hε : 0 ≤ ε)
    (hstoch : Real.sqrt (n : ℝ) * |empiricalProcess sample (shellResidual ℓ score p.truth) n (θ-p.truth) w| ≤ ε * (1 + ‖Real.sqrt (n : ℝ) • (θ-p.truth)‖^2))
    (hmean : |(∫ x, shellResidual ℓ score p.truth (θ-p.truth) x ∂ν) +
      ⟪J ((θ : (EuclideanSpace ℝ (Fin d))) - p.truth), (θ : (EuclideanSpace ℝ (Fin d))) - p.truth⟫ / 2| ≤ ε * ‖(θ : (EuclideanSpace ℝ (Fin d))) - p.truth‖^2) :
    let a := Real.sqrt (n : ℝ) • ((θ : (EuclideanSpace ℝ (Fin d)))-p.truth)
    let u := normalizedScore sample score n w
    |(sampleLogLikelihood sample ℓ n w p.truth - sampleLogLikelihood sample ℓ n w θ) -
      (⟪J a,a⟫/2 - ⟪u,a⟫)| ≤ (2*ε)*(1+‖a‖^2)

theorem ShellLocalLikelihood.mle_limit {Ω' : Type*} [MeasurableSpace Ω']
    {Q : Measure Ω'} [IsProbabilityMeasure Q] {Z : Ω' → (EuclideanSpace ℝ (Fin d))}
    (H : ShellLocalLikelihood ν p ℓ score J) (hd : 0 < d) (hd4 : d < 4)
    (sample : IIDSample P ν) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin d)))
    (hcons : Consistent P m.estimate p.truth)
    (hmax : MaximizesInProbability sample ℓ p.domain m)
    (hCLT : TendstoInDistribution
      (fun n w ↦ J.symm (normalizedScore sample score n w)) atTop Z (fun _ ↦ P) Q) :
    TendstoInMeasure P (fun n w ↦ rootNError m.estimate p.truth n w -
      J.symm (normalizedScore sample score n w)) atTop (fun _ ↦ 0) ∧
    Consistent P m.estimate p.truth ∧
    TendstoInDistribution (rootNError m.estimate p.truth) atTop Z (fun _ ↦ P) Q

theorem ShellLocalLikelihood.efficient_mle_limit
    (H : ShellLocalLikelihood ν p ℓ score J) (hd : 0 < d) (hd4 : d < 4)
    (sample : IIDSample P ν) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin d)))
    (I : Matrix (Fin d) (Fin d) ℝ) (moments : ScoreMoments ν score I)
    (hI : (J : (EuclideanSpace ℝ (Fin d)) →L[ℝ] (EuclideanSpace ℝ (Fin d))) =
      Matrix.toEuclideanCLM (𝕜 := ℝ) I)
    (hcons : Consistent P m.estimate p.truth)
    (hmax : MaximizesInProbability sample ℓ p.domain m) :
    TendstoInMeasure P (fun n w ↦ rootNError m.estimate p.truth n w -
      Matrix.toEuclideanCLM (𝕜 := ℝ) I⁻¹ (normalizedScore sample score n w))
      atTop (fun _ ↦ 0) ∧ Consistent P m.estimate p.truth ∧
    Efficient P m.estimate p.truth I

theorem shell_fields_of_score {X : Type*} [MeasurableSpace X] {ν : Measure X}
    [IsProbabilityMeasure ν] {θ : EuclideanSpace ℝ (Fin d)} {ρ : ℝ} (hρ : 0 < ρ)
    (ℓ : X → EuclideanSpace ℝ (Fin d) → ℝ)
    (S : X → EuclideanSpace ℝ (Fin d) → EuclideanSpace ℝ (Fin d))
    (hℓ : ∀ z, Measurable (fun x ↦ ℓ x z))
    (hm : ∀ z, Measurable (fun x ↦ S x z))
    (hder : ∀ x z, z ∈ Metric.closedBall θ ρ →
      HasFDerivWithinAt (ℓ x) (innerSL ℝ (S x z)) (Metric.closedBall θ ρ) z)
    (hc : ∀ x, ContinuousOn (S x) (Metric.closedBall θ ρ))
    (B : X → ℝ) (hB : MemLp B 4 ν)
    (henv : ∀ x z, z ∈ Metric.closedBall θ ρ → ‖S x z‖ ≤ B x) :
    ∃ L : ℝ → ℝ≥0, (∃ M : ℝ≥0, ∀ r, 0 < r → r ≤ ρ → L r ≤ M) ∧
      Tendsto L (𝓝[>] 0) (𝓝 0) ∧
      ∀ r, 0 < r → r ≤ ρ →
        (∀ u, Measurable (shellClass ℓ (fun x ↦ S x θ) θ r u)) ∧
        (∀ u, MemLp (shellClass ℓ (fun x ↦ S x θ) θ r u) 4 ν) ∧
        (∀ x, Continuous (fun u ↦ shellClass ℓ (fun x ↦ S x θ) θ r u x)) ∧
        (∀ s t, (∫ x, (shellClass ℓ (fun x ↦ S x θ) θ r s x -
          shellClass ℓ (fun x ↦ S x θ) θ r t x)^4 ∂ν) ≤ (L r : ℝ)^4 * dist s t ^ 4)

theorem shell_mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (sample : IIDSample P (stdGaussian V)) (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample logDensity parameter.domain m) :
    TendstoInMeasure P (fun n w ↦ rootNError m.estimate 0 n w -
      normalizedScore sample id n w) atTop (fun _ ↦ 0) ∧
    Consistent P m.estimate 0 ∧ Efficient P m.estimate 0 (1 : Matrix (Fin 1) (Fin 1) ℝ)

```

### `Singular/SkewNormal.lean`

```lean
@[expose] noncomputable def tOfAlpha (a : ℝ) : ℝ := b*a/sqrt (1+c*a^2)
@[expose] noncomputable def alphaOfT (t : ℝ) : ℝ := t/sqrt (b^2-c*t^2)
@[expose] noncomputable def tOfGamma (g : ℝ) : ℝ := cubeRootHomeomorph (g/k)
@[expose] noncomputable def gammaOfT (t : ℝ) : ℝ := k*t^3
@[expose] noncomputable def gstar : ℝ := k*(b/sqrt c)^3

@[expose] noncomputable def alphaOfT (t : ℝ) : ℝ := t/sqrt (b^2-c*t^2)
@[expose] noncomputable def tOfGamma (g : ℝ) : ℝ := cubeRootHomeomorph (g/k)
@[expose] noncomputable def gammaOfT (t : ℝ) : ℝ := k*t^3
@[expose] noncomputable def gstar : ℝ := k*(b/sqrt c)^3

@[expose] noncomputable def tOfGamma (g : ℝ) : ℝ := cubeRootHomeomorph (g/k)
@[expose] noncomputable def gammaOfT (t : ℝ) : ℝ := k*t^3
@[expose] noncomputable def gstar : ℝ := k*(b/sqrt c)^3

@[expose] noncomputable def gammaOfT (t : ℝ) : ℝ := k*t^3
@[expose] noncomputable def gstar : ℝ := k*(b/sqrt c)^3

@[expose] noncomputable def gstar : ℝ := k*(b/sqrt c)^3

@[expose] def directDomain : Set V := {p | 0 < p 1}
@[expose] noncomputable def centeredDomain : Set V := {p | 0 < p 1 ∧ |p 2| < gstar}

@[expose] noncomputable def centeredDomain : Set V := {p | 0 < p 1 ∧ |p 2| < gstar}

@[expose] noncomputable def toCentered (p : V) : V :=
  let t := tOfAlpha (p 2)
  let σ := p 1 / sqrt (1+t^2)
  WithLp.toLp 2 ![p 0 + σ*t, σ, gammaOfT t]

@[expose] noncomputable def toDirect (p : V) : V :=
  let t := tOfGamma (p 2)
  WithLp.toLp 2 ![p 0-p 1*t, p 1*sqrt (1+t^2), alphaOfT t]

@[expose] noncomputable def chart : directDomain ≃ₜ centeredDomain

@[expose] noncomputable def density (x : ℝ) (p : V) : ℝ :=
  let z := (x-p 0)/p 1
  2 / p 1 * φ z * Φ (p 2*z)
@[expose] noncomputable def directLogDensity (x : ℝ) (p : V) : ℝ := log (density x p)
@[expose] noncomputable def logDensity (x : ℝ) (p : V) : ℝ := directLogDensity x (toDirect p)

@[expose] noncomputable def directLogDensity (x : ℝ) (p : V) : ℝ := log (density x p)
@[expose] noncomputable def logDensity (x : ℝ) (p : V) : ℝ := directLogDensity x (toDirect p)

@[expose] noncomputable def logDensity (x : ℝ) (p : V) : ℝ := directLogDensity x (toDirect p)

```

### `Singular/SkewNormalMoments.lean`

```lean
@[expose] noncomputable def symmetryScore (x μ σ : ℝ) : V :=
  let y := (x-μ)/σ
  WithLp.toLp 2 ![y/σ,(y^2-1)/σ,H3 y/6]

@[expose] noncomputable def information (σ : ℝ) : Matrix (Fin 3) (Fin 3) ℝ :=
  Matrix.diagonal ![σ⁻¹^2,2*σ⁻¹^2,1/6]

theorem projection_mean (v : V) : (∫ x, ⟪score x,v⟫ ∂ν) = 0

theorem projection_second (v : V) :
    (∫ x, ⟪score x,v⟫^2 ∂ν) = (v 0)^2 + 2*(v 1)^2 + (v 2)^2/6

theorem scoreMoments : ScoreMoments ν score (information 1)

```

### `Singular/SkewNormalTaylor.lean`

```lean
theorem correction_jet (y : ℝ) :
    correction y 0 = 0 ∧ deriv (correction y) 0 = 0 ∧
    iteratedDeriv 2 (correction y) 0 = 0 ∧
    iteratedDeriv 3 (correction y) 0 = k*(y^3-3*y)

theorem correctionQuotient_continuousOn :
    ContinuousOn (fun p : ℝ × ℝ ↦ correctionQuotient p.1 p.2) {p | p.2 ∈ tDomain}

theorem derivQuotient_continuousOn :
    ContinuousOn (fun p : ℝ × ℝ ↦ derivQuotient p.1 p.2) {p | p.2 ∈ tDomain}

theorem fullScore_symmetry (x μ σ : ℝ) :
    fullScore x (WithLp.toLp 2 ![μ,σ,0]) =
      WithLp.toLp 2 ![((x-μ)/σ)/σ,(((x-μ)/σ)^2-1)/σ,
        (((x-μ)/σ)^3-3*((x-μ)/σ))/6]

theorem logDensity_hasFDerivAt (x : ℝ) {p : V} (hp : p ∈ centeredDomain) :
    HasFDerivAt (logDensity x) (innerSL ℝ (fullScore x p)) p

theorem fullScore_continuousOn :
    ContinuousOn (fun q : ℝ × V ↦ fullScore q.1 q.2) {q | q.2 ∈ centeredDomain}

```

### `Singular/SkewNormalRegularity.lean`

```lean
theorem fullScore_polynomial_envelope :
    ∃ C : ℝ, 0 < C ∧ ∀ x p, p ∈ localBox →
      ‖fullScore x p‖ ≤ C*(1+|x|)^6

theorem polynomial_envelope_memLp (C : ℝ) :
    MemLp (fun x : ℝ ↦ C*(1+|x|)^6) 4 ν

```

### `Singular/SkewNormalExpectation.lean`

```lean
theorem density_integral {p : V} (hp : p ∈ directDomain) : (∫ x, density x p) = 1

theorem expected_expansion :
    ∃ ρ > 0, Metric.closedBall truth ρ ⊆ localBox ∧
    ∀ ε > (0:ℝ), ∃ δ > (0:ℝ), ∀ h : V,
      ‖h‖ ≤ ρ → ‖h‖ < δ →
      |(∫ x, shellResidual logDensity score truth h x ∂N0) +
        ((h 0)^2+2*(h 1)^2+(h 2)^2/6)/2| ≤ ε*‖h‖^2

noncomputable def shellLikelihood :
    ShellLocalLikelihood N0 parameter logDensity score informationEquiv

theorem mle_limit_of_consistent {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] (sample : IIDSample P N0)
    (m : EstimatorSequence Ω V) (hcons : Consistent P m.estimate truth)
    (hmax : MaximizesInProbability sample logDensity centeredDomain m) :
    TendstoInMeasure P (fun n w ↦ rootNError m.estimate truth n w -
      Matrix.toEuclideanCLM (𝕜 := ℝ) (information 1)⁻¹ (normalizedScore sample score n w))
      atTop (fun _ ↦ 0) ∧ Consistent P m.estimate truth ∧ Efficient P m.estimate truth (information 1)

```

### `Singular/SkewNormalConsistency.lean`

```lean
theorem competitive_confinement {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (sample : IIDSample P N0) :
    ∃ M > 0, ∃ G : ℕ → Set Ω,
      Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n w, w ∈ G n → ∀ p ∈ directDomain,
        averageLog sample n w truth ≤ averageLog sample n w p → p ∈ rectangle M

theorem compact_wald_separation {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (sample : IIDSample P N0) {M : ℝ} {A : Set V}
    (hA : IsCompact A) (hsub : A ⊆ rectangle M) (htruth : truth ∉ A) :
    ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n w, w ∈ G n → ∀ p ∈ A, averageLog sample n w p < averageLog sample n w truth

theorem consistent {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (sample : IIDSample P N0) (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample logDensity centeredDomain m) :
    Consistent P m.estimate truth

theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (sample : IIDSample P N0) (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample logDensity centeredDomain m) :
    TendstoInMeasure P (fun n w ↦ rootNError m.estimate truth n w -
      Matrix.toEuclideanCLM (𝕜 := ℝ) (information 1)⁻¹ (normalizedScore sample score n w))
      atTop (fun _ ↦ 0) ∧ Consistent P m.estimate truth ∧ Efficient P m.estimate truth (information 1)

```

### `Singular/SkewNormalLimit.lean`

```lean
@[expose] noncomputable def directScale (n : ℕ) (v : V) : V :=
  WithLp.toLp 2 ![sixthScale n*v 0,(sixthScale n)^2*v 1,sixthScale n*v 2]

@[expose] noncomputable def directLimitMap (ω : ℝ) (v : V) : V :=
  let T := Tshape v
  WithLp.toLp 2 ![-ω*T,ω*T^2/2,T/b]

theorem inverseTriangular_uniform (ω : ℝ) :
    ∀ R ε : ℝ, 0 < ε → ∀ᶠ n in atTop,
      ∀ v : V, ‖v‖ ≤ R → ‖inverseTriangular ω n v - directLimitMap ω v‖ < ε

theorem direct_limit_of_centered {Ω Ω' : Type*} [MeasurableSpace Ω] [MeasurableSpace Ω']
    {P : Measure Ω} [IsProbabilityMeasure P] {Q : Measure Ω'} [IsProbabilityMeasure Q]
    {ξ ω : ℝ} (hω : 0 < ω)
    (m : ℕ → Ω → centeredDomain) (hm : ∀ n, Measurable (m n)) {Z : Ω' → V}
    (h : TendstoInDistribution (rootNError (fun n w ↦ (m n w : V)) (truthAt ξ ω))
      atTop Z (fun _ ↦ P) Q) :
    TendstoInDistribution
      (fun n w ↦ directScale n (toDirect (m n w)-truthAt ξ ω))
      atTop (directLimitMap ω ∘ Z) (fun _ ↦ P) Q

theorem mle_direct_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (sample : IIDSample P N0) (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample logDensity centeredDomain m) :
    TendstoInDistribution (fun n w ↦ directScale n (toDirect (m.estimate n w)-truth))
      atTop (directLimitMap 1) (fun _ ↦ P)
      (multivariateGaussian (0:V) (Matrix.diagonal ![1,1/2,6]))

theorem mle_centered_limit_affine {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {ξ ω : ℝ} (hω : 0 < ω)
    (sample : IIDSample P (normalTruthLaw ξ ω)) (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample logDensity centeredDomain m) :
    Consistent P m.estimate (truthAt ξ ω) ∧ Efficient P m.estimate (truthAt ξ ω) (information ω)

theorem mle_direct_limit_affine {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {ξ ω : ℝ} (hω : 0 < ω)
    (sample : IIDSample P (normalTruthLaw ξ ω)) (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample logDensity centeredDomain m) :
    TendstoInDistribution (fun n w ↦ directScale n (toDirect (m.estimate n w)-truthAt ξ ω))
      atTop (directLimitMap ω) (fun _ ↦ P)
      (multivariateGaussian (0:V) (Matrix.diagonal ![1,1/2,6]))

```

## Validation and resource usage

Final individual checks were run sequentially from `dev/lean/` with
`/usr/bin/time -f '%e s %M KB' /tmp/umvl-cpu/run nice -n 10 env LEAN_NUM_THREADS=1 /home/jonas/.elan/bin/lake env lean <file>`.

| File | Wall time (s) | Peak RSS (KB) |
|---|---:|---:|
| Chaining/Shell | 4.98 | 1,834,988 |
| Singular/SkewNormal | 1.80 | 1,710,448 |
| Singular/SkewNormalMoments | 1.95 | 1,723,732 |
| Singular/SkewNormalTaylor | 3.45 | 1,826,544 |
| Singular/SkewNormalRegularity | 20.64 | 1,986,284 |
| Singular/SkewNormalExpectation | 7.45 | 1,880,304 |
| Singular/SkewNormalConsistency | 6.70 | 1,851,532 |
| Singular/SkewNormalLimit | 3.15 | 1,778,168 |

All eight checks exited zero. Regularity was both the slowest module
and the largest peak RSS (approximately 1.89 GiB); Expectation and
Consistency were the next slowest. Existing and new nonfatal linter
warnings remain, including unused simp arguments and long lines.
There are no explicit `sorry`, `admit`, `axiom`, or
`native_decide` declarations/tactics in the new modules, nor any
sorry warning in their individual checks.

The first final aggregate invocation placed the temporary imports after
the existing root declarations, which Lean rejected as invalid import
positions. This was corrected by inserting them just after `module`.
The final command was
`/usr/bin/time -f '%e s %M KB' /tmp/umvl-cpu/run nice -n 10 env LEAN_NUM_THREADS=1 /home/jonas/.elan/bin/lake build Asymptotics`.
With all eight new modules temporarily imported, it exited zero:
**Build completed successfully (8430 jobs)**, 4.83 s, 1,604,320 KB
peak RSS (incremental build). Temporary imports were removed and
`git diff --exit-code dev/lean/Asymptotics.lean` exited zero.
No existing file edits, commits, board edits, Mathlib rebuild or
non-Lean build are part of the delivered changes.
