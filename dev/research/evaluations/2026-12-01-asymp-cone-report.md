# TASK-625 · Cone-constrained limits at faces

## Scope

The concave theorem handles the actual moving feasible sets
(D_n=sqrt n(D-p)) for (n>0), even when a fixed vector on the
boundary of the closed tangent cone is never feasible at any finite
sample size. The finite-sample contrast is evaluated only on feasible
parameters in the one-sided arguments. For a convex (D) containing
(p), every (D_n) lies in (C=operatorname{cl}igcup_n D_n).
The sets increase, the closure is a convex cone, and compactness gives
uniform recovery of bounded subsets of (C).

The proof first localizes a concave fit by comparing the contrast at zero
with its values on a feasible sphere. An estimate farther from zero
would give a contradictory comparison along the segment to the estimate.
On a bounded set, comparison with a feasible approximation to the
quadratic minimizer gives convergence in probability of the optimizer
error and of the optimized contrast error. The generic concave entry
requires a **uniform on bounded feasible sets** remainder. The
one-sided upgrade from pointwise convergence alone is open here. For an
exponential family the existing ambient pointwise expansion and
open-domain Hjort–Pollard lemma discharge the uniform condition before
restriction to (D). These distinctions follow the convex
localization and tangent-experiment arguments in
[Hjort and Pollard](https://arxiv.org/abs/1107.3806),
[Chernoff](https://doi.org/10.1214/aoms/1177728725),
[Self and Liang](https://doi.org/10.1080/01621459.1987.10478472), and
[Geyer](https://doi.org/10.1214/aos/1176325768).

The nonconcave route assumes consistency and two one-sided controls.
The bounded-set absolute remainder is used for comparison.
The relative bound, on feasible displacements in some ordinary
neighborhood of the truth, controls the remainder by one quarter of the
information lower bound times the squared local norm. This gives
root-(n) tightness by comparing the fit to the truth. Compact-scale
LAN and consistency alone supply no such control over displacements
that shrink more slowly than (n^{-1/2}).

## Limit laws

For a score draw (z), `argmax` is a continuous, Lipschitz map into the
ambient parameter space. It selects the unique minimizer on (C) of
`criterion J z h`, namely
(langle Jh,h
angle/2-langle z,h
angle).
The theorem states the estimator law as the law of `b ∘ Z` on the
limit probability space. Completing the square makes this the
information-metric projection of (J^{-1}Z). The optimized increment
against the point truth is (-2,	exttt{criterion}(J,Z,b(Z))).
For two fits, `likelihood_ratio_limit` subtracts the two optimized
quadratic criteria using the same score draw. On each finite-sample
maximization event, evaluating at the fit equals taking the supremum.

For the half-space (langle v,h
anglege0) and null hyperplane
(langle v,h
angle=0), set (w=J^{-1}v), (a=langle v,J^{-1}Z
angle)
and (d=langle v,w
angle>0). The constrained coordinate is
(max(0,a)). The LR for the hyperplane null is (max(0,a)^2/d).
For a canonical Gaussian with covariance (J^{-1}), the normal
coordinate has variance (d) and (a/sqrt d) is standard normal.
Lean expresses the chi-bar law as half a Dirac measure at zero plus
half the pushforward of the standard normal under squaring. With
nuisance coordinates, the LR against the point truth and the LR
against the hyperplane are different statistics.

## Negative binomial at a positive Poisson mean

The Lean development defines the extended log PMF, the two score
polynomials, and the information operator in mean and inverse-size
coordinates. It proves convexity of the parameter set, inclusion of
the truth, the exact half-space tangent, symmetry and a positive
curvature bound for the proposed information, its inverse action,
and the Poisson descending-factorial integral identity for all orders.
The parameter set has (mu>0,	auge0). It includes the Poisson face
and is relatively closed in the positive-mean parameter space.

For a count (k), write (A_i(k)=sum_{j<k}j^i). The right Taylor expansion
at fixed (mu) has constant term (klogmu-log k!-mu), linear
coefficient (A_1(k)-kmu+mu^2/2) and quadratic coefficient
(-A_2(k)/2+kmu^2/2-mu^3/3). The face scores are
[
s_mu=(k-mu)/mu,qquad s_	au=((k-mu)^2-k)/2.
]
Under the Poisson law, the factorial moments yield zero score means,
variances (1/mu) and (mu^2/2), and zero cross covariance.
The face Hessian entries are (-k/mu^2), (mu-k), and
(-A_2(k)+kmu^2-2mu^3/3). Using
(A_2(k)=(k)_3/3+(k)_2/2) shows that the expected negative Hessian
is the same diagonal information. These derivative and score-moment
consequences are mathematical derivations here and remain to be
connected to Lean's score CLT.

For a direct one-sided Taylor proof, write
(log(1+	aumu)/	au=muint_0^1(1+s	aumu)^{-1},ds).
On a compact interval around the positive truth and a small
nonnegative (	au)-interval, derivatives through order three of this
term and of (klog(1+	aumu)) are bounded by a constant times
(1+k). The third derivatives from the rising-factorial log terms
are bounded by a constant times (1+k^4), by summing (j^3).
The same bound covers the derivatives of (klogmu). The sample
average of the envelope is bounded with probability tending to one
by the LLN, and the average Hessian at the truth converges to its
expectation. Taylor's formula along feasible segments then gives
the bounded-scale absolute remainder and, by choosing an ordinary
neighborhood small enough, the relative remainder. These Taylor,
envelope and LLN steps remain to be formalized.

For consistency, profile (mu) out at the positive sample mean.
For every fixed (delta>0), the per-observation profile difference
at (	au=delta) versus zero tends to the negative KL divergence
from the true Poisson law to the negative binomial with the same
mean and inverse size (delta). It is strictly negative since those
laws have different variances. The LLN at fixed mean and a continuous
sample-mean substitution justify this profile convergence. In fact the
profile log-likelihood difference at fixed (delta) has mean derivative
(-(ar k+delta^{-1})delta/(1+deltamu)+1) per observation,
locally bounded as (ar k	omu).
The positive-mean profile has either a boundary maximum or a unique
interior maximum with strict increase below it in the (	au)
coordinate. If an interior maximum is at or beyond (delta), its
profile at (delta) is at least its value at zero. This proves
consistency on the Poisson-extended model since the all-zero event
has probability (e^{-nmu}). The formal consistency proof still
needs the profile argument and LLN. The underlying existence
classification and Poisson supremum are recorded in the
[negative-binomial dossier](../../../univariateML-cpp/include/cppunivariate/distributions/nbinom/README.md)
and [atlas Lean map](../existence-atlas/lean-map.csv).

`NBinom.dispersion_limit` therefore remains conditional on the
specified score CLT, absolute and relative expansions, consistency,
asymptotic maximization, and measurability of the likelihood increment.
With (Z_	ausim N(0,mu^2/2)) its output is the positive part of
(N(0,2/mu^2)), with atom (1/2) at zero. The exact finite-sample
face probability is a separate conclusion. On positive-mean samples
the atlas sign criterion is (s_n^2lear k), with (s_n^2) using
divisor (n). Its uncensored statistic satisfies
[
sqrt n(s_n^2-ar k)
 = 2n^{-1/2}sum_{i=1}^n s_	au(k_i)-sqrt n(ar k-mu)^2
  Rightarrow N(0,2mu^2).
]
The second term vanishes by root-(n) tightness of the sample
mean. Portmanteau at zero for this continuous normal law then
gives (P(hat	au=0)	o1/2). Lean proves the normal sign-probability
and the transfer across an asymptotically negligible sign-classification
error. The uncensored-statistic CLT and the bridge from the atlas to the
operational event remain hypotheses. The analysis concerns exact
maximization and the mathematical escape criterion used to call
`mlpois`. Floating-point status frequencies are outside it.

## Public entry points

The statements below use the section variables and local notation of their source modules.

### `Face/Quadratic.lean`

```lean
theorem argmax_spec {C : Set E} (hC : IsClosed C) (h0 : (0 : E) ∈ C)
    {J : E →L[ℝ] E} (H : Information J) (z : E) :
    argmax hC h0 H z ∈ C ∧ IsMinOn (criterion J z) C (argmax hC h0 H z)
```

```lean
theorem argmax_lipschitz {C : Set E} (hC : IsClosed C) (hc : Convex ℝ C)
    (h0 : (0 : E) ∈ C) {J : E →L[ℝ] E} (H : Information J) :
    LipschitzWith ⟨H.curvature⁻¹, inv_nonneg.mpr H.positive.le⟩ (argmax hC h0 H)
```

```lean
theorem criterion_projection {J : E →L[ℝ] E} (H : Information J) {z b : E}
    (hb : J b = z) (x : E) :
    criterion J z x - criterion J z b = ⟪J (x - b), x - b⟫ / 2
```


### `Face/Comparison.lean`

```lean
theorem compare {C : Set E} (hC : IsClosed C) (hc : Convex ℝ C) (h0 : (0 : E) ∈ C)
    {J : E →L[ℝ] E} (H : Information J) {D : ℕ → Set E}
    (hsub : ∀ n, D n ⊆ C) (hrecover : Recovers D C)
    {A : ℕ → Ω → E → ℝ} {U m : ℕ → Ω → E}
    (hU : BoundedInProbability P U) (hexp : UniformExpansion P D A J U)
    (hmin : Tendsto (fun n ↦ P {ω | ¬ (m n ω ∈ D n ∧ IsMinOn (A n ω) (D n) (m n ω))})
      atTop (𝓝 0))
    (hloc : BoundedInProbability P m) :
    TendstoInMeasure P (fun n ω ↦ m n ω - argmax hC h0 H (U n ω))
      atTop (fun _ ↦ 0) ∧
    TendstoInMeasure P (fun n ω ↦ A n ω (m n ω) -
      criterion J (U n ω) (argmax hC h0 H (U n ω))) atTop (fun _ ↦ 0)
```


### `Face/Likelihood.lean`

```lean
theorem concave_mle_limit {sample : IIDSample P ν} {ℓ : X → E → ℝ}
    {D : Set E} {p : E} (hd : Convex ℝ D) (hp : p ∈ D)
    {J : E →L[ℝ] E} (H : Information J)
    {U : ℕ → Ω → E} {Z : Ω' → E}
    (hCLT : TendstoInDistribution U atTop Z (fun _ ↦ P) Q)
    (hexp : UniformExpansion P (localDomain D p) (contrast sample ℓ p) J U)
    (hconc : ∀ x, ConcaveOn ℝ D (ℓ x))
    (m : EstimatorSequence Ω E) (hmax : MaximizesInProbability sample ℓ D m)
    (hℓm : ∀ n, AEMeasurable (fun ω ↦ sampleLogLikelihood sample ℓ n ω (m.estimate n ω) -
      sampleLogLikelihood sample ℓ n ω p) P) :
    let b := argmax (C := tangent D p) isClosed_closure (zero_mem_tangent D p hp) H
    Consistent P m.estimate p ∧
    TendstoInDistribution (rootNError m.estimate p) atTop (b ∘ Z) (fun _ ↦ P) Q ∧
    TendstoInDistribution
      (fun n ω ↦ 2 * (sampleLogLikelihood sample ℓ n ω (m.estimate n ω) -
        sampleLogLikelihood sample ℓ n ω p))
      atTop (fun ω ↦ -2 * criterion J (Z ω) (b (Z ω))) (fun _ ↦ P) Q
```

```lean
theorem likelihood_ratio_limit {sample : IIDSample P ν} {ℓ : X → E → ℝ}
    {D F : Set E} {p : E} (hd : Convex ℝ D) (hf : Convex ℝ F) (hp : p ∈ D) (hpF : p ∈ F)
    {J : E →L[ℝ] E} (H : Information J) {U : ℕ → Ω → E} {Z : Ω' → E}
    (hCLT : TendstoInDistribution U atTop Z (fun _ ↦ P) Q)
    (heD : UniformExpansion P (localDomain D p) (contrast sample ℓ p) J U)
    (heF : UniformExpansion P (localDomain F p) (contrast sample ℓ p) J U)
    (m f : EstimatorSequence Ω E)
    (hm : MaximizesInProbability sample ℓ D m) (hfm : MaximizesInProbability sample ℓ F f)
    (htD : BoundedInProbability P (rootNError m.estimate p))
    (htF : BoundedInProbability P (rootNError f.estimate p))
    (hmeas : ∀ n, AEMeasurable (fun ω ↦ sampleLogLikelihood sample ℓ n ω (m.estimate n ω) -
      sampleLogLikelihood sample ℓ n ω (f.estimate n ω)) P) :
    let b := argmax (C := tangent D p) isClosed_closure (zero_mem_tangent D p hp) H
    let c := argmax (C := tangent F p) isClosed_closure (zero_mem_tangent F p hpF) H
    TendstoInDistribution
      (fun n ω ↦ 2 * (sampleLogLikelihood sample ℓ n ω (m.estimate n ω) -
        sampleLogLikelihood sample ℓ n ω (f.estimate n ω))) atTop
      (fun ω ↦ 2 * (criterion J (Z ω) (c (Z ω)) - criterion J (Z ω) (b (Z ω))))
      (fun _ ↦ P) Q
```


### `Face/Exponential.lean`

```lean
theorem exponential_mle_limit (F : ExpFamily.Model X d) {p : V} (hp : p ∈ F.domain)
    (hJ : F.MinimalAt p) {D : Set V} (hd : Convex ℝ D) (hpD : p ∈ D)
    (hD : D ⊆ F.domain) (hmeas : Measurable F.partition)
    (sample : IIDSample P (F.law p)) (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample F.logDensity D m) :
    let J := op (F.information p)
    let b := argmax (C := tangent D p) isClosed_closure (zero_mem_tangent D p hpD)
      (matrixInformation hJ)
    let G := multivariateGaussian (0 : V) (F.information p)⁻¹
    Consistent P m.estimate p ∧
    TendstoInDistribution (rootNError m.estimate p) atTop (b ∘ J) (fun _ ↦ P) G ∧
    TendstoInDistribution
      (fun n ω ↦ 2 * (sampleLogLikelihood sample F.logDensity n ω (m.estimate n ω) -
        sampleLogLikelihood sample F.logDensity n ω p))
      atTop (fun z ↦ -2 * criterion J (J z) (b (J z))) (fun _ ↦ P) G
```


### `Face/Local.lean`

```lean
theorem local_mle_limit {sample : IIDSample P ν} {ℓ : X → E → ℝ}
    {D : Set E} {p : E} (hd : Convex ℝ D) (hp : p ∈ D)
    {J : E →L[ℝ] E} (H : Information J)
    {U : ℕ → Ω → E} {Z : Ω' → E}
    (hCLT : TendstoInDistribution U atTop Z (fun _ ↦ P) Q)
    (hexp : UniformExpansion P (localDomain D p) (contrast sample ℓ p) J U)
    (hrel : RelativeExpansion P (localDomain D p) (contrast sample ℓ p) J U H.curvature)
    (m : EstimatorSequence Ω E) (hmax : MaximizesInProbability sample ℓ D m)
    (hcons : Consistent P m.estimate p)
    (hℓm : ∀ n, AEMeasurable (fun ω ↦ sampleLogLikelihood sample ℓ n ω (m.estimate n ω) -
      sampleLogLikelihood sample ℓ n ω p) P) :
    let b := argmax (C := tangent D p) isClosed_closure (zero_mem_tangent D p hp) H
    TendstoInDistribution (rootNError m.estimate p) atTop (b ∘ Z) (fun _ ↦ P) Q ∧
    TendstoInDistribution
      (fun n ω ↦ 2 * (sampleLogLikelihood sample ℓ n ω (m.estimate n ω) -
        sampleLogLikelihood sample ℓ n ω p))
      atTop (fun ω ↦ -2 * criterion J (Z ω) (b (Z ω))) (fun _ ↦ P) Q
```


### `Face/Halfspace.lean`

```lean
theorem argmax_halfspace_coordinate {C : Set E} (hC : IsClosed C) (hc : Convex ℝ C)
    (h0 : (0 : E) ∈ C) {J : E →L[ℝ] E} (H : Information J)
    {z b v w : E} (hb : J b = z) (hw : J w = v) (hd : 0 < ⟪v, w⟫)
    (he : C = {h | 0 ≤ ⟪v, h⟫}) :
    ⟪v, argmax hC h0 H z⟫ = max 0 ⟪v, b⟫
```

```lean
theorem halfspace_argmax_lr_law {Ω : Type*} [MeasurableSpace Ω] {Q : Measure Ω}
    {D F : Set E} (hD : IsClosed D) (hF : IsClosed F) (hd : Convex ℝ D) (hf : Convex ℝ F)
    (h0 : 0 ∈ D) (h0F : 0 ∈ F)
    {J : E →L[ℝ] E} (H : Information J) {z b : Ω → E} {v w : E}
    (hhalf : D = {h | 0 ≤ ⟪v, h⟫}) (hface : F = {h | ⟪v, h⟫ = 0})
    (hb : ∀ ω, J (b ω) = z ω) (hw : J w = v) (hv : 0 < ⟪v, w⟫)
    (hN : HasLaw (fun ω ↦ ⟪v, b ω⟫ / Real.sqrt ⟪v, w⟫) (gaussianReal 0 1) Q) :
    HasLaw (fun ω ↦ 2 * (criterion J (z ω) (argmax hF h0F H (z ω)) -
      criterion J (z ω) (argmax hD h0 H (z ω))))
      ((1 / 2 : ℝ≥0∞) • Measure.dirac 0 +
        (1 / 2 : ℝ≥0∞) • (gaussianReal 0 1).map (fun x ↦ x ^ 2)) Q
```

```lean
theorem gaussian_standardized_coordinate {S : Matrix (Fin d) (Fin d) ℝ}
    (hS : S.PosSemidef) {v : V} (hv : 0 < ⟪v, op S v⟫) :
    HasLaw (fun x : V ↦ ⟪v, x⟫ / Real.sqrt ⟪v, op S v⟫) (gaussianReal 0 1)
      (multivariateGaussian (0 : V) S)
```


### `Face/NBinom.lean`

```lean
theorem poisson_factorial_moment (r : ℝ≥0) (k : ℕ) :
    (∫ x : ℕ, (x.descFactorial k : ℝ) ∂poissonMeasure r) = (r : ℝ) ^ k
```

```lean
theorem dispersion_limit {Ω Ω' : Type*} [MeasurableSpace Ω] [MeasurableSpace Ω']
    {P : Measure Ω} {Q : Measure Ω'} [IsProbabilityMeasure P] [IsProbabilityMeasure Q]
    {μ : ℝ} (hμ : 0 < μ)
    (sample : IIDSample P (poissonMeasure (Real.toNNReal μ))) {Z : Ω' → V}
    (hCLT : TendstoInDistribution (normalizedScore sample (score μ)) atTop Z (fun _ ↦ P) Q)
    (hexp : UniformExpansion P (localDomain domain (truth μ)) (contrast sample logDensity (truth μ))
      (information μ) (normalizedScore sample (score μ)))
    (hrel : RelativeExpansion P (localDomain domain (truth μ))
      (contrast sample logDensity (truth μ)) (information μ)
      (normalizedScore sample (score μ)) (positiveInformation hμ).curvature)
    (m : EstimatorSequence Ω V) (hmax : MaximizesInProbability sample logDensity domain m)
    (hcons : Consistent P m.estimate (truth μ))
    (hℓm : ∀ n, AEMeasurable (fun ω ↦ sampleLogLikelihood sample logDensity n ω (m.estimate n ω) -
      sampleLogLikelihood sample logDensity n ω (truth μ)) P) :
    TendstoInDistribution (fun (n : ℕ) ω ↦ Real.sqrt (n : ℝ) * m.estimate n ω 1) atTop
      (fun ω ↦ max 0 ((2 / μ ^ 2) * Z ω 1)) (fun _ ↦ P) Q
```

```lean
theorem escape_probability {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {r : ℝ≥0} (sample : IIDSample P (poissonMeasure r))
    (m : EstimatorSequence Ω V) {v : ℝ≥0} (hv : v ≠ 0)
    (hCLT : TendstoInDistribution (dispersionStatistic sample) atTop id
      (fun _ ↦ P) (gaussianReal 0 v))
    (hbridge : Tendsto (fun n ↦
        P {ω | ¬ (m.estimate n ω 1 = 0 ↔ dispersionStatistic sample n ω ≤ 0)})
      atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {ω | m.estimate n ω 1 = 0}) atTop (𝓝 (1 / 2))
```

### Remainder hypotheses

```lean
@[expose] def UniformExpansion (P : Measure Ω) (D : ℕ → Set E)
    (A : ℕ → Ω → E → ℝ) (J : E →L[ℝ] E) (U : ℕ → Ω → E) : Prop :=
  ∀ R ε : ℝ, 0 < ε →
    Tendsto (fun n ↦ P {ω | ∃ h ∈ D n, ‖h‖ ≤ R ∧
      ε ≤ |A n ω h - criterion J (U n ω) h|}) atTop (𝓝 0)
```

```lean
@[expose] def RelativeExpansion (P : Measure Ω) (D : ℕ → Set E) (A : ℕ → Ω → E → ℝ)
    (J : E →L[ℝ] E) (U : ℕ → Ω → E) (k : ℝ) : Prop :=
  ∃ r > 0, Tendsto (fun n ↦ P {ω | ∃ h ∈ D n, 0 < ‖h‖ ∧ ‖h‖ ≤ scale n * r ∧
    k / 4 * ‖h‖ ^ 2 ≤ |A n ω h - criterion J (U n ω) h|}) atTop (𝓝 0)
```

## Lean verification

Each module was checked sequentially from `dev/lean` with the prescribed
single-thread runner and `/usr/bin/time -f '%e s %M KB'`.

| Module | Wall time | Peak RSS |
| --- | ---: | ---: |
| `Comparison` | 4.27 s | 1,833,812 KB |
| `Halfspace` | 3.16 s | 1,835,380 KB |
| `Likelihood` | 3.02 s | 1,823,092 KB |
| `Exponential` | 2.83 s | 1,824,676 KB |
| `NBinom` | 2.64 s | 1,815,232 KB |
| `Quadratic` | 2.51 s | 1,830,068 KB |
| `Local` | 2.12 s | 1,802,144 KB |

`Comparison` was the slowest module. `Halfspace` had the highest peak RSS.
The modules contain no proof placeholders.

The initial successful aggregate build with the new modules took
20.70 s and reported 1,569,308 KB peak RSS. The final incremental
`lake build Asymptotics` passed (8,326 jobs, 5.02 s,
1,544,520 KB peak RSS), with the two temporary top-level imports
`Asymptotics.Face.Exponential` and `Asymptotics.Face.NBinom`.
Those imports transitively cover all seven modules. The temporary
lines were removed, and `git diff --exit-code dev/lean/Asymptotics.lean`
passed. The final build emitted no warnings from the new modules.
