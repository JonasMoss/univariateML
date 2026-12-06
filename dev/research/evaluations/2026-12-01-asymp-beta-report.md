# TASK-614 · Interior beta asymptotics

The beta model with both shapes free satisfies the regular concave likelihood
hypotheses at every positive shape pair. A measurable MLE sequence maximizes
almost surely for each sample size at least two. Every measurable sequence
that maximizes with probability tending to one is consistent and has a
centered root-sample-size Gaussian limit with covariance equal to the inverse
Fisher information at the truth.

## Proof route

- The positive quadrant is open. The beta log normalizer is strictly convex
  by `UnivariateML.Beta.logBeta_strictConvex`, which gives concavity of the log
  likelihood in the original shape coordinates.
- Exponential tilting identifies the cumulant generating function of each
  directional log statistic with a log-normalizer difference near zero.
  Its first two derivatives give the mean and variance of that statistic.
  Differentiating the log-gamma representation gives the trigamma entries.
  A zero directional variance would make the directional log statistic
  constant throughout the open unit interval, forcing both coefficients to
  vanish. This proves positive definiteness of the information.
- A one-variable Taylor expansion of the log normalizer gives the deterministic
  pointwise quadratic remainder after the centered score is removed. This
  supplies the expansion for `RegularConcaveLikelihood.mle_limit`.
- The beta dossier and `UnivariateML.Beta.jointMLE_iff` give the exact
  finite-sample condition for nonempty samples in the open unit interval.
  At least two observations must differ. Absolute continuity and independence
  imply that the first two observations differ almost surely. On the space of
  nonconstant interior data, closed preimages under the unique maximizer are
  countable unions of closed projections over compact shape boxes. Extending
  the selector measurably over exceptional data and composing it with
  measurable versions of the observations gives the estimator.

The Lean statements use Mathlib's `ProbabilityTheory.betaMeasure`.
`Efficient P m.estimate p (information p)` asserts positive-definite
information and convergence in distribution of the centered root-sample-size
error to `multivariateGaussian 0 (information p)⁻¹`.

## Shared modules and remaining work

The proof uses the existing concave route and beta family results as written.
The compact-box selection argument is private to this leaf. If another
multivariate family needs the same construction, `Basic.Argmax` could expose a
selector for a jointly continuous criterion on a countable union of compact
sets when the maximizer exists uniquely. The root module needs the beta import
at integration time. All beta targets are proved.

## Verification

Checks ran from `dev/lean/` with the CPU wrapper, `nice -n 10`, and
`LEAN_NUM_THREADS=1`. The time and maximum resident set size were measured
with `/usr/bin/time -f '%e s %M KB'`.

| Check | Wall time | Peak RSS |
| --- | ---: | ---: |
| Final standalone `Asymptotics/Families/Beta.lean` check | 13.99 s | 1,772,212 KB |
| Final `lake build Asymptotics` with temporary beta import | 12.56 s | 1,601,436 KB |

The standalone check peaked at 1,772,212 KB across the iteration checks.
The beta leaf was the slowest rebuilt module. Lake reported 7.0 s for the beta leaf and
completed successfully (7,902 jobs reported).

The root import was removed after the build.
`git diff --exit-code dev/lean/Asymptotics.lean` passed.

## Public interface

```lean
local notation "ψ" => UnivariateML.Gamma.digamma
local notation "ψ'" => deriv UnivariateML.Gamma.digamma
local notation "E" => EuclideanSpace ℝ (Fin 2)

noncomputable abbrev logPartition := UnivariateML.Beta.logBeta

noncomputable def directionStatistic (h : ℝ × ℝ) (x : ℝ) : ℝ :=
  h.1 * Real.log x + h.2 * Real.log (1 - x)

theorem beta_exponential_tilt {p h : ℝ × ℝ} {t : ℝ}
    (hp : p ∈ UnivariateML.Beta.domain) (hz : p + t • h ∈ UnivariateML.Beta.domain) :
    Integrable (fun x ↦ Real.exp (t * directionStatistic h x)) (betaMeasure p.1 p.2) ∧
    (∫ x, Real.exp (t * directionStatistic h x) ∂betaMeasure p.1 p.2) =
      Real.exp (logPartition (p + t • h) - logPartition p)

theorem directional_partition_moments {p : ℝ × ℝ} (hp : p ∈ UnivariateML.Beta.domain)
    (h : ℝ × ℝ) :
    MemLp (directionStatistic h) 2 (betaMeasure p.1 p.2) ∧
    deriv (fun t : ℝ ↦ logPartition (p + t • h)) 0 =
      (∫ x, directionStatistic h x ∂betaMeasure p.1 p.2) ∧
    iteratedDeriv 2 (fun t : ℝ ↦ logPartition (p + t • h)) 0 =
      Var[directionStatistic h; betaMeasure p.1 p.2]

theorem directional_variance_pos {p h : ℝ × ℝ} (hp : p ∈ UnivariateML.Beta.domain)
    (hh : h ≠ 0) : 0 < Var[directionStatistic h; betaMeasure p.1 p.2]

theorem directional_variance_eq {p : ℝ × ℝ} (hp : p ∈ UnivariateML.Beta.domain)
    (h : ℝ × ℝ) :
    Var[directionStatistic h; betaMeasure p.1 p.2] =
      ψ' p.1 * h.1 ^ 2 + ψ' p.2 * h.2 ^ 2 - ψ' (p.1 + p.2) * (h.1 + h.2) ^ 2

theorem partition_rootN_expansion {p : ℝ × ℝ} (hp : p ∈ UnivariateML.Beta.domain)
    (h : ℝ × ℝ) :
    Tendsto (fun n : ℕ ↦ (n : ℝ) *
      (logPartition (p + (Real.sqrt (n : ℝ))⁻¹ • h) - logPartition p -
        (Real.sqrt (n : ℝ))⁻¹ * ∫ x, directionStatistic h x ∂betaMeasure p.1 p.2))
      atTop (𝓝 (Var[directionStatistic h; betaMeasure p.1 p.2] / 2))

@[expose] noncomputable def pairLogDensity (x : ℝ) (p : ℝ × ℝ) : ℝ :=
  (p.1 - 1) * Real.log x + (p.2 - 1) * Real.log (1 - x) - logPartition p

theorem logDensity_concave (x : ℝ) :
    ConcaveOn ℝ UnivariateML.Beta.domain (pairLogDensity x)

theorem ae_exists_unique_mle {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {a b : ℝ} (ha : 0 < a) (hb : 0 < b)
    (sample : IIDSample P (betaMeasure a b)) {n : ℕ} (hn : 2 ≤ n) :
    ∀ᵐ ω ∂P, ∃! p : ℝ × ℝ, p ∈ UnivariateML.Beta.domain ∧
      IsMaxOn (UnivariateML.Beta.logLik (fun i : Fin n ↦ sample.obs i ω))
        UnivariateML.Beta.domain p

@[expose] def parameter (p : E) (ha : 0 < p 0) (hb : 0 < p 1) : InteriorPoint E where
  domain := {q | 0 < q 0 ∧ 0 < q 1}
  isOpen_domain := (isOpen_lt continuous_const (EuclideanSpace.proj 0).continuous).inter
    (isOpen_lt continuous_const (EuclideanSpace.proj 1).continuous)
  truth := p
  truth_mem := ⟨ha, hb⟩

@[expose] noncomputable def logDensity (x : ℝ) (p : E) : ℝ :=
  pairLogDensity x (p 0, p 1)

@[expose] noncomputable def information (p : E) : Matrix (Fin 2) (Fin 2) ℝ :=
  !![ψ' (p 0) - ψ' (p 0 + p 1), -ψ' (p 0 + p 1);
     -ψ' (p 0 + p 1), ψ' (p 1) - ψ' (p 0 + p 1)]

theorem logDensity_eq_log_pdf (p : E) (ha : 0 < p 0) (hb : 0 < p 1)
    {x : ℝ} (hx : x ∈ Ioo 0 1) :
    logDensity x p = Real.log (betaPDFReal (p 0) (p 1) x)

noncomputable def score (p : E) (x : ℝ) : E :=
  WithLp.toLp 2 ![Real.log x - ∫ y, Real.log y ∂betaMeasure (p 0) (p 1),
    Real.log (1 - x) - ∫ y, Real.log (1 - y) ∂betaMeasure (p 0) (p 1)]

theorem hasDerivAt_logDensity {p : E} (ha : 0 < p 0) (hb : 0 < p 1) (x : ℝ) (h : E) :
    HasDerivAt (fun t : ℝ ↦ logDensity x (p + t • h)) ⟪score p x, h⟫ 0

theorem score_variance {p : E} (ha : 0 < p 0) (hb : 0 < p 1) (h : E) :
    Var[fun x ↦ ⟪score p x, h⟫; betaMeasure (p 0) (p 1)] =
      ⟪Matrix.toEuclideanCLM (𝕜 := ℝ) (information p) h, h⟫

theorem regular {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : E} (ha : 0 < p 0) (hb : 0 < p 1)
    (sample : IIDSample P (betaMeasure (p 0) (p 1))) :
    RegularConcaveLikelihood sample (parameter p ha hb) logDensity (score p) (information p)

theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : E} (ha : 0 < p 0) (hb : 0 < p 1)
    (sample : IIDSample P (betaMeasure (p 0) (p 1))) (m : EstimatorSequence Ω E)
    (hmax : MaximizesInProbability sample logDensity (parameter p ha hb).domain m) :
    TendstoInMeasure P (fun n ω ↦ rootNError m.estimate p n ω -
      Matrix.toEuclideanCLM (𝕜 := ℝ) (information p)⁻¹ (normalizedScore sample (score p) n ω))
      atTop (fun _ ↦ 0) ∧ Consistent P m.estimate p ∧ Efficient P m.estimate p (information p)

theorem exists_measurable_mle {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : E} (ha : 0 < p 0) (hb : 0 < p 1)
    (sample : IIDSample P (betaMeasure (p 0) (p 1))) :
    ∃ m : EstimatorSequence Ω E, ∀ n ≥ 2, ∀ᵐ ω ∂P,
      m.estimate n ω ∈ (parameter p ha hb).domain ∧
      IsMaxOn (sampleLogLikelihood sample logDensity n ω) (parameter p ha hb).domain
        (m.estimate n ω)

theorem exists_efficient_mle {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P]
    {p : E} (ha : 0 < p 0) (hr : 0 < p 1) (sample : IIDSample P (betaMeasure (p 0) (p 1))) :
    ∃ m : EstimatorSequence Ω E,
      (∀ n ≥ 2, ∀ᵐ ω ∂P, m.estimate n ω ∈ (parameter p ha hr).domain ∧
        IsMaxOn (sampleLogLikelihood sample logDensity n ω) (parameter p ha hr).domain
          (m.estimate n ω)) ∧
      Consistent P m.estimate p ∧ Efficient P m.estimate p (information p)
```
