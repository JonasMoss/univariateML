module

public import Asymptotics.ExpFamily.Coordinates
public import Mathlib.Probability.Distributions.Poisson.Basic

set_option linter.style.header false

/-! # Poisson maximum likelihood at a positive rate -/

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal Matrix

namespace Asymptotics.ExpFamily.Poisson

local notation "V" => EuclideanSpace ℝ (Fin 1)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)

private noncomputable def embed (r : ℝ) : V := WithLp.toLp 2 (fun _ ↦ r)

private theorem embed_apply (r : ℝ) (i : Fin 1) : embed r i = r := rfl

private noncomputable def statistic (n : ℕ) : V := embed n

private theorem statistic_inner (n : ℕ) (p : V) : ⟪statistic n, p⟫ = p 0 * n := by
  simp [PiLp.inner_apply, RCLike.inner_apply, statistic, embed_apply]

private noncomputable def carrier (n : ℕ) : ℝ≥0∞ :=
  ENNReal.ofReal (Real.exp (-Real.log (n.factorial : ℝ)))

private noncomputable def base : Measure ℕ := Measure.count.withDensity carrier

private noncomputable def mass (p : V) (n : ℕ) : ℝ≥0∞ :=
  ENNReal.ofReal (Real.exp (⟪statistic n, p⟫ - Real.exp (p 0)))

noncomputable def rate (p : V) : ℝ≥0 :=
  ⟨Real.exp (p 0), (Real.exp_pos _).le⟩

private theorem withDensity_eq (p : V) : base.withDensity (mass p) = poissonMeasure (rate p) := by
  rw [base, ← withDensity_mul _ (Measurable.of_discrete) (Measurable.of_discrete)]
  apply Measure.ext_of_singleton
  intro n
  rw [withDensity_apply _ (measurableSet_singleton n), lintegral_singleton,
    Measure.count_singleton, mul_one, poissonMeasure_singleton]
  rw [Pi.mul_apply, carrier, mass, statistic_inner,
    ← ENNReal.ofReal_mul (Real.exp_pos _).le, Real.exp_neg, Real.exp_log (by positivity),
    Real.exp_sub, mul_comm (p 0) (n : ℝ), Real.exp_nat_mul, Real.exp_neg]
  change ENNReal.ofReal _ = ENNReal.ofReal
    ((Real.exp (Real.exp (p 0)))⁻¹ * Real.exp (p 0) ^ n / n.factorial)
  congr 1
  ring

/-- Counting measure with the parameter-independent factor (1/k!) in the carrier. -/
noncomputable def model : Model ℕ 1 where
  base := base
  statistic := statistic
  measurable_statistic := Measurable.of_discrete
  domain := univ
  isOpen_domain := isOpen_univ
  convex_domain := convex_univ
  partition p := Real.exp (p 0)
  normalized p _ := by
    change (∫⁻ n, mass p n ∂base) = 1
    rw [← Measure.restrict_univ (μ := base), ← withDensity_apply _ MeasurableSet.univ,
      withDensity_eq]
    exact (inferInstance : IsProbabilityMeasure (poissonMeasure (rate p))).measure_univ

theorem law_eq (p : V) : model.law p = poissonMeasure (rate p) := withDensity_eq p

private theorem variance_projection (p h : V) :
    Var[model.projection h; model.law p] = Real.exp (p 0) * h 0 ^ 2 := by
  rw [← (model.directional_partition_moments (p := p) (mem_univ p) h).2.2]
  have hd (t : ℝ) : HasDerivAt (fun s : ℝ ↦ Real.exp (p 0 + s * h 0))
      (Real.exp (p 0 + t * h 0) * h 0) t := by
    simpa using (((hasDerivAt_id t).mul_const (h 0)).const_add (p 0)).exp
  change iteratedDeriv 2 (fun t : ℝ ↦ Real.exp (p 0 + t * h 0)) 0 = _
  rw [iteratedDeriv_succ, iteratedDeriv_one, funext fun t ↦ (hd t).deriv,
    ((hd 0).mul_const (h 0)).deriv]
  simp
  ring

theorem information_eq (p : V) :
    model.information p = Matrix.diagonal (fun _ ↦ Real.exp (p 0)) := by
  have hpos : (Matrix.diagonal (fun _ : Fin 1 ↦ Real.exp (p 0))).PosDef := by
    apply Matrix.posDef_diagonal_iff.mpr
    intro i
    positivity
  apply model.information_eq_of_variance (mem_univ p) hpos.isHermitian
  intro h
  rw [variance_projection, real_inner_comm, Matrix.inner_toEuclideanCLM]
  simp [Matrix.mulVec, dotProduct]
  ring

/-- The positive rate domain, represented in one Euclidean coordinate. -/
@[expose] def rateDomain : Set V := {r | 0 < r 0}

@[expose] noncomputable def logDensity (n : ℕ) (r : V) : ℝ :=
  n * Real.log (r 0) - r 0 - Real.log (n.factorial : ℝ)

private noncomputable def toRate (p : V) : V := embed (Real.exp (p 0))
noncomputable def toNatural (r : V) : V := embed (Real.log (r 0))

private theorem toRate_toNatural {r : V} (hr : r ∈ rateDomain) :
    toRate (toNatural r) = r := by
  ext i
  have hi : i = 0 := Subsingleton.elim _ _
  subst i
  exact Real.exp_log hr

private theorem hasFDerivAt_toRate (p : V) :
    HasFDerivAt toRate (op (Matrix.diagonal (fun _ ↦ Real.exp (p 0)))) p := by
  let project := EuclideanSpace.proj (𝕜 := ℝ) (0 : Fin 1)
  let lift : ℝ →L[ℝ] V := (1 : ℝ →L[ℝ] ℝ).smulRight (embed 1)
  have he (x : ℝ) : lift x = embed x := by
    ext i
    change x * (1 : ℝ) = x
    ring
  have hd := lift.hasFDerivAt.comp p
    ((Real.hasDerivAt_exp (p 0)).comp_hasFDerivAt p project.hasFDerivAt)
  convert hd using 1
  · funext x
    exact (he _).symm
  · ext x : 1
    ext i
    have hi : i = 0 := Subsingleton.elim _ _
    subst i
    simp [lift, project, Matrix.ofLp_toEuclideanCLM, Matrix.mulVec, dotProduct,
      embed_apply, mul_comm]

private theorem target_info (p : V) :
    Reparam.targetInformation (Matrix.diagonal (fun _ ↦ Real.exp (p 0))) (model.information p) =
      Matrix.diagonal (fun _ ↦ (Real.exp (p 0))⁻¹) := by
  let a := Real.exp (p 0)
  have hinv : (Matrix.diagonal (fun _ : Fin 1 ↦ a))⁻¹ =
      Matrix.diagonal (fun _ ↦ a⁻¹) := by
    apply Matrix.inv_eq_left_inv
    rw [Matrix.diagonal_mul_diagonal]
    simp [a, ← Matrix.diagonal_one]
  rw [Reparam.targetInformation, information_eq]
  change _ = Matrix.diagonal (fun _ ↦ a⁻¹)
  rw [hinv, Matrix.diagonal_transpose, Matrix.diagonal_mul_diagonal, Matrix.diagonal_mul_diagonal]
  simp [a]

/-- Any measurable sequence attaining the Poisson likelihood with probability
tending to one is consistent and efficient at a positive rate. -/
theorem mle_limit_model {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {r : V} (hr : r ∈ rateDomain) (sample : IIDSample P (model.law (toNatural r)))
    (m : EstimatorSequence Ω V) (hmax : MaximizesInProbability sample logDensity rateDomain m) :
    Consistent P m.estimate r ∧ Efficient P m.estimate r (Matrix.diagonal (fun _ ↦ (r 0)⁻¹)) := by
  let p := toNatural r
  let A : Matrix (Fin 1) (Fin 1) ℝ := Matrix.diagonal (fun _ ↦ Real.exp (p 0))
  have hA : A.PosDef := Matrix.posDef_diagonal_iff.mpr fun _ ↦ Real.exp_pos _
  have hmin : model.MinimalAt p := by
    change (model.information p).PosDef
    rw [information_eq]
    exact hA
  have hl (n : ℕ) : ∀ᵐ ω ∂P, ∃ c : ℝ, EqOn
      (sampleLogLikelihood sample logDensity n ω ∘ toRate)
      (fun q ↦ sampleLogLikelihood sample model.logDensity n ω q + c) model.domain := by
    apply ae_of_all
    intro ω
    refine ⟨∑ i ∈ Finset.range n, -Real.log ((sample.obs i ω).factorial : ℝ), ?_⟩
    intro q _
    change (∑ i ∈ Finset.range n, logDensity (sample.obs i ω) (toRate q)) =
      (∑ i ∈ Finset.range n, model.logDensity (sample.obs i ω) q) + _
    rw [← Finset.sum_add_distrib]
    apply Finset.sum_congr rfl
    intro i _
    unfold logDensity
    change _ * Real.log (Real.exp (q 0)) - Real.exp (q 0) - _ =
      (⟪statistic (sample.obs i ω), q⟫ - Real.exp (q 0)) + _
    rw [Real.log_exp, statistic_inner]
    ring
  have hmeas {f : V → ℝ} (hf : Measurable f) : Measurable (fun x ↦ embed (f x)) :=
    (WithLp.measurable_toLp 2 (Fin 1 → ℝ)).comp (Measurable.of_eval fun _ ↦ hf)
  have h := model.mle_limit_reparam (mem_univ p) hmin sample
    (fun _ _ ↦ Real.exp_pos _) (fun _ _ ↦ mem_univ _) (fun _ h ↦ toRate_toNatural h)
    (hmeas ((EuclideanSpace.proj (𝕜 := ℝ) (0 : Fin 1)).continuous.measurable.exp))
    (hmeas ((EuclideanSpace.proj (𝕜 := ℝ) (0 : Fin 1)).continuous.measurable.log))
    hA.isUnit (hasFDerivAt_toRate p) hl m hmax
  rw [target_info] at h
  rw [show toRate p = r from toRate_toNatural hr] at h
  simpa [p, toNatural, embed_apply, Real.exp_log hr] using h

theorem law_eq_rate {r : V} (hr : r ∈ rateDomain) :
    model.law (toNatural r) = poissonMeasure (Real.toNNReal (r 0)) := by
  rw [law_eq]
  congr 1
  apply NNReal.eq
  change Real.exp (Real.log (r 0)) = (Real.toNNReal (r 0) : ℝ)
  have h : 0 < r 0 := hr
  rw [Real.exp_log h, Real.coe_toNNReal _ h.le]

/-- The positive-rate limit stated for observations with Mathlib's Poisson law. -/
theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {r : V} (hr : r ∈ rateDomain) (sample : IIDSample P (poissonMeasure (Real.toNNReal (r 0))))
    (m : EstimatorSequence Ω V) (hmax : MaximizesInProbability sample logDensity rateDomain m) :
    Consistent P m.estimate r ∧ Efficient P m.estimate r (Matrix.diagonal (fun _ ↦ (r 0)⁻¹)) := by
  revert hmax sample
  rw [← law_eq_rate hr]
  exact fun sample hmax ↦ mle_limit_model hr sample m hmax

end Asymptotics.ExpFamily.Poisson

end
