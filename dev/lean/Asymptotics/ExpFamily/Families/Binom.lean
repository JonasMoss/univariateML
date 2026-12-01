module

public import Asymptotics.ExpFamily.Coordinates
public import Mathlib.Probability.Distributions.Binomial

set_option linter.style.header false

/-! # Binom maximum likelihood at a positive held size -/

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal Matrix

namespace Asymptotics.ExpFamily.Binom

local notation "V" => EuclideanSpace ℝ (Fin 1)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)

private noncomputable def embed (r : ℝ) : V := WithLp.toLp 2 (fun _ ↦ r)

private theorem embed_apply (r : ℝ) (i : Fin 1) : embed r i = r := rfl

private noncomputable def statistic (n : ℕ) : V := embed n

private theorem statistic_inner (n : ℕ) (p : V) : ⟪statistic n, p⟫ = p 0 * n := by
  simp [PiLp.inner_apply, RCLike.inner_apply, statistic, embed_apply]

@[expose] noncomputable def prob (q : V) : ℝ := Real.exp (q 0) / (1 + Real.exp (q 0))

private theorem prob_mem (q : V) : prob q ∈ Ioo 0 1 := by
  constructor
  · unfold prob
    positivity
  · unfold prob
    exact (div_lt_one (by positivity)).2 (by linarith)

private theorem failure_eq (q : V) : 1 - prob q = (1 + Real.exp (q 0))⁻¹ := by
  unfold prob
  have h : 0 < 1 + Real.exp (q 0) := by positivity
  field_simp
  ring

private noncomputable def success (q : V) : unitInterval :=
  ⟨prob q, ⟨(prob_mem q).1.le, (prob_mem q).2.le⟩⟩

private noncomputable def carrier (size k : ℕ) : ℝ≥0∞ := ENNReal.ofReal (size.choose k : ℝ)

private noncomputable def base (size : ℕ) : Measure ℕ := Measure.count.withDensity (carrier size)

private noncomputable def partition (size : ℕ) (q : V) : ℝ :=
  size * Real.log (1 + Real.exp (q 0))

private noncomputable def mass (size : ℕ) (q : V) (n : ℕ) : ℝ≥0∞ :=
  ENNReal.ofReal (Real.exp (⟪statistic n, q⟫ - partition size q))

private theorem withDensity_eq (size : ℕ) (q : V) :
    (base size).withDensity (mass size q) = binomial size (success q) := by
  rw [base, ← withDensity_mul _ Measurable.of_discrete Measurable.of_discrete]
  apply Measure.ext_of_singleton
  intro k
  rw [withDensity_apply _ (measurableSet_singleton k), lintegral_singleton,
    Measure.count_singleton, mul_one, Pi.mul_apply, carrier, binomial_singleton]
  change ENNReal.ofReal (size.choose k : ℝ) * mass size q k =
    ENNReal.ofReal ((size.choose k : ℝ) * prob q ^ k * (1 - prob q) ^ (size - k))
  by_cases hk : k ≤ size
  · rw [mass, ← ENNReal.ofReal_mul (Nat.cast_nonneg _), statistic_inner, partition, Real.exp_sub,
      mul_comm (q 0) (k : ℝ), Real.exp_nat_mul, Real.exp_nat_mul,
      Real.exp_log (by positivity), failure_eq, prob, div_pow, inv_pow]
    congr 1
    rw [div_eq_mul_inv, div_eq_mul_inv]
    calc
      _ = (size.choose k : ℝ) * (Real.exp (q 0) ^ k *
          ((1 + Real.exp (q 0)) ^ size)⁻¹) := by ring
      _ = _ := by
        have hpow : (1 + Real.exp (q 0)) ^ size =
            (1 + Real.exp (q 0)) ^ k * (1 + Real.exp (q 0)) ^ (size - k) := by
          rw [← pow_add, Nat.add_sub_of_le hk]
        rw [hpow, mul_inv_rev]
        ring
  · simp [Nat.choose_eq_zero_of_lt (lt_of_not_ge hk)]

noncomputable def model (size : ℕ) : Model ℕ 1 where
  base := base size
  statistic := statistic
  measurable_statistic := Measurable.of_discrete
  domain := univ
  isOpen_domain := isOpen_univ
  convex_domain := convex_univ
  partition := partition size
  normalized q _ := by
    change (∫⁻ k, mass size q k ∂base size) = 1
    rw [← Measure.restrict_univ (μ := base size), ← withDensity_apply _ MeasurableSet.univ,
      withDensity_eq]
    exact (inferInstance : IsProbabilityMeasure (binomial size (success q))).measure_univ

theorem information_eq (size : ℕ) (q : V) :
    (model size).information q = Matrix.diagonal (fun _ ↦ size * prob q * (1 - prob q)) := by
  have hsym : (Matrix.diagonal (fun _ : Fin 1 ↦ size * prob q * (1 - prob q))).IsHermitian := by
    rw [Matrix.IsHermitian, Matrix.conjTranspose_eq_transpose_of_trivial, Matrix.diagonal_transpose]
  apply (model size).information_eq_of_variance (mem_univ q) hsym
  intro h
  rw [← ((model size).directional_partition_moments (p := q) (mem_univ q) h).2.2]
  let e := fun t : ℝ ↦ Real.exp (q 0 + t * h 0)
  change iteratedDeriv 2 (fun t : ℝ ↦ size * Real.log (1 + e t)) 0 = _
  have hd (t : ℝ) : HasDerivAt e (e t * h 0) t := by
    simpa [e] using (((hasDerivAt_id t).mul_const (h 0)).const_add (q 0)).exp
  have hne (t : ℝ) : 1 + e t ≠ 0 := by unfold e; positivity
  have he : deriv (fun t : ℝ ↦ size * Real.log (1 + e t)) =
      fun t ↦ size * (e t * h 0 / (1 + e t)) := by
    funext t
    exact ((((hd t).const_add 1).log (hne t)).const_mul (size : ℝ)).deriv
  have hs := (((hd 0).mul_const (h 0)).div ((hd 0).const_add 1) (hne 0)).const_mul (size : ℝ)
  simp only [Pi.div_def] at hs
  rw [iteratedDeriv_succ, iteratedDeriv_one, he, hs.deriv,
    real_inner_comm, Matrix.inner_toEuclideanCLM]
  simp [Matrix.mulVec, dotProduct, e, prob]
  have hpos : 0 < 1 + Real.exp (q 0) := by positivity
  field_simp

@[expose] def domain : Set V := {r | r 0 ∈ Ioo 0 1}

private noncomputable def toProb (q : V) : V := embed (prob q)

noncomputable def toNatural (r : V) : V := embed (Real.log (r 0 / (1 - r 0)))

private theorem rightInverse {r : V} (hr : r ∈ domain) : toProb (toNatural r) = r := by
  have ha : 0 < r 0 := hr.1
  have hb : 0 < 1 - r 0 := sub_pos.mpr hr.2
  ext i
  have hi : i = 0 := Subsingleton.elim _ _
  subst i
  change Real.exp (Real.log (r 0 / (1 - r 0))) /
    (1 + Real.exp (Real.log (r 0 / (1 - r 0)))) = r 0
  rw [Real.exp_log (div_pos ha hb)]
  have hne : 1 + r 0 / (1 - r 0) ≠ 0 := by positivity
  field_simp
  ring

noncomputable def slope (q : V) : ℝ := prob q * (1 - prob q)

private theorem slope_pos (q : V) : 0 < slope q :=
  mul_pos (prob_mem q).1 (sub_pos.mpr (prob_mem q).2)

private theorem hasFDerivAt_toProb (q : V) :
    HasFDerivAt toProb (op (Matrix.diagonal (fun _ ↦ slope q))) q := by
  let project := EuclideanSpace.proj (𝕜 := ℝ) (0 : Fin 1)
  let lift : ℝ →L[ℝ] V := (1 : ℝ →L[ℝ] ℝ).smulRight (embed 1)
  have he (x : ℝ) : lift x = embed x := by
    ext i
    change x * (1 : ℝ) = x
    ring
  have hd := (Real.hasDerivAt_exp (q 0)).div ((Real.hasDerivAt_exp (q 0)).const_add 1)
    (by positivity)
  have hd' : HasDerivAt (fun x : ℝ ↦ Real.exp x / (1 + Real.exp x)) (slope q) (q 0) := by
    convert hd using 1
    rw [slope, failure_eq, prob]
    have hpos : 0 < 1 + Real.exp (q 0) := by positivity
    field_simp
    ring
  have hc := lift.hasFDerivAt.comp q (hd'.comp_hasFDerivAt q project.hasFDerivAt)
  convert hc using 1
  · funext x
    exact (he _).symm
  · ext x : 1
    ext i
    have hi : i = 0 := Subsingleton.elim _ _
    subst i
    simp [lift, project, Matrix.ofLp_toEuclideanCLM, Matrix.mulVec, dotProduct,
      embed_apply, mul_comm]

theorem target_information_eq (size : ℕ) (q : V) :
    Reparam.targetInformation (Matrix.diagonal (fun _ ↦ slope q)) ((model size).information q) =
      Matrix.diagonal (fun _ ↦ size / (prob q * (1 - prob q))) := by
  let a := slope q
  have hinv : (Matrix.diagonal (fun _ : Fin 1 ↦ a))⁻¹ =
      Matrix.diagonal (fun _ ↦ a⁻¹) := by
    apply Matrix.inv_eq_left_inv
    rw [Matrix.diagonal_mul_diagonal]
    simp [a, ← Matrix.diagonal_one, (slope_pos q).ne']
  rw [Reparam.targetInformation, information_eq]
  change (Matrix.diagonal (fun _ ↦ a))⁻¹ᵀ * _ * (Matrix.diagonal (fun _ ↦ a))⁻¹ = _
  rw [hinv, Matrix.diagonal_transpose, Matrix.diagonal_mul_diagonal, Matrix.diagonal_mul_diagonal]
  congr 1
  funext i
  change a⁻¹ * (size * prob q * (1 - prob q)) * a⁻¹ = size / a
  rw [show (size : ℝ) * prob q * (1 - prob q) = size * a by unfold a slope; ring]
  field_simp [(slope_pos q).ne']

noncomputable def law (size : ℕ) (r : V) (hr : r ∈ domain) : Measure ℕ :=
  binomial size ⟨r 0, ⟨hr.1.le, hr.2.le⟩⟩

theorem law_eq {r : V} (hr : r ∈ domain) (size : ℕ) :
    (model size).law (toNatural r) = law size r hr := by
  unfold Model.law
  change (base size).withDensity (mass size (toNatural r)) = _
  rw [withDensity_eq, law]
  congr 1
  apply Subtype.ext
  exact congrFun (congrArg WithLp.ofLp (rightInverse hr)) 0

@[expose] noncomputable def logDensity (size k : ℕ) (r : V) : ℝ :=
  Real.log (size.choose k : ℝ) + k * Real.log (r 0) + (size - (k : ℝ)) * Real.log (1 - r 0)

/-- Success probability is free and the positive integer size is held. -/
theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {size : ℕ} (hsize : 0 < size) {r : V} (hr : r ∈ domain)
    (sample : IIDSample P (law size r hr)) (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample (logDensity size) domain m) :
    Consistent P m.estimate r ∧ Efficient P m.estimate r
      (Matrix.diagonal (fun _ ↦ size / (r 0 * (1 - r 0)))) := by
  revert hmax sample
  rw [← law_eq hr]
  intro sample hmax
  let q := toNatural r
  have hA : (Matrix.diagonal (fun _ : Fin 1 ↦ slope q)).PosDef :=
    Matrix.posDef_diagonal_iff.mpr fun _ ↦ slope_pos q
  have hmin : (model size).MinimalAt q := by
    change ((model size).information q).PosDef
    rw [information_eq]
    apply Matrix.posDef_diagonal_iff.mpr
    intro i
    have : 0 < (size : ℝ) := by exact_mod_cast hsize
    exact mul_pos (mul_pos this (prob_mem q).1) (sub_pos.mpr (prob_mem q).2)
  have hl (n : ℕ) : ∀ᵐ ω ∂P, ∃ c : ℝ, EqOn
      (sampleLogLikelihood sample (logDensity size) n ω ∘ toProb)
      (fun p ↦ sampleLogLikelihood sample (model size).logDensity n ω p + c)
      (model size).domain := by
    apply ae_of_all
    intro ω
    refine ⟨∑ i ∈ Finset.range n, Real.log (size.choose (sample.obs i ω) : ℝ), ?_⟩
    intro p _
    change (∑ i ∈ Finset.range n, logDensity size (sample.obs i ω) (toProb p)) =
      (∑ i ∈ Finset.range n, (model size).logDensity (sample.obs i ω) p) + _
    rw [← Finset.sum_add_distrib]
    apply Finset.sum_congr rfl
    intro i _
    change Real.log (size.choose (sample.obs i ω) : ℝ) + _ * Real.log (prob p) +
      (_ - _) * Real.log (1 - prob p) =
      (⟪statistic (sample.obs i ω), p⟫ - partition size p) + _
    rw [statistic_inner, failure_eq, Real.log_inv, prob,
      Real.log_div (Real.exp_pos _).ne' (by positivity), Real.log_exp, partition]
    ring
  have hmeas {f : V → ℝ} (hf : Measurable f) : Measurable (fun x ↦ embed (f x)) :=
    (WithLp.measurable_toLp 2 (Fin 1 → ℝ)).comp (Measurable.of_eval fun _ ↦ hf)
  have hproj := (EuclideanSpace.proj (𝕜 := ℝ) (0 : Fin 1)).continuous.measurable
  have h := (model size).mle_limit_reparam (mem_univ q) hmin sample
    (fun p _ ↦ prob_mem p) (fun p _ ↦ mem_univ (toNatural p)) (fun _ hp ↦ rightInverse hp)
    (hmeas (hproj.exp.div (measurable_const.add hproj.exp)))
    (hmeas (hproj.div (measurable_const.sub hproj)).log)
    hA.isUnit (hasFDerivAt_toProb q) hl m hmax
  have hp : prob q = r 0 := congrFun (congrArg WithLp.ofLp (rightInverse hr)) 0
  rwa [target_information_eq, rightInverse hr, hp] at h

end Asymptotics.ExpFamily.Binom

end
