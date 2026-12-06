module

public import Asymptotics.ExpFamily.Coordinates
import Mathlib.Analysis.SpecialFunctions.Log.Deriv

set_option linter.style.header false

/-! # Lgser maximum likelihood at an interior logarithmic-series parameter -/

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal Matrix

namespace Asymptotics.ExpFamily.Lgser

local notation "V" => EuclideanSpace ℝ (Fin 1)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)

private noncomputable def embed (r : ℝ) : V := WithLp.toLp 2 (fun _ ↦ r)

private theorem embed_apply (r : ℝ) (i : Fin 1) : embed r i = r := rfl

private noncomputable def statistic (n : ℕ) : V := embed (n + 1)

private theorem statistic_inner (n : ℕ) (q : V) : ⟪statistic n, q⟫ = q 0 * (n + 1) := by
  simp [PiLp.inner_apply, RCLike.inner_apply, statistic, embed_apply]

@[expose] def naturalDomain : Set V := {q | q 0 < 0}

@[expose] noncomputable def normalizer (θ : ℝ) : ℝ := -Real.log (1 - θ)

private theorem normalizer_gt {θ : ℝ} (hθ : θ ∈ Ioo 0 1) : θ < normalizer θ := by
  have h := Real.log_lt_sub_one_of_pos (sub_pos.mpr hθ.2)
    (show 1 - θ ≠ 1 by linarith [hθ.1])
  unfold normalizer
  linarith

private theorem exp_mem {q : V} (hq : q ∈ naturalDomain) : Real.exp (q 0) ∈ Ioo 0 1 :=
  ⟨Real.exp_pos _, Real.exp_lt_one_iff.mpr hq⟩

private noncomputable def carrier (n : ℕ) : ℝ≥0∞ := ENNReal.ofReal ((n + 1 : ℝ)⁻¹)

private noncomputable def base : Measure ℕ := Measure.count.withDensity carrier

private theorem normalized_carrier (q : V) (hq : q ∈ naturalDomain) :
    (∫⁻ n, ENNReal.ofReal (Real.exp (⟪statistic n, q⟫ -
      Real.log (normalizer (Real.exp (q 0))))) ∂base) = 1 := by
  let θ := Real.exp (q 0)
  have hθ : θ ∈ Ioo 0 1 := exp_mem hq
  have hn := hθ.1.trans (normalizer_gt hθ)
  rw [base, lintegral_withDensity_eq_lintegral_mul _ Measurable.of_discrete
    Measurable.of_discrete, lintegral_count]
  have hmass (n : ℕ) : carrier n * ENNReal.ofReal
      (Real.exp (⟪statistic n, q⟫ - Real.log (normalizer θ))) =
      ENNReal.ofReal ((θ ^ (n + 1) / (n + 1 : ℝ)) / normalizer θ) := by
    rw [carrier, ← ENNReal.ofReal_mul (by positivity), statistic_inner, Real.exp_sub,
      Real.exp_log hn, mul_comm (q 0), ← Nat.cast_add_one, Real.exp_nat_mul]
    congr 1
    ring
  change (∑' n : ℕ, carrier n * ENNReal.ofReal
    (Real.exp (⟪statistic n, q⟫ - Real.log (normalizer θ)))) = 1
  simp_rw [hmass]
  have hs := Real.hasSum_pow_div_log_of_abs_lt_one (show |θ| < 1 by
    rw [abs_of_pos hθ.1]
    exact hθ.2)
  have hs' := hs.div_const (normalizer θ)
  rw [← ENNReal.ofReal_tsum_of_nonneg (fun n ↦ by positivity) hs'.summable, hs'.tsum_eq]
  change ENNReal.ofReal (normalizer θ / normalizer θ) = 1
  rw [div_self hn.ne', ENNReal.ofReal_one]

noncomputable def model : Model ℕ 1 where
  base := base
  statistic := statistic
  measurable_statistic := Measurable.of_discrete
  domain := naturalDomain
  isOpen_domain := isOpen_lt (EuclideanSpace.proj 0).continuous continuous_const
  convex_domain := by
    intro x hx y hy a b ha hb hab
    change x 0 < 0 at hx
    change y 0 < 0 at hy
    change a * x 0 + b * y 0 < 0
    rcases eq_or_lt_of_le ha with rfl | ha
    · have : b = 1 := by linarith
      simpa [this] using hy
    · exact add_neg_of_neg_of_nonpos (mul_neg_of_pos_of_neg ha hx)
        (mul_nonpos_of_nonneg_of_nonpos hb hy.le)
  partition q := Real.log (normalizer (Real.exp (q 0)))
  normalized := normalized_carrier

noncomputable def naturalCoefficient (θ : ℝ) : ℝ :=
  θ * (normalizer θ - θ) / ((1 - θ)^2 * (normalizer θ)^2)

private theorem coefficient_pos {θ : ℝ} (hθ : θ ∈ Ioo 0 1) :
    0 < naturalCoefficient θ := by
  have ht : 0 < θ := hθ.1
  have hsub := sub_pos.mpr hθ.2
  have hn := sub_pos.mpr (normalizer_gt hθ)
  have hl := hθ.1.trans (normalizer_gt hθ)
  unfold naturalCoefficient
  positivity

theorem information_eq {q : V} (hq : q ∈ naturalDomain) :
    model.information q = Matrix.diagonal (fun _ ↦ naturalCoefficient (Real.exp (q 0))) := by
  have hpos : (Matrix.diagonal (fun _ : Fin 1 ↦ naturalCoefficient (Real.exp (q 0)))).PosDef :=
    Matrix.posDef_diagonal_iff.mpr fun _ ↦ coefficient_pos (exp_mem hq)
  apply model.information_eq_of_variance hq hpos.isHermitian
  intro h
  rw [← (model.directional_partition_moments (p := q) hq h).2.2]
  let e := fun t : ℝ ↦ Real.exp (q 0 + t * h 0)
  have hd (t : ℝ) : HasDerivAt e (e t * h 0) t := by
    simpa [e] using (((hasDerivAt_id t).mul_const (h 0)).const_add (q 0)).exp
  have he0 : e 0 = Real.exp (q 0) := by simp [e]
  have ht0 : e 0 ∈ Ioo 0 1 := he0 ▸ exp_mem hq
  have ht : ∀ᶠ t in 𝓝 0, e t ∈ Ioo 0 1 :=
    (show ContinuousAt e 0 by unfold e; fun_prop).eventually (Ioo_mem_nhds ht0.1 ht0.2)
  change iteratedDeriv 2 (fun t : ℝ ↦ Real.log (normalizer (e t))) 0 = _
  have hn (t : ℝ) (ht : e t ∈ Ioo 0 1) :
      HasDerivAt (fun s : ℝ ↦ normalizer (e s)) (e t * h 0 / (1 - e t)) t := by
    simpa only [normalizer, Pi.neg_def, Pi.sub_def, zero_sub, neg_div, neg_neg] using
      (((hasDerivAt_const t (1 : ℝ)).sub (hd t)).log (sub_pos.mpr ht.2).ne').neg
  have he : deriv (fun t : ℝ ↦ Real.log (normalizer (e t))) =ᶠ[𝓝 0]
      fun t ↦ e t * h 0 / ((1 - e t) * normalizer (e t)) := by
    filter_upwards [ht] with t hmem
    simpa [div_div] using
      ((hn t hmem).log (hmem.1.trans (normalizer_gt hmem)).ne').deriv
  have hden := ((hasDerivAt_const 0 (1 : ℝ)).sub (hd 0)).mul (hn 0 ht0)
  have hs := ((hd 0).mul_const (h 0)).div hden
    (mul_ne_zero (sub_pos.mpr ht0.2).ne' (ht0.1.trans (normalizer_gt ht0)).ne')
  simp only [Pi.div_def, Pi.sub_def, Pi.mul_def] at hs
  rw [iteratedDeriv_succ, iteratedDeriv_one, he.deriv_eq, hs.deriv,
    real_inner_comm, Matrix.inner_toEuclideanCLM]
  rw [he0]
  simp [Matrix.mulVec, dotProduct, naturalCoefficient]
  have hθ : Real.exp (q 0) ∈ Ioo 0 1 := exp_mem hq
  field_simp [(sub_pos.mpr hθ.2).ne', (hθ.1.trans (normalizer_gt hθ)).ne']
  ring

@[expose] def domain : Set V := {r | r 0 ∈ Ioo 0 1}

@[expose] noncomputable def logDensity (n : ℕ) (r : V) : ℝ :=
  (n + 1 : ℝ) * Real.log (r 0) - Real.log (n + 1 : ℝ) -
    Real.log (normalizer (r 0))

noncomputable def toTheta (q : V) : V := embed (Real.exp (q 0))
noncomputable def toNatural (r : V) : V := embed (Real.log (r 0))

private theorem rightInverse {r : V} (hr : r ∈ domain) : toTheta (toNatural r) = r := by
  ext i
  have hi : i = 0 := Subsingleton.elim _ _
  subst i
  exact Real.exp_log hr.1

private theorem natural_mem {r : V} (hr : r ∈ domain) : toNatural r ∈ naturalDomain :=
  Real.log_neg hr.1 hr.2

noncomputable def law (r : V) : Measure ℕ := model.law (toNatural r)

/-- The normalized mass in theta coordinates. Index k represents count k + 1. -/
theorem singleton_mass {r : V} (hr : r ∈ domain) (k : ℕ) :
    law r {k} = ENNReal.ofReal ((r 0)^(k + 1) / ((k + 1 : ℝ) * normalizer (r 0))) := by
  let q := toNatural r
  have he : Real.exp (q 0) = r 0 := congrFun (congrArg WithLp.ofLp (rightInverse hr)) 0
  rw [law, Model.law, withDensity_apply _ (measurableSet_singleton k), lintegral_singleton]
  change ENNReal.ofReal (Real.exp (⟪statistic k, q⟫ - Real.log (normalizer (Real.exp (q 0))))) *
    base {k} = _
  rw [base, withDensity_apply _ (measurableSet_singleton k), lintegral_singleton,
    Measure.count_singleton, mul_one, carrier, ← ENNReal.ofReal_mul (Real.exp_pos _).le,
    statistic_inner,
    Real.exp_sub, mul_comm (q 0), ← Nat.cast_add_one, Real.exp_nat_mul, he,
    Real.exp_log (hr.1.trans (normalizer_gt hr))]
  congr 1
  ring

private theorem hasFDerivAt_toTheta (p : V) :
    HasFDerivAt toTheta (op (Matrix.diagonal (fun _ ↦ Real.exp (p 0)))) p := by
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

/-- Information in the dossier's theta coordinate. -/
noncomputable def information (r : V) : Matrix (Fin 1) (Fin 1) ℝ :=
  Matrix.diagonal (fun _ ↦ (normalizer (r 0) - r 0) /
    (r 0 * (1 - r 0)^2 * (normalizer (r 0))^2))

theorem target_information_eq {q : V} (hq : q ∈ naturalDomain) :
    Reparam.targetInformation (Matrix.diagonal (fun _ ↦ Real.exp (q 0))) (model.information q) =
      information (toTheta q) := by
  let a := Real.exp (q 0)
  have hinv : (Matrix.diagonal (fun _ : Fin 1 ↦ a))⁻¹ =
      Matrix.diagonal (fun _ ↦ a⁻¹) := by
    apply Matrix.inv_eq_left_inv
    rw [Matrix.diagonal_mul_diagonal]
    simp [a, ← Matrix.diagonal_one]
  rw [Reparam.targetInformation, information_eq hq, information]
  change (Matrix.diagonal (fun _ ↦ a))⁻¹ᵀ * _ * (Matrix.diagonal (fun _ ↦ a))⁻¹ = _
  rw [hinv, Matrix.diagonal_transpose, Matrix.diagonal_mul_diagonal, Matrix.diagonal_mul_diagonal]
  congr 1
  funext i
  simp [a, naturalCoefficient, toTheta, embed_apply]
  have hθ := exp_mem hq
  field_simp [(Real.exp_pos (q 0)).ne', (sub_pos.mpr hθ.2).ne',
    (hθ.1.trans (normalizer_gt hθ)).ne']

/-- Theta is the only free parameter, with observation index zero denoting count one. -/
theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {r : V} (hr : r ∈ domain) (sample : IIDSample P (law r))
    (m : EstimatorSequence Ω V) (hmax : MaximizesInProbability sample logDensity domain m) :
    Consistent P m.estimate r ∧ Efficient P m.estimate r (information r) := by
  let q := toNatural r
  have hq : q ∈ model.domain := natural_mem hr
  have hA : (Matrix.diagonal (fun _ : Fin 1 ↦ Real.exp (q 0))).PosDef :=
    Matrix.posDef_diagonal_iff.mpr fun _ ↦ Real.exp_pos _
  have hmin : model.MinimalAt q := by
    change (model.information q).PosDef
    rw [information_eq hq]
    exact Matrix.posDef_diagonal_iff.mpr fun _ ↦ coefficient_pos (exp_mem hq)
  have hl (n : ℕ) : ∀ᵐ ω ∂P, ∃ c : ℝ, EqOn
      (sampleLogLikelihood sample logDensity n ω ∘ toTheta)
      (fun p ↦ sampleLogLikelihood sample model.logDensity n ω p + c) model.domain := by
    apply ae_of_all
    intro ω
    refine ⟨∑ i ∈ Finset.range n, -Real.log ((sample.obs i ω : ℝ) + 1), ?_⟩
    intro p _
    change (∑ i ∈ Finset.range n, logDensity (sample.obs i ω) (toTheta p)) =
      (∑ i ∈ Finset.range n, model.logDensity (sample.obs i ω) p) + _
    rw [← Finset.sum_add_distrib]
    apply Finset.sum_congr rfl
    intro i _
    unfold logDensity
    change _ * Real.log (Real.exp (p 0)) - Real.log _ - Real.log (normalizer (Real.exp (p 0))) =
      (⟪statistic (sample.obs i ω), p⟫ - Real.log (normalizer (Real.exp (p 0)))) + _
    rw [Real.log_exp, statistic_inner]
    ring
  have hmeas {f : V → ℝ} (hf : Measurable f) : Measurable (fun x ↦ embed (f x)) :=
    (WithLp.measurable_toLp 2 (Fin 1 → ℝ)).comp (Measurable.of_eval fun _ ↦ hf)
  have hproj := (EuclideanSpace.proj (𝕜 := ℝ) (0 : Fin 1)).continuous.measurable
  have h := model.mle_limit_reparam hq hmin sample
    (fun _ hp ↦ exp_mem hp) (fun _ hp ↦ natural_mem hp) (fun _ hp ↦ rightInverse hp)
    (hmeas hproj.exp) (hmeas hproj.log) hA.isUnit (hasFDerivAt_toTheta q) hl m hmax
  rwa [target_information_eq hq, rightInverse hr] at h

end Asymptotics.ExpFamily.Lgser

end
