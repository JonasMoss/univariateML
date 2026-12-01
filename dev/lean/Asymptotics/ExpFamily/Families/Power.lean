module

public import Asymptotics.ExpFamily.DataTransform
public import Asymptotics.ExpFamily.Families.Exp
import all Asymptotics.ExpFamily.Families.Exp

set_option linter.style.header false

/-! # Power maximum likelihood with endpoint alpha held -/

public section

open Set MeasureTheory ProbabilityTheory RealInnerProductSpace

namespace Asymptotics.ExpFamily.Power

local notation "V" => EuclideanSpace ℝ (Fin 1)
local notation "Positive" => Set.Ioi (0 : ℝ)

noncomputable def observationEquiv (b : ℝ) (hb : 0 < b) : ℝ ≃ᵐ Positive where
  toFun x := ⟨b * Real.exp (-x), mul_pos hb (Real.exp_pos _)⟩
  invFun y := -Real.log ((y : ℝ) / b)
  left_inv x := by
    change -Real.log (b * Real.exp (-x) / b) = x
    rw [mul_div_cancel_left₀ _ hb.ne', Real.log_exp]
    simp
  right_inv y := by
    apply Subtype.ext
    change b * Real.exp (-(-Real.log ((y : ℝ) / b))) = (y : ℝ)
    rw [neg_neg]
    rw [Real.exp_log (div_pos y.property hb)]
    field_simp
  measurable_toFun := Measurable.subtype_mk (by fun_prop)
  measurable_invFun := by
    change Measurable (fun y : Positive ↦ -Real.log ((y : ℝ) / b))
    fun_prop

noncomputable def law (b : ℝ) (hb : 0 < b) (r : V) : Measure Positive :=
  (expMeasure (r 0)).map (observationEquiv b hb)

@[expose] noncomputable def logDensity (b : ℝ) (y : Positive) (r : V) : ℝ :=
  Real.log (r 0) - r 0 * Real.log b + (r 0 - 1) * Real.log (y : ℝ)

theorem exp_statistic (b : ℝ) (hb : 0 < b) (y : Positive) :
    (observationEquiv b hb).symm y = -(Real.log (y : ℝ) - Real.log b) := by
  change -Real.log ((y : ℝ) / b) = _
  rw [Real.log_div y.property.ne' hb.ne']

noncomputable def model (b : ℝ) (hb : 0 < b) : Model Positive 1 where
  base := Exp.model.base.map (observationEquiv b hb)
  statistic := Exp.model.statistic ∘ (observationEquiv b hb).symm
  measurable_statistic :=
    Exp.model.measurable_statistic.comp (observationEquiv b hb).symm.measurable
  domain := Exp.model.domain
  isOpen_domain := Exp.model.isOpen_domain
  convex_domain := Exp.model.convex_domain
  partition := Exp.model.partition
  normalized r hr := by
    let e := observationEquiv b hb
    have hf : Measurable (fun y : Positive ↦ ENNReal.ofReal
        (Real.exp (⟪Exp.statistic (e.symm y), r⟫ - Exp.model.partition r))) := by
      simp_rw [Exp.statistic_inner]
      exact ((e.symm.measurable.const_mul (r 0)).neg.sub_const _).exp.ennreal_ofReal
    change (∫⁻ y : Positive, ENNReal.ofReal
      (Real.exp (⟪Exp.statistic (e.symm y), r⟫ - Exp.model.partition r))
        ∂Exp.model.base.map e) = 1
    rw [lintegral_map hf e.measurable]
    simp only [MeasurableEquiv.symm_apply_apply]
    exact Exp.model.normalized r hr

theorem law_eq (b : ℝ) (hb : 0 < b) {r : V} (hr : r ∈ Exp.domain) :
    (model b hb).law r = law b hb r := by
  rw [law, ← Exp.law_eq hr, Model.law]
  have hf : Measurable (fun x : ℝ ↦ ENNReal.ofReal
      (Real.exp (⟪Exp.model.statistic x, r⟫ - Exp.model.partition r))) :=
    by
      change Measurable (fun x : ℝ ↦ ENNReal.ofReal
        (Real.exp (⟪Exp.statistic x, r⟫ - Exp.model.partition r)))
      simp_rw [Exp.statistic_inner]
      fun_prop
  exact (IIDSample.map_withDensity_equiv (observationEquiv b hb) hf).symm

theorem information_eq (b : ℝ) (hb : 0 < b) {r : V} (hr : r ∈ Exp.domain) :
    (model b hb).information r = Matrix.diagonal (fun _ ↦ ((r 0)^2)⁻¹) := by
  rw [← Exp.information_eq hr]
  have hr' : r ∈ (model b hb).domain := hr
  have hpos : (Exp.model.information r).PosDef := by
    rw [Exp.information_eq hr]
    have hr0 : 0 < r 0 := hr
    exact Matrix.posDef_diagonal_iff.mpr fun _ ↦ by positivity
  apply (model b hb).information_eq_of_variance hr' hpos.isHermitian
  intro h
  rw [← ((model b hb).directional_partition_moments hr' h).2.2,
    ← (Exp.model.partition_derivatives (p := r) hr h).2]
  rfl

/-- With endpoint alpha held, shape beta is the only free parameter. -/
theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (alpha : ℝ) (hAlpha : 0 < alpha) {r : V} (hr : r ∈ Exp.domain)
    (sample : IIDSample P (law alpha hAlpha r))
    (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample (logDensity alpha) Exp.domain m) :
    Consistent P m.estimate r ∧ Efficient P m.estimate r
      (Matrix.diagonal (fun _ ↦ ((r 0)^2)⁻¹)) := by
  revert hmax sample
  rw [← law_eq alpha hAlpha hr, ← information_eq alpha hAlpha hr]
  intro sample hmax
  have hr' : r ∈ (model alpha hAlpha).domain := hr
  apply (model alpha hAlpha).mle_limit hr' ?_ sample m ?_
  · change ((model alpha hAlpha).information r).PosDef
    rw [information_eq alpha hAlpha hr]
    have hr0 : 0 < r 0 := hr
    exact Matrix.posDef_diagonal_iff.mpr fun _ ↦ by positivity
  · apply (maximizesInProbability_iff_add sample (D := (model alpha hAlpha).domain)
      (L := (model alpha hAlpha).logDensity)
      (c := fun y : Positive ↦ -Real.log (y : ℝ)) ?_ m).mp hmax
    intro y q _
    change logDensity alpha y q =
      (⟪Exp.model.statistic ((observationEquiv alpha hAlpha).symm y), q⟫ -
        Exp.model.partition q) - Real.log (y : ℝ)
    change logDensity alpha y q =
      (⟪Exp.statistic ((observationEquiv alpha hAlpha).symm y), q⟫ - -Real.log (q 0)) -
        Real.log (y : ℝ)
    rw [Exp.statistic_inner, exp_statistic alpha hAlpha y, logDensity]
    ring

end Asymptotics.ExpFamily.Power

end
