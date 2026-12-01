module

public import Asymptotics.ExpFamily.Coordinates
public import Asymptotics.Families.InvGauss
import all Asymptotics.Families.InvGauss

set_option linter.style.header false

/-! # Inverse Gaussian as an exponential family -/

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal Matrix

namespace Asymptotics.ExpFamily.InvGauss

open Asymptotics.InvGauss

local notation "V" => EuclideanSpace ℝ (Fin 2)

private noncomputable def statistic (x : ℝ) : V := !₂[-x / 2, -x⁻¹ / 2]

private theorem statistic_inner (x : ℝ) (h : V) :
    ⟪statistic x, h⟫ = directionStatistic h x := by
  simp only [PiLp.inner_apply, Fin.sum_univ_two, RCLike.inner_apply, conj_trivial]
  change h 0 * (-x / 2) + h 1 * (-x⁻¹ / 2) = _
  unfold directionStatistic
  ring

private noncomputable def carrier (x : ℝ) : ℝ≥0∞ :=
  ENNReal.ofReal (Real.exp (-(3 / 2) * Real.log x))

private noncomputable def base : Measure ℝ := (volume.restrict (Ioi 0)).withDensity carrier

private theorem withDensity_eq (p : V) :
    base.withDensity
      (fun x ↦ ENNReal.ofReal (Real.exp (⟪statistic x, p⟫ - logPartition p))) =
      naturalMeasure p := by
  unfold base naturalMeasure
  have hm : Measurable (fun x ↦ ENNReal.ofReal (Real.exp (⟪statistic x, p⟫ - logPartition p))) := by
    simp_rw [statistic_inner]
    unfold directionStatistic
    fun_prop
  rw [← withDensity_mul _ (by unfold carrier; fun_prop) hm]
  congr 1
  funext x
  rw [Pi.mul_apply, carrier, ← ENNReal.ofReal_mul (Real.exp_pos _).le, ← Real.exp_add,
    statistic_inner, directionStatistic, naturalLogDensity]
  congr 2
  ring

/-- The carrier absorbs the parameter-free factor (x^{-3/2}). -/
noncomputable def model : Model ℝ 2 where
  base := base
  statistic := statistic
  measurable_statistic := by
    apply (WithLp.measurable_toLp 2 (Fin 2 → ℝ)).comp
    apply Measurable.of_eval
    intro i
    fin_cases i
    · change Measurable (fun x : ℝ ↦ -x / 2)
      fun_prop
    · change Measurable (fun x : ℝ ↦ -x⁻¹ / 2)
      fun_prop
  domain := positiveQuadrant
  isOpen_domain := isOpen_positiveQuadrant
  convex_domain := convex_positiveQuadrant
  partition := logPartition
  normalized p hp := by
    rw [← Measure.restrict_univ (μ := base), ← withDensity_apply _ MeasurableSet.univ,
      withDensity_eq]
    exact (isProbabilityMeasure_naturalMeasure hp).measure_univ

theorem law_eq (p : V) : model.law p = naturalMeasure p := withDensity_eq p

theorem information_eq {p : V} (hp : p ∈ positiveQuadrant) :
    model.information p = naturalInformation p := by
  apply model.information_eq_of_variance hp (naturalInformation_posDef hp).isHermitian
  intro h
  rw [law_eq]
  convert directional_variance_eq hp h using 1
  congr 1
  funext x
  exact statistic_inner x h

theorem target_information_eq {p : V} (hp : p ∈ positiveQuadrant) :
    Reparam.targetInformation (meanShapeJacobian p) (model.information (toNatural p)) =
      information p := by
  rw [information_eq (toNatural_mapsTo hp), targetInformation_eq hp]

theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : V} (hp : p ∈ positiveQuadrant) (sample : IIDSample P (model.law p))
    (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample model.logDensity model.domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (naturalInformation p) := by
  rw [← information_eq hp]
  apply model.mle_limit hp _ sample m hmax
  change (model.information p).PosDef
  rw [information_eq hp]
  exact naturalInformation_posDef hp

theorem mle_limit_mean_shape {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : V} (hp : p ∈ positiveQuadrant)
    (sample : IIDSample P (model.law (toNatural p))) (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample logDensity positiveQuadrant m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p) := by
  have hq := toNatural_mapsTo hp
  have hmin : model.MinimalAt (toNatural p) := by
    change (model.information (toNatural p)).PosDef
    rw [information_eq hq]
    exact naturalInformation_posDef hq
  have hpos : ∀ᵐ ω ∂P, ∀ i : ℕ, 0 < sample.obs i ω := by
    apply ae_all_iff.mpr
    intro i
    apply ((sample.law i).ae_iff (measurableSet_setOfPred.mp measurableSet_Ioi)).mpr
    rw [law_eq, naturalMeasure]
    exact (withDensity_absolutelyContinuous _ _).ae_le (ae_restrict_mem measurableSet_Ioi)
  have hl (n : ℕ) : ∀ᵐ ω ∂P, ∃ c : ℝ, EqOn
      (sampleLogLikelihood sample logDensity n ω ∘ toMeanShape)
      (fun q ↦ sampleLogLikelihood sample model.logDensity n ω q + c) model.domain := by
    filter_upwards [hpos] with ω hω
    refine ⟨∑ i ∈ Finset.range n, -(3 / 2) * Real.log (sample.obs i ω), ?_⟩
    intro q hq
    change (∑ i ∈ Finset.range n, logDensity (sample.obs i ω) (toMeanShape q)) =
      (∑ i ∈ Finset.range n, model.logDensity (sample.obs i ω) q) + _
    rw [← Finset.sum_add_distrib]
    apply Finset.sum_congr rfl
    intro i _
    rw [logDensity_eq_natural (toMeanShape_mapsTo hq) (hω i), toNatural_toMeanShape hq]
    change naturalLogDensity (sample.obs i ω) q = (⟪statistic (sample.obs i ω), q⟫ -
      logPartition q) + _
    rw [statistic_inner, directionStatistic, naturalLogDensity]
    ring
  have h := model.mle_limit_reparam hq hmin sample toMeanShape_mapsTo toNatural_mapsTo
    (fun _ ↦ toMeanShape_toNatural) measurable_toMeanShape measurable_toNatural
    (meanShapeJacobian_isUnit hp) (hasFDerivAt_toMeanShape hp) hl m hmax
  rwa [toMeanShape_toNatural hp, target_information_eq hp] at h

end Asymptotics.ExpFamily.InvGauss

end
