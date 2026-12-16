module

public import Asymptotics.Endpoint.UnitLimit
public import Asymptotics.Endpoint.GEVScore
public import Asymptotics.Local.OneBound
public import Asymptotics.Threshold.JumpJoint
import all Asymptotics.Threshold.Exponential

set_option linter.style.header false

/-!
# GEV maximum and regular scores at the lower shape bound

With the endpoint held fixed, the regular coordinates are distance scale
a and exponent α. At α = 1, the two-dimensional inverse-information
step has a nonsingular Gaussian limit independent of the extreme gap.

## Deviations

The score result is unconditional. The estimation result requires the
profile comparisons for the chosen efficient direction, including the
remaining coordinate if one is fitted. It does not prove localization.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix

namespace Asymptotics.Endpoint.GEV

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {a : ℝ}

local notation "op" => Matrix.toEuclideanCLM (n := Fin 2) (𝕜 := ℝ)

/-- Physical scale and shape step at the true endpoint. -/
noncomputable def unitStep (a d : ℝ) : Nuisance :=
  op (information a 1)⁻¹ (nuisanceScore a 1 d)

private theorem unit_slope (ha : 0 < a) :
    Tendsto (fun t : ℝ ↦ cdf (distanceLaw a 1) (0 + t) / t) (𝓝[>] 0) (𝓝 a⁻¹) := by
  let := distanceLaw_probability (α := 1) ha
  have hd : HasDerivAt (fun t : ℝ ↦ 1 - Real.exp (-(a⁻¹ * t))) a⁻¹ 0 := by
    simpa using (((hasDerivAt_id' (0 : ℝ)).const_mul a⁻¹).neg.exp.const_sub (1 : ℝ))
  apply hd.tendsto_slope_zero_right.congr'
  filter_upwards [self_mem_nhdsWithin] with t ht
  simp [cdf_eq_real, distance_cdf ha one_pos, (show 0 < t from ht).le, div_eq_inv_mul]

theorem unit_gap_score (ha : 0 < a) (s : IIDSample P (distanceLaw a 1)) :
    let := isProbabilityMeasure_expMeasure (inv_pos.mpr ha)
    TendstoInDistribution (fun (n : ℕ) w ↦
      ((n : ℝ) * Threshold.sampleMin s n w, normalizedScore s (unitStep a) n w))
      atTop id (fun _ ↦ P)
      ((expMeasure a⁻¹).prod (multivariateGaussian 0 (information a 1)⁻¹)) := by
  let := isProbabilityMeasure_expMeasure (inv_pos.mpr ha)
  let := distanceLaw_probability (α := 1) ha
  have h := nuisance_score_moments_one_le ha le_rfl
  obtain ⟨h₂, h₀, _⟩ := nuisance_moments_one_le ha le_rfl
  let A := op (information a 1)⁻¹
  have hm : Measurable (unitStep a) := A.continuous.measurable.comp h.measurable_score
  have hi : MemLp (unitStep a) 2 (distanceLaw a 1) := A.comp_memLp' h₂
  have hz : (∫ x, unitStep a x ∂distanceLaw a 1) = 0 := by
    change (∫ x, A (nuisanceScore a 1 x) ∂distanceLaw a 1) = 0
    rw [A.integral_comp_comm (h₂.integrable one_le_two), h₀, map_zero]
  have hclt : TendstoInDistribution (normalizedScore s (unitStep a)) atTop id (fun _ ↦ P)
      (multivariateGaussian 0 (information a 1)⁻¹) := by
    refine (h.inverse_information_clt s).congr
      (fun n ↦ ae_of_all _ fun w ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
    simp only [normalizedScore, unitStep, map_smul, map_sum]
  simpa only [sub_zero] using
    Threshold.jump_score_joint s (inv_pos.mpr ha) (unit_slope ha) _ hm hi hz hclt

open UnitProfile

/-- Any nonzero linear efficient direction has a nondegenerate normal
marginal. The second linear functional and k specify recovery of the
remaining regular coordinate. -/
theorem unit_of_profile (ha : 0 < a) (s : IIDSample P (distanceLaw a 1))
    (v u : Nuisance) (hv : v ≠ 0) (k : ℝ) (t c y : ℕ → Ω → ℝ)
    (ht : ∀ n, AEMeasurable (t n) P) (hc : ∀ n, AEMeasurable (c n) P)
    (hy : ∀ n, AEMeasurable (y n) P)
    (h : Approximates P (fun n w ↦ ⟪v, normalizedScore s (unitStep a) n w⟫)
      (fun n w ↦ ⟪u, normalizedScore s (unitStep a) n w⟫) t c y k) :
    let := isProbabilityMeasure_expMeasure (inv_pos.mpr ha)
    TendstoInDistribution (fun (n : ℕ) w ↦
      report ((n : ℝ) * Threshold.sampleMin s n w) (t n w) (y n w) (c n w))
      atTop (fun q : ℝ × Nuisance ↦ limit k (q.1, ⟪v, q.2⟫, ⟪u, q.2⟫)) (fun _ ↦ P)
        ((expMeasure a⁻¹).prod (multivariateGaussian 0 (information a 1)⁻¹)) ∧
    Tendsto (fun n ↦ P {w | t n w = 0}) atTop (𝓝 (1 / 2)) ∧
    Tendsto (fun n ↦ P {w | c n w = 0}) atTop (𝓝 (1 / 2)) ∧
    Tendsto (fun n ↦ P {w | ¬ (c n w = 0 ↔ t n w = 0)}) atTop (𝓝 0) := by
  let := isProbabilityMeasure_expMeasure (inv_pos.mpr ha)
  have hJ := (nuisance_score_moments_one_le ha le_rfl).posDef
  have hz := Face.gaussian_information_coordinate
    (Matrix.posDef_inv_iff.mpr hJ).posSemidef v
  exact of_product (unit_gap_score ha s) (continuous_const.inner continuous_id)
    (continuous_const.inner continuous_id) (Real.toNNReal_pos.mpr
      (inverse_information_pos hJ hv)).ne' hz h ht hy hc

end Asymptotics.Endpoint.GEV

end
