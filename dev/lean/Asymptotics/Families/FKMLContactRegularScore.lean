module

public import Asymptotics.Families.FKMLRegularShape
import all Asymptotics.Families.FKMLRegularShape
import Mathlib.Tactic

set_option linter.style.header false

/-! # Regular shape score opposite a fixed contact endpoint

Issue #142. The derivative of the fixed contact tail contributes zero
to the location score. The moving shape flux vanishes at that endpoint
because the velocity is zero, even though the density has a jump.
-/

@[expose] public section
noncomputable section
open Real MeasureTheory Set Filter Topology ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal
namespace Asymptotics.FKMLRegular

variable {a b : ℝ}

theorem leftScore_contact_bound (ha : a < 1 / 2) :
    ∃ c ∈ Ico (0:ℝ) (1/2), ∃ C > (0:ℝ), ∀ u ∈ Ioo (0:ℝ) 1,
      ‖leftScore a 1 u‖ ≤ |log u| + C * u ^ (-c) := by
  obtain ⟨c,K,hc,hK,hk⟩ := weighted_bound ha
  have ha' : 0 < 1-a := by linarith
  refine ⟨max c 0,⟨le_max_right _ _,max_lt hc (by norm_num)⟩,(1-a)*K,by positivity,?_⟩
  intro u hu
  have hx := hu.1
  have hy := sub_pos.mpr hu.2
  have h₁ : |u ^ (a - 1) * log u * displacement a 1 u| ≤ |log u| := by
    rw [displacement, abs_mul, abs_mul, abs_neg, abs_of_pos (rpow_pos_of_pos hx _),
      abs_inv, abs_of_pos (by positivity : 0 < u ^ (a - 1) + (1 - u) ^ ((1:ℝ) - 1)),
      ← div_eq_mul_inv, div_le_iff₀ (by positivity), mul_comm]
    exact mul_le_mul_of_nonneg_left (le_add_of_nonneg_right (by positivity)) (abs_nonneg _)
  have h₂ : |velocity a u * contribution a 1 u| ≤ (1-a)*K * u ^ (-c) := by
    rw [abs_mul]
    refine (mul_le_mul_of_nonneg_left (contribution_bound (by linarith) hu)
      (abs_nonneg _)).trans ?_
    rw [mul_left_comm, mul_assoc]
    exact mul_le_mul_of_nonneg_left (hk u hu) (by linarith)
  rw [Real.norm_eq_abs,leftScore,locationScore,show contribution 1 a (1-u) = 0 by
    simp [contribution],zero_sub,mul_neg,← sub_eq_add_neg]
  apply (abs_sub _ _).trans
  refine add_le_add h₁ (h₂.trans (mul_le_mul_of_nonneg_left ?_ (by positivity)))
  exact rpow_le_rpow_of_exponent_ge hu.1 hu.2.le (neg_le_neg (le_max_left _ _))

private theorem leftScore_contact (ha : a < 1 / 2) : MemLp (leftScore a 1) 2 unitLaw := by
  obtain ⟨c,hc,C,_,h⟩ := leftScore_contact_bound ha
  apply (Asymptotics.FKMLJoint.log_memLp.abs.add
    ((power_memLp hc.2).const_mul C)).mono' (measurable_leftScore a 1).aestronglyMeasurable
  filter_upwards [ae_restrict_mem measurableSet_Ioo] with u hu using h u hu

theorem rightScore_memLp_closed (ha : a ≤ 1) (hb : b < 1 / 2) :
    MemLp (rightScore a b) 2 unitLaw := by
  rcases ha.eq_or_lt with rfl|h
  · exact (leftScore_contact hb).comp_measurePreserving reflection
  exact (leftScore_memLp_of_lt_one hb h).comp_measurePreserving reflection

theorem rightScore_contact_mean (hb : b < 1 / 2) :
    ∫ u, rightScore 1 b u ∂unitLaw = 0 := by
  refine ((HasLaw.mk reflection.measurable.aemeasurable reflection.map_eq).integral_comp
    (measurable_leftScore b 1).aestronglyMeasurable).trans ?_
  have hi : IntervalIntegrable (leftScore b 1) volume 0 1 := by
    rw [intervalIntegrable_iff_integrableOn_Ioo_of_le zero_le_one]
    exact (leftScore_contact hb).integrable (by norm_num)
  have hr : Tendsto (shapeFlux b 1) (𝓝[<] 1) (𝓝 0) := by
    have hd : ContinuousAt (displacement b 1) 1 := by
      unfold displacement
      simp only [sub_self,rpow_zero]
      fun_prop (disch := norm_num)
    have hv := (velocity_deriv ⟨zero_lt_one, le_rfl⟩ b).continuousAt
    have h := (hv.mul hd).continuousWithinAt (s := Iio 1) |>.tendsto
    rw [Pi.mul_apply,show velocity b 1 = 0 by simp [velocity], zero_mul] at h
    exact h
  have h := intervalIntegral.integral_eq_sub_of_hasDerivAt_of_tendsto zero_lt_one
    (fun _ hu ↦ shapeFlux_deriv hu) hi (shapeFlux_left hb) hr
  rwa [intervalIntegral.integral_of_le zero_le_one, integral_Ioc_eq_integral_Ioo, sub_zero] at h

theorem rightScore_contact_pos (hb : b < 1 / 2) :
    0 < ∫ u, (rightScore 1 b u)^2 ∂unitLaw := by
  rw [show (∫ u, (rightScore 1 b u)^2 ∂unitLaw) = ∫ u, (leftScore b 1 u)^2 ∂unitLaw from
    (HasLaw.mk reflection.measurable.aemeasurable reflection.map_eq).integral_comp
      (leftScore_contact hb).integrable_sq.aestronglyMeasurable]
  apply lt_of_le_of_ne' (integral_nonneg fun _ ↦ sq_nonneg _)
  intro hz
  have he := (integral_eq_zero_iff_of_nonneg_ae (ae_of_all _ fun _ ↦ sq_nonneg _)
    (leftScore_contact hb).integrable_sq).mp hz
  have hv (p : ℝ) (hp : p ∈ Ioo (0:ℝ) 1) : velocity b p = 0 := by
    have hi : IntervalIntegrable (leftScore b 1) volume 0 p := by
      rw [intervalIntegrable_iff_integrableOn_Ioo_of_le hp.1.le]
      exact (show IntegrableOn (leftScore b 1) (Ioo 0 1) volume from
        (leftScore_contact hb).integrable (by norm_num)).mono_set (Ioo_subset_Ioo le_rfl hp.2.le)
    have hr := (shapeFlux_deriv (a := b) (b := 1) hp).continuousAt.continuousWithinAt
      (s := Iio p) |>.tendsto
    have h := intervalIntegral.integral_eq_sub_of_hasDerivAt_of_tendsto hp.1
      (fun _ hu ↦ shapeFlux_deriv ⟨hu.1, hu.2.trans hp.2⟩) hi (shapeFlux_left hb) hr
    rw [intervalIntegral.integral_of_le hp.1.le, integral_Ioc_eq_integral_Ioo, sub_zero] at h
    have hx := hp.1
    have hy := sub_pos.mpr hp.2
    have hD : displacement b 1 p < 0 := neg_neg_of_pos (by positivity)
    apply (mul_eq_zero.mp (show velocity b p * displacement b 1 p = 0 from h.symm.trans ?_)).resolve_right hD.ne
    apply integral_eq_zero_of_ae
    filter_upwards [ae_mono (show volume.restrict (Ioo 0 p) ≤ unitLaw from
      Measure.restrict_mono (Ioo_subset_Ioo le_rfl hp.2.le) le_rfl) he] with u hu
    exact sq_eq_zero_iff.mp hu
  have hp : (1/2 : ℝ) ∈ Ioo (0:ℝ) 1 := by constructor <;> norm_num
  have hd := (hasDerivAt_const (1/2 : ℝ) (0 : ℝ)).congr_of_eventuallyEq
    (show velocity b =ᶠ[𝓝 (1/2 : ℝ)] fun _ ↦ (0:ℝ) from
      (eventually_mem_set.mpr (isOpen_Ioo.mem_nhds hp)).mono (fun p hp ↦ hv p hp))
  exact (mul_neg_of_pos_of_neg (rpow_pos_of_pos hp.1 (b-1))
    (log_neg hp.1 hp.2)).ne ((velocity_deriv ⟨hp.1,hp.2.le⟩ b).unique hd)

end Asymptotics.FKMLRegular
