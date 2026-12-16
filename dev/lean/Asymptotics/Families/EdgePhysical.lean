module

public import Asymptotics.Families.EdgeCompactPhysical

set_option linter.style.header false

/-! # Normalization of physical two-piece densities

The density retains the full peak at the join even if one width
vanishes. The two open sides have masses proportional to their
respective widths. The singleton join carries no mass.

## Deviations

The shape is fixed. Both nonnegative widths, including either hard
face, are admitted provided the total width is positive.
-/

@[expose] public section

open Real Set Filter MeasureTheory
namespace Asymptotics.ThinEdge

noncomputable def physicalDensity (φ : ℝ → ℝ) (c x d a b : ℝ) :=
  if (a = 0 ∧ x < d) ∨ (b = 0 ∧ d < x) then 0 else c * exp (physicalLog φ x d a b)

variable {L φ : ℝ → ℝ} {c x d a b : ℝ}

theorem RadialLoss.physical_nonneg (h : RadialLoss L φ c) (x d a b : ℝ) :
    0 ≤ physicalDensity φ c x d a b := by
  unfold physicalDensity
  split
  · exact le_rfl
  · exact (mul_pos h.peak (exp_pos _)).le

theorem RadialLoss.physical_measurable (h : RadialLoss L φ c) (d a b : ℝ) :
    Measurable (fun x ↦ physicalDensity φ c x d a b) := by
  unfold physicalDensity
  apply Measurable.ite _ measurable_const
  · have hc := h.cont.measurable
    unfold physicalLog
    fun_prop
  · have hs (y : ℝ) : MeasurableSet {x : ℝ | y = 0} := by
      by_cases hy : y = 0 <;> simp [hy]
    exact ((hs a).inter measurableSet_Iio).union ((hs b).inter measurableSet_Ioi)

theorem RadialLoss.physical_truth (h : RadialLoss L φ c) {x : ℝ} (hx : 0 ≤ x) :
    physicalDensity φ c x 0 0 1 = halfDensity L c x := by
  simp [physicalDensity,physicalLog,h.density,h.zero,not_lt.mpr hx,max_eq_left hx]

theorem RadialLoss.reference_integral (h : RadialLoss L φ c) :
    (∫ x in Ioi (0 : ℝ), halfDensity L c x) = 1 := by
  let _ := h.probability
  have hm : Measurable (halfDensity L c) := by
    rw [funext h.density]
    exact (continuous_const.mul (Real.continuous_exp.comp h.cont.neg)).measurable
  have ht : halfLaw L c univ = 1 := measure_univ
  rw [halfLaw,withDensity_apply _ MeasurableSet.univ,Measure.restrict_univ] at ht
  rw [integral_eq_lintegral_of_nonneg_ae
    (ae_of_all _ fun x ↦ (show 0 ≤ halfDensity L c x from
      (mul_pos h.peak (exp_pos (-L (c * x)))).le))
    hm.aestronglyMeasurable,ht,ENNReal.toReal_one]

private noncomputable def sideKernel (L : ℝ → ℝ) (c W a : ℝ) :=
  (Ioi (0 : ℝ)).indicator (fun y ↦ if a = 0 then 0 else halfDensity L c (y / a) / W)

private theorem side_integral (h : RadialLoss L φ c) {W : ℝ} (hW : 0 < W) (ha : 0 ≤ a) :
    Integrable (sideKernel L c W a) ∧ (∫ y, sideKernel L c W a y) = a / W := by
  rcases ha.eq_or_lt with ha|ha
  · subst a
    simp [sideKernel]
  have he : (∫ y, sideKernel L c W a y) = a / W := by
    simp only [sideKernel,ite_eq_right ha.ne',integral_indicator measurableSet_Ioi,
      integral_div]
    have hs := integral_comp_mul_left_Ioi (halfDensity L c) 0 (inv_pos.mpr ha)
    simp only [zero_mul,inv_inv,smul_eq_mul,mul_comm a⁻¹,h.reference_integral,mul_one] at hs
    simp_rw [div_eq_mul_inv]
    rw [hs]
  exact ⟨Integrable.of_integral_ne_zero (he.trans_ne (div_pos ha hW).ne'),he⟩

private theorem side_right (h : RadialLoss L φ c) (hw : 0 < a + b) (hx : 0 < x) :
    physicalDensity φ c (x + d) d a b = sideKernel L c (a + b) b x := by
  rw [sideKernel,indicator_of_mem (mem_Ioi.mpr hx)]
  have hxd : d < x + d := lt_add_of_pos_left _ hx
  by_cases hb : b = 0
  · simp [physicalDensity,hb,hxd]
  simp only [physicalDensity,hxd.not_gt,hb,false_and,and_false,or_self,ite_false,
    physicalLog,add_sub_cancel_right,max_eq_left hx.le,max_eq_right (sub_nonpos.mpr hxd.le),
    zero_div,h.zero,sub_zero,h.density]
  rw [sub_eq_add_neg,exp_add,exp_neg,exp_log hw]
  ring

private theorem side_left (h : RadialLoss L φ c) (hw : 0 < a + b) (hx : x < 0) :
    physicalDensity φ c (x + d) d a b = sideKernel L c (a + b) a (-x) := by
  rw [sideKernel,indicator_of_mem (mem_Ioi.mpr (neg_pos.mpr hx))]
  have hxd : x + d < d := add_lt_of_neg_left _ hx
  by_cases ha : a = 0
  · simp [physicalDensity,ha,hxd]
  simp only [physicalDensity,hxd.not_gt,ha,false_and,and_false,or_self,ite_false,physicalLog,
    max_eq_right (sub_nonpos.mpr hxd.le),zero_div,h.zero,sub_zero,
    show d - (x + d) = -x by ring,max_eq_left (neg_nonneg.mpr hx.le),h.density]
  rw [sub_eq_add_neg,exp_add,exp_neg,exp_log hw]
  ring

theorem RadialLoss.physical_integral (h : RadialLoss L φ c)
    (ha : 0 ≤ a) (hb : 0 ≤ b) (hw : 0 < a + b) :
    Integrable (fun x ↦ physicalDensity φ c x d a b) ∧
      (∫ x, physicalDensity φ c x d a b) = 1 := by
  have hneg : MeasurePreserving (fun x : ℝ ↦ -x) volume volume :=
    ⟨measurable_neg,Measure.map_neg_eq_self volume⟩
  have he : (fun x ↦ physicalDensity φ c (x + d) d a b) =ᵐ[volume]
      (fun x ↦ sideKernel L c (a + b) b x + sideKernel L c (a + b) a (-x)) := by
    filter_upwards [volume.ae_ne (0 : ℝ)] with x hx
    rcases hx.lt_or_gt with hx|hx
    · rw [side_left h hw hx,show sideKernel L c (a + b) b x = 0 from
        indicator_of_notMem (notMem_Ioi.mpr hx.le) _,zero_add]
    · rw [side_right h hw hx,show sideKernel L c (a + b) a (-x) = 0 from
        indicator_of_notMem (notMem_Ioi.mpr (neg_nonpos.mpr hx.le)) _,add_zero]
  obtain ⟨hia,hea⟩ := side_integral h hw ha
  obtain ⟨hib,heb⟩ := side_integral h hw hb
  have hleft : (∫ x, sideKernel L c (a + b) a (-x)) = a / (a + b) :=
    (hneg.integral_comp (Homeomorph.neg ℝ).measurableEmbedding _).trans hea
  have hs := (measurePreserving_add_right (volume : Measure ℝ) d).integral_comp
    (Homeomorph.addRight d).measurableEmbedding (fun x ↦ physicalDensity φ c x d a b)
  have ht : (∫ x, physicalDensity φ c x d a b) = 1 := by
    rw [← hs]
    have hi : Integrable (fun x ↦ sideKernel L c (a + b) a (-x)) :=
      hneg.integrable_comp_of_integrable hia
    rw [integral_congr_ae he,integral_add hib hi,hleft,heb,← add_div,add_comm b,
      div_self hw.ne']
  exact ⟨Integrable.of_integral_ne_zero (ht.trans_ne one_ne_zero),ht⟩

end Asymptotics.ThinEdge
