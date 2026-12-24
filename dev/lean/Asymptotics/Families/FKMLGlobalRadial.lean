module

public import Asymptotics.Families.FKMLGlobalBase
import Mathlib.MeasureTheory.Function.JacobianOneDim
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Radial bounds on the fitted FKML square

Each tail divided by the square root of its contribution to the quantile
derivative stays bounded across the entire square. The resulting Cauchy
envelope also covers all endpoint contacts.

## Deviations
The log integrability result assumes measurability of the true density.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory ProbabilityTheory Asymptotics.FKMLFractional
namespace Asymptotics.FKMLGlobal

variable {a u t r : ℝ} {q : Chart}

private theorem power_diff (hu : u ∈ Ioo (0 : ℝ) 1) {b c : ℝ}
    (hb : 1 / 4 ≤ b) (hc : 1 / 4 ≤ c) :
    |u^b - u^c| ≤ 4 * |b-c| := by
  have h1 := rpow_pos_of_pos hu.1 b
  have h2 := rpow_pos_of_pos hu.1 c
  have h3 := abs_log_mul_self_rpow_lt u (1/4) hu.1 hu.2.le (by norm_num)
  rw [abs_mul,abs_of_pos (rpow_pos_of_pos hu.1 _)] at h3
  have h4 : |log u| * u ^ b ≤ 4 := by
    apply (mul_le_mul_of_nonneg_left (rpow_le_rpow_of_exponent_ge hu.1 hu.2.le hb)
      (abs_nonneg (log u))).trans
    linarith
  have h5 : |log u| * u ^ c ≤ 4 := by
    apply (mul_le_mul_of_nonneg_left (rpow_le_rpow_of_exponent_ge hu.1 hu.2.le hc)
      (abs_nonneg (log u))).trans
    linarith
  have hh {x y : ℝ} (hx : 0 < x) (hy : 0 < y) : x-y ≤ |log x - log y| * x := by
    have h := log_le_sub_one_of_pos (div_pos hy hx)
    rw [log_div hy.ne' hx.ne'] at h
    have he : (x-y)/x ≤ |log x - log y| := by
      rw [sub_div,div_self hx.ne']
      exact le_trans (by linarith) (le_abs_self _)
    exact (div_le_iff₀ hx).mp he
  have h6 := hh h1 h2
  have h7 := hh h2 h1
  rw [abs_sub_comm (log (u^c))] at h7
  rw [log_rpow hu.1,log_rpow hu.1,← sub_mul,abs_mul,mul_assoc] at h6 h7
  rw [abs_sub_le_iff]
  constructor <;> nlinarith [abs_nonneg (b-c)]

private theorem tail_scaled (ha : a ∈ Icc (-1 : ℝ) 1) (hu : u ∈ Ioo (0 : ℝ) 1) :
    |tail a u * u ^ ((1-a)/2)| ≤ 4 := by
  by_cases h : a = 0
  · subst a
    simp only [tail,ite_true,sub_zero,neg_mul,abs_neg]
    have hd := abs_log_mul_self_rpow_lt u (1/2) hu.1 hu.2.le (by norm_num)
    linarith
  have he : tail a u * u ^ ((1-a)/2) =
      (u ^ ((1-a)/2) - u ^ ((1+a)/2))/a := by
    rw [tail,ite_eq_right h,div_mul_eq_mul_div,sub_mul,one_mul,← rpow_add hu.1,
      show a + (1-a)/2 = (1+a)/2 by ring]
  rw [he,abs_div,div_le_iff₀ (abs_pos.mpr h)]
  rcases le_total |a| (1/2) with hl | hl
  · have hd := abs_le.mp hl
    have he' := power_diff hu (by linarith : 1/4 ≤ (1-a)/2) (by linarith : 1/4 ≤ (1+a)/2)
    rwa [show (1-a)/2 - (1+a)/2 = -a by ring,abs_neg] at he'
  · have h1 := rpow_le_one hu.1.le hu.2.le (by linarith [ha.2] : 0 ≤ (1-a)/2)
    have h2 := rpow_le_one hu.1.le hu.2.le (by linarith [ha.1] : 0 ≤ (1+a)/2)
    rw [abs_le]
    constructor <;> linarith [rpow_pos_of_pos hu.1 ((1-a)/2),rpow_pos_of_pos hu.1 ((1+a)/2)]

theorem tail_square (ha : a ∈ Icc (-1 : ℝ) 1) (hu : u ∈ Ioo (0 : ℝ) 1) :
    (tail a u)^2 ≤ 16 * u ^ (a-1) := by
  have h := pow_le_pow_left₀ (abs_nonneg _) (tail_scaled ha hu) 2
  rw [sq_abs,mul_pow,← rpow_two (u ^ ((1-a)/2)),← rpow_mul hu.1.le,
    show (1-a)/2 * 2 = -(a-1) by ring, rpow_neg hu.1.le,← div_eq_mul_inv,
    div_le_iff₀ (rpow_pos_of_pos hu.1 _)] at h
  linarith

private theorem jac_sum_lower {a b : ℝ} (ha : a ≤ 1) (hb : b ≤ 1)
    (hu : u ∈ Ioo (0 : ℝ) 1) :
    2 ≤ u ^ (a-1) + (1-u) ^ (b-1) := by
  have h1 := Real.one_le_rpow_of_pos_of_le_one_of_nonpos hu.1 hu.2.le (sub_nonpos.mpr ha)
  have h2 := Real.one_le_rpow_of_pos_of_le_one_of_nonpos (sub_pos.mpr hu.2)
    (by linarith [hu.1]) (sub_nonpos.mpr hb)
  linarith

/-- Uniform peak bound, including shape-one contact. -/
theorem density_scale (hq : q ∈ domain) (x : ℝ) : density x q ≤ q.1.2⁻¹ := by
  have hs := hq.1
  unfold density
  split
  · rename_i h
    have hj := jac_sum_lower hq.2.1.2 hq.2.2.2 h.choose_spec.1
    unfold weight
    exact (inv_le_inv₀ (mul_pos hs (by linarith)) hs).mpr
      (le_mul_of_one_le_right hs.le (by linarith))
  split
  · exact (inv_le_inv₀ (by positivity) hs).mpr (by linarith)
  · positivity

/-- Cauchy envelope valid uniformly through endpoint contact. -/
theorem density_radial (hq : q ∈ domain) (x : ℝ) :
    density x q ≤ 33 / (q.1.2 * (1+((x-q.1.1)/q.1.2)^2)) := by
  have hs := hq.1
  unfold density
  split
  · rename_i h
    let u := h.choose
    have hu : u ∈ Ioo (0:ℝ) 1 := h.choose_spec.1
    have he : (x-q.1.1)/q.1.2 = tail q.2.2 (1-u)-tail q.2.1 u := by
      rw [← h.choose_spec.2, physical,add_sub_cancel_left,mul_div_cancel_left₀ _ hs.ne']
    have ha := tail_square hq.2.1 hu
    have hb := tail_square hq.2.2 (show 1-u ∈ Ioo (0:ℝ) 1 from
      ⟨sub_pos.mpr hu.2,by linarith [hu.1]⟩)
    have hc := jac_sum_lower hq.2.1.2 hq.2.2.2 hu
    have hd : 0 < u ^ (q.2.1-1) + (1-u) ^ (q.2.2-1) := by linarith
    change weight q u ≤ _
    rw [he,weight,← one_div,div_le_div_iff₀ (mul_pos hs hd) (by positivity),
      one_mul, mul_left_comm (33:ℝ)]
    exact mul_le_mul_of_nonneg_left (by nlinarith [sq_nonneg (tail q.2.2 (1-u)+tail q.2.1 u)]) hs.le
  split
  · rename_i h
    have he : ((x-q.1.1)/q.1.2)^2 = 1 := by
      rcases h with h | h <;> rw [h.2] <;> field_simp <;> ring
    rw [he,← one_div,div_le_div_iff₀ (by positivity) (by positivity)]
    linarith
  · positivity

/-- The fractional truth puts at most the interval length in any interval,
since its gap Jacobian is at least one. -/
theorem interval_bound (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1)
    (m d : ℝ) (hd : 0 < d) :
    (gapLaw t r (Icc (m-2*d) (m+2*d))).toReal ≤ 1*(4*d) := by
  have ht0 : 0 < t := by linarith [ht.1]
  let S := Icc (m-2*d) (m+2*d)
  let A := gap t r ⁻¹' S ∩ Ioo 0 1
  have ha : MeasurableSet A := ((measurable_gap t r) measurableSet_Icc).inter measurableSet_Ioo
  have hs : gap t r '' A ⊆ S := by rintro _ ⟨x,hx,rfl⟩; exact hx.1
  have h : volume A ≤ volume (gap t r '' A) := by
    rw [← setLIntegral_one A,← setLIntegral_one (gap t r '' A),
      lintegral_image_eq_lintegral_abs_deriv_mul (f := gap t r) (f' := jac t r)
        ha (fun p hp ↦ (gap_deriv ht0 hp.2).hasDerivWithinAt)
        ((gap_strictMonoOn ht0 r).injOn.mono inter_subset_right)]
    apply lintegral_mono_ae
    filter_upwards [ae_restrict_mem ha] with p hp
    rw [mul_one,ENNReal.one_le_ofReal]
    apply le_trans _ (le_abs_self _)
    unfold jac
    nlinarith [jac_sum_lower ht.2.le hr.2.le hp.2,ht.1]
  have h' := h.trans (measure_mono hs)
  rw [gapLaw,Measure.map_apply (measurable_gap t r) measurableSet_Icc,
      Measure.restrict_apply ((measurable_gap t r) measurableSet_Icc)]
  refine (ENNReal.toReal_mono (by simp [S]) h').trans ?_
  simp [S,Real.volume_Icc,show m+2*d-(m-2*d)=4*d by ring,hd.le]

/-- Under fractional truth the Jacobian is at least one. Its integral
equals the finite length of the image, so it dominates the absolute log. -/
theorem true_log_integrable (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1)
    (hm : Measurable (fun x ↦ density x (trueParam t r))) :
    Integrable (fun x ↦ log (density x (trueParam t r))) (gapLaw t r) := by
  have ht0 : 0 < t := by linarith [ht.1]
  have hr0 : 0 < r := by linarith [hr.1]
  have hsub : gap t r '' Ioo 0 1 ⊆ Ioo 0 (1+t/r) := by
    rintro _ ⟨u,hu,rfl⟩
    exact gap_inside ht0 hr0 hu
  have he := integrableOn_image_iff_integrableOn_abs_deriv_smul (f := gap t r) (f' := jac t r)
    measurableSet_Ioo (fun p hp ↦ (gap_deriv ht0 hp).hasDerivWithinAt)
    (gap_strictMonoOn ht0 r).injOn (fun _ ↦ (1:ℝ))
  have hi := he.mp ((integrableOn_const (s := Ioo 0 (1+t/r)) (by simp)).mono_set hsub)
  unfold gapLaw
  apply (integrable_map_measure (Real.measurable_log.comp hm).aestronglyMeasurable
    (measurable_gap t r).aemeasurable).mpr
  unfold IntegrableOn at hi
  refine hi.mono' ((Real.measurable_log.comp hm).comp (measurable_gap t r)).aestronglyMeasurable ?_
  filter_upwards [ae_restrict_mem measurableSet_Ioo] with p hp
  have hj : 1 ≤ jac t r p := by
    unfold jac
    nlinarith [jac_sum_lower ht.2.le hr.2.le hp,ht.1]
  have hpos := zero_lt_one.trans_le hj
  simp only [Function.comp_apply, ← true_gap ht0 r p, density_on (true_mem ht hr) hp,
    smul_eq_mul,mul_one,abs_of_pos hpos,Real.norm_eq_abs]
  change |log (jac t r p)⁻¹| ≤ _
  rw [Real.log_inv,abs_neg,abs_of_nonneg (Real.log_nonneg hj)]
  linarith [Real.log_le_sub_one_of_pos hpos]

end Asymptotics.FKMLGlobal
