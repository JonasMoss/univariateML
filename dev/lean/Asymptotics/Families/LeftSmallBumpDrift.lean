module
public import Asymptotics.Families.LeftHuberNormalization
import Mathlib.Analysis.SpecialFunctions.Log.Deriv
import Mathlib.Analysis.SpecialFunctions.Exp
set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.LeftSmallBumpDrift
variable {X : Type*} [MeasurableSpace X] {ν : Measure X} [IsProbabilityMeasure ν]

theorem exp_remainder : ∃ C δ : ℝ, 0≤C ∧ 0<δ ∧
    ∀ t : ℝ, |t|<δ → |exp (-t)-1+t-t^2/2|≤C*|t|^3 := by
  obtain ⟨C,hC⟩ := (Real.exp_sub_sum_range_isBigO_pow 3).exists_nonneg
  obtain ⟨δ,hδ,h⟩ := Metric.mem_nhds_iff.mp hC.2.bound
  refine ⟨C,δ,hC.1,hδ,?_⟩
  intro t ht
  have H := h (show -t∈Metric.ball (0:ℝ) δ by simpa [Real.dist_eq] using ht)
  change ‖exp (-t) - ∑ i∈Finset.range 3, (-t)^i/i.factorial‖ ≤ C*‖(-t)^3‖ at H
  norm_num [Finset.sum_range_succ,Real.norm_eq_abs,abs_pow] at H
  convert H using 2 <;> ring

/-- Cubic Taylor residue bound for a uniformly small log-density decrement. -/
theorem integral_remainder {g : X→ℝ} (hg : Measurable g) {b C δ : ℝ}
    (hb : 0≤b) (hC : 0≤C) (hbd : b<δ)
    (hR : ∀ t : ℝ, |t|<δ → |exp (-t)-1+t-t^2/2|≤C*|t|^3)
    (hgb : ∀ x, 0≤g x ∧ g x≤b) :
    |(∫ x,exp (-g x) ∂ν)-1+(∫ x,g x ∂ν)-(∫ x,g x^2 ∂ν)/2|
      ≤ C*b*(∫ x,g x^2 ∂ν) := by
  have hi : Integrable g ν := (integrable_const b).mono' hg.aestronglyMeasurable
    (ae_of_all _ fun x ↦ by rw [Real.norm_of_nonneg (hgb x).1]; exact (hgb x).2)
  have hq : Integrable (fun x ↦ g x^2) ν :=
    (integrable_const (b^2)).mono' (hg.pow_const 2).aestronglyMeasurable
      (ae_of_all _ fun x ↦ by rw [Real.norm_of_nonneg (sq_nonneg _)]; exact pow_le_pow_left₀ (hgb x).1 (hgb x).2 2)
  have he : Integrable (fun x ↦ exp (-g x)) ν :=
    (integrable_const (1:ℝ)).mono' (continuous_exp.measurable.comp hg.neg).aestronglyMeasurable
      (ae_of_all _ fun x ↦ by rw [Real.norm_of_nonneg (exp_pos _).le]; exact exp_le_one_iff.mpr (neg_nonpos.mpr (hgb x).1))
  let r (x : X) := exp (-g x)-1+g x-g x^2/2
  have hr : Integrable r ν := ((he.sub (integrable_const _)).add hi).sub (hq.div_const 2)
  have H := abs_integral_le_integral_abs (μ:=ν) (f:=r)
  have hbound : (∫ x,|r x| ∂ν) ≤ ∫ x,C*b*g x^2 ∂ν := by
    apply integral_mono hr.abs (hq.const_mul _)
    intro x
    have H := hR (g x) (by rw [abs_of_nonneg (hgb x).1]; exact (hgb x).2.trans_lt hbd)
    rw [abs_of_nonneg (hgb x).1] at H
    apply H.trans
    nlinarith [mul_le_mul_of_nonneg_left ((hgb x).2) (mul_nonneg hC (sq_nonneg (g x)))]
  have H' := H.trans hbound
  unfold r at H'
  rw [integral_sub (f:=fun x ↦ exp (-g x)-1+g x) ((he.sub (integrable_const _)).add hi) (hq.div_const 2),
    integral_add (f:=fun x ↦ exp (-g x)-1) (he.sub (integrable_const _)) hi,
    integral_sub he (integrable_const _),integral_const,integral_div,integral_const_mul] at H'
  simpa using H'

/-- Exact leading KL drift for normalized bounded shrinking decrements
whose first and second moments have respectively quadratic and cubic order. -/
theorem cubic_drift (g : ℝ→X→ℝ) {C m k : ℝ} (hC : 0<C)
    (hg : ∀ w>0, Measurable (g w))
    (hgb : ∀ w>0,∀ x,0≤g w x ∧ g w x≤C*w)
    (hm : Tendsto (fun w ↦ (∫ x,g w x ∂ν)/w^2) (𝓝[>] 0) (𝓝 m))
    (hk : Tendsto (fun w ↦ (∫ x,g w x^2 ∂ν)/w^3) (𝓝[>] 0) (𝓝 k)) :
    Tendsto (fun w ↦ (-log (∫ x,exp (-g w x) ∂ν)-(∫ x,g w x ∂ν))/w^3)
      (𝓝[>] 0) (𝓝 (-k/2)) := by
  let M (w : ℝ) := ∫ x,g w x ∂ν
  let Q (w : ℝ) := ∫ x,g w x^2 ∂ν
  let Z (w : ℝ) := ∫ x,exp (-g w x) ∂ν
  let r (w : ℝ) := Z w-1+M w-Q w/2
  have hw0 : Tendsto (fun w : ℝ ↦ w) (𝓝[>] 0) (𝓝 0) := tendsto_id.mono_left nhdsWithin_le_nhds
  obtain ⟨D,δ,hD,hδ,hR⟩ := exp_remainder
  have hr : Tendsto (fun w ↦ r w/w^3) (𝓝[>] 0) (𝓝 0) := by
    apply tendsto_zero_iff_norm_tendsto_zero.mpr
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (h:=fun w ↦ D*C*w*(Q w/w^3))
    · have H := (hw0.const_mul (D*C)).mul hk
      simpa using H
    · exact Eventually.of_forall fun _ ↦ norm_nonneg _
    · filter_upwards [self_mem_nhdsWithin,(hw0.const_mul C).eventually (Iio_mem_nhds (by simpa using hδ))] with w hw hb
      have hw' : 0<w := hw
      have H := integral_remainder (ν:=ν) (hg w hw') (mul_nonneg hC.le hw'.le) hD (show C*w<δ from hb) hR (hgb w hw')
      rw [norm_div,Real.norm_eq_abs,Real.norm_of_nonneg (pow_nonneg hw'.le 3)]
      apply (div_le_div_of_nonneg_right H (pow_nonneg hw'.le 3)).trans_eq
      unfold Q
      ring
  have hz : Tendsto (fun w ↦ (Z w-1)/w^2) (𝓝[>] 0) (𝓝 (-m)) := by
    have H := hm.neg.add ((hw0.mul hk).div_const 2) |>.add (hw0.mul hr)
    simp only [zero_mul,zero_div,add_zero] at H
    apply H.congr'
    filter_upwards [self_mem_nhdsWithin] with w hw
    have hw' : 0<w := hw
    change -(M w/w^2)+w*(Q w/w^3)/2+w*(r w/w^3)=(Z w-1)/w^2
    unfold r
    field_simp [hw'.ne']
    ring
  have hz0 : Tendsto (fun w ↦ Z w-1) (𝓝[>] 0) (𝓝 0) := by
    have H := (hw0.pow 2).mul hz
    simp only [zero_pow (by norm_num : 2≠0),zero_mul] at H
    apply H.congr'
    filter_upwards [self_mem_nhdsWithin] with w hw
    have hw' : 0<w := hw
    field_simp [hw'.ne']
  have hL : Tendsto (fun w ↦ (log (Z w)-(Z w-1))/w^3) (𝓝[>] 0) (𝓝 0) := by
    apply tendsto_zero_iff_norm_tendsto_zero.mpr
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (h:=fun w ↦ w*((Z w-1)/w^2)^2/(1-|Z w-1|))
    · have H := (hw0.mul (hz.pow 2)).div (hz0.abs.const_sub 1) (by norm_num)
      change Tendsto (fun w ↦ w*((Z w-1)/w^2)^2/(1-|Z w-1|)) _ _ at H
      simpa using H
    · exact Eventually.of_forall fun _ ↦ norm_nonneg _
    · filter_upwards [self_mem_nhdsWithin,hz0.abs.eventually (Iio_mem_nhds (by norm_num : |(0:ℝ)|<1))] with w hw hz'
      have hw' : 0<w := hw
      have H := abs_log_sub_add_sum_range_le (x:=-(Z w-1)) (by rw [abs_neg]; exact hz') 1
      norm_num [Finset.sum_range_succ,abs_neg] at H
      rw [show 1-Z w=-(Z w-1) by ring,neg_sq,abs_neg] at H
      rw [norm_div,Real.norm_eq_abs,Real.norm_of_nonneg (pow_nonneg hw'.le 3)]
      have he : log (Z w)-(Z w-1)=-(Z w-1)+log (Z w) := by ring
      rw [he]
      apply (div_le_div_of_nonneg_right H (pow_nonneg hw'.le 3)).trans_eq
      field_simp [hw'.ne',sub_ne_zero.mpr (ne_of_gt hz')]
  have H := (hk.div_const 2).neg.sub hr |>.sub hL
  simp only [sub_zero] at H
  rw [show -(k/2)=-k/2 by ring] at H
  apply H.congr'
  filter_upwards [self_mem_nhdsWithin] with w hw
  have hw' : 0<w := hw
  change -(Q w/w^3/2)-r w/w^3-(log (Z w)-(Z w-1))/w^3 =
    (-log (Z w)-M w)/w^3
  unfold r
  field_simp [hw'.ne']
  ring

#print axioms cubic_drift
#print axioms integral_remainder
end Asymptotics.LeftSmallBumpDrift
