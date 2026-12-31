module

public import Asymptotics.Families.FKMLTransitionCritical
import all Asymptotics.Families.FKMLMixedScore
import all Asymptotics.Families.FKMLMixedResidual
import all Asymptotics.Families.FKMLFractionalIntegrable
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-! # Centering the free opposite-shape score at FKML contact

Issue #142. The location score alone has a nonzero mean at contact.
We center the shape score directly by its vanishing boundary flux.
-/

@[expose] public section
noncomputable section
open Set Filter Topology MeasureTheory Real
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLMixed
open Asymptotics.Face Asymptotics.Endpoint
namespace Asymptotics.FKMLContact

variable {t p : ℝ} (ht : t ∈ Ico (1/2:ℝ) 1)

private theorem loc_bound (ha : t < 1) (hp : p ∈ Ioo (0:ℝ) 1) :
    |locationScore t 1 p| ≤ (1-t)*p^(-t) := by
  have h : contribution 1 t (1-p) = 0 := by simp [contribution]
  rw [locationScore,h,zero_sub,abs_neg]
  exact contribution_bound ha hp

private theorem weighted (ha : t < 1) (f : ℝ → ℝ) (hf : Measurable f) (h2 : MemLp f 2 unitLaw) :
    MemLp (fun u ↦ u ^ t * f u * locationScore t 1 u) 2 unitLaw := by
  apply (h2.abs.const_mul (1-t)).mono'
    (by apply Measurable.aestronglyMeasurable; unfold locationScore contribution; fun_prop)
  filter_upwards [ae_restrict_mem measurableSet_Ioo] with u hu
  rw [norm_eq_abs,abs_mul]
  refine (mul_le_mul_of_nonneg_left (loc_bound ha hu) (abs_nonneg _)).trans_eq ?_
  rw [abs_mul,abs_of_pos (rpow_pos_of_pos hu.1 _),Real.rpow_neg hu.1.le]
  have hx := rpow_pos_of_pos hu.1 t
  change _ = (1-t)*|f u|
  field_simp

include ht in
theorem centered_component : MemLp (fun u ↦ score t 1 u 1) 2 unitLaw := by
  have ht0 : 0 < t := by linarith [ht.1]
  have h₀ := weighted ht.2 _ measurable_const (memLp_const (1:ℝ))
  have h₁ := weighted ht.2 log measurable_log FKMLJoint.log_memLp
  have hd : MemLp (fun u ↦ u ^ (t-1) * log u * displacement t 1 u) 2 unitLaw := by
    apply FKMLJoint.log_memLp.abs.mono'
      (by apply Measurable.aestronglyMeasurable; unfold displacement; fun_prop)
    filter_upwards [ae_restrict_mem measurableSet_Ioo] with u hu
    have hx := hu.1
    have hy := sub_pos.mpr hu.2
    rw [norm_eq_abs,displacement,abs_mul,abs_mul,abs_neg,abs_of_pos (rpow_pos_of_pos hx _),
      abs_inv,abs_of_pos (by positivity : 0 < u ^ (t-1)+(1-u) ^ ((1:ℝ)-1)),
      ← div_eq_mul_inv,div_le_iff₀ (by positivity),mul_comm]
    exact mul_le_mul_of_nonneg_left (le_add_of_nonneg_right (by positivity)) (abs_nonneg _)
  apply ((hd.add (h₁.mul_const t⁻¹)).sub (h₀.mul_const (t^2)⁻¹)).ae_eq
  filter_upwards [ae_restrict_mem measurableSet_Ioo] with u hu
  simp [score,leftScore,vel ht0 hu,div_eq_mul_inv]
  ring

include ht in
private theorem rem_bound (hp : p ∈ Ioo (0:ℝ) 1) :
    |remainder t 1 p| ≤ (56 + |∫ x, x⁻¹ ∂gapLaw t 1|)*p^(1-2*t) := by
  let m := ∫ x, x⁻¹ ∂gapLaw t 1
  have ht0 : 0 < t := by linarith [ht.1]
  have hr : (1:ℝ) ∈ Icc (-1:ℝ) 1 := by constructor <;> norm_num
  have hpt := Real.rpow_pos_of_pos hp.1 t
  have hb := power_le_gap ht0 hr (p:=p) ⟨hp.1.le,hp.2⟩
  have hg := hpt.trans_le hb
  have hc : 1/t ≤ 2 := (div_le_iff₀ ht0).mpr (by linarith [ht.1])
  have hc0 : 0 ≤ 1/t-1 := sub_nonneg.mpr ((le_div_iff₀ ht0).mpr (by linarith [ht.2]))
  have hm : |(1/t-1)*m| ≤ |m| := by
    rw [abs_mul,abs_of_nonneg hc0]
    exact mul_le_of_le_one_left (abs_nonneg _) (by linarith)
  have hpow : 1 ≤ p^(1-2*t) := one_le_rpow_of_pos_of_le_one_of_nonpos hp.1 hp.2.le
    (by linarith [ht.1])
  rw [remainder,basePole,poleTerm,add_zero,mul_sub,← div_eq_mul_inv,← sub_add,add_mul]
  refine (abs_add_le _ _).trans (add_le_add ?_ (hm.trans (le_mul_of_one_le_right (abs_nonneg _) hpow)))
  rcases le_total p (1/2) with hl|hu
  · have hsmall := FKMLFractionalDensity.pole_error_closed ht hr ⟨hp.1,hl⟩
    rw [show FKMLFractionalDensity.score t 1 p - (1/t-1)/gap t 1 p =
        (gap t 1 p*FKMLFractionalDensity.score t 1 p - (1/t-1))/gap t 1 p by field_simp,
      abs_div,abs_of_pos hg,show 1-2*t = 1-t-t by ring,Real.rpow_sub hp.1,← mul_div_assoc]
    exact (div_le_div_of_nonneg_right hsmall hg.le).trans
      (div_le_div_of_nonneg_left ((abs_nonneg _).trans hsmall) hpt hb)
  have hpt' : p ≤ p^t := by simpa using rpow_le_rpow_of_exponent_ge hp.1 hp.2.le ht.2.le
  have hpow' : p^(-t) ≤ 2 := by
    rw [rpow_neg hp.1.le,inv_le_iff_one_le_mul₀ hpt]
    linarith
  have hdiv : |(1/t-1)/gap t 1 p| ≤ 2 := by
    rw [abs_of_nonneg (div_nonneg hc0 hg.le),div_le_iff₀ hg]
    linarith
  apply (abs_sub _ _).trans
  rw [shift_eq,abs_div,abs_neg,abs_of_pos ht0]
  have hh : |locationScore t 1 p| / t ≤ 4 := by
    rw [div_le_iff₀ ht0]
    nlinarith [loc_bound ht.2 hp,ht.1,rpow_pos_of_pos hp.1 (-t)]
  linarith


private def noise (t p : ℝ) := remainder t 1 p - t * score t 1 p 1

private theorem noise_meas (t : ℝ) : Measurable (noise t) :=
  (measurable_remainder _ _).sub (measurable_const.mul
    ((PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 1).measurable.comp (measurable_score t 1)))

include ht in
private theorem noise_lp {q : ℝ} (hq : q ∈ Icc (1:ℝ) 2) (hp : (2*t-1)*q < 1) :
    MemLp (noise t) (ENNReal.ofReal q) unitLaw := by
  have h0 : 0 < q := lt_of_lt_of_le one_pos hq.1
  have h2 : ENNReal.ofReal q ≤ 2 := by simpa using ENNReal.ofReal_le_ofReal hq.2
  have hr : MemLp (remainder t 1) (ENNReal.ofReal q) unitLaw := by
    rw [← integrable_norm_rpow_iff (measurable_remainder _ _).aestronglyMeasurable
      (by positivity) ENNReal.ofReal_ne_top,ENNReal.toReal_ofReal h0.le]
    simp only [norm_eq_abs]
    exact power_moment (a:=1-2*t) (K:=56+|∫ x, x⁻¹ ∂gapLaw t 1|)
      (measurable_remainder _ _) (by positivity) h0.le (by linarith) (fun _ ↦ rem_bound ht)
  exact hr.sub (((centered_component ht).mono_exponent h2).const_mul t)

include ht in
private theorem noise_mean (hi : Integrable (noise t) unitLaw) :
    ∫ p, noise t p ∂unitLaw = 0 := by
  have ht0 : 0 < t := by linarith [ht.1]
  have ht' : t ∈ Ioo (0:ℝ) 1 := ⟨ht0,ht.2⟩
  have hr : (1:ℝ) ∈ Icc (-1:ℝ) 1 := by constructor <;> norm_num
  have hb := basePole_integrable ht' hr
  have he : (fun p ↦ noise t p + basePole t 1 p) = fun p ↦ -t * leftScore t 1 p := by
    funext p
    simp only [noise,remainder,shift_eq]
    change -locationScore t 1 p/t - basePole t 1 p -
      t*(leftScore t 1 p-locationScore t 1 p / t^2) + _ = _
    field_simp
    ring
  have hj : Integrable (fun p ↦ noise t p + basePole t 1 p) unitLaw := hi.add hb
  rw [he] at hj
  have hL : IntervalIntegrable (leftScore t 1) volume 0 1 := by
    rw [intervalIntegrable_iff_integrableOn_Ioo_of_le zero_le_one]
    change Integrable (leftScore t 1) unitLaw
    simpa only [← mul_assoc,inv_mul_cancel₀ (neg_ne_zero.mpr ht0.ne'),one_mul] using
      hj.const_mul (-t)⁻¹
  have h₀ : Tendsto (shapeFlux t 1) (𝓝[>] 0) (𝓝 0) := by
    have hx : Tendsto (fun x : ℝ ↦ x) (𝓝[>] 0) (𝓝 0) := nhdsWithin_le_nhds
    have h1 := hx.rpow_const (p:=t) (.inr ht0.le)
    have h2 := (tendsto_log_mul_rpow_nhdsGT_zero ht0).div_const t
    have hv := ((tendsto_const_nhds (x:=1/t^2)).add h2).sub (h1.div_const (t^2))
    have hh := hv.mul (left_limit (b:=1) ht.2)
    rw [mul_zero] at hh
    apply hh.congr'
    filter_upwards [Ioo_mem_nhdsGT (show (0:ℝ)<1 from one_pos)] with u hu
    simp only [shapeFlux,fast_velocity ht0 hu,mul_comm (log u)]
  have h₁ : Tendsto (shapeFlux t 1) (𝓝[<] 1) (𝓝 0) := by
    have hv := (velocity_deriv ⟨one_pos,le_rfl⟩ t).continuousAt
    have hd : ContinuousAt (displacement t 1) 1 := by
      unfold displacement
      simp only [sub_self,rpow_zero]
      fun_prop (disch := norm_num)
    unfold shapeFlux
    simpa [velocity,Pi.mul_def] using
      (hv.mul hd).continuousWithinAt (s:=Iio 1) |>.tendsto
  have hz := intervalIntegral.integral_eq_sub_of_hasDerivAt_of_tendsto zero_lt_one
    (fun _ hu ↦ shapeFlux_deriv hu) hL h₀ h₁
  rw [intervalIntegral.integral_of_le zero_le_one,integral_Ioc_eq_integral_Ioo,sub_zero] at hz
  have h := congrArg (fun f ↦ ∫ p, f p ∂unitLaw) he
  dsimp only at h
  rw [integral_add hi hb,basePole_mean_zero ht' hr,add_zero,integral_const_mul] at h
  change ∫ p, leftScore t 1 p ∂unitLaw = 0 at hz
  rwa [hz,mul_zero] at h

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw)

theorem noise_tight (ht : t = 1/2) :
    BoundedInProbability P (scaledSum s (fun p ↦ remainder t 1 p - t * score t 1 p 1) t) := by
  have ht' : t ∈ Ico (1/2:ℝ) 1 := by rw [ht]; constructor <;> norm_num
  have hi : MemLp (noise t) 2 unitLaw := by
    simpa using noise_lp ht' (show (2:ℝ) ∈ Icc (1:ℝ) 2 by constructor <;> norm_num)
      (by rw [ht];norm_num)
  change BoundedInProbability P (scaledSum s (noise t) t)
  rw [show scaledSum s (noise t) t = normalizedScore s (noise t) by
    funext n w
    simp only [scaledSum,normalizedScore,smul_eq_mul,sqrt_eq_rpow,ht,div_eq_inv_mul]]
  exact boundedInProbability_of_limit (centered_clt s (noise_meas _) hi
    (noise_mean ht' (hi.integrable (by norm_num))))

theorem noise_small (ht : t ∈ Ioo (1/2:ℝ) 1) :
    Tendsto (fun i ↦ scaledSum s (fun p ↦ remainder t 1 p - t * score t 1 p 1)
      t i.1 i.2) (highProbability P) (𝓝 0) := by
  have ht0 : 0 < t := by linarith [ht.1]
  have h1 : 1 < 1/t := (lt_div_iff₀ ht0).mpr (by linarith [ht.2])
  have h2 : 1/t < 2 := (div_lt_iff₀ ht0).mpr (by linarith [ht.1])
  have ha : 0 < 2*t-1 := by linarith [ht.1]
  have h3 : 1/t < 1/(2*t-1) := by
    rw [div_lt_div_iff₀ ht0 ha]
    linarith [ht.2]
  obtain ⟨q,hl,hu⟩ := exists_between (lt_min h2 h3)
  obtain ⟨hq,hq'⟩ := lt_min_iff.mp hu
  rw [lt_div_iff₀ ha,mul_comm] at hq'
  have hq0 := one_pos.trans (h1.trans hl)
  have hq1 : q ∈ Icc (1:ℝ) 2 := ⟨(h1.trans hl).le,hq.le⟩
  have ht' : t ∈ Ico (1/2:ℝ) 1 := ⟨ht.1.le,ht.2⟩
  have h := noise_lp ht' hq1 hq'
  have hi := h.integrable (by simpa using ENNReal.ofReal_le_ofReal hq1.1)
  refine moment_small s hq1 (by rwa [mul_comm,← div_lt_iff₀ ht0]) (noise_meas _) hi
    (noise_mean ht' hi) ?_
  simpa only [noise,norm_eq_abs,ENNReal.toReal_ofReal hq0.le] using
    h.integrable_norm_rpow (by positivity) ENNReal.ofReal_ne_top

end Asymptotics.FKMLContact
