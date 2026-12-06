module
public import Asymptotics.Families.LeftHuberNormalization
import Mathlib.MeasureTheory.Integral.IntervalIntegral.Basic

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.LeftHuberLaplaceConstant
open HuberLaplaceWindow LeftHuberNormalization

theorem weighted_scaled_limit :
    Tendsto (fun a : ℝ ↦ (∫ z in (0:ℝ)..a,(bump a z)^2*exp (-z)/2)/a^3)
      (𝓝[>] 0) (𝓝 (1/40)) := by
  have h := (continuous_exp.continuousAt.tendsto.comp (continuous_neg.continuousAt.tendsto : Tendsto (fun a : ℝ ↦ -a) (𝓝 0) (𝓝 (-0)))).div_const 40
  have h' : Tendsto (fun a : ℝ ↦ exp (-a)/40) (𝓝[>] 0) (𝓝 (1/40)) := by
    simpa [Function.comp_def] using h.mono_left nhdsWithin_le_nhds
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' h' tendsto_const_nhds
  · filter_upwards [self_mem_nhdsWithin] with a ha
    have ha' : 0<a := ha
    have H := (weighted_window_bounds ha').1
    apply (le_div_iff₀ (pow_pos ha' 3)).mpr
    linarith only [H,show exp (-a)/40*a^3=exp (-a)*a^3/40 by ring]
  · filter_upwards [self_mem_nhdsWithin] with a ha
    have ha' : 0<a := ha
    apply (div_le_iff₀ (pow_pos ha' 3)).mpr
    have H := (weighted_window_bounds ha').2
    linarith only [H,show a^3/40=(1/40)*a^3 by ring]

noncomputable def decrement (a z : ℝ) := 1-exp (-bump a z/2)

theorem decrement_bounds {a : ℝ} (ha : 0<a) :
    exp (-a/2)/4*(∫ z in (0:ℝ)..a,(bump a z)^2*exp (-z)/2) ≤
      (∫ z in (0:ℝ)..a,(decrement a z)^2*exp (-z)/2) ∧
    (∫ z in (0:ℝ)..a,(decrement a z)^2*exp (-z)/2) ≤
      (1/4)*(∫ z in (0:ℝ)..a,(bump a z)^2*exp (-z)/2) := by
  let f (z : ℝ) := (bump a z)^2*exp (-z)/2
  let g (z : ℝ) := (decrement a z)^2*exp (-z)/2
  have he (z : ℝ) (hz : z∈uIcc (0:ℝ) a) : bump a z=(a-z)^2/(2*a) := by
    rw [uIcc_of_le ha.le] at hz
    unfold bump
    rw [abs_of_nonneg hz.1,if_pos hz.2]
  have hf : IntervalIntegrable f volume 0 a := by
    have h : Continuous (fun z : ℝ ↦ ((a-z)^2/(2*a))^2*exp (-z)/2) := by fun_prop
    apply (h.intervalIntegrable (μ:=volume) 0 a).congr
    intro z hz
    unfold f
    rw [he z (uIoc_subset_uIcc hz)]
  have hg : IntervalIntegrable g volume 0 a := by
    have h : Continuous (fun z : ℝ ↦ (1-exp (-((a-z)^2/(2*a))/2))^2*exp (-z)/2) := by fun_prop
    apply (h.intervalIntegrable (μ:=volume) 0 a).congr
    intro z hz
    unfold g decrement
    rw [he z (uIoc_subset_uIcc hz)]
  have hpt (z : ℝ) : exp (-a/2)/4*f z≤g z ∧ g z≤(1/4)*f z := by
    have H := laplace_sqrt_bump ha z
    have h0 := bump_nonneg ha z
    have hD : 0≤decrement a z := by unfold decrement; linarith [H.1,mul_nonneg (exp_pos (-a/4)).le h0]
    have hL := pow_le_pow_left₀ (show 0≤exp (-a/4)*bump a z/2 by positivity [h0]) H.1 2
    have hU := pow_le_pow_left₀ hD H.2 2
    have hExp : (exp (-a/4)*bump a z/2)^2=exp (-a/2)/4*(bump a z)^2 := by
      rw [div_pow,mul_pow,← exp_nat_mul]
      norm_num
      rw [show 2*(-a/4)=-a/2 by ring]
      ring
    rw [hExp] at hL
    change exp (-a/2)/4*(bump a z)^2≤(decrement a z)^2 at hL
    unfold f g
    constructor
    · have H := mul_le_mul_of_nonneg_right hL (exp_pos (-z)).le
      linarith only [H]
    · have H := mul_le_mul_of_nonneg_right hU (exp_pos (-z)).le
      nlinarith only [H]
  have h1 := intervalIntegral.integral_mono_on ha.le (hf.const_mul _) hg (fun z _ ↦ (hpt z).1)
  have h2 := intervalIntegral.integral_mono_on ha.le hg (hf.const_mul _) (fun z _ ↦ (hpt z).2)
  rw [intervalIntegral.integral_const_mul] at h1 h2
  exact ⟨h1,h2⟩

/-- The half-window square-root decrement has the exact leading
constant 1/160. The full centered normalization still needs the
rare-window mean correction and actual optimizer transfer. -/
theorem decrement_scaled_limit :
    Tendsto (fun a : ℝ ↦ (∫ z in (0:ℝ)..a,(decrement a z)^2*exp (-z)/2)/a^3)
      (𝓝[>] 0) (𝓝 (1/160)) := by
  have hE : Tendsto (fun a : ℝ ↦ exp (-a/2)/4) (𝓝[>] 0) (𝓝 (1/4)) := by
    have H : Continuous (fun a : ℝ ↦ exp (-a/2)/4) := by fun_prop
    simpa using (H.continuousAt (x:=0)).tendsto.mono_left nhdsWithin_le_nhds
  have hL := hE.mul weighted_scaled_limit
  have hU := weighted_scaled_limit.const_mul (1/4)
  have h1 : (1/4:ℝ)*(1/40)=1/160 := by norm_num
  rw [h1] at hL hU
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' hL hU
  · filter_upwards [self_mem_nhdsWithin] with a ha
    have ha' : 0<a := ha
    have H := (decrement_bounds ha').1
    rw [← mul_div_assoc]
    exact div_le_div_of_nonneg_right H (pow_nonneg ha'.le _)
  · filter_upwards [self_mem_nhdsWithin] with a ha
    have ha' : 0<a := ha
    have H := (decrement_bounds ha').2
    rw [← mul_div_assoc]
    exact div_le_div_of_nonneg_right H (pow_nonneg ha'.le _)

#print axioms decrement_scaled_limit
end Asymptotics.LeftHuberLaplaceConstant
