module
public import Asymptotics.Families.LeftPGWThresholdHazard
public import Asymptotics.Families.PowerLayerContactClearance
public import Asymptotics.Families.LeftInvBurrWidth
import all UnivariateML.Family.PGWEnvelope

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.LeftPGWThresholdDrift
open PowerLayerExperiment LeftPGWThresholdTruth LeftPGWThresholdHazard LeftPGWThresholdLarge WeibullClan
open PowerLayerContactClearance
open UnivariateML.PGWEnvelope (loss softplus logistic logistic_pos logistic_le_one)
open Twopiece4GedProfilePath
local notation "sp" => GB2LayerCommon.softplus
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {a : ℝ}

theorem exp_integrable (ha : 0<a) : Integrable (fun d ↦ exp (2*a*d)) (conditionalLaw a) := by
  let _ := conditionalLaw_probability ha
  let _ := isProbabilityMeasure_expMeasure ha
  let h : HasLaw (hazard a) (expMeasure a) (conditionalLaw a) :=
    ⟨(hazard_cont a).measurable.aemeasurable,hazard_law ha⟩
  have h1 : Integrable (fun x : ℝ ↦ x) (expMeasure a) := by simpa using TauCeti.Probability.integrable_pow_expMeasure ha 1
  have h2 : Integrable (fun x : ℝ ↦ x^2) (expMeasure a) := TauCeti.Probability.integrable_pow_expMeasure ha 2
  have hi : Integrable (fun x : ℝ ↦ (1+a*x)^2) (expMeasure a) := by
    have H := ((integrable_const (1:ℝ)).add (h1.const_mul (2*a))).add (h2.const_mul (a^2))
    exact H.congr (ae_of_all _ fun x ↦ by change 1+2*a*x+a^2*x^2=(1+a*x)^2; ring)
  have H := h.integrable_comp hi
  apply H.congr
  apply ae_of_all
  intro d
  change (1+a*hazard a d)^2=exp (2*a*d)
  unfold hazard
  rw [show 1+a*((exp (a*d)-1)/a)=exp (a*d) by field_simp [ha.ne']; ring,← exp_nat_mul]
  norm_num
  ring

theorem hazard_mean (ha : 0<a) : (∫ d,exp (a*d)-1 ∂conditionalLaw a)=1 := by
  let h : HasLaw (hazard a) (expMeasure a) (conditionalLaw a) :=
    ⟨(hazard_cont a).measurable.aemeasurable,hazard_law ha⟩
  have hi : Integrable (fun x : ℝ ↦ x) (expMeasure a) := by simpa using TauCeti.Probability.integrable_pow_expMeasure ha 1
  have H := h.integral_comp hi.aestronglyMeasurable
  have he : (fun d ↦ exp (a*d)-1)=fun d ↦ a*hazard a d := by
    funext d
    unfold hazard
    field_simp [ha.ne']
  change (∫ d, hazard a d ∂conditionalLaw a)=_ at H
  rw [he,integral_const_mul,H,TauCeti.Probability.integral_id_expMeasure ha,mul_inv_cancel₀ ha.ne']

theorem drift_limit (ha : 0<a) :
    Tendsto (fun k : ℝ ↦ k*(∫ d,exp (k*d)-1 ∂conditionalLaw a)) (𝓝 a) (𝓝 a) := by
  let _ := conditionalLaw_probability ha
  have H : Tendsto (fun k : ℝ ↦ ∫ d,exp (k*d)-1 ∂conditionalLaw a) (𝓝 a) (𝓝 1) := by
    conv_rhs => rw [← hazard_mean ha]
    apply tendsto_integral_filter_of_dominated_convergence (fun d ↦ exp (2*a*d)+1)
    · exact Eventually.of_forall fun k ↦ (show Continuous (fun d ↦ exp (k*d)-1) by fun_prop).aestronglyMeasurable
    · filter_upwards [Iio_mem_nhds (show a<2*a by linarith)] with k hk
      filter_upwards [support_ae a] with d hd
      rw [Real.norm_eq_abs]
      have hE := exp_le_exp.mpr (mul_le_mul_of_nonneg_right hk.le hd)
      rw [abs_le]
      constructor <;> linarith [exp_pos (k*d),exp_pos (2*a*d)]
    · exact (exp_integrable ha).add (integrable_const _)
    · exact ae_of_all _ fun d ↦ (show Continuous (fun k ↦ exp (k*d)-1) by fun_prop).continuousAt.tendsto
  simpa using tendsto_id.mul H

theorem drift_event (ha : 0<a) (s : IIDSample P (conditionalLaw a)) {e : ℝ} (he : 0<e) :
    ∃ δ>0, ∃ J : ℕ→Set Ω,Tendsto (fun n ↦ P (J n)ᶜ) atTop (𝓝 0) ∧
      ∀ n w,(hn : 0<n) → w∈J n → (∀ i : Fin n,0≤s.obs i w) ∧
        ∀ k>0,k≤a+δ →
          k*(∑ i : Fin n,(exp (k*(s.obs i w-first hn (fun j : Fin n ↦ s.obs j w)))-1))≤(n:ℝ)*a*(1+e) := by
  let _ := conditionalLaw_probability ha
  have hnear := (drift_limit ha).eventually (Iio_mem_nhds (show a<a*(1+e) by nlinarith [mul_pos ha he]))
  obtain ⟨r,hr,hR⟩ := Metric.mem_nhds_iff.mp hnear
  let δ := min (a/2) (r/2)
  have hδ : 0<δ := lt_min (half_pos ha) (half_pos hr)
  let k₀ := a+δ
  have hk₀ : 0<k₀ := add_pos ha hδ
  have hk₂ : k₀≤2*a := by dsimp [k₀,δ]; linarith [min_le_left (a/2) (r/2)]
  have hmean : k₀*(∫ d,exp (k₀*d)-1 ∂conditionalLaw a)<a*(1+e) := by
    apply hR
    rw [Metric.mem_ball,Real.dist_eq,show k₀-a=δ by unfold k₀; ring,abs_of_pos hδ]
    exact (min_le_right _ _).trans_lt (by linarith)
  let f (d : ℝ) := exp (k₀*d)-1
  have hfm : Measurable f := by unfold f; fun_prop
  have hfi : Integrable f (conditionalLaw a) := by
    apply ((exp_integrable ha).add (integrable_const 1)).mono' hfm.aestronglyMeasurable
    filter_upwards [support_ae a] with d hd
    rw [Real.norm_eq_abs]
    change |exp (k₀*d)-1|≤exp (2*a*d)+1
    rw [abs_le]
    constructor <;> linarith [exp_pos (k₀*d),exp_pos (2*a*d),exp_le_exp.mpr (mul_le_mul_of_nonneg_right hk₂ hd)]
  let E (n : ℕ) : Set Ω := {w | k₀*empiricalMean s f n w≤a*(1+e)}
  have hE : Tendsto (fun n ↦ P (E n)ᶜ) atTop (𝓝 0) := by
    apply nullEvent_failure
    · intro n
      exact nullMeasurableSet_le
        ((Finset.aemeasurable_fun_sum _ fun i _ ↦ hfm.comp_aemeasurable (s.law i).aemeasurable).const_smul ((n:ℝ)⁻¹) |>.const_mul k₀) aemeasurable_const
    · filter_upwards [s.empiricalMean_tendsto_ae hfm hfi] with w hw
      exact ((hw.const_mul k₀).eventually (Iio_mem_nhds hmean)).mono fun n h ↦ h.le
  let S : Set Ω := {w | ∀ i : ℕ,0≤s.obs i w}
  have hS : P Sᶜ=0 := by
    apply mem_ae_iff.mp
    apply ae_all_iff.mpr
    intro i
    exact (s.law i).ae_iff (by fun_prop : Measurable (fun d : ℝ ↦ 0≤d)) |>.mpr (support_ae a)
  refine ⟨δ,hδ,fun n ↦ E n∩S,GenGammaFreePowerConfine.failure_inter hE (by simp [hS]),?_⟩
  intro n w hn hw
  have hy (i : Fin n) : 0≤s.obs i w := hw.2 i
  refine ⟨hy,?_⟩
  intro k hk hK
  let M := first hn (fun i : Fin n ↦ s.obs i w)
  have hm : 0≤M := by obtain ⟨i,hi⟩ := first_witness hn (fun i : Fin n ↦ s.obs i w); unfold M; rw [hi]; exact hy i
  have hpoint (i : Fin n) : k*(exp (k*(s.obs i w-M))-1)≤k₀*f (s.obs i w) := by
    have hd := sub_nonneg.mpr (first_le hn (fun i : Fin n ↦ s.obs i w) i)
    have H := mul_le_mul hK (show s.obs i w-M≤s.obs i w by linarith) hd hk₀.le
    apply mul_le_mul hK (sub_le_sub_right (exp_le_exp.mpr H) _) (sub_nonneg.mpr (one_le_exp_iff.mpr (mul_nonneg hk.le hd))) hk₀.le
  have H := Finset.sum_le_sum (s:=Finset.univ) (fun i _ ↦ hpoint i)
  simp only [← Finset.mul_sum] at H
  have hh : k₀*empiricalMean s f n w≤a*(1+e) := hw.1
  unfold empiricalMean at hh
  rw [← Fin.sum_univ_eq_sum_range,smul_eq_mul,← mul_assoc,mul_comm k₀ _,mul_assoc,← div_eq_inv_mul] at hh
  have H' := (div_le_iff₀ (Nat.cast_pos.mpr hn)).mp hh
  nlinarith only [H,H']

#print axioms drift_event
end Asymptotics.LeftPGWThresholdDrift
