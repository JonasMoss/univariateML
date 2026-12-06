module
public import Asymptotics.Families.LeftPGWThresholdSelect
import Mathlib.MeasureTheory.Integral.IntegralEqImproper

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.LeftPGWThresholdScore
open PowerLayerExperiment LeftPGWThresholdTruth
noncomputable def score (a d : ℝ) := a⁻¹+d*(1-exp (a*d))
noncomputable def info (a : ℝ) := ∫ d,(score a d)^2 ∂conditionalLaw a

theorem exp_moment (ha : 0<a) (k : ℝ) : Integrable (fun d ↦ exp (k*d)) (conditionalLaw a) := by
  rw [integrable_density ha,integrableOn_Ici_iff_integrableOn_Ioi]
  let C := log a+1+(k/a+2)^2/2
  apply ((integrableOn_exp_mul_Ioi (a:=-a) (neg_neg_of_pos ha) 0).const_mul (exp C)).mono'
    ((continuous_exp.comp (truthLog_continuous a)).mul (continuous_exp.comp (continuous_id.const_mul k))).aestronglyMeasurable
  filter_upwards [ae_restrict_mem measurableSet_Ioi] with d hd
  change ‖exp (truthLog a d)*exp (k*d)‖≤exp C*exp (-a*d)
  rw [Real.norm_of_nonneg (by positivity),← exp_add,← exp_add]
  apply exp_le_exp.mpr
  have H := quadratic_le_exp_of_nonneg (mul_nonneg ha.le hd.le)
  have H' : a*d*(k/a+2)=k*d+2*a*d := by field_simp [ha.ne'] <;> ring
  have H'' := sq_nonneg (a*d-(k/a+2))
  unfold C truthLog
  nlinarith only [H,H',H'',mul_nonneg ha.le (show 0≤d from hd.le)]

theorem score_bound (ha : 0<a) {d : ℝ} (hd : 0≤d) :
    |score a d|≤(2/a)*exp (2*a*d) := by
  have h1 : 1≤exp (a*d) := one_le_exp_iff.mpr (mul_nonneg ha.le hd)
  have hD : d≤exp (a*d)/a := (le_div_iff₀ ha).mpr (by linarith [add_one_le_exp (a*d)])
  have h := mul_le_mul hD (show exp (a*d)-1≤exp (a*d) by linarith) (by linarith) (by positivity)
  have hE : exp (a*d)/a*exp (a*d)=exp (2*a*d)/a := by rw [div_mul_eq_mul_div,← exp_add]; congr 2; ring
  rw [hE] at h
  have h2 : 1≤exp (2*a*d) := one_le_exp_iff.mpr (by positivity)
  unfold score
  rw [abs_le]
  have H : 1/a≤exp (2*a*d)/a := div_le_div_of_nonneg_right h2 ha.le
  constructor <;> nlinarith only [h,h1,hd,H,inv_nonneg.mpr ha.le,div_nonneg (exp_pos (2*a*d)).le ha.le,show a⁻¹=1/a by rw [one_div],show (2/a)*exp (2*a*d)=2*(exp (2*a*d)/a) by ring]

theorem score_memLp (ha : 0<a) : MemLp (score a) 2 (conditionalLaw a) := by
  apply (memLp_two_iff_integrable_sq (show Continuous (score a) by unfold score; fun_prop).aestronglyMeasurable).2
  apply ((exp_moment ha (4*a)).const_mul ((2/a)^2)).mono'
    (show Continuous (fun d ↦ (score a d)^2) by unfold score; fun_prop).aestronglyMeasurable
  filter_upwards [support_ae a] with d hd
  have H := score_bound ha hd
  rw [Real.norm_of_nonneg (sq_nonneg _)]
  have H' : |score a d|^2≤((2/a)*exp (2*a*d))^2 := by gcongr
  rw [sq_abs,mul_pow,← exp_nat_mul] at H'
  norm_num at H'
  exact H'.trans_eq (by congr 2; ring)

theorem density_deriv {a : ℝ} (ha : 0<a) (d : ℝ) :
    HasDerivAt (conditionalDensity a) (a*(1-exp (a*d))*conditionalDensity a d) d := by
  unfold conditionalDensity
  have h := (((((hasDerivAt_id d).const_mul a).add_const 1).sub
      ((hasDerivAt_id d).const_mul a).exp).exp).const_mul a
  convert h using 1 <;> simp only [id_eq,Pi.sub_apply] <;> ring

theorem tail_bound (ha : 0<a) {d : ℝ} (hd : 0≤d) (k : ℝ) :
    exp (k*d)*conditionalDensity a d≤exp (log a+1+(k/a+2)^2/2)*exp (-a*d) := by
  rw [← exp_truthLog ha,← exp_add,← exp_add]
  apply exp_le_exp.mpr
  have H := quadratic_le_exp_of_nonneg (mul_nonneg ha.le hd)
  have H' : a*d*(k/a+2)=k*d+2*a*d := by field_simp [ha.ne'] <;> ring
  have H'' := sq_nonneg (a*d-(k/a+2))
  unfold truthLog
  nlinarith only [H,H',H'',mul_nonneg ha.le hd]

theorem score_centered (ha : 0<a) : (∫ d,score a d ∂conditionalLaw a)=0 := by
  let _ := conditionalLaw_probability ha
  have hd (d : ℝ) : HasDerivAt (fun x ↦ x/a*conditionalDensity a x) (conditionalDensity a d*score a d) d := by
    convert ((hasDerivAt_id d).div_const a).mul (density_deriv ha d) using 1
    · rfl
    unfold score
    simp only [id_eq]
    field_simp [ha.ne']
  have hi := (integrable_density ha (score a)).mp ((score_memLp ha).integrable (by norm_num))
  simp_rw [exp_truthLog ha] at hi
  have ht : Tendsto (fun d ↦ d/a*conditionalDensity a d) atTop (𝓝 0) := by
    have H : Tendsto (fun d : ℝ ↦ (a⁻¹*a⁻¹)*exp (log a+1+(a/a+2)^2/2)*exp (-a*d)) atTop (𝓝 0) := by
      have H := tendsto_exp_atBot.comp (tendsto_id.const_mul_atTop_of_neg (neg_neg_of_pos ha))
      simpa using H.const_mul (a⁻¹*a⁻¹*exp (log a+1+(a/a+2)^2/2))
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds H
    · filter_upwards [eventually_ge_atTop (0:ℝ)] with d hd'
      exact mul_nonneg (div_nonneg hd' ha.le) (conditionalDensity_bound ha _).1.le
    · filter_upwards [eventually_ge_atTop (0:ℝ)] with d hd'
      have hD : d/a≤a⁻¹*a⁻¹*exp (a*d) := by
        have H := add_one_le_exp (a*d)
        field_simp [ha.ne']
        rw [mul_comm d a]
        linarith
      have h := mul_le_mul_of_nonneg_right hD (conditionalDensity_bound ha d).1.le
      have H := mul_le_mul_of_nonneg_left (tail_bound ha hd' a) (show 0≤a⁻¹*a⁻¹ by positivity)
      calc
        _ ≤ a⁻¹*a⁻¹*exp (a*d)*conditionalDensity a d := h
        _ ≤ _ := by nlinarith only [H]
  have I := integral_Ioi_of_hasDerivAt_of_tendsto' (a:=0) (fun d _ ↦ hd d)
    (hi.mono_set Ioi_subset_Ici_self) ht
  rw [integral_density ha]
  simp_rw [exp_truthLog ha]
  rw [integral_Ici_eq_integral_Ioi,I]
  simp

#print axioms score_centered
#print axioms score_memLp


noncomputable def hessCore (a d : ℝ) := d^2*exp (a*d)
theorem hess_integrable (ha : 0<a) : Integrable (hessCore a) (conditionalLaw a) := by
  apply ((exp_moment ha (3*a)).const_mul (a⁻¹^2)).mono'
    (show Continuous (hessCore a) by unfold hessCore; fun_prop).aestronglyMeasurable
  filter_upwards [support_ae a] with d hd
  have hD : d≤a⁻¹*exp (a*d) := by
    rw [← div_eq_inv_mul]
    apply (le_div_iff₀ ha).2
    linarith [add_one_le_exp (a*d)]
  have H : d^2≤(a⁻¹*exp (a*d))^2 := by gcongr
  have h := mul_le_mul_of_nonneg_right H (exp_pos (a*d)).le
  unfold hessCore
  rw [Real.norm_of_nonneg (by positivity)]
  apply h.trans_eq
  rw [mul_pow,mul_assoc,← exp_nat_mul,← exp_add]
  congr 2
  norm_num
  ring

theorem info_identity (ha : 0<a) :
    info a = a⁻¹^2+∫ d,hessCore a d ∂conditionalLaw a := by
  let _ := conditionalLaw_probability ha
  let S (d : ℝ) := (score a d)^2+score a d/a-a⁻¹^2-hessCore a d
  have hder (d : ℝ) : HasDerivAt (fun d ↦ d/a*conditionalDensity a d*score a d)
      (conditionalDensity a d*S d) d := by
    have h1 := ((hasDerivAt_id d).div_const a).mul (density_deriv ha d)
    have h2 : HasDerivAt (score a) (1-exp (a*d)-a*d*exp (a*d)) d := by
      unfold score
      have h := ((hasDerivAt_id d).mul (((hasDerivAt_id d).const_mul a).exp.const_sub 1)).const_add a⁻¹
      convert h using 1
      · funext u; simp
      · simp; ring
    convert h1.mul h2 using 1
    · rfl
    · unfold S hessCore score
      simp only [id_eq,Pi.mul_apply]
      field_simp [ha.ne']
      ring
  have i1 := (memLp_two_iff_integrable_sq (show Continuous (score a) by unfold score; fun_prop).aestronglyMeasurable).1 (score_memLp ha)
  have i2 := (score_memLp ha).integrable (by norm_num)
  have iS : Integrable S (conditionalLaw a) := ((i1.add (i2.div_const a)).sub (integrable_const _)).sub (hess_integrable ha)
  have hI := (integrable_density ha S).1 iS
  simp_rw [exp_truthLog ha] at hI
  have ht : Tendsto (fun d ↦ d/a*conditionalDensity a d*score a d) atTop (𝓝 0) := by
    let C := (a⁻¹*a⁻¹)*(2/a)*exp (log a+1+(3*a/a+2)^2/2)
    have hL : Tendsto (fun d : ℝ ↦ C*exp (-a*d)) atTop (𝓝 0) := by
      have H := tendsto_exp_atBot.comp (tendsto_id.const_mul_atTop_of_neg (neg_neg_of_pos ha))
      simpa using H.const_mul C
    apply tendsto_zero_iff_norm_tendsto_zero.mpr
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hL (Eventually.of_forall fun _ ↦ norm_nonneg _)
    filter_upwards [eventually_ge_atTop (0:ℝ)] with d hd
    rw [Real.norm_eq_abs,abs_mul,abs_of_nonneg (mul_nonneg (div_nonneg hd ha.le) (conditionalDensity_bound ha d).1.le)]
    have hD : d/a≤a⁻¹*a⁻¹*exp (a*d) := by
      have H := add_one_le_exp (a*d)
      field_simp [ha.ne']
      rw [mul_comm d a]
      linarith
    have h := mul_le_mul (mul_le_mul_of_nonneg_right hD (conditionalDensity_bound ha d).1.le)
      (score_bound ha hd) (abs_nonneg _) (mul_nonneg (by positivity : 0≤a⁻¹*a⁻¹*exp (a*d)) (conditionalDensity_bound ha d).1.le)
    apply h.trans
    have H := tail_bound ha hd (3*a)
    have H' := mul_le_mul_of_nonneg_left H (show 0≤a⁻¹*a⁻¹*(2/a) by positivity)
    unfold C
    rw [show exp (3*a*d)=exp (a*d)*exp (2*a*d) by rw [← exp_add]; congr 1; ring] at H'
    nlinarith only [H']
  have H := integral_Ioi_of_hasDerivAt_of_tendsto' (a:=0) (fun d _ ↦ hder d)
    (hI.mono_set Ioi_subset_Ici_self) ht
  have hzero : (∫ d,S d ∂conditionalLaw a)=0 := by
    rw [integral_density ha]
    simp_rw [exp_truthLog ha]
    rw [integral_Ici_eq_integral_Ioi,H]
    simp
  have he1 := integral_sub ((i1.add (i2.div_const a)).sub (integrable_const (a⁻¹^2))) (hess_integrable ha)
  have he2 := integral_sub (i1.add (i2.div_const a)) (integrable_const (a⁻¹^2))
  have he3 := integral_add i1 (i2.div_const a)
  change (∫ d, (score a d)^2+score a d/a-a⁻¹^2-hessCore a d ∂conditionalLaw a)=0 at hzero
  simp only [Pi.add_apply,Pi.sub_apply] at he1 he2 he3
  rw [he1,he2,he3,integral_div,score_centered ha,zero_div,add_zero,integral_const,probReal_univ,one_smul] at hzero
  unfold info
  linarith

#print axioms info_identity
end Asymptotics.LeftPGWThresholdScore
