module
public import Asymptotics.Families.GB2DoubleParetoLayerDegenerate
import Mathlib.MeasureTheory.Integral.DominatedConvergence
import Mathlib.MeasureTheory.Measure.Haar.NormedSpace

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.LeftGB2DoubleParetoMoment
open GB2DoubleParetoEnvelope GB2DoubleParetoLayerDegenerate

noncomputable def kernel (t : ℝ) := log (1+exp (-|t|))
noncomputable def penalty (A B t : ℝ) := A*max (-t) 0+B*max t 0
noncomputable def profile (A B w : ℝ) (k : ℕ) (t : ℝ) :=
  (kernel t)^k*exp (-w*penalty A B t)

theorem kernel_pos (t : ℝ) : 0<kernel t := by
  unfold kernel
  exact log_pos (by linarith [exp_pos (-|t|)])

theorem kernel_bound (t : ℝ) : kernel t≤exp (-|t|) := (GB2LayerCommon.residual_bounds t).2

theorem kernel_pow_integrable {k : ℕ} (hk : 0<k) : Integrable (fun t ↦ kernel t^k) := by
  have hI := Asymptotics.Burr.integrable_abs_pow_exp 0 (by norm_num : 0<(1:ℝ))
  simp only [pow_zero,one_mul,neg_one_mul] at hI
  apply hI.mono' (by unfold kernel; exact (continuous_const.add (continuous_exp.comp continuous_abs.neg)).log (fun t ↦ (add_pos one_pos (exp_pos (-|t|))).ne') |>.pow k |>.aestronglyMeasurable)
  apply ae_of_all
  intro t
  rw [Real.norm_of_nonneg (pow_nonneg (kernel_pos t).le _)]
  have h := pow_le_pow_left₀ (kernel_pos t).le (kernel_bound t) k
  have h1 : exp (-|t|)≤1 := exp_le_one_iff.mpr (neg_nonpos.mpr (abs_nonneg _))
  exact h.trans (by simpa using pow_le_pow_of_le_one (exp_pos _).le h1 (show 1≤k by omega))

theorem kernel_pow_integral_pos {k : ℕ} (hk : 0<k) : 0<∫ t,kernel t^k := by
  apply (integral_pos_iff_support_of_nonneg (fun t ↦ pow_nonneg (kernel_pos t).le _) (kernel_pow_integrable hk)).mpr
  have h : Function.support (fun t ↦ kernel t^k)=univ := by
    ext t
    simp [Function.mem_support,(pow_pos (kernel_pos t) k).ne']
  rw [h]
  simp

theorem profile_limit {A B : ℝ} (hA : 0<A) (hB : 0<B) {k : ℕ} (hk : 0<k) :
    Tendsto (fun w : ℝ ↦ ∫ t,profile A B w k t) (𝓝[>] 0) (𝓝 (∫ t,kernel t^k)) := by
  have h := tendsto_integral_filter_of_dominated_convergence (l:=𝓝[>] (0:ℝ)) (fun t ↦ kernel t^k)
    (Eventually.of_forall fun w ↦ (show Continuous (profile A B w k) by
      unfold profile kernel penalty
      have h : Continuous (fun t : ℝ ↦ log (1+exp (-|t|))) :=
        (continuous_const.add (continuous_exp.comp continuous_abs.neg)).log (fun t ↦ (add_pos one_pos (exp_pos _)).ne')
      exact (h.pow k).mul (continuous_exp.comp ((show Continuous (penalty A B) by unfold penalty; fun_prop).const_mul (-w)))).aestronglyMeasurable)
    (by
      filter_upwards [self_mem_nhdsWithin] with w hw
      apply ae_of_all
      intro t
      unfold profile
      rw [Real.norm_of_nonneg (by positivity [kernel_pos t])]
      apply mul_le_of_le_one_right (pow_nonneg (kernel_pos t).le _)
      apply exp_le_one_iff.mpr
      have hP : 0≤penalty A B t := by unfold penalty; positivity [le_max_right (-t) 0,le_max_right t 0]
      exact mul_nonpos_of_nonpos_of_nonneg (neg_nonpos.mpr ((show 0<w from hw).le)) hP)
    (kernel_pow_integrable hk)
    (f:=fun t ↦ kernel t^k) (ae_of_all _ fun t ↦ by
      have H : ContinuousAt (fun w : ℝ ↦ profile A B w k t) 0 := by unfold profile; fun_prop
      simpa [profile] using H.tendsto.mono_left (show 𝓝[>] (0:ℝ)≤𝓝 0 from nhdsWithin_le_nhds))
  simpa [profile] using h

theorem density_scaled {A B w : ℝ} (hA : 0<A) (hB : 0<B) (hw : 0<w) (t : ℝ) :
    exp (limitLog A B 0 (w*t))=(A*B/(A+B))*exp (-w*penalty A B t) := by
  unfold limitLog penalty
  rw [zero_sub,sub_zero,show -(w*t)=w*(-t) by ring]
  have hmax (x : ℝ) : max (w*x) 0=w*max x 0 := by
    simpa only [mul_zero] using (mul_max_of_nonneg x 0 hw.le).symm
  rw [hmax,hmax]
  rw [show log (A*B/(A+B))-A*(w*max (-t) 0)-B*(w*max t 0)=
      log (A*B/(A+B))+-w*(A*max (-t) 0+B*max t 0) by ring,
    exp_add,exp_log (by positivity)]

/-- Exact residual moment scaling for a fixed double-Pareto log kink.
The second moment of the true log-likelihood bump is cubic in width. -/
theorem moment_scaling {A B w : ℝ} (hA : 0<A) (hB : 0<B) (hw : 0<w) (k : ℕ) :
    (∫ y,exp (limitLog A B 0 y)*(w*residual 0 w y)^k)=
      w^(k+1)*(A*B/(A+B))*(∫ t,profile A B w k t) := by
  let f (y : ℝ) := exp (limitLog A B 0 y)*(w*residual 0 w y)^k
  have h := Measure.integral_comp_mul_left f w
  rw [abs_of_pos (inv_pos.mpr hw)] at h
  have he (t : ℝ) : f (w*t)=w^k*(A*B/(A+B))*profile A B w k t := by
    unfold f profile GB2DoubleParetoLayerDegenerate.residual kernel
    rw [density_scaled hA hB hw,sub_zero,show w*t/w=t by field_simp [hw.ne']]
    ring
  simp_rw [he,integral_const_mul] at h
  have H := congrArg (fun x : ℝ ↦ w*x) h
  simp only [smul_eq_mul] at H
  rw [← mul_assoc w w⁻¹,mul_inv_cancel₀ hw.ne',one_mul] at H
  rw [← H]
  change _=_
  rw [pow_succ]
  ring

theorem scaled_cubic_moment {A B : ℝ} (hA : 0<A) (hB : 0<B) :
    Tendsto (fun w : ℝ ↦ (∫ y, exp (limitLog A B 0 y)*(w*residual 0 w y)^2)/w^3)
      (𝓝[>] 0) (𝓝 ((A*B/(A+B))*(∫ t,kernel t^2))) := by
  apply ((profile_limit hA hB (by norm_num : 0<2)).const_mul (A*B/(A+B))).congr'
  filter_upwards [self_mem_nhdsWithin] with w hw
  have hw' : 0<w := hw
  rw [moment_scaling hA hB hw']
  field_simp [hw'.ne']

theorem scaled_mean {A B : ℝ} (hA : 0<A) (hB : 0<B) :
    Tendsto (fun w : ℝ ↦ (∫ y, exp (limitLog A B 0 y)*(w*residual 0 w y))/w^2)
      (𝓝[>] 0) (𝓝 ((A*B/(A+B))*(∫ t,kernel t))) := by
  have H := (profile_limit hA hB (by norm_num : 0<1)).const_mul (A*B/(A+B))
  simp only [pow_one] at H
  apply H.congr'
  filter_upwards [self_mem_nhdsWithin] with w hw
  have hw' : 0<w := hw
  have h := moment_scaling hA hB hw' 1
  simp only [pow_one] at h
  rw [h]
  field_simp [hw'.ne']

theorem scaled_cubic_variance {A B : ℝ} (hA : 0<A) (hB : 0<B) :
    Tendsto (fun w : ℝ ↦
      ((∫ y,exp (limitLog A B 0 y)*(w*residual 0 w y)^2)-
        (∫ y,exp (limitLog A B 0 y)*(w*residual 0 w y))^2)/w^3)
      (𝓝[>] 0) (𝓝 ((A*B/(A+B))*(∫ t,kernel t^2))) := by
  have H := (tendsto_id.mono_left (show 𝓝[>] (0:ℝ)≤𝓝 0 from nhdsWithin_le_nhds)).mul
    ((scaled_mean hA hB).pow 2)
  rw [zero_mul] at H
  have h := (scaled_cubic_moment hA hB).sub H
  rw [sub_zero] at h
  apply h.congr'
  filter_upwards [self_mem_nhdsWithin] with w hw
  have hw' : 0<w := hw
  dsimp [id]
  field_simp [hw'.ne']
  congr 1
  apply integral_congr_ae
  exact ae_of_all _ fun t ↦ by ring

#print axioms scaled_cubic_variance
#print axioms scaled_cubic_moment
end Asymptotics.LeftGB2DoubleParetoMoment
