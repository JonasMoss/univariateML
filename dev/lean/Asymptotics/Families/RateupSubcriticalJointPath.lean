module

public import Asymptotics.Families.RateupJointContrast
public import Asymptotics.Families.RateupSubcriticalArgmax
import all Asymptotics.Families.RateupSubcriticalArgmax
public import Asymptotics.Families.RateupReportedJoint
import all Asymptotics.Families.CuspFamilyOrthogonality
import all Asymptotics.Families.CuspFamilyExperiment
import all Asymptotics.Families.CuspSubcriticalFDD
import all Asymptotics.Families.GedCuspNuisance
import all Asymptotics.Families.SgedFixedSkewCuspNuisance

set_option linter.style.header false
set_option linter.unusedSectionVars false
public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory Metric
open scoped ENNReal NNReal
namespace Asymptotics.RateupSubcriticalJointPath
open Cusp RateupSubcriticalArgmax
local notation "K" => Metric.closedBall (0:ℝ) 1
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Both signs of the local index vanish at root-n scale at every
observation where the ordinary derivative exists. -/
theorem rootN_shift_pointwise {f : ℝ→ℝ} {θ g v : ℝ} (hf : HasDerivAt f g θ)
    (hv : 0<v) (hv2 : v<1/2) (t : ℝ) :
    Tendsto (fun n : ℕ ↦ sqrt (n:ℝ)*(f (θ+subcriticalStep v n*t)-f θ)) atTop (𝓝 0) := by
  by_cases ht : t=0
  · simp [ht]
  let r (n : ℕ) := subcriticalStep v n*t
  have hr : Tendsto r atTop (𝓝[≠] 0) := by
    apply tendsto_nhdsWithin_iff.mpr
    refine ⟨?_,?_⟩
    · simpa [r] using ((subcriticalStep_tendsto hv).mono_right nhdsWithin_le_nhds).mul_const t
    · filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
      exact mul_ne_zero (subcriticalStep_pos hn).ne' ht
  have hroot : Tendsto (fun n : ℕ ↦ sqrt (n:ℝ)*r n) atTop (𝓝 0) := by
    simpa [r,mul_assoc] using (subcritical_rootN_step_zero hv hv2).mul_const t
  have H : Tendsto (fun x : ℝ ↦ (f (θ+x)-f θ)/x) (𝓝[≠] 0) (𝓝 g) := by
    simpa [smul_eq_mul,div_eq_mul_inv,mul_comm] using hf.tendsto_slope_zero
  have h := (H.comp hr).mul hroot
  rw [mul_zero] at h
  apply h.congr'
  filter_upwards [hr.eventually self_mem_nhdsWithin] with n hn
  have hn' : r n≠0 := hn
  change ((f (θ+r n)-f θ)/r n)*(sqrt (n:ℝ)*r n)=_
  field_simp [hn']
  <;> ring

section GED
open GedSubunit

theorem ged_joint_window {p : Parameter} (hp : p∈domain) (hv : p.2.2<1/2)
    {R : ℝ} (hR : 0<R) (sample : IIDSample P (law p)) :
    ∃ (G : ℕ→Ω→C(K,ℝ)) (Q : ProbabilityMeasure C(K,ℝ)),
      (∀ n w t, G n w t=∑ i ∈ Finset.range n,
        (logDensity (sample.obs i w) (p.1+subcriticalStep p.2.2 n*(R*t),p.2.1,p.2.2)-logDensity (sample.obs i w) p)) ∧
      TendstoInDistribution (fun n w ↦ (G n w,normalizedScore sample (logWidthScore p) n w)) atTop id
        (fun _ ↦ P) ((windowCriterionLaw (2*p.2.2+1) (gedAmplitude p) R (by linarith [hp.2]) Q : Measure C(K,ℝ)).prod
          (gaussianReal 0 p.2.2.toNNReal)) ∧
      (∀ I : Finset K,(Q : Measure C(K,ℝ)).map (fun f : C(K,ℝ) ↦ I.restrict (f:K→ℝ)) =
        RateupGaussianProcess.gaussianMarginal (kernel (2*p.2.2+1) (gedAmplitude p) R) I) := by
  classical
  let := law_isProbabilityMeasure hp
  let ℓ (x t : ℝ) := logDensity x (t,p.2.1,p.2.2)
  obtain ⟨L,hL,hinc⟩ := log_location_increment hp hv
  let B (n : ℕ) := (|subcriticalStep p.2.2 n| *R/p.2.1)^p.2.2
  have hB : Tendsto B atTop (𝓝 0) := by
    have h := ((subcriticalStep_tendsto hp.2).mono_right nhdsWithin_le_nhds).abs.mul_const R
    simpa [B,zero_mul,zero_div,zero_rpow hp.2.ne'] using (h.div_const p.2.1).rpow_const (Or.inr hp.2.le)
  have hb : ∀ᶠ n in atTop, ∀ t : K, ∀ x, |ℓ x (p.1+subcriticalStep p.2.2 n*(R*t))-ℓ x p.1|≤B n := by
    apply Eventually.of_forall
    intro n t x
    have h := contrast_abs_bound hp (by linarith : p.2.2≤1) (p.1+subcriticalStep p.2.2 n*(R*t)) x
    refine h.trans ?_
    rw [show p.1+subcriticalStep p.2.2 n*(R*t)-p.1=subcriticalStep p.2.2 n*(R*t) by ring,
      abs_mul,abs_mul,abs_of_pos hR]
    apply rpow_le_rpow (div_nonneg (mul_nonneg (abs_nonneg _) (mul_nonneg hR.le (abs_nonneg _))) hp.1.le) _ hp.2.le
    apply div_le_div_of_nonneg_right _ hp.1.le
    have ht : |(t:ℝ)|≤1 := by have H : dist (t:ℝ) 0≤1 := t.property; simpa [Real.dist_eq] using H
    rw [← mul_assoc]
    exact mul_le_of_le_one_right (mul_nonneg (abs_nonneg _) hR.le) ht
  obtain ⟨G,Q,hG,hQ,hF⟩ := RateupCompactCusp.ged_compact_location_limit hp hv hR sample
  let W := windowCriterionLaw (2*p.2.2+1) (gedAmplitude p) R (by linarith [hp.2]) Q
  have hQ' : TendstoInDistribution G atTop (fun f : C(K,ℝ) ↦ f+drift (2*p.2.2+1) (gedAmplitude p) R (by linarith [hp.2]))
      (fun _ ↦ P) (Q : Measure C(K,ℝ)) := by
    apply hQ.congr (fun _ ↦ ae_of_all _ fun _ ↦ rfl)
    apply ae_of_all
    intro f
    ext t
    change f t+(-locationSubcriticalCov p (R*t) (R*t)/2)=f t+(-kernel (2*p.2.2+1) (gedAmplitude p) R t t/2)
    rw [ged_kernel_eq]
  have hW : TendstoInDistribution G atTop id (fun _ ↦ P) (W : Measure C(K,ℝ)) := by
    refine ⟨hQ'.forall_aemeasurable,aemeasurable_id,?_⟩
    have he : (⟨(W : Measure C(K,ℝ)).map id,inferInstance⟩ : ProbabilityMeasure C(K,ℝ))=W := by apply Subtype.ext; simp
    rw [he]
    exact hQ'.tendsto
  let D (n : ℕ) (t : K) (x : ℝ) := ℓ x (p.1+subcriticalStep p.2.2 n*(R*t))-ℓ x p.1
  have hD2 (n : ℕ) (t : K) : MemLp (D n t) 2 (law p) := (hinc _ _).1
  obtain ⟨hS,hS0,hSv⟩ := logWidthScore_moments hp
  have hs : Measurable (logWidthScore p) := by
    unfold logWidthScore 
    fun_prop
  have hcross (t : K) : Tendsto (fun n : ℕ ↦ ∫ x,|sqrt (n:ℝ)*D n t x*logWidthScore p x| ∂law p) atTop (𝓝 0) := by
    let Z (n : ℕ) (x : ℝ) := sqrt (n:ℝ)*D n t x
    have hZ (n : ℕ) : MemLp (Z n) 2 (law p) := (hD2 n t).const_mul _
    have hpt : ∀ᵐ x ∂law p, Tendsto (fun n ↦ Z n x) atTop (𝓝 0) := by
      filter_upwards [law_no_atom p] with x hx
      exact rootN_shift_pointwise (location_score_derivative hp hx) hp.2 hv (R*t)
    have hlim : Tendsto (fun n ↦ ∫ x,(Z n x)^2 ∂law p) atTop (𝓝 (locationSubcriticalCov p (R*t) (R*t))) := by
      simp only [Z,mul_pow,sq_sqrt (Nat.cast_nonneg _),integral_const_mul]
      simpa [D,ℓ,pow_two] using location_subcritical_row_covariance hp hv (R*t) (R*t)
    have hnon : 0≤locationSubcriticalCov p (R*t) (R*t) := ge_of_tendsto hlim (Eventually.of_forall fun n ↦ integral_nonneg fun _ ↦ sq_nonneg _)
    exact weak_L2_abs_zero Z _ hZ hS hpt (C:=locationSubcriticalCov p (R*t) (R*t)+1) (by linarith)
      ((hlim.eventually (Iio_mem_nhds (by linarith))).mono fun _ h ↦ h.le)
  refine ⟨G,Q,hG,?_,?_⟩
  · apply RateupJointContrast.joint_contrast_limit sample D
      (fun n t ↦ (measurable_logDensity _).sub (measurable_logDensity _)) hD2
      (fun s t ↦ locationSubcriticalCov p (R*s) (R*t)) (fun s t ↦ location_subcritical_row_covariance hp hv (R*s) (R*t))
      B hB hb
      (fun n t ↦ exp_contrast_normalized (measurable_logDensity p) (integral_density (show (p.1+subcriticalStep p.2.2 n*(R*t),p.2.1,p.2.2)∈domain from hp)))
      (logWidthScore p) hs hS hS0 hp.2.le hSv hcross G W hW hG
  · intro I
    rw [hF I]
    congr 1
    ext s t
    exact ged_kernel_eq p R s t

end GED
section SGED
open SgedSubunit
open SgedKernel (Parameter law logDensity density width loss logDensity_measurable law_null_iff)

theorem sged_joint_window {p : Parameter} (hp : p∈domain) (hv : p.1<1/2)
    {R : ℝ} (hR : 0<R) (sample : IIDSample P (law p)) :
    ∃ (G : ℕ→Ω→C(K,ℝ)) (Q : ProbabilityMeasure C(K,ℝ)),
      (∀ n w t, G n w t=∑ i ∈ Finset.range n,
        (logDensity (sample.obs i w) (p.1,p.2.1+subcriticalStep p.1 n*(R*t),p.2.2.1,p.2.2.2)-logDensity (sample.obs i w) p)) ∧
      TendstoInDistribution (fun n w ↦ (G n w,normalizedScore sample (logMultiplierScore p) n w)) atTop id
        (fun _ ↦ P) ((windowCriterionLaw (2*p.1+1) (sgedAmplitude p) R (by linarith [hp.1]) Q : Measure C(K,ℝ)).prod
          (gaussianReal 0 p.1.toNNReal)) ∧
      (∀ I : Finset K,(Q : Measure C(K,ℝ)).map (fun f : C(K,ℝ) ↦ I.restrict (f:K→ℝ)) =
        RateupGaussianProcess.gaussianMarginal (kernel (2*p.1+1) (sgedAmplitude p) R) I) := by
  classical
  let := probability hp
  let ℓ (x t : ℝ) := logDensity x (p.1,t,p.2.2.1,p.2.2.2)
  obtain ⟨L,hL,hinc⟩ := log_join_increment hp hv
  let B (n : ℕ) := (|subcriticalStep p.1 n| *R/p.2.2.1)^p.1+(|subcriticalStep p.1 n| *R/p.2.2.2)^p.1
  have hB : Tendsto B atTop (𝓝 0) := by
    have h := ((subcriticalStep_tendsto hp.1).mono_right nhdsWithin_le_nhds).abs.mul_const R
    have h₁ := (h.div_const p.2.2.1).rpow_const (Or.inr hp.1.le)
    have h₂ := (h.div_const p.2.2.2).rpow_const (Or.inr hp.1.le)
    simpa [B,zero_mul,zero_div,zero_rpow hp.1.ne'] using h₁.add h₂
  have hb : ∀ᶠ n in atTop, ∀ t : K, ∀ x, |ℓ x (p.2.1+subcriticalStep p.1 n*(R*t))-ℓ x p.2.1|≤B n := by
    apply Eventually.of_forall
    intro n t x
    have h := contrast_bound hp (by linarith : p.1≤1) (p.2.1+subcriticalStep p.1 n*(R*t)) x
    refine h.trans ?_
    unfold shiftBound B
    rw [show p.2.1+subcriticalStep p.1 n*(R*t)-p.2.1=subcriticalStep p.1 n*(R*t) by ring,
      abs_mul,abs_mul,abs_of_pos hR,← mul_assoc]
    have ht : |(t:ℝ)|≤1 := by have H : dist (t:ℝ) 0≤1 := t.property; simpa [Real.dist_eq] using H
    have hle := mul_le_of_le_one_right (mul_nonneg (abs_nonneg (subcriticalStep p.1 n)) hR.le) ht
    apply add_le_add <;> apply rpow_le_rpow <;> try exact hp.1.le
    · exact div_nonneg (by positivity) hp.2.1.le
    · exact div_le_div_of_nonneg_right hle hp.2.1.le
    · exact div_nonneg (by positivity) hp.2.2.le
    · exact div_le_div_of_nonneg_right hle hp.2.2.le
  obtain ⟨G,Q,hG,hQ,hF⟩ := RateupCompactCusp.sged_compact_join_limit hp hv hR sample
  let W := windowCriterionLaw (2*p.1+1) (sgedAmplitude p) R (by linarith [hp.1]) Q
  have hQ' : TendstoInDistribution G atTop (fun f : C(K,ℝ) ↦ f+drift (2*p.1+1) (sgedAmplitude p) R (by linarith [hp.1]))
      (fun _ ↦ P) (Q : Measure C(K,ℝ)) := by
    apply hQ.congr (fun _ ↦ ae_of_all _ fun _ ↦ rfl)
    apply ae_of_all
    intro f
    ext t
    change f t+(-joinSubcriticalCov p (R*t) (R*t)/2)=f t+(-kernel (2*p.1+1) (sgedAmplitude p) R t t/2)
    rw [sged_kernel_eq]
  have hW : TendstoInDistribution G atTop id (fun _ ↦ P) (W : Measure C(K,ℝ)) := by
    refine ⟨hQ'.forall_aemeasurable,aemeasurable_id,?_⟩
    have he : (⟨(W : Measure C(K,ℝ)).map id,inferInstance⟩ : ProbabilityMeasure C(K,ℝ))=W := by apply Subtype.ext; simp
    rw [he]
    exact hQ'.tendsto
  let D (n : ℕ) (t : K) (x : ℝ) := ℓ x (p.2.1+subcriticalStep p.1 n*(R*t))-ℓ x p.2.1
  have hD2 (n : ℕ) (t : K) : MemLp (D n t) 2 (law p) := (hinc _ _).1
  obtain ⟨hS,hS0,hSv⟩ := logMultiplierScore_moments hp
  have hs : Measurable (logMultiplierScore p) := by
    unfold logMultiplierScore loss
    fun_prop
  have hcross (t : K) : Tendsto (fun n : ℕ ↦ ∫ x,|sqrt (n:ℝ)*D n t x*logMultiplierScore p x| ∂law p) atTop (𝓝 0) := by
    let Z (n : ℕ) (x : ℝ) := sqrt (n:ℝ)*D n t x
    have hZ (n : ℕ) : MemLp (Z n) 2 (law p) := (hD2 n t).const_mul _
    have hpt : ∀ᵐ x ∂law p, Tendsto (fun n ↦ Z n x) atTop (𝓝 0) := by
      have hAE : ∀ᵐ x ∂law p,x≠p.2.1 := by
        rw [ae_iff]
        rw [show {x : ℝ | ¬x≠p.2.1}={p.2.1} by ext x; simp]
        exact (law_null_iff p _).mpr (measure_singleton _)
      filter_upwards [hAE] with x hx
      simpa [Z,D,ℓ,shift,shift_self] using rootN_shift_pointwise (join_score_derivative hp x p.2.1 hx) hp.1 hv (R*t)
    have hlim : Tendsto (fun n ↦ ∫ x,(Z n x)^2 ∂law p) atTop (𝓝 (joinSubcriticalCov p (R*t) (R*t))) := by
      simp only [Z,mul_pow,sq_sqrt (Nat.cast_nonneg _),integral_const_mul]
      simpa [D,ℓ,pow_two] using join_subcritical_row_covariance hp hv (R*t) (R*t)
    have hnon : 0≤joinSubcriticalCov p (R*t) (R*t) := ge_of_tendsto hlim (Eventually.of_forall fun n ↦ integral_nonneg fun _ ↦ sq_nonneg _)
    exact weak_L2_abs_zero Z _ hZ hS hpt (C:=joinSubcriticalCov p (R*t) (R*t)+1) (by linarith)
      ((hlim.eventually (Iio_mem_nhds (by linarith))).mono fun _ h ↦ h.le)
  refine ⟨G,Q,hG,?_,?_⟩
  · apply RateupJointContrast.joint_contrast_limit sample D
      (fun n t ↦ (logDensity_measurable _).sub (logDensity_measurable _)) hD2
      (fun s t ↦ joinSubcriticalCov p (R*s) (R*t)) (fun s t ↦ join_subcritical_row_covariance hp hv (R*s) (R*t))
      B hB hb
      (fun n t ↦ exp_contrast_normalized (logDensity_measurable p) (integral_density (show (p.1,p.2.1+subcriticalStep p.1 n*(R*t),p.2.2.1,p.2.2.2)∈domain from hp)))
      (logMultiplierScore p) hs hS hS0 hp.1.le hSv hcross G W hW hG
  · intro I
    rw [hF I]
    congr 1
    ext s t
    exact sged_kernel_eq p R s t

end SGED
end Asymptotics.RateupSubcriticalJointPath
end
