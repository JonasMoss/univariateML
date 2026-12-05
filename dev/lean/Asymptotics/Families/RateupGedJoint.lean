module

public import Asymptotics.Families.RateupMixedCLT
public import Asymptotics.Families.RateupGedLinearization
public import Asymptotics.Families.CuspFamilyOrthogonality
import all Asymptotics.Families.CuspCriticalLAN
import all Asymptotics.Families.GedCuspNuisance
import all Asymptotics.Families.CuspFamilyExperiment
import all Asymptotics.Families.CuspFamilyOrthogonality

set_option linter.style.header false
public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal Matrix

namespace Asymptotics.RateupGedJoint
open GedSubunit Cusp

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem critical_joint_score {p : Parameter} (hp : p∈domain) (hv : p.2.2=1/2)
    (sample : IIDSample P (law p)) :
    TendstoInDistribution
      (fun n w ↦ WithLp.toLp 2 ![∑ i ∈ Finset.range n,
        ((logDensity (sample.obs i w) (p.1+criticalStep n,p.2.1,p.2.2)-logDensity (sample.obs i w) p)-
          ∫ x,(logDensity x (p.1+criticalStep n,p.2.1,p.2.2)-logDensity x p) ∂law p),
        normalizedScore sample (logWidthScore p) n w])
      atTop id (fun _ ↦ P)
      (multivariateGaussian (0:EuclideanSpace ℝ (Fin 2)) (Matrix.diagonal ![locationCriticalI p 1,p.2.2])) := by
  let := law_isProbabilityMeasure hp
  let D (n : ℕ) (x : ℝ) := logDensity x (p.1+criticalStep n,p.2.1,p.2.2)-logDensity x p
  let B (n : ℕ) := (|criticalStep n|/p.2.1)^p.2.2
  have hm (n : ℕ) : Measurable (D n) := (measurable_logDensity _).sub (measurable_logDensity _)
  have hb (n : ℕ) (x : ℝ) : |D n x|≤B n := by
    have h := contrast_abs_bound hp (by linarith) (p.1+criticalStep n) x
    simpa [D,B,show p.1+criticalStep n-p.1=criticalStep n by ring] using h
  have h2 (n : ℕ) : MemLp (D n) 2 (law p) :=
    MemLp.of_bound (hm n).aestronglyMeasurable (B n)
      (ae_of_all _ fun x ↦ by simpa only [Real.norm_eq_abs] using hb n x)
  have hstep := criticalStep_tendsto.mono_right nhdsWithin_le_nhds
  have hB : Tendsto B atTop (𝓝 0) := by
    have H := (hstep.abs.div_const p.2.1).rpow_const (p:=p.2.2) (Or.inr hp.2.le)
    simpa [B,zero_rpow hp.2.ne'] using H
  let J := locationCriticalI p 1
  have hJ : 0<J := by
    unfold J locationCriticalI
    have hd : 0<density p p.1 := exp_pos _
    have ha := rpow_pos_of_pos hp.1 (-p.2.2)
    positivity
  have hvar : Tendsto (fun n : ℕ ↦ (n:ℝ)*∫ x,D n x^2 ∂law p) atTop (𝓝 J) := by
    have H := ((location_critical_difference hp hv 1 0).comp criticalStep_tendsto).mul criticalStep_normalization
    have he : (((p.2.1^(-p.2.2))^2+(p.2.1^(-p.2.2))^2)*density p p.1/4*(1-0)^2)*(1/2)=J := by
      unfold J locationCriticalI
      ring
    rw [he] at H
    apply H.congr'
    filter_upwards [Endpoint.criticalRate_atTop.eventually (eventually_gt_atTop 1)] with n hn
    have hs : 0<criticalStep n := inv_pos.mpr (by linarith)
    have hlog : 0<log (1/criticalStep n) := by rw [criticalStep,one_div,inv_inv]; exact log_pos hn
    simp only [Function.comp_apply,mul_one,mul_zero,add_zero]
    unfold D
    field_simp [hs.ne',hlog.ne']
    <;> ring
  have hnorm (n : ℕ) : (∫ x,exp (D n x) ∂law p)=1 := by
    exact Cusp.exp_contrast_normalized (measurable_logDensity p)
      (integral_density (show (p.1+criticalStep n,p.2.1,p.2.2)∈domain from hp))
  have hmean := Cusp.normalized_row_mean hJ.le D h2 hvar B hB
    (Eventually.of_forall hb) (Eventually.of_forall hnorm)
  obtain ⟨hS,hS0,hSv⟩ := logWidthScore_moments hp
  have hs : Measurable (logWidthScore p) := by
    unfold logWidthScore
    fun_prop
  have H := RateupMixedCLT.mixed_raw_clt sample D (logWidthScore p) hm hs h2 hS hS0 hJ.le
    (by linarith : 0≤p.2.2) hvar hmean hSv
    (location_critical_orthogonal hp hv _ hS) (fun ε hε ↦
      (hB.eventually (Iio_mem_nhds hε)).mono fun n hn x ↦ (hb n x).trans hn.le)
  refine H.congr (fun n ↦ ae_of_all _ fun w ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  ext i
  fin_cases i <;> simp [D,normalizedScore,Uniform.scale,smul_eq_mul]

/-- Joint critical cusp limit in the kernel join and power-width coordinates.
The latter is a smooth regular coordinate of the reported scale. -/
theorem critical_joint_mle_power {p : Parameter} (hp : p∈domain) (hv : p.2.2=1/2)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : MaximizesInProbability sample (fun x q ↦ logDensity x (q.1,q.2,p.2.2))
      {q | 0<q.2} m) :
    TendstoInDistribution
      (fun n w ↦ WithLp.toLp 2 ![Endpoint.criticalRate n*((m.estimate n w).1-p.1),
        sqrt (n:ℝ)*((m.estimate n w).2^p.2.2/p.2.1^p.2.2-1)])
      atTop (fun z : EuclideanSpace ℝ (Fin 2) ↦ WithLp.toLp 2 ![z 0/locationCriticalI p 1,z 1])
      (fun _ ↦ P) (multivariateGaussian 0 (Matrix.diagonal ![locationCriticalI p 1,p.2.2])) := by
  let a : EstimatorSequence Ω ℝ := ⟨fun n w ↦ (m.estimate n w).1,fun n ↦ (m.measurable_estimate n).fst⟩
  have ha := RateupGedLinearization.location_critical_mle_linearization hp hv sample a
    (joint_location_maximizes hp sample m hm)
  have hb := RateupGedLinearization.joint_width_power_linearization hp hv.le sample m hm
  let T (z : EuclideanSpace ℝ (Fin 2)) : EuclideanSpace ℝ (Fin 2) :=
    WithLp.toLp 2 ![z 0/locationCriticalI p 1,z 1]
  have hT : Continuous T := by
    apply (PiLp.continuous_toLp 2 (fun _ : Fin 2 ↦ ℝ)).comp
    apply continuous_pi
    intro i
    fin_cases i
    · exact (PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ) 0).div_const _
    · exact PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ) 1
  have H := (critical_joint_score hp hv sample).continuous_comp hT
  apply limit_of_sub_tendstoInMeasure H
  · intro n
    apply (PiLp.continuous_toLp 2 (fun _ : Fin 2 ↦ ℝ)).measurable.comp_aemeasurable
    apply Measurable.aemeasurable
    apply measurable_pi_lambda
    intro i
    fin_cases i
    · exact (((m.measurable_estimate n).fst.sub_const _).const_mul _)
    · have hpow : Measurable (fun x : ℝ ↦ x^p.2.2) := by fun_prop
      exact ((((hpow.comp (m.measurable_estimate n).snd).div_const _).sub_const _).const_mul _)
  · have h := RateupMixedCLT.pair_error_small _ _ ha hb
    convert h using 1
    funext n w
    ext i
    fin_cases i <;> simp [T,a,centeredUnitContrast]

end Asymptotics.RateupGedJoint
end
