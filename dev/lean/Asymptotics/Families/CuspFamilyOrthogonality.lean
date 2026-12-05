module

public import Asymptotics.Families.CuspOrthogonality
public import Asymptotics.Families.CuspSubcriticalFDD
import all Asymptotics.Families.CuspFamilyExperiment
import all Asymptotics.Families.CuspSubcriticalFDD

set_option linter.style.header false
public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal


namespace Asymptotics.GedSubunit
open Cusp

theorem location_row_orthogonal {p : Parameter} (hp : p∈domain) (hv : p.2.2≤1)
    (r : ℕ→ℝ) (hr : Tendsto r atTop (𝓝[>] 0))
    (hroot : Tendsto (fun n : ℕ ↦ sqrt (n:ℝ)*r n) atTop (𝓝 0))
    {I : ℝ} (hI : 0≤I)
    (hvar : Tendsto (fun n : ℕ ↦ (n:ℝ)*∫ x,(logDensity x (p.1+r n,p.2.1,p.2.2)-logDensity x p)^2 ∂law p) atTop (𝓝 I))
    (S : ℝ→ℝ) (hS : MemLp S 2 (law p)) :
    Tendsto (fun n : ℕ ↦ ∫ x,|sqrt (n:ℝ)*(logDensity x (p.1+r n,p.2.1,p.2.2)-logDensity x p)*S x| ∂law p)
      atTop (𝓝 0) := by
  let := law_isProbabilityMeasure hp
  let D (n : ℕ) (x : ℝ) := logDensity x (p.1+r n,p.2.1,p.2.2)-logDensity x p
  let B (n : ℕ) := (|r n|/p.2.1)^p.2.2
  have hb (n : ℕ) (x : ℝ) : |D n x|≤B n := by
    have h := contrast_abs_bound hp hv (p.1+r n) x
    simpa [D,B,show p.1+r n-p.1=r n by ring] using h
  have h2 (n : ℕ) : MemLp (D n) 2 (law p) :=
    MemLp.of_bound ((measurable_logDensity _).sub (measurable_logDensity _)).aestronglyMeasurable (B n)
      (ae_of_all _ fun x ↦ by simpa only [Real.norm_eq_abs] using hb n x)
  let Z (n : ℕ) (x : ℝ) := sqrt (n:ℝ)*D n x
  have hZ (n : ℕ) : MemLp (Z n) 2 (law p) := (h2 n).const_mul _
  have hpt : ∀ᵐ x ∂law p, Tendsto (fun n ↦ Z n x) atTop (𝓝 0) := by
    filter_upwards [law_no_atom p] with x hx
    exact rootN_contrast_pointwise (location_score_derivative hp hx) r hr hroot
  have hlim : Tendsto (fun n ↦ ∫ x,(Z n x)^2 ∂law p) atTop (𝓝 I) := by
    simpa [Z,D,mul_pow,sq_sqrt (Nat.cast_nonneg _),integral_const_mul] using hvar
  exact weak_L2_abs_zero Z S hZ hS hpt (C:=I+1) (by linarith)
    ((hlim.eventually (Iio_mem_nhds (by linarith : I<I+1))).mono fun _ h ↦ h.le)

theorem location_subcritical_orthogonal {p : Parameter} (hp : p∈domain) (hv : p.2.2<1/2)
    (S : ℝ→ℝ) (hS : MemLp S 2 (law p)) :
    Tendsto (fun n : ℕ ↦ ∫ x,|sqrt (n:ℝ)*(logDensity x (p.1+subcriticalStep p.2.2 n,p.2.1,p.2.2)-logDensity x p)*S x| ∂law p)
      atTop (𝓝 0) := by
  have H := location_subcritical_row_covariance hp hv 1 1
  have hI : 0<locationSubcriticalCov p 1 1 := by
    unfold locationSubcriticalCov
    simp only [abs_one,one_rpow,sub_self,abs_zero,zero_rpow (by linarith [hp.2] : 2*p.2.2+1≠0),sub_zero]
    have hD : 0<density p p.1 := exp_pos _
    have hC := subcritical_constant_pos (a:=p.2.1^(-p.2.2)) (b:=p.2.1^(-p.2.2)) hp.2 hv (rpow_pos_of_pos hp.1 ( -p.2.2))
    positivity
  apply location_row_orthogonal hp (by linarith) (subcriticalStep p.2.2) (subcriticalStep_tendsto hp.2)
    (subcritical_rootN_step_zero hp.2 hv) hI.le _ S hS
  simpa [pow_two] using H

theorem location_critical_orthogonal {p : Parameter} (hp : p∈domain) (hv : p.2.2=1/2)
    (S : ℝ→ℝ) (hS : MemLp S 2 (law p)) :
    Tendsto (fun n : ℕ ↦ ∫ x,|sqrt (n:ℝ)*(logDensity x (p.1+criticalStep n,p.2.1,p.2.2)-logDensity x p)*S x| ∂law p)
      atTop (𝓝 0) := by
  let J := locationCriticalI p 1
  have hJ : 0<J := by
    unfold J locationCriticalI
    have ha : 0<p.2.1^(-p.2.2) := rpow_pos_of_pos hp.1 _
    have hb : 0<p.2.1^(-p.2.2) := rpow_pos_of_pos hp.1 _
    have h : 0<density p p.1 := exp_pos _
    positivity
  apply location_row_orthogonal hp (by linarith) criticalStep criticalStep_tendsto
    critical_rootN_step_zero hJ.le _ S hS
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
  let U := ∫ x,(logDensity x (p.1+criticalStep n,p.2.1,p.2.2)-logDensity x p)^2 ∂law p
  let T := (criticalStep n)^2*log (1/criticalStep n)
  have hT : T≠0 := mul_ne_zero (pow_ne_zero 2 hs.ne') hlog.ne'
  change U/T*((n:ℝ)*(criticalStep n)^2*log (1/criticalStep n))=(n:ℝ)*U
  rw [mul_assoc (n:ℝ)]
  calc
    _=(n:ℝ)*(U/T*T) := by unfold T; ring
    _=_ := by rw [div_mul_cancel₀ _ hT]


end Asymptotics.GedSubunit

namespace Asymptotics.SgedSubunit
open Cusp
open SgedKernel (Parameter width logDensity density law logDensity_measurable law_null_iff)

theorem join_row_orthogonal {p : Parameter} (hp : p∈domain) (hv : p.1≤1)
    (r : ℕ→ℝ) (hr : Tendsto r atTop (𝓝[>] 0))
    (hroot : Tendsto (fun n : ℕ ↦ sqrt (n:ℝ)*r n) atTop (𝓝 0))
    {I : ℝ} (hI : 0≤I)
    (hvar : Tendsto (fun n : ℕ ↦ (n:ℝ)*∫ x,(logDensity x (p.1,p.2.1+r n,p.2.2.1,p.2.2.2)-logDensity x p)^2 ∂law p) atTop (𝓝 I))
    (S : ℝ→ℝ) (hS : MemLp S 2 (law p)) :
    Tendsto (fun n : ℕ ↦ ∫ x,|sqrt (n:ℝ)*(logDensity x (p.1,p.2.1+r n,p.2.2.1,p.2.2.2)-logDensity x p)*S x| ∂law p)
      atTop (𝓝 0) := by
  let := probability hp
  let D (n : ℕ) (x : ℝ) := logDensity x (p.1,p.2.1+r n,p.2.2.1,p.2.2.2)-logDensity x p
  let B (n : ℕ) := (|r n|/p.2.2.1)^p.1+(|r n|/p.2.2.2)^p.1
  have hb (n : ℕ) (x : ℝ) : |D n x|≤B n := by
    have h := contrast_bound hp hv (p.2.1+r n) x
    simpa [D,B,shift,shiftBound,show p.2.1+r n-p.2.1=r n by ring] using h
  have h2 (n : ℕ) : MemLp (D n) 2 (law p) :=
    MemLp.of_bound ((logDensity_measurable _).sub (logDensity_measurable _)).aestronglyMeasurable (B n)
      (ae_of_all _ fun x ↦ by simpa only [Real.norm_eq_abs] using hb n x)
  let Z (n : ℕ) (x : ℝ) := sqrt (n:ℝ)*D n x
  have hZ (n : ℕ) : MemLp (Z n) 2 (law p) := (h2 n).const_mul _
  have hpt : ∀ᵐ x ∂law p, Tendsto (fun n ↦ Z n x) atTop (𝓝 0) := by
    have hAE : ∀ᵐ x ∂law p,x≠p.2.1 := by
      rw [ae_iff]
      rw [show {x : ℝ | ¬x≠p.2.1}={p.2.1} by ext x; simp]
      exact (law_null_iff p _).mpr (measure_singleton _)
    filter_upwards [hAE] with x hx
    simpa [shift,shift_self] using rootN_contrast_pointwise (join_score_derivative hp x p.2.1 hx) r hr hroot
  have hlim : Tendsto (fun n ↦ ∫ x,(Z n x)^2 ∂law p) atTop (𝓝 I) := by
    simpa [Z,D,mul_pow,sq_sqrt (Nat.cast_nonneg _),integral_const_mul] using hvar
  exact weak_L2_abs_zero Z S hZ hS hpt (C:=I+1) (by linarith)
    ((hlim.eventually (Iio_mem_nhds (by linarith : I<I+1))).mono fun _ h ↦ h.le)

theorem join_subcritical_orthogonal {p : Parameter} (hp : p∈domain) (hv : p.1<1/2)
    (S : ℝ→ℝ) (hS : MemLp S 2 (law p)) :
    Tendsto (fun n : ℕ ↦ ∫ x,|sqrt (n:ℝ)*(logDensity x (p.1,p.2.1+subcriticalStep p.1 n,p.2.2.1,p.2.2.2)-logDensity x p)*S x| ∂law p)
      atTop (𝓝 0) := by
  have H := join_subcritical_row_covariance hp hv 1 1
  have hI : 0<joinSubcriticalCov p 1 1 := by
    unfold joinSubcriticalCov
    simp only [abs_one,one_rpow,sub_self,abs_zero,zero_rpow (by linarith [hp.1] : 2*p.1+1≠0),sub_zero]
    have hD : 0<density p p.2.1 := exp_pos _
    have hC := subcritical_constant_pos (a:=p.2.2.1^(-p.1)) (b:=p.2.2.2^(-p.1)) hp.1 hv (rpow_pos_of_pos hp.2.2 ( -p.1))
    positivity
  apply join_row_orthogonal hp (by linarith) (subcriticalStep p.1) (subcriticalStep_tendsto hp.1)
    (subcritical_rootN_step_zero hp.1 hv) hI.le _ S hS
  simpa [pow_two] using H

theorem join_critical_orthogonal {p : Parameter} (hp : p∈domain) (hv : p.1=1/2)
    (S : ℝ→ℝ) (hS : MemLp S 2 (law p)) :
    Tendsto (fun n : ℕ ↦ ∫ x,|sqrt (n:ℝ)*(logDensity x (p.1,p.2.1+criticalStep n,p.2.2.1,p.2.2.2)-logDensity x p)*S x| ∂law p)
      atTop (𝓝 0) := by
  let J := joinCriticalI p 1
  have hJ : 0<J := by
    unfold J joinCriticalI
    have ha : 0<p.2.2.1^(-p.1) := rpow_pos_of_pos hp.2.1 _
    have hb : 0<p.2.2.2^(-p.1) := rpow_pos_of_pos hp.2.2 _
    have h : 0<density p p.2.1 := exp_pos _
    positivity
  apply join_row_orthogonal hp (by linarith) criticalStep criticalStep_tendsto
    critical_rootN_step_zero hJ.le _ S hS
  have H := ((join_critical_difference hp hv 1 0).comp criticalStep_tendsto).mul criticalStep_normalization
  have he : (((p.2.2.1^(-p.1))^2+(p.2.2.2^(-p.1))^2)*density p p.2.1/4*(1-0)^2)*(1/2)=J := by
    unfold J joinCriticalI
    ring
  rw [he] at H
  apply H.congr'
  filter_upwards [Endpoint.criticalRate_atTop.eventually (eventually_gt_atTop 1)] with n hn
  have hs : 0<criticalStep n := inv_pos.mpr (by linarith)
  have hlog : 0<log (1/criticalStep n) := by rw [criticalStep,one_div,inv_inv]; exact log_pos hn
  simp only [Function.comp_apply,mul_one,mul_zero,add_zero]
  let U := ∫ x,(logDensity x (p.1,p.2.1+criticalStep n,p.2.2.1,p.2.2.2)-logDensity x p)^2 ∂law p
  let T := (criticalStep n)^2*log (1/criticalStep n)
  have hT : T≠0 := mul_ne_zero (pow_ne_zero 2 hs.ne') hlog.ne'
  change U/T*((n:ℝ)*(criticalStep n)^2*log (1/criticalStep n))=(n:ℝ)*U
  rw [mul_assoc (n:ℝ)]
  calc
    _=(n:ℝ)*(U/T*T) := by unfold T; ring
    _=_ := by rw [div_mul_cancel₀ _ hT]


end Asymptotics.SgedSubunit

end
