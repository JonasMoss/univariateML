module
public import Asymptotics.Families.Twopiece3StudentTailRatio
import Mathlib.Analysis.SpecialFunctions.ImproperIntegrals
import Mathlib.Analysis.Calculus.ParametricIntegral

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.Twopiece3StudentCDFTail
open SkewStudentNormalCDF Twopiece3StudentMills Twopiece3StudentTailRatio

theorem kernel_continuous_x {s : ℝ} (hs : 0≤s) : Continuous (kernelExt s) := by
  rw [← continuousOn_univ]
  apply kernel_continuousOn.comp (show ContinuousOn (fun x : ℝ ↦ (s,x)) univ by fun_prop)
  intro x _
  exact ⟨by linarith,by linarith [mul_nonneg hs (sq_nonneg x)]⟩

theorem kernelDeriv_continuous_x {s : ℝ} (hs : 0≤s) : Continuous (kernelDeriv s) := by
  rw [← continuousOn_univ]
  apply kernelDeriv_continuousOn.comp (show ContinuousOn (fun x : ℝ ↦ (s,x)) univ by fun_prop)
  intro x _
  exact ⟨by linarith,by linarith [mul_nonneg hs (sq_nonneg x)]⟩

theorem kernel_peak_bound :
    ∃ M≥0,∀ s∈Icc (0:ℝ) (1/16),kernelExt s 0≤M := by
  have hc : ContinuousOn (fun s : ℝ ↦ kernelExt s 0) (Icc 0 (1/16)) := by
    apply kernel_continuousOn.comp (show ContinuousOn (fun s : ℝ ↦ (s,(0:ℝ))) (Icc 0 (1/16)) by fun_prop)
    intro s hs
    exact ⟨by linarith [hs.1],by simp⟩
  obtain ⟨M,hM⟩ := (isCompact_Icc.image_of_continuousOn hc).isBounded.exists_norm_le
  refine ⟨|M|,abs_nonneg M,fun s hs ↦ ?_⟩
  exact (le_abs_self _).trans ((hM _ ⟨s,hs,rfl⟩).trans (le_abs_self M))

/-- Common absolute derivative envelope, integrable over the entire
real line, near the normal face. -/
theorem kernelDeriv_integrable_envelope :
    ∃ C≥0,∀ s∈Icc (0:ℝ) (1/16),∀ x : ℝ,
      |kernelDeriv s x|≤C*(1+x^2)⁻¹ := by
  obtain ⟨K,hK,hscore⟩ := kernel_score_bound
  obtain ⟨M,hM,hpeak⟩ := kernel_peak_bound
  refine ⟨K*M*16^8,by positivity,fun s hs x ↦ ?_⟩
  have h16 : s∈Icc (0:ℝ) 1 := ⟨hs.1,hs.2.trans (by norm_num)⟩
  have htail : kernelExt s x≤kernelExt s 0*16^8/(1+x^2)^8 := by
    have h := kernel_tail_ratio hs (x:=0) (y:=|x|) le_rfl (abs_nonneg x)
    rw [show kernelExt s |x|=kernelExt s x by
      rcases le_or_gt 0 x with h|h
      · rw [abs_of_nonneg h]
      · rw [abs_of_neg h,kernel_even]] at h
    simpa using h
  have h := (hscore s h16 x).trans (mul_le_mul_of_nonneg_left
    (htail.trans (div_le_div_of_nonneg_right (mul_le_mul_of_nonneg_right (hpeak s hs) (by norm_num)) (by positivity)))
    (by positivity : 0≤K*(1+x^2)^3))
  refine h.trans ?_
  have hW : 0<1+x^2 := by positivity
  have hW1 : 1≤1+x^2 := by linarith [sq_nonneg x]
  calc
    _ = K*M*16^8/(1+x^2)^5 := by
      field_simp [hW.ne']
    _ ≤ K*M*16^8/(1+x^2) := div_le_div_of_nonneg_left (by positivity) hW
      (le_self_pow₀ hW1 (by norm_num : (5:ℕ)≠0))
    _ = _ := by ring

/-- Differentiation of the actual CDF tail integral at every positive
inverse df sufficiently close to zero, with an integrable envelope
independent of the data coordinate. -/
theorem cdf_shape_derivative {s : ℝ} (hs : s∈Ioo (0:ℝ) (1/16)) (z : ℝ) :
    HasDerivAt (fun t ↦ ordinaryCDFExt t z)
      (∫ x in Iic z,kernelDeriv s x) s := by
  obtain ⟨C,hC,hbound⟩ := kernelDeriv_integrable_envelope
  let μ := volume.restrict (Iic z)
  have hs' : Ioo (0:ℝ) (1/16)∈𝓝 s := Ioo_mem_nhds hs.1 hs.2
  have hF : ∀ᶠ t in 𝓝 s,AEStronglyMeasurable (kernelExt t) μ := by
    filter_upwards [hs'] with t ht
    exact (kernel_continuous_x ht.1.le).aestronglyMeasurable
  have hI : Integrable (kernelExt s) μ := (kernel_integrable (show s∈Icc (0:ℝ) 1 from ⟨hs.1.le,hs.2.le.trans (by norm_num)⟩)).integrableOn
  have h := hasDerivAt_integral_of_dominated_loc_of_deriv_le (μ:=μ)
    (F:=kernelExt) (F':=kernelDeriv) (bound:=fun x : ℝ ↦ C*(1+x^2)⁻¹) hs' hF hI
    (kernelDeriv_continuous_x hs.1.le).aestronglyMeasurable
    (ae_of_all _ fun x t ht ↦ by rw [Real.norm_eq_abs]; exact hbound t ⟨ht.1.le,ht.2.le⟩ x)
    (integrable_inv_one_add_sq.const_mul C).integrableOn
    (ae_of_all _ fun x t ht ↦ kernel_deriv (by linarith [ht.1]) (by linarith [mul_nonneg ht.1.le (sq_nonneg x)]))
  apply h.2.congr_of_eventuallyEq
  filter_upwards [hs'] with t ht
  exact cdf_integral ⟨ht.1.le,ht.2.le.trans (by norm_num)⟩ z

/-- Relative tail envelope for the derivative, with a translated
integrable weight. The negative CDF tail is the critical case. -/
theorem derivative_negative_tail_bound :
    ∃ C≥0,∀ s∈Icc (0:ℝ) (1/16),∀ z≤(0:ℝ),∀ y≤z,
      |kernelDeriv s y|≤C*(1+z^2)^11*kernelExt s z*(1+(y-z)^2)⁻¹ := by
  obtain ⟨K,hK,hscore⟩ := kernel_score_bound
  refine ⟨K*2^3*16^8,by positivity,fun s hs z hz y hy ↦ ?_⟩
  have hs' : s∈Icc (0:ℝ) 1 := ⟨hs.1,hs.2.trans (by norm_num)⟩
  have htail := kernel_tail_ratio hs (x:= -z) (y:= -y) (neg_nonneg.mpr hz) (neg_le_neg hy)
  rw [kernel_even,kernel_even,show (-z)^2=z^2 by ring,show (-y- -z)^2=(y-z)^2 by ring] at htail
  let W := 1+z^2
  let U := 1+(y-z)^2
  have hW : 0<W := by dsimp [W]; positivity
  have hU : 0<U := by dsimp [U]; positivity
  have hU1 : 1≤U := by dsimp [U]; linarith [sq_nonneg (y-z)]
  have hY : 1+y^2≤2*W*U := by
    dsimp [W,U]
    nlinarith only [sq_nonneg (y-2*z),mul_nonneg (sq_nonneg z) (sq_nonneg (y-z))]
  have hpow := pow_le_pow_left₀ (show 0≤1+y^2 by positivity) hY 3
  change kernelExt s y≤kernelExt s z*(16*W)^8/U^8 at htail
  have h := (hscore s hs' y).trans (mul_le_mul (mul_le_mul_of_nonneg_left hpow hK) htail
    (exp_pos _).le (by positivity : 0≤K*(2*W*U)^3))
  refine h.trans ?_
  change _≤K*2^3*16^8*W^11*kernelExt s z*U⁻¹
  calc
    _ = K*2^3*16^8*W^11*kernelExt s z/U^5 := by
      field_simp [hU.ne']
    _ ≤ K*2^3*16^8*W^11*kernelExt s z/U := div_le_div_of_nonneg_left
      (by positivity [show 0<kernelExt s z from exp_pos _]) hU
      (le_self_pow₀ hU1 (by norm_num : (5:ℕ)≠0))
    _ = _ := by ring

/-- The ordinary inverse-df CDF score has a polynomial observation
envelope on a full one-sided neighborhood of the normal seam. -/
theorem logCDF_shape_score_bound :
    ∃ C≥0,∀ s∈Ioo (0:ℝ) (1/16),∀ z : ℝ,
      |deriv (fun t ↦ log (ordinaryCDFExt t z)) s|≤C*(1+z^2)^12 := by
  obtain ⟨A,hA,hA'⟩ := kernelDeriv_integrable_envelope
  obtain ⟨B,hB,hB'⟩ := derivative_negative_tail_bound
  let I := ∫ y : ℝ,(1+y^2)⁻¹
  have hI : 0≤I := integral_nonneg fun _ ↦ by positivity
  let C := 2*A*I+2*B*I*exp 3
  refine ⟨C,by dsimp [C]; positivity,fun s hs z ↦ ?_⟩
  have hs' : s∈Icc (0:ℝ) (1/16) := ⟨hs.1.le,hs.2.le⟩
  have hs1 : s∈Icc (0:ℝ) 1 := ⟨hs.1.le,hs.2.le.trans (by norm_num)⟩
  obtain ⟨hpos,hmills⟩ := mills_linear hs1 z
  have hd := (cdf_shape_derivative hs z).log hpos.ne'
  rw [hd.deriv,abs_div,abs_of_pos hpos]
  have hi : Integrable (kernelDeriv s) :=
    (integrable_inv_one_add_sq.const_mul A).mono' (kernelDeriv_continuous_x hs.1.le).aestronglyMeasurable
      (ae_of_all _ fun y ↦ by rw [Real.norm_eq_abs]; exact hA' s hs' y)
  let W := 1+z^2
  have hW : 1≤W := by dsimp [W]; linarith [sq_nonneg z]
  have hW0 : 0<W := zero_lt_one.trans_le hW
  by_cases hz : z≤0
  · let D := B*W^11*kernelExt s z
    have hD : 0≤D := by dsimp [D]; positivity [show 0<kernelExt s z from exp_pos _]
    have hInt : Integrable (fun y : ℝ ↦ D*(1+(y-z)^2)⁻¹) :=
      (integrable_inv_one_add_sq.comp_sub_right z).const_mul D
    have hmono : |∫ y in Iic z,kernelDeriv s y|≤D*I := by
      refine (abs_integral_le_integral_abs).trans ?_
      have h := integral_mono_ae hi.abs.integrableOn (hInt.integrableOn (s:=Iic z)) (by
        filter_upwards [ae_restrict_mem measurableSet_Iic] with y hy
        exact hB' s hs' z hz y hy)
      refine h.trans ((setIntegral_mono_set (hInt.integrableOn (s:=univ)) (ae_of_all _ fun _ ↦ by positivity)
        (ae_of_all _ fun _ _ ↦ mem_univ _)).trans_eq ?_)
      rw [setIntegral_univ,integral_const_mul]
      change D*(∫ y : ℝ,(1+(y-z)^2)⁻¹)=D*I
      congr 1
      exact integral_sub_right_eq_self (μ:=volume) (fun y : ℝ ↦ (1+y^2)⁻¹) z
    have h := (div_le_div_of_nonneg_right hmono hpos.le)
    have he : D*I/ordinaryCDFExt s z=(B*W^11*I)*(kernelExt s z/ordinaryCDFExt s z) := by dsimp [D]; ring
    rw [he] at h
    have hm := mul_le_mul_of_nonneg_left hmills (show 0≤B*W^11*I by positivity)
    have hzW : 1+|z|≤2*W := by
      dsimp [W]
      have h : |z|≤1+z^2 := abs_le.mpr ⟨by nlinarith [sq_nonneg (z+1)],by nlinarith [sq_nonneg (z-1)]⟩
      linarith [sq_nonneg z]
    have hh := mul_le_mul_of_nonneg_left hzW (show 0≤B*W^11*I*exp 3 by positivity)
    have hC : 2*B*I*exp 3≤C := le_add_of_nonneg_left (by positivity)
    have hlast := mul_le_mul_of_nonneg_right hC (show 0≤W^12 by positivity)
    change _≤C*W^12
    nlinarith only [h,hm,hh,hlast,show W^12=W^11*W by ring]
  · have hge : 1/2≤ordinaryCDFExt s z := by
      have hzero : ordinaryCDFExt s 0=1/2 := by simp [ordinaryCDFExt]
      rw [← hzero,cdf_integral hs1,cdf_integral hs1]
      exact setIntegral_mono_set (kernel_integrable hs1).integrableOn
        (ae_of_all _ fun _ ↦ (exp_pos _).le)
        (ae_of_all _ fun y hy ↦ hy.trans (le_of_not_ge hz))
    have hInt := integrable_inv_one_add_sq.const_mul A
    have hmono : |∫ y in Iic z,kernelDeriv s y|≤A*I := by
      refine (abs_integral_le_integral_abs).trans ?_
      have h := integral_mono_ae hi.abs.integrableOn (hInt.integrableOn (s:=Iic z))
        (ae_of_all _ fun y ↦ hA' s hs' y)
      refine h.trans ((setIntegral_mono_set (hInt.integrableOn (s:=univ))
        (ae_of_all _ fun _ ↦ by positivity) (ae_of_all _ fun _ _ ↦ mem_univ _)).trans_eq ?_)
      rw [setIntegral_univ,integral_const_mul]
    have h := (div_le_div_of_nonneg_right hmono hpos.le).trans
      (div_le_div_of_nonneg_left (by positivity : 0≤A*I) (by norm_num) hge)
    have hC : 2*A*I≤C := le_add_of_nonneg_right (by positivity)
    have hW12 : 1≤W^12 := one_le_pow₀ hW
    calc
      _ ≤ 2*A*I := h.trans_eq (by ring)
      _ ≤ C := hC
      _ ≤ C*W^12 := le_mul_of_one_le_right (by dsimp [C]; positivity) hW12

#print axioms logCDF_shape_score_bound
end Asymptotics.Twopiece3StudentCDFTail
