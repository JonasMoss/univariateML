module
public import Asymptotics.Families.Twopiece3StudentCDFTail
import all UnivariateML.Family.StudentSkew
import Mathlib.Analysis.Calculus.Deriv.MeanValue

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.Twopiece3StudentPartials
open SkewStudentNormalCDF Twopiece3StudentMills Twopiece3StudentTailRatio Twopiece3StudentCDFTail

noncomputable def kernelLog (s z : ℝ) := log (kernelExt s z)
noncomputable def cdfLog (s z : ℝ) := log (ordinaryCDFExt s z)

theorem kernelLog_deriv_shape {s : ℝ} (hs : 0≤s) (z : ℝ) :
    HasDerivAt (fun t ↦ kernelLog t z) (kernelDeriv s z/kernelExt s z) s :=
  (kernel_deriv (by linarith) (by linarith [mul_nonneg hs (sq_nonneg z)])).log (exp_pos _).ne'

theorem kernelLog_deriv_obs {s : ℝ} (hs : 0≤s) (z : ℝ) :
    HasDerivAt (kernelLog s) (-(1+s)*z/(1+s*z^2)) z := by
  rcases hs.eq_or_lt with h|h
  · rw [← h]
    have hd := (hasDerivAt_const z (-(log (2*π)/2))).sub (((hasDerivAt_id z).pow 2).div_const 2)
    convert hd using 1
    · funext x; exact log_kernel_zero x
    · simp
  · have hd := ((hasDerivAt_const z (1:ℝ)).add (((hasDerivAt_id z).pow 2).const_mul s)).log
      (by positivity : 1+s*z^2≠0)
    have h' := (hasDerivAt_const z (-(log (2*π)/2)+Binet.tRatioExt s)).sub
      (hd.const_mul ((1+s)/(2*s)))
    convert h' using 1
    · funext x; exact log_kernel_formula h x
    · simp only [Pi.add_apply,Pi.pow_apply,id_eq,Nat.cast_ofNat]
      
      field_simp [h.ne',show 1+s*z^2≠0 by positivity]
      ring

theorem cdfLog_deriv_obs {s : ℝ} (hs : s∈Icc (0:ℝ) 1) (z : ℝ) :
    HasDerivAt (cdfLog s) (kernelExt s z/ordinaryCDFExt s z) z := by
  have hpos := (mills_linear hs z).1
  have hd : HasDerivAt (ordinaryCDFExt s) (kernelExt s z) z := by
    rcases hs.1.eq_or_lt with h|h
    · rw [← h,kernel_zero]
      rw [show ordinaryCDFExt 0=UnivariateML.SkewLSGaussian.Φ from funext ordinaryCDFExt_zero]
      exact UnivariateML.SkewLSGaussian.cdf_hasDerivAt z
    · rw [show ordinaryCDFExt s=UnivariateML.StudentSkew.studentCDF s⁻¹ from funext (ordinaryCDFExt_interior h hs.2),
        kernelExt_eq h hs.2]
      simpa [SkewStudentCDF.density_mass (inv_pos.mpr h)] using UnivariateML.StudentSkew.cdf_hasDerivAt (inv_pos.mpr h) z
  exact hd.log hpos.ne'

theorem cdfLog_shape_bound_closed :
    ∃ C≥0,∀ s∈Icc (0:ℝ) (1/32),∀ z,
      |deriv (fun t ↦ cdfLog t z) s|≤C*(1+z^2)^12 := by
  obtain ⟨A,hA,hA'⟩ := logCDF_shape_score_bound
  let C := A+exp 3
  refine ⟨C,by dsimp [C]; positivity,fun s hs z ↦ ?_⟩
  have hW : 1≤1+z^2 := by linarith [sq_nonneg z]
  have hW0 : 0<1+z^2 := by positivity
  rcases hs.1.eq_or_lt with h|h
  · rw [← h]
    have hpos : 0<ordinaryCDFExt 0 z := (mills_linear (by norm_num) z).1
    have hd := (ordinaryCDFExt_derivative z).log hpos.ne'
    rw [show (fun t ↦ cdfLog t z)=(fun t ↦ log (ordinaryCDFExt t z)) by rfl,hd.deriv,
      abs_div,abs_of_pos hpos,abs_div,abs_of_pos (by norm_num : (0:ℝ)<4),abs_mul,abs_neg]
    have hφ : 0<UnivariateML.SkewLSGaussian.φ z := UnivariateML.SkewLSGaussian.phi_pos z
    rw [abs_of_pos hφ]
    have hm := (mills_linear (s:=0) (by norm_num) z).2
    rw [kernel_zero] at hm
    have hz : |z|≤1+z^2 := abs_le.mpr ⟨by nlinarith [sq_nonneg (z+1)],by nlinarith [sq_nonneg (z-1)]⟩
    have hpoly : |z^3+z|≤(1+z^2)^2 := by
      rw [show z^3+z=z*(1+z^2) by ring,abs_mul,abs_of_pos hW0]
      simpa [pow_two] using mul_le_mul_of_nonneg_right hz hW0.le
    have hM : 1+|z|≤2*(1+z^2) := by linarith [sq_nonneg z]
    have hh := mul_le_mul hm hpoly (abs_nonneg _) (by positivity : 0≤exp 3*(1+|z|))
    have hh' := mul_le_mul_of_nonneg_right (mul_le_mul_of_nonneg_left hM (exp_pos 3).le)
      (by positivity : 0≤(1+z^2)^2)
    have hsep : (UnivariateML.SkewLSGaussian.φ z*|z^3+z|/4)/ordinaryCDFExt 0 z=
        (UnivariateML.SkewLSGaussian.φ z/ordinaryCDFExt 0 z)*|z^3+z|/4 := by ring
    rw [hsep]
    have hpow : (1+z^2)^3≤(1+z^2)^12 := pow_le_pow_right₀ hW (by norm_num)
    have hp := mul_le_mul_of_nonneg_left hpow (exp_pos 3).le
    have hC := mul_le_mul_of_nonneg_right (show exp 3≤C from le_add_of_nonneg_left hA)
      (by positivity : 0≤(1+z^2)^12)
    nlinarith only [hh,hh',hp,hC,show 0≤exp 3*(1+z^2)^3 by positivity]
  · have hh := hA' s ⟨h,hs.2.trans_lt (by norm_num)⟩ z
    exact hh.trans (mul_le_mul_of_nonneg_right (le_add_of_nonneg_right (exp_pos 3).le) (by positivity))

/-- Uniform scalar Lipschitz bounds in reciprocal df for the ordinary
log kernel and log CDF, including the exact Gaussian seam. -/
theorem shape_lipschitz :
    ∃ C≥0,∀ s∈Icc (0:ℝ) (1/32),∀ t∈Icc (0:ℝ) (1/32),∀ z,
      |kernelLog s z-kernelLog t z|≤C*(1+z^2)^12*|s-t| ∧
      |cdfLog s z-cdfLog t z|≤C*(1+z^2)^12*|s-t| := by
  obtain ⟨A,hA,hA'⟩ := kernel_score_bound
  obtain ⟨B,hB,hB'⟩ := cdfLog_shape_bound_closed
  let C := max A B
  refine ⟨C,hA.trans (le_max_left _ _),fun s hs t ht z ↦ ?_⟩
  have hW : 1≤1+z^2 := by linarith [sq_nonneg z]
  have hC : 0≤C := hA.trans (le_max_left _ _)
  have hdK (q : ℝ) (hq : q∈Icc (0:ℝ) (1/32)) :
      HasDerivAt (fun q ↦ kernelLog q z) (kernelDeriv q z/kernelExt q z) q :=
    kernelLog_deriv_shape hq.1 z
  have hKd (q : ℝ) (hq : q∈Icc (0:ℝ) (1/32)) :
      ‖kernelDeriv q z/kernelExt q z‖≤C*(1+z^2)^12 := by
    rw [Real.norm_eq_abs,abs_div,abs_of_pos (show 0<kernelExt q z from exp_pos _)]
    apply (div_le_iff₀ (show 0<kernelExt q z from exp_pos _)).2
    refine (hA' q ⟨hq.1,hq.2.trans (by norm_num)⟩ z).trans ?_
    exact mul_le_mul_of_nonneg_right
      (mul_le_mul (le_max_left A B) (pow_le_pow_right₀ hW (by norm_num))
        (by positivity) hC) (exp_pos _).le
  have hD (q : ℝ) (hq : q∈Icc (0:ℝ) (1/32)) :
      HasDerivAt (fun q ↦ cdfLog q z) (deriv (fun q ↦ cdfLog q z) q) q := by
    rcases hq.1.eq_or_lt with h|h
    · subst q
      exact ((ordinaryCDFExt_derivative z).log (mills_linear (by norm_num) z).1.ne').differentiableAt.hasDerivAt
    · exact ((cdf_shape_derivative ⟨h,hq.2.trans_lt (by norm_num)⟩ z).log
        (mills_linear ⟨hq.1,hq.2.trans (by norm_num)⟩ z).1.ne').differentiableAt.hasDerivAt
  have hCd (q : ℝ) (hq : q∈Icc (0:ℝ) (1/32)) :
      ‖deriv (fun q ↦ cdfLog q z) q‖≤C*(1+z^2)^12 := by
    rw [Real.norm_eq_abs]
    exact (hB' q hq z).trans (mul_le_mul_of_nonneg_right (le_max_right _ _) (by positivity))
  constructor
  · have h := (convex_Icc (0:ℝ) (1/32)).norm_image_sub_le_of_norm_hasDerivWithin_le
      (fun q hq ↦ (hdK q hq).hasDerivWithinAt) hKd ht hs
    simpa only [Real.norm_eq_abs] using h
  · have h := (convex_Icc (0:ℝ) (1/32)).norm_image_sub_le_of_norm_hasDerivWithin_le
      (fun q hq ↦ (hD q hq).hasDerivWithinAt) hCd ht hs
    simpa only [Real.norm_eq_abs] using h

/-- Both spatial log scores have a common linear observation bound on
the closed reciprocal-shape interval. -/
theorem observation_lipschitz {s Z : ℝ} (hs : s∈Icc (0:ℝ) 1) (hZ : 0≤Z)
    {x y : ℝ} (hx : |x|≤Z) (hy : |y|≤Z) :
    |kernelLog s x-kernelLog s y|≤2*Z*|x-y| ∧
    |cdfLog s x-cdfLog s y|≤exp 3*(1+Z)*|x-y| := by
  have hs0 : 0≤s := hs.1
  have hx' := abs_le.mp hx
  have hy' := abs_le.mp hy
  constructor
  · have h := (convex_Icc (-Z) Z).norm_image_sub_le_of_norm_hasDerivWithin_le
      (fun z hz ↦ (kernelLog_deriv_obs hs.1 z).hasDerivWithinAt)
      (fun z hz ↦ by
        rw [Real.norm_eq_abs,abs_div,abs_mul,abs_of_nonpos (by linarith [hs.1] : -(1+s)≤0),
          neg_neg,abs_of_nonneg (by positivity : 0≤1+s*z^2)]
        have h := (div_le_iff₀ (show 0<1+s*z^2 by positivity)).2
          (show (1+s)*|z|≤(2*Z)*(1+s*z^2) by
            have h1 := mul_le_mul (show 1+s≤2 by linarith [hs.2]) (abs_le.mpr hz)
              (abs_nonneg _) (by norm_num : (0:ℝ)≤2)
            nlinarith only [h1,mul_nonneg (show 0≤2*Z by positivity) (mul_nonneg hs.1 (sq_nonneg z))])
        exact h)
      hy' hx'
    simpa only [Real.norm_eq_abs] using h
  · have h := (convex_Icc (-Z) Z).norm_image_sub_le_of_norm_hasDerivWithin_le
      (fun z hz ↦ (cdfLog_deriv_obs hs z).hasDerivWithinAt)
      (fun z hz ↦ by
        rw [Real.norm_eq_abs,abs_of_nonneg (div_nonneg (show 0<kernelExt s z from exp_pos _).le (mills_linear hs z).1.le)]
        exact (mills_linear hs z).2.trans (mul_le_mul_of_nonneg_left
          (add_le_add_right (abs_le.mpr hz) 1) (exp_pos 3).le))
      hy' hx'
    simpa only [Real.norm_eq_abs] using h

#print axioms shape_lipschitz
#print axioms observation_lipschitz
end Asymptotics.Twopiece3StudentPartials
