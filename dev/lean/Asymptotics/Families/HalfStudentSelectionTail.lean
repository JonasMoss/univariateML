module
public import Asymptotics.Families.Twopiece3StudentMills
public import Asymptotics.Families.HalfStudentNormalConfine
public import Asymptotics.Families.HalfSelectionTail
import Mathlib.Analysis.SpecialFunctions.ImproperIntegrals

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.HalfStudentSelectionTail
open Twopiece2HalfJoint (studentLoss)
open SkewStudentNormalCDF (kernelExt ordinaryCDFExt)
open Twopiece3StudentMills (kernel_integrable cdf_integral)
open HalfStudentNormalConfine (kernel_bound kernel_eq)
open TwoPieceStudentRegular (kernel)

/-- The selection CDF in ST has df one larger than the bulk df.
On its inverse-df interval [0,1/2], the common tail can be sharpened
from a Cauchy density bound to an integrable CDF-defect bound. -/
theorem loss_lower {t : ℝ} (ht : t∈Icc (0:ℝ) (1/2)) (z : ℝ) :
    (3/2)*log (1+z^2/4)≤studentLoss t z := by
  rcases ht.1.eq_or_lt with h|h
  · rw [← h]
    simp only [studentLoss,ite_true]
    have hz := log_le_sub_one_of_pos (show 0<1+z^2/4 by positivity)
    nlinarith
  unfold studentLoss
  rw [if_neg h.ne']
  have hlog : 0≤log (1+t*z^2) := log_nonneg (by nlinarith [mul_nonneg ht.1 (sq_nonneg z)])
  have hl : 0≤log (1+z^2/4) := log_nonneg (by linarith [sq_nonneg z])
  by_cases hsmall : t≤1/4
  · have hc := strictConcaveOn_log_Ioi.concaveOn.2
      (show (1:ℝ)∈Ioi 0 by norm_num)
      (show (1+z^2/4:ℝ)∈Ioi 0 from show 0<1+z^2/4 by positivity)
      (show 0≤1-4*t by linarith) (show 0≤4*t by positivity)
      (show (1-4*t)+4*t=1 by ring)
    simp only [smul_eq_mul,Real.log_one,mul_zero,zero_add] at hc
    rw [show (1-4*t)*1+4*t*(1+z^2/4)=1+t*z^2 by ring] at hc
    have h₁ : 2*log (1+z^2/4)≤log (1+t*z^2)/(2*t) := by
      apply (le_div_iff₀ (by positivity : 0<2*t)).mpr
      linarith
    have h₂ : log (1+t*z^2)/(2*t)≤(1+t)/(2*t)*log (1+t*z^2) := by
      rw [div_mul_eq_mul_div]
      apply div_le_div_of_nonneg_right _ (by positivity)
      nlinarith [mul_nonneg ht.1 hlog]
    linarith
  · have hcoef : (3/2:ℝ)≤(1+t)/(2*t) := by
      apply (le_div_iff₀ (by positivity : 0<2*t)).mpr
      linarith [ht.2]
    have h₁ : log (1+z^2/4)≤log (1+t*z^2) := by
      apply log_le_log (by positivity)
      nlinarith [mul_nonneg (sub_nonneg.mpr (le_of_not_ge hsmall)) (sq_nonneg z)]
    exact (mul_le_mul_of_nonneg_left h₁ (by norm_num)).trans
      (mul_le_mul_of_nonneg_right hcoef hlog)

theorem density_tail :
    ∃ C>0,∀ t∈Icc (0:ℝ) (1/2),∀ z>0,kernelExt t z≤C/z^3 := by
  obtain ⟨C,hC,hK⟩ := kernel_bound
  refine ⟨8*C,by positivity,fun t ht z hz ↦ ?_⟩
  have ht' : t∈Icc (0:ℝ) 1 := ⟨ht.1,ht.2.trans (by norm_num)⟩
  have hp : kernel t 0≤C := by simpa using hK t ht' 0
  have hlog := HalfStudentNormalRate.kernel_log ht' z
  have hEq : kernel t z=kernel t 0*exp (-studentLoss t z) := by
    have hh := congrArg exp hlog
    rw [exp_log (HalfStudentNormalConfine.kernel_pos _ _),exp_sub,exp_log (HalfStudentNormalConfine.kernel_pos _ _)] at hh
    simpa [exp_neg,div_eq_mul_inv] using hh
  rw [← kernel_eq ht' z,hEq]
  have hpos : 0<1+z^2/4 := by positivity
  have he : exp (-((3/2)*log (1+z^2/4)))= ((1+z^2/4)^((3/2:ℝ)))⁻¹ := by
    rw [exp_neg,Real.rpow_def_of_pos hpos,mul_comm]
  have hbound : exp (-studentLoss t z)≤((1+z^2/4)^((3/2:ℝ)))⁻¹ := by
    rw [← he]
    exact exp_le_exp.mpr (neg_le_neg (loss_lower ht z))
  have hp' : 0≤kernel t 0 := (HalfStudentNormalConfine.kernel_pos _ _).le
  apply (mul_le_mul hp hbound (exp_pos _).le hC.le).trans
  have hpow : (z/2)^((3:ℝ))≤(1+z^2/4)^((3/2:ℝ)) := by
    rw [show (z/2)^((3:ℝ))=((z/2)^2)^((3/2:ℝ)) by
      rw [← rpow_natCast_mul (by positivity : 0≤z/2)]
      congr 1
      norm_num]
    exact rpow_le_rpow (sq_nonneg _) (by ring_nf; linarith) (by norm_num)
  have hz3 : 0<(z/2)^((3:ℝ)) := rpow_pos_of_pos (by positivity) _
  have hu := inv_anti₀ hz3 hpow
  have h := mul_le_mul_of_nonneg_left hu hC.le
  apply h.trans_eq
  rw [show (z/2)^((3:ℝ))=(z/2)^3 by norm_cast]
  field_simp [hz.ne']
  ring

theorem kernel_mass {t : ℝ} (ht : t∈Icc (0:ℝ) 1) : (∫ x,kernelExt t x)=1 := by
  have hi := kernel_integrable ht
  have hh := TwoPieceStudentRegular.kernel_half ht.1
  simp_rw [kernel_eq ht] at hh
  have he (x : ℝ) : kernelExt t (-x)=kernelExt t x := by
    rw [← kernel_eq ht,← kernel_eq ht,TwoPieceStudentRegular.kernel_even]
  have h := integral_add_compl (s:=Iic (0:ℝ)) measurableSet_Iic hi
  rw [compl_Iic] at h
  have hsym := integral_comp_neg_Iic (0:ℝ) (kernelExt t)
  simp_rw [he,neg_zero] at hsym
  linarith

theorem cdf_tail :
    ∃ C>0,∀ t∈Icc (0:ℝ) (1/2),∀ z>0,1-ordinaryCDFExt t z≤C/z^2 := by
  obtain ⟨C,hC,hK⟩ := density_tail
  refine ⟨C/2,by positivity,fun t ht z hz ↦ ?_⟩
  have ht' : t∈Icc (0:ℝ) 1 := ⟨ht.1,ht.2.trans (by norm_num)⟩
  have hi := kernel_integrable ht'
  have he : 1-ordinaryCDFExt t z=∫ x in Ioi z,kernelExt t x := by
    rw [cdf_integral ht',← kernel_mass ht']
    have h := integral_add_compl (μ:=volume) (f:=kernelExt t) (s:=Iic z) measurableSet_Iic hi
    rw [compl_Iic] at h
    linarith
  rw [he]
  have hj : IntegrableOn (fun x : ℝ ↦ C*x^(-3:ℝ)) (Ioi z) :=
    (integrableOn_Ioi_rpow_of_lt (by norm_num : (-3:ℝ)< -1) hz).const_mul C
  have hl : (∫ x in Ioi z,kernelExt t x)≤∫ x in Ioi z,C*x^(-3:ℝ) := by
    apply integral_mono_ae hi.integrableOn hj
    filter_upwards [ae_restrict_mem measurableSet_Ioi] with x hx
    have hx' : 0<x := hz.trans hx
    have h := hK t ht x hx'
    rw [rpow_neg hx'.le,show x^((3:ℝ))=x^3 by norm_cast,← div_eq_mul_inv]
    exact h
  apply hl.trans_eq
  rw [integral_const_mul,integral_Ioi_rpow_of_lt (by norm_num : (-3:ℝ)< -1) hz]
  norm_num
  ring

/-- The finite-df selection argument has a uniform two-region envelope.
Even when observation size is unbounded the squared reciprocal splits
into a spatial tail term and a sample-size term. -/
theorem selection_defect {C t r A D n x : ℝ} (hC : 0<C)
    (hbound : ∀ s∈Icc (0:ℝ) (1/2),∀ z>0,1-ordinaryCDFExt s z≤C/z^2)
    (ht : t∈Icc (0:ℝ) 1) (hr : 0<r) (hA : 0<A) (hn : 0<n) (hx : D<n*x) :
    let z := (n*x-D)/A*sqrt ((1+t)/(1+t*((x-D/n)/r)^2))
    1-ordinaryCDFExt (t/(1+t)) z≤
      C*(A^2/(n*x-D)^2+A^2*t/(n^2*r^2)) := by
  dsimp only
  have ht1 : 0<1+t := by positivity [ht.1]
  have ht' : t/(1+t)∈Icc (0:ℝ) (1/2) := ⟨div_nonneg ht.1 ht1.le,
    (div_le_iff₀ ht1).mpr (by linarith [ht.2])⟩
  have harg : 0<(1+t)/(1+t*((x-D/n)/r)^2) := by positivity [ht.1]
  have hz : 0<(n*x-D)/A*sqrt ((1+t)/(1+t*((x-D/n)/r)^2)) :=
    mul_pos (div_pos (sub_pos.mpr hx) hA) (sqrt_pos.mpr harg)
  apply (hbound _ ht' _ hz).trans
  have he := sq_sqrt harg.le
  have hf : ((n*x-D)/A*sqrt ((1+t)/(1+t*((x-D/n)/r)^2)))^2=
      ((n*x-D)/A)^2*((1+t)/(1+t*((x-D/n)/r)^2)) := by rw [mul_pow,he]
  rw [hf]
  have hEq : C/(((n*x-D)/A)^2*((1+t)/(1+t*((x-D/n)/r)^2)))=
      (C*(A^2/(n*x-D)^2+A^2*t/(n^2*r^2)))/(1+t) := by
    field_simp [hA.ne',hn.ne',hr.ne',(sub_pos.mpr hx).ne',ht1.ne',show 1+t*((x-D/n)/r)^2≠0 by positivity [ht.1]] <;> ring
  rw [hEq]
  exact div_le_self (by positivity [ht.1]) (by linarith [ht.1])

#print axioms loss_lower
#print axioms cdf_tail
#print axioms selection_defect
end Asymptotics.HalfStudentSelectionTail
end
