module

public import Asymptotics.Families.TwoPieceStudentBase
import Mathlib.Analysis.SpecialFunctions.Sqrt
import Mathlib.Analysis.Calculus.Deriv.Inv
import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.Ring
import Mathlib.Tactic.Linarith

set_option linter.style.header false

/-! # Moment chart through zero reciprocal degrees of freedom -/

@[expose] public section
open Real Set Filter Topology
namespace Asymptotics.TwoPieceStudentRegular

open UnivariateML.TwoPieceStudent (halfMoment)
open UnivariateML.TwoPieceNormal (halfMean)
open UnivariateML.SS3HeldMomentsShape (varianceFraction varianceFraction_pos)

/-- The ordinary half-Student mean has a nonsingular continuation at zero
reciprocal df. This is the Binet ratio at the shifted Gamma arguments. -/
noncomputable def halfOrdExt (t : ℝ) : ℝ :=
  halfMean * exp (-log (1-t)/2 - Binet.tRatioExt (t/(1-t)))

theorem halfOrdExt_zero : halfOrdExt 0=halfMean := by
  simp [halfOrdExt,Binet.tRatioExt_zero]

theorem halfOrdExt_identity {t : ℝ} (ht : 0<t) (ht1 : t<1) :
    halfOrdExt t=halfOrd t⁻¹ := by
  have hv : 0<t⁻¹ := inv_pos.mpr ht
  have hv1 : 1<t⁻¹ := (one_lt_inv₀ ht).2 ht1
  have hsub : 0<1-t := sub_pos.mpr ht1
  have hu : 0<t/(1-t) := div_pos ht hsub
  have hG1 := Gamma_pos_of_pos (show 0<(t⁻¹-1)/2 by linarith)
  have hG2 := Gamma_pos_of_pos (show 0<t⁻¹/2 by positivity)
  have hk : 0<halfMean := sqrt_pos.2 (div_pos two_pos pi_pos)
  have hi : (t/(1-t))⁻¹=t⁻¹-1 := by field_simp [ht.ne',hsub.ne']
  have he : (t⁻¹-1)/2=t⁻¹*(1-t)/2 := by field_simp [ht.ne']
  apply log_injOn_pos
    (show halfOrdExt t∈Ioi (0:ℝ) from mul_pos hk (exp_pos _))
    (show halfOrd t⁻¹∈Ioi (0:ℝ) from
      mul_pos (sqrt_pos.2 hv) (div_pos hG1 (mul_pos (sqrt_pos.2 pi_pos) hG2)))
  rw [halfOrdExt,log_mul hk.ne' (exp_pos _).ne',log_exp,Binet.tRatioExt_identity hu]
  unfold Binet.tRatio halfOrd halfMoment halfMean
  rw [hi, show (t⁻¹-1+1)/2=t⁻¹/2 by ring,
    log_mul (sqrt_pos.2 hv).ne' (div_pos hG1 (mul_pos (sqrt_pos.2 pi_pos) hG2)).ne',
    log_div hG1.ne' (mul_pos (sqrt_pos.2 pi_pos) hG2).ne',
    log_mul (sqrt_pos.2 pi_pos).ne' hG2.ne',
    log_sqrt hv.le,log_sqrt pi_pos.le,
    log_sqrt (div_nonneg two_pos.le pi_pos.le),log_div two_ne_zero pi_pos.ne']
  rw [he,log_div (mul_pos hv hsub).ne' two_ne_zero,log_mul hv.ne' hsub.ne']
  ring

theorem halfOrdExt_derivative :
    HasDerivAt halfOrdExt (3*halfMean/4) 0 := by
  have hsub := (hasDerivAt_id (0:ℝ)).const_sub 1
  have harg : HasDerivAt (fun t : ℝ ↦ t/(1-t)) 1 0 := by
    convert (hasDerivAt_id (0:ℝ)).div hsub (by norm_num) using 1
    · rfl
    · norm_num
  have hl : HasDerivAt (fun t : ℝ ↦ log (1-t)) (-1) 0 := by
    have h : HasDerivAt log (1:ℝ)⁻¹ (1-0) := by simpa using hasDerivAt_log (by norm_num : (1:ℝ)≠0)
    convert h.comp 0 hsub using 1
    · rfl
    · norm_num
  have hr : HasDerivAt (fun t : ℝ ↦ Binet.tRatioExt (t/(1-t))) (-1/4) 0 := by
    have h : HasDerivAt Binet.tRatioExt (-1/4) (0/(1-0)) := by simpa using Binet.tRatioExt_first
    convert h.comp 0 harg using 1
    · rfl
    · norm_num
  have h := ((hl.neg.div_const 2).sub hr).exp.const_mul halfMean
  convert h using 1
  · rfl
  · norm_num [Binet.tRatioExt_zero]
    ring

/-- Variance in ordinary-width units with the left-width fraction fixed. -/
noncomputable def normalVarianceExt (t u : ℝ) : ℝ :=
  ((1-2*u)^2+u*(1-u))/(1-2*t)-halfOrdExt t^2*(1-2*u)^2

theorem normalVarianceExt_zero (u : ℝ) :
    normalVarianceExt 0 u=UnivariateML.TwoPieceNormal.varianceFraction u := by
  simp [normalVarianceExt,halfOrdExt_zero,UnivariateML.TwoPieceNormal.varianceFraction]
  ring

theorem normalVarianceExt_identity {t u : ℝ} (ht : 0<t) (ht2 : t<1/2)
    (hu : u∈Icc (0:ℝ) 1) :
    (factor t⁻¹ u)^2=normalVarianceExt t u := by
  have hv : 2<t⁻¹ := by
    rw [← one_div]
    exact (lt_div_iff₀ ht).2 (by linarith)
  have hvp : 0<t⁻¹ := by linarith
  have hvar := varianceFraction_pos hv hu
  have hH : halfOrdExt t ^2=t⁻¹*(halfMoment t⁻¹)^2 := by
    rw [halfOrdExt_identity ht (by linarith),halfOrd,mul_pow,sq_sqrt hvp.le]
  unfold factor normalVarianceExt
  rw [mul_pow,sq_sqrt hvp.le,sq_sqrt hvar.le,hH]
  unfold varianceFraction
  field_simp [ht.ne', (sub_pos.mpr hv).ne',show 1-2*t≠0 by linarith]
  <;> ring

theorem normalVarianceExt_derivative (u : ℝ) :
    HasDerivAt (fun t : ℝ ↦ normalVarianceExt t u)
      (2*((1-2*u)^2+u*(1-u))-(3/2)*halfMean^2*(1-2*u)^2) 0 := by
  let A := (1-2*u)^2+u*(1-u)
  have hden := ((hasDerivAt_id (0:ℝ)).const_mul 2).const_sub 1
  have h₁ := (hasDerivAt_const 0 A).div hden (by norm_num)
  have h₂ := (halfOrdExt_derivative.pow 2).mul_const ((1-2*u)^2)
  convert h₁.sub h₂ using 1
  · rfl
  · norm_num [halfOrdExt_zero,A]
    ring

/-- The public mean, SD, skew and inverse df have a regular local
continuation at the normal boundary. -/
noncomputable def reportedInverseDF (q : V) : V :=
  WithLp.toLp 2 ![q 0+halfOrdExt (q 3)*(q 2-q 1),
    (q 1+q 2)*sqrt (normalVarianceExt (q 3) (q 1/(q 1+q 2))),
    sqrt (q 2/q 1),q 3]

theorem reportedInverseDF_interior {q : V} (hq : q∈localDomain) :
    reportedInverseDF q=WithLp.toLp 2 ![report q 0,report q 1,report q 2,q 3] := by
  have hs := add_pos hq.1 hq.2.1
  have hu : q 1/(q 1+q 2)∈Ioo (0:ℝ) 1 :=
    ⟨div_pos hq.1 hs,(div_lt_one hs).2 (by linarith [hq.2.1])⟩
  have hv : 2<(q 3)⁻¹ := by
    rw [← one_div]
    exact (lt_div_iff₀ hq.2.2.1).2 (by linarith [hq.2.2.2])
  have hf := factor_pos hv (Ioo_subset_Icc_self hu)
  ext i
  fin_cases i
  · change q 0+halfOrdExt (q 3)*(q 2-q 1)=q 0+halfOrd ((q 3)⁻¹)*(q 2-q 1)
    rw [halfOrdExt_identity hq.2.2.1 (by linarith [hq.2.2.2])]
  · change (q 1+q 2)*sqrt (normalVarianceExt (q 3) (q 1/(q 1+q 2)))=
      (q 1+q 2)*factor ((q 3)⁻¹) (q 1/(q 1+q 2))
    rw [← normalVarianceExt_identity hq.2.2.1 hq.2.2.2 (Ioo_subset_Icc_self hu),sqrt_sq hf.le]
  · rfl
  · rfl

theorem reportedInverseDF_normal {q : V} (hq : q∈chartDomain) (ht : q 3=0) :
    reportedInverseDF q =
      WithLp.toLp 2 ![TwoPieceNormalRegular.report (WithLp.toLp 2 ![q 0,q 1,q 2]) 0,
        TwoPieceNormalRegular.report (WithLp.toLp 2 ![q 0,q 1,q 2]) 1,
        TwoPieceNormalRegular.report (WithLp.toLp 2 ![q 0,q 1,q 2]) 2,0] := by
  ext i
  fin_cases i
  · change q 0+halfOrdExt (q 3)*(q 2-q 1)=q 0+halfMean*(q 2-q 1)
    rw [ht,halfOrdExt_zero]
  · change (q 1+q 2)*sqrt (normalVarianceExt (q 3) (q 1/(q 1+q 2)))=
      (q 1+q 2)*sqrt (UnivariateML.TwoPieceNormal.varianceFraction (q 1/(q 1+q 2)))
    rw [ht,normalVarianceExt_zero]
  · rfl
  · exact ht

theorem reportedInverseDF_differentiableAt {q : V} (hq : q∈chartDomain) (ht : q 3=0) :
    DifferentiableAt ℝ reportedInverseDF q := by
  let u (p : V) := p 1/(p 1+p 2)
  have h (i : Fin 4) : DifferentiableAt ℝ (fun p : V ↦ p i) q :=
    (PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 4 ↦ ℝ) i).differentiableAt
  have hs := add_pos hq.1 hq.2.1
  have hw := (h 1).add (h 2)
  have hu : DifferentiableAt ℝ u q := by
    unfold u
    change DifferentiableAt ℝ (fun p : V ↦ p 1*(p 1+p 2)⁻¹) q
    exact (h 1).fun_mul (hw.inv hs.ne')
  have hH : DifferentiableAt ℝ (fun p : V ↦ halfOrdExt (p 3)) q := by
    have hh : DifferentiableAt ℝ halfOrdExt (q 3) := ht.symm ▸ halfOrdExt_derivative.differentiableAt
    exact hh.fun_comp' q (g:=halfOrdExt) (f:=fun p : V ↦ p 3) (h 3)
  have hv : DifferentiableAt ℝ (fun p : V ↦ normalVarianceExt (p 3) (u p)) q := by
    have hA := ((hu.const_mul 2).const_sub 1).pow 2
    have hB := hu.fun_mul (hu.const_sub 1)
    have hden := ((h 3).const_mul 2).const_sub 1
    have hd : 1-2*q 3≠0 := by simp [ht]
    unfold normalVarianceExt
    change DifferentiableAt ℝ (fun p : V ↦
      ((1-2*u p)^2+u p*(1-u p))*(1-2*p 3)⁻¹-halfOrdExt (p 3)^2*(1-2*u p)^2) q
    exact ((hA.add hB).fun_mul (hden.inv hd)).sub ((hH.pow 2).fun_mul hA)
  have hu' : u q∈Ioo (0:ℝ) 1 :=
    ⟨div_pos hq.1 hs,(div_lt_one hs).2 (by linarith [hq.2.1])⟩
  have hvpos : 0<normalVarianceExt (q 3) (u q) := by
    rw [ht,normalVarianceExt_zero]
    exact TwoPieceNormalRegular.variance_pos hu'
  have hratio : DifferentiableAt ℝ (fun p : V ↦ p 2/p 1) q := by
    change DifferentiableAt ℝ (fun p : V ↦ p 2*(p 1)⁻¹) q
    exact (h 2).fun_mul ((h 1).inv hq.1.ne')
  apply (PiLp.continuousLinearEquiv 2 ℝ (fun _ : Fin 4 ↦ ℝ)).symm.differentiableAt.comp
  apply differentiableAt_pi.mpr
  intro i
  fin_cases i
  · exact (h 0).add (hH.fun_mul ((h 2).sub (h 1)))
  · exact hw.fun_mul (hv.sqrt hvpos.ne')
  · exact hratio.sqrt (div_ne_zero hq.2.1.ne' hq.1.ne')
  · exact h 3

end Asymptotics.TwoPieceStudentRegular
