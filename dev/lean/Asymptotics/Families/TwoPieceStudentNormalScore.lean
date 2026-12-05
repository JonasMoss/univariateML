module

public import Asymptotics.Families.TwoPieceStudentFaceChart
public import Asymptotics.Face.StudentTUnconditional
import all Asymptotics.Face.StudentTUnconditional
import Mathlib.Analysis.Calculus.FDeriv.WithLp

set_option linter.style.header false

/-! # The full one-sided score at the two-piece normal seam -/

@[expose] public section
open Real Set Filter Topology RealInnerProductSpace
open scoped InnerProductSpace
namespace Asymptotics.TwoPieceStudentNormalScore

open TwoPieceStudentRegular (V S chartDomain sideParam sideLog chartLog side_mem normalFaceScore)
open Asymptotics.Face.StudentT (gradientCoord coordCLM coordCLM_apply)
local notation "pr" => PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 4 ↦ ℝ)

def widthDomain : Set V := {q | 0<q 1 ∧ 0<q 2}

theorem widthDomain_open : IsOpen widthDomain :=
  (isOpen_lt continuous_const (PiLp.continuous_apply 2 _ 1)).inter
    (isOpen_lt continuous_const (PiLp.continuous_apply 2 _ 2))

theorem width_mem {q : V} (hq : q∈chartDomain) : q∈widthDomain := ⟨hq.1,hq.2.1⟩

theorem side_pos {q : V} (hq : q∈widthDomain) (i : Fin 4) (hi : i=1 ∨ i=2) : 0<q i := by
  rcases hi with rfl|rfl
  · exact hq.1
  · exact hq.2

theorem sideParam_smooth (i : Fin 4) (hi : i=1 ∨ i=2) :
    ContDiffOn ℝ 3 (sideParam i) widthDomain := by
  have h (j : Fin 4) : ContDiff ℝ 3 (fun q : V ↦ q j) := (pr j).contDiff
  apply (PiLp.continuousLinearEquiv 2 ℝ (fun _ : Fin 3 ↦ ℝ)).symm.contDiff.comp_contDiffOn
  apply contDiffOn_pi.mpr
  intro j
  fin_cases j
  · exact (h 0).contDiffOn
  · exact (h i).contDiffOn.log (fun q hq ↦ (side_pos hq i hi).ne')
  · exact (h 3).contDiffOn

noncomputable def correction (i : Fin 4) (q : V) := log (2*q i/(q 1+q 2))

theorem correction_smooth (i : Fin 4) (hi : i=1 ∨ i=2) : ContDiffOn ℝ 3 (correction i) widthDomain := by
  have h (j : Fin 4) : ContDiff ℝ 3 (fun q : V ↦ q j) := (pr j).contDiff
  exact ((contDiffOn_const.mul (h i).contDiffOn).div ((h 1).add (h 2)).contDiffOn (s:=widthDomain)
    (fun q hq ↦ (add_pos hq.1 hq.2).ne')).log
    (fun q hq ↦ (div_pos (mul_pos two_pos (side_pos hq i hi)) (add_pos hq.1 hq.2)).ne')

noncomputable def Dside (i : Fin 4) (q : V) := fderiv ℝ (sideParam i) q
noncomputable def Cgrad (i : Fin 4) (q : V) : V :=
  (InnerProductSpace.toDual ℝ V).symm (fderiv ℝ (correction i) q)

theorem Dside_smooth (i : Fin 4) (hi : i=1 ∨ i=2) :
    ContDiffOn ℝ 2 (Dside i) widthDomain :=
  (sideParam_smooth i hi).fderiv_of_isOpen widthDomain_open (by norm_num)

theorem Cgrad_smooth (i : Fin 4) (hi : i=1 ∨ i=2) :
    ContDiffOn ℝ 2 (Cgrad i) widthDomain :=
  (InnerProductSpace.toDual ℝ V).symm.toContinuousLinearEquiv.contDiff.comp_contDiffOn
    ((correction_smooth i hi).fderiv_of_isOpen widthDomain_open (by norm_num))

theorem Dside_deriv {q : V} (hq : q∈widthDomain) (i : Fin 4) (hi : i=1 ∨ i=2) :
    HasFDerivAt (sideParam i) (Dside i q) q :=
  (((sideParam_smooth i hi).differentiableOn (by norm_num) q hq).differentiableAt
    (widthDomain_open.mem_nhds hq)).hasFDerivAt

theorem Dside_apply {q : V} (hq : q∈widthDomain) (i : Fin 4) (hi : i=1 ∨ i=2) (v : V) :
    Dside i q v=WithLp.toLp 2 ![v 0,v i/q i,v 3] := by
  have h := (Dside_deriv hq i hi).hasFDerivWithinAt (s:=univ)
  rw [hasFDerivWithinAt_piLp] at h
  ext j
  have hh := (h j).hasFDerivAt univ_mem
  fin_cases j
  · have he := hh.unique ((pr 0).hasFDerivAt (x:=q))
    exact congrArg (fun A : V →L[ℝ] ℝ ↦ A v) he
  · have he := hh.unique (((pr i).hasFDerivAt (x:=q)).log (side_pos hq i hi).ne')
    have hv := congrArg (fun A : V →L[ℝ] ℝ ↦ A v) he
    simpa [div_eq_mul_inv,mul_comm] using hv
  · have he := hh.unique ((pr 3).hasFDerivAt (x:=q))
    exact congrArg (fun A : V →L[ℝ] ℝ ↦ A v) he

theorem correction_deriv {q : V} (hq : q∈widthDomain) (i : Fin 4) (hi : i=1 ∨ i=2) :
    HasFDerivAt (correction i) (innerSL ℝ (Cgrad i q)) q := by
  have h := (((correction_smooth i hi).differentiableOn (by norm_num) q hq).differentiableAt
    (widthDomain_open.mem_nhds hq)).hasFDerivAt
  refine h.congr_fderiv ?_
  change _ = (InnerProductSpace.toDual ℝ V) (Cgrad i q)
  rw [Cgrad,LinearIsometryEquiv.apply_symm_apply]

theorem correction_inner {q : V} (hq : q∈widthDomain) (i : Fin 4) (hi : i=1 ∨ i=2) (v : V) :
    ⟪Cgrad i q,v⟫_ℝ=v i/q i-(v 1+v 2)/(q 1+q 2) := by
  have ha := ((pr i).hasFDerivAt (x:=q)).log (side_pos hq i hi).ne'
  have hb := (((pr 1).hasFDerivAt (x:=q)).add ((pr 2).hasFDerivAt (x:=q))).log
    (add_pos hq.1 hq.2).ne'
  have h := (ha.sub hb).const_add (log 2)
  have he : (fun u : V ↦ log 2+(log (u i)-log (u 1+u 2)))=ᶠ[𝓝 q] correction i := by
    filter_upwards [widthDomain_open.mem_nhds hq] with u hu
    rw [correction,log_div (mul_pos two_pos (side_pos hu i hi)).ne'
      (add_pos hu.1 hu.2).ne',log_mul two_ne_zero (side_pos hu i hi).ne']
    ring
  have hh := (correction_deriv hq i hi).unique (h.congr_of_eventuallyEq he.symm)
  have hv := congrArg (fun A : V →L[ℝ] ℝ ↦ A v) hh
  simpa [div_eq_mul_inv,mul_comm,mul_add,add_mul] using hv


noncomputable def sideScore (i : Fin 4) (x : ℝ) (q : V) : V :=
  let z := (x-q 0)/q i
  WithLp.toLp 2 ![z/q i,
    (if i=1 then z^2/q i else 0)-1/(q 1+q 2),
    (if i=2 then z^2/q i else 0)-1/(q 1+q 2),
    (z^4-2*z^2-1)/4]

theorem side_gradient {q : V} (hq : q∈chartDomain) (ht : q 3=0)
    (i : Fin 4) (hi : i=1 ∨ i=2) (x : ℝ) :
    let z := (x-q 0)/q i
    gradientCoord x (sideParam i q) 0=z/q i ∧
      gradientCoord x (sideParam i q) 1=z^2-1 ∧
      gradientCoord x (sideParam i q) 2=(z^4-2*z^2-1)/4 := by
  dsimp only
  have hs := side_pos (width_mem hq) i hi
  have hz : Asymptotics.Face.StudentT.studentResidual x (sideParam i q)=(x-q 0)/q i := by
    change (x-q 0)*exp (-log (q i))=_
    rw [exp_neg,exp_log hs,div_eq_mul_inv]
  have ha : Asymptotics.Face.StudentT.studentArg x (sideParam i q)=0 := by
    change q 3 * (Asymptotics.Face.StudentT.studentResidual x (sideParam i q))^2=0
    rw [ht,zero_mul]
  have hshape : sideParam i q 2=0 := ht
  have hscale : exp (-sideParam i q 1)=(q i)⁻¹ := by
    change exp (-log (q i))=_
    rw [exp_neg,exp_log hs]
  simp [gradientCoord,hz,ha,hshape,hscale,Binet.tRatioExt_first.deriv,Binet.logQuot_zero,
    Binet.logQuot_first.deriv,div_eq_mul_inv] <;> ring_nf <;> simp

theorem sideLog_normal_deriv {q : V} (hq : q∈chartDomain) (ht : q 3=0)
    (i : Fin 4) (hi : i=1 ∨ i=2) (x : ℝ) :
    HasFDerivWithinAt (sideLog i x) (innerSL ℝ (sideScore i x q)) chartDomain q := by
  have hD := (Dside_deriv (width_mem hq) i hi).hasFDerivWithinAt (s:=chartDomain)
  have hc := (Asymptotics.Face.StudentT.logDensity_gradient_within x (side_mem hq i)).comp q hD
    (fun u hu ↦ side_mem hu i)
  have hd := hc.add (correction_deriv (width_mem hq) i hi).hasFDerivWithinAt
  refine hd.congr_fderiv ?_
  ext v
  have ⟨h0,h1,h2⟩ := side_gradient hq ht i hi x
  simp only [ContinuousLinearMap.add_apply,ContinuousLinearMap.comp_apply,ContinuousLinearMap.sum_apply,
    ContinuousLinearMap.smul_apply,smul_eq_mul,Fin.sum_univ_three,coordCLM_apply]
  rw [Dside_apply (width_mem hq) i hi]
  change gradientCoord x (sideParam i q) 0*v 0+
    gradientCoord x (sideParam i q) 1*(v i/q i)+
    gradientCoord x (sideParam i q) 2*v 3+⟪Cgrad i q,v⟫_ℝ=⟪sideScore i x q,v⟫_ℝ
  rw [correction_inner (width_mem hq) i hi,h0,h1,h2]
  rcases hi with rfl|rfl <;>
    simp [sideScore,PiLp.inner_apply,Fin.sum_univ_four,Real.inner_apply] <;> ring

/-- The full four-vector one-sided score formula, off the join. -/
theorem normalFaceScore_derivative {q : V} (hq : q∈chartDomain) (ht : q 3=0)
    (x : ℝ) (hx : x≠q 0) :
    HasFDerivWithinAt (chartLog x) (innerSL ℝ (normalFaceScore (q 0) (q 1) (q 2) x)) chartDomain q := by
  rcases lt_or_gt_of_ne hx with hx|hx
  · have h := sideLog_normal_deriv hq ht 1 (Or.inl rfl) x
    have h' : HasFDerivWithinAt (sideLog 1 x)
        (innerSL ℝ (normalFaceScore (q 0) (q 1) (q 2) x)) chartDomain q := by
      simpa [normalFaceScore,sideScore,hx] using h
    apply h'.congr_of_eventuallyEq
    · filter_upwards [((PiLp.continuous_apply 2 (fun _ : Fin 4 ↦ ℝ) 0).continuousAt.eventually
        (Ioi_mem_nhds hx)).filter_mono (nhdsWithin_le_nhds (s:=chartDomain))] with u hu
      simp [chartLog,show x<u 0 from hu]
    · simp [chartLog,hx]
  · have h := sideLog_normal_deriv hq ht 2 (Or.inr rfl) x
    have h' : HasFDerivWithinAt (sideLog 2 x)
        (innerSL ℝ (normalFaceScore (q 0) (q 1) (q 2) x)) chartDomain q := by
      simpa [normalFaceScore,sideScore,not_lt_of_gt hx] using h
    apply h'.congr_of_eventuallyEq
    · filter_upwards [((PiLp.continuous_apply 2 (fun _ : Fin 4 ↦ ℝ) 0).continuousAt.eventually
        (Iio_mem_nhds hx)).filter_mono (nhdsWithin_le_nhds (s:=chartDomain))] with u hu
      simp [chartLog,not_lt_of_gt (show u 0<x from hu)]
    · simp [chartLog,not_lt_of_gt hx]

end Asymptotics.TwoPieceStudentNormalScore
