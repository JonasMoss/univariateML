module

public import Asymptotics.Families.TwoPieceStudentNormalScore
import all Asymptotics.Face.StudentTUnconditional
import Mathlib.Analysis.Calculus.FDeriv.WithLp
import Mathlib.Analysis.InnerProductSpace.Adjoint

set_option linter.style.header false

@[expose] public section
open Real Set Filter Topology RealInnerProductSpace
open scoped InnerProductSpace

namespace Asymptotics.TwoPieceStudentNormalLocal

open TwoPieceStudentRegular (V S chartDomain sideParam sideLog chartLog side_mem sideLog_at_mode normalFaceScore)
open TwoPieceStudentNormalScore (widthDomain widthDomain_open width_mem side_pos Dside Dside_deriv Dside_apply Cgrad correction_deriv correction_inner side_gradient sideScore)
open Asymptotics.Face.StudentT (gradientCoord coordCLM coordCLM_apply studentResidual studentArg)

noncomputable def sideGrad (i : Fin 4) (x : ℝ) (q : V) : V :=
  WithLp.toLp 2 ![gradientCoord x (sideParam i q) 0,
    (if i=1 then (gradientCoord x (sideParam i q) 1+1)/q i else 0)-1/(q 1+q 2),
    (if i=2 then (gradientCoord x (sideParam i q) 1+1)/q i else 0)-1/(q 1+q 2),
    gradientCoord x (sideParam i q) 2]

theorem sideGrad_deriv {q : V} (hq : q∈chartDomain)
    (i : Fin 4) (hi : i=1 ∨ i=2) (x : ℝ) :
    HasFDerivWithinAt (sideLog i x) (innerSL ℝ (sideGrad i x q)) chartDomain q := by
  have hD := (Dside_deriv (width_mem hq) i hi).hasFDerivWithinAt (s:=chartDomain)
  have hc := (Asymptotics.Face.StudentT.logDensity_gradient_within x (side_mem hq i)).comp q hD
    (fun u hu ↦ side_mem hu i)
  have hd := hc.add (correction_deriv (width_mem hq) i hi).hasFDerivWithinAt
  refine hd.congr_fderiv ?_
  ext v
  simp only [ContinuousLinearMap.add_apply,ContinuousLinearMap.comp_apply,
    ContinuousLinearMap.smul_apply,smul_eq_mul,Fin.sum_univ_three,coordCLM_apply]
  rw [Dside_apply (width_mem hq) i hi]
  change gradientCoord x (sideParam i q) 0*v 0+
    gradientCoord x (sideParam i q) 1*(v i/q i)+
    gradientCoord x (sideParam i q) 2*v 3+⟪Cgrad i q,v⟫_ℝ=⟪sideGrad i x q,v⟫_ℝ
  rw [correction_inner (width_mem hq) i hi]
  rcases hi with rfl|rfl <;> simp [sideGrad,PiLp.inner_apply,Fin.sum_univ_four,Real.inner_apply] <;> ring

theorem sideGrad_normal {p : V} (hp : p∈chartDomain) (ht : p 3=0)
    (i : Fin 4) (hi : i=1 ∨ i=2) (x : ℝ) :
    sideGrad i x p=sideScore i x p := by
  have ⟨h0,h1,h2⟩ := side_gradient hp ht i hi x
  ext j
  fin_cases j <;> simp [sideGrad,sideScore,h0,h1,h2] <;> ring

theorem sideGrad_at_join {q : V} (hq : q∈chartDomain) :
    sideGrad 1 (q 0) q=sideGrad 2 (q 0) q := by
  have hz (i : Fin 4) : studentResidual (q 0) (sideParam i q)=0 := by
    simp [studentResidual,sideParam]
  have ha (i : Fin 4) : studentArg (q 0) (sideParam i q)=0 := by
    simp [studentArg,hz]
  have he (i : Fin 4) :
      gradientCoord (q 0) (sideParam i q) 0=0 ∧
      gradientCoord (q 0) (sideParam i q) 1= -1 ∧
      gradientCoord (q 0) (sideParam i q) 2=deriv Binet.tRatioExt (q 3) := by
    simp [gradientCoord,hz,ha]
    rfl
  obtain ⟨h0,h1,h2⟩ := he 1
  obtain ⟨k0,k1,k2⟩ := he 2
  ext j
  fin_cases j <;> simp [sideGrad,h0,h1,h2,k0,k1,k2]

noncomputable def gradient (x : ℝ) (q : V) : V :=
  if x<q 0 then sideGrad 1 x q else sideGrad 2 x q

theorem gradient_normal {p : V} (hp : p∈chartDomain) (ht : p 3=0) (x : ℝ) :
    gradient x p=normalFaceScore (p 0) (p 1) (p 2) x := by
  unfold gradient
  by_cases h : x<p 0
  · rw [ite_eq_left h,sideGrad_normal hp ht 1 (Or.inl rfl)]
    simp [sideScore,normalFaceScore,h]
  · rw [ite_eq_right h,sideGrad_normal hp ht 2 (Or.inr rfl)]
    simp [sideScore,normalFaceScore,h]

/-- The score exists as a within-domain derivative even at the moving join:
both side derivatives agree at contact. -/
theorem gradient_deriv {q : V} (hq : q∈chartDomain) (x : ℝ) :
    HasFDerivWithinAt (chartLog x) (innerSL ℝ (gradient x q)) chartDomain q := by
  let A := chartDomain ∩ {u : V | x≤u 0}
  let B := chartDomain ∩ {u : V | u 0≤x}
  have hU : A∪B=chartDomain := by
    ext u
    constructor
    · rintro (⟨h,_⟩|⟨h,_⟩) <;> exact h
    · intro h
      exact (le_total x (u 0)).elim (fun hh ↦ Or.inl ⟨h,hh⟩) (fun hh ↦ Or.inr ⟨h,hh⟩)
  rcases lt_trichotomy x (q 0) with h|h|h
  · rw [gradient,ite_eq_left h]
    apply (sideGrad_deriv hq 1 (Or.inl rfl) x).congr_of_eventuallyEq
    · filter_upwards [((PiLp.continuous_apply 2 (fun _ : Fin 4 ↦ ℝ) 0).continuousAt.eventually
        (Ioi_mem_nhds h)).filter_mono (nhdsWithin_le_nhds (s:=chartDomain))] with u hu
      simp [chartLog,show x<u 0 from hu]
    · simp [chartLog,h]
  · rw [gradient,ite_eq_right (not_lt.mpr h.ge)]
    rw [← hU]
    apply HasFDerivWithinAt.union
    · have hh := (sideGrad_deriv hq 1 (Or.inl rfl) x).mono (show A⊆chartDomain from inter_subset_left)
      rw [show sideGrad 1 x q=sideGrad 2 x q by rw [h,sideGrad_at_join hq]] at hh
      apply hh.congr
      · intro u hu
        rcases (show x≤u 0 from hu.2).eq_or_lt with he|hlt
        · rw [chartLog,ite_eq_right he.not_lt,he,sideLog_at_mode hu.1]
        · rw [chartLog,ite_eq_left hlt]
      · rw [chartLog,ite_eq_right (not_lt.mpr h.ge),h,sideLog_at_mode hq]
    · apply ((sideGrad_deriv hq 2 (Or.inr rfl) x).mono (show B⊆chartDomain from inter_subset_left)).congr
      · intro u hu
        rw [chartLog,ite_eq_right (not_lt_of_ge (show u 0≤x from hu.2))]
      · rw [chartLog,ite_eq_right (not_lt.mpr h.ge)]
  · rw [gradient,ite_eq_right (not_lt_of_gt h)]
    apply (sideGrad_deriv hq 2 (Or.inr rfl) x).congr_of_eventuallyEq
    · filter_upwards [((PiLp.continuous_apply 2 (fun _ : Fin 4 ↦ ℝ) 0).continuousAt.eventually
        (Iio_mem_nhds h)).filter_mono (nhdsWithin_le_nhds (s:=chartDomain))] with u hu
      simp [chartLog,not_lt_of_gt (show u 0<x from hu)]
    · simp [chartLog,not_lt_of_gt h]

/-- Standardize one side at the truth; zero reciprocal df maps exactly
to the ordinary Student normal seam at the origin. -/
noncomputable def normalizedParam (p : V) (i : Fin 4) (q : V) : S :=
  WithLp.toLp 2 ![(q 0-p 0)/p i,log (q i/p i),q 3]

theorem normalizedParam_truth {p : V} (hp : p∈widthDomain) (ht : p 3=0)
    (i : Fin 4) (hi : i=1 ∨ i=2) :
    normalizedParam p i p=0 := by
  ext j
  fin_cases j
  · change (p 0-p 0)/p i=0
    simp
  · change log (p i/p i)=0
    rw [div_self (side_pos hp i hi).ne',log_one]
  · exact ht

theorem normalizedParam_smooth {p : V} (hp : p∈widthDomain)
    (i : Fin 4) (hi : i=1 ∨ i=2) : ContDiffOn ℝ 3 (normalizedParam p i) widthDomain := by
  have h (j : Fin 4) : ContDiff ℝ 3 (fun q : V ↦ q j) :=
    (PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 4 ↦ ℝ) j).contDiff
  apply (PiLp.continuousLinearEquiv 2 ℝ (fun _ : Fin 3 ↦ ℝ)).symm.contDiff.comp_contDiffOn
  apply contDiffOn_pi.mpr
  intro j
  fin_cases j
  · exact ((h 0).sub contDiff_const).div_const _ |>.contDiffOn
  · exact ((h i).div_const (p i)).contDiffOn.log
      (fun q hq ↦ (div_pos (side_pos hq i hi) (side_pos hp i hi)).ne')
  · exact (h 3).contDiffOn

theorem normalizedParam_deriv {p : V} (hp : p∈widthDomain)
    (i : Fin 4) (hi : i=1 ∨ i=2) :
    HasFDerivAt (normalizedParam p i) (fderiv ℝ (normalizedParam p i) p) p :=
  (((normalizedParam_smooth hp i hi).differentiableOn (by norm_num) p hp).differentiableAt
    (widthDomain_open.mem_nhds hp)).hasFDerivAt

theorem normalized_gradient {p q : V} (hp : p∈widthDomain) (hq : q∈widthDomain)
    (i : Fin 4) (hi : i=1 ∨ i=2) (x : ℝ) :
    let y := (x-p 0)/p i
    let r := normalizedParam p i q
    gradientCoord x (sideParam i q) 0=gradientCoord y r 0/p i ∧
    gradientCoord x (sideParam i q) 1=gradientCoord y r 1 ∧
    gradientCoord x (sideParam i q) 2=gradientCoord y r 2 := by
  dsimp only
  have ha := side_pos hp i hi
  have hb := side_pos hq i hi
  let y := (x-p 0)/p i
  let r := normalizedParam p i q
  have hz : studentResidual x (sideParam i q)=studentResidual y r := by
    change (x-q 0)*exp (-log (q i))=((x-p 0)/p i-(q 0-p 0)/p i)*exp (-log (q i/p i))
    rw [exp_neg,exp_log hb,exp_neg,exp_log (div_pos hb ha)]
    field_simp [ha.ne',hb.ne'] <;> ring
  have hu : studentArg x (sideParam i q)=studentArg y r := by
    change q 3*(studentResidual x (sideParam i q))^2=q 3*(studentResidual y r)^2
    rw [hz]
  have hs : exp (-(sideParam i q) 1)=exp (-r 1)/p i := by
    change exp (-log (q i))=exp (-log (q i/p i))/p i
    rw [exp_neg,exp_log hb,exp_neg,exp_log (div_pos hb ha)]
    field_simp [ha.ne',hb.ne'] <;> ring
  change gradientCoord x (sideParam i q) 0=gradientCoord y r 0/p i ∧
    gradientCoord x (sideParam i q) 1=gradientCoord y r 1 ∧
    gradientCoord x (sideParam i q) 2=gradientCoord y r 2
  have ht : sideParam i q 2=r 2 := rfl
  constructor
  · simp only [gradientCoord,hz,hu,ht,hs,Matrix.cons_val_zero]
    ring
  · simp [gradientCoord,hz,hu,ht]

theorem side_coordinate_differentiable {p : V} (hp : p∈chartDomain) (ht : p 3=0)
    (i : Fin 4) (hi : i=1 ∨ i=2) (x : ℝ) (j : Fin 3) :
    DifferentiableAt ℝ (fun q ↦ gradientCoord x (sideParam i q) j) p := by
  let y := (x-p 0)/p i
  have hd (j : Fin 3) : DifferentiableAt ℝ (fun q : V ↦ gradientCoord y (normalizedParam p i q) j) p := by
    have h' : DifferentiableAt ℝ (fun r ↦ gradientCoord y r j) (normalizedParam p i p) := by
      rw [normalizedParam_truth (width_mem hp) ht i hi]
      exact (Face.StudentT.gradientCoord_deriv_zero y j).differentiableAt
    exact h'.fun_comp' p (normalizedParam_deriv (width_mem hp) i hi).differentiableAt
  fin_cases j
  · have hh : DifferentiableAt ℝ (fun q : V ↦ gradientCoord y (normalizedParam p i q) 0/p i) p := by
      change DifferentiableAt ℝ (fun q : V ↦ gradientCoord y (normalizedParam p i q) 0 * (p i)⁻¹) p
      exact (hd 0).mul_const _
    apply hh.congr_of_eventuallyEq
    filter_upwards [widthDomain_open.mem_nhds (width_mem hp)] with q hq
    exact (normalized_gradient (width_mem hp) hq i hi x).1
  · apply (hd 1).congr_of_eventuallyEq
    filter_upwards [widthDomain_open.mem_nhds (width_mem hp)] with q hq
    exact (normalized_gradient (width_mem hp) hq i hi x).2.1
  · apply (hd 2).congr_of_eventuallyEq
    filter_upwards [widthDomain_open.mem_nhds (width_mem hp)] with q hq
    exact (normalized_gradient (width_mem hp) hq i hi x).2.2

theorem sideGrad_differentiable {p : V} (hp : p∈chartDomain) (ht : p 3=0)
    (i : Fin 4) (hi : i=1 ∨ i=2) (x : ℝ) :
    DifferentiableAt ℝ (sideGrad i x) p := by
  have h (j : Fin 4) : DifferentiableAt ℝ (fun p : V ↦ p j) p :=
    (PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 4 ↦ ℝ) j).differentiableAt
  have hs := side_pos (width_mem hp) i hi
  have hw : DifferentiableAt ℝ (fun q : V ↦ (q 1+q 2)⁻¹) p :=
    ((h 1).add (h 2)).inv (add_pos hp.1 hp.2.1).ne'
  have hg (j : Fin 3) := side_coordinate_differentiable hp ht i hi x j
  have hscale : DifferentiableAt ℝ (fun q : V ↦
      (gradientCoord x (sideParam i q) 1+1)/q i) p := by
    change DifferentiableAt ℝ (fun q : V ↦ (gradientCoord x (sideParam i q) 1+1)*(q i)⁻¹) p
    exact ((hg 1).add_const 1).fun_mul ((h i).inv hs.ne')
  apply (PiLp.continuousLinearEquiv 2 ℝ (fun _ : Fin 4 ↦ ℝ)).symm.differentiableAt.comp
  apply differentiableAt_pi.mpr
  intro j
  fin_cases j
  · exact hg 0
  · rcases hi with rfl|rfl
    · convert hscale.fun_sub hw using 1
      funext q
      simp [sideGrad,one_div,sub_eq_add_neg]
    · convert hw.neg using 1
      funext q
      simp [sideGrad,one_div,sub_eq_add_neg]
  · rcases hi with rfl|rfl
    · convert hw.neg using 1
      funext q
      simp [sideGrad,one_div,sub_eq_add_neg]
    · convert hscale.fun_sub hw using 1
      funext q
      simp [sideGrad,one_div,sub_eq_add_neg]
  · exact hg 2

/-- Almost-everywhere second differentiation at the normal truth. -/
theorem gradient_differentiable {p : V} (hp : p∈chartDomain) (ht : p 3=0)
    (x : ℝ) (hx : x≠p 0) :
    DifferentiableAt ℝ (gradient x) p := by
  have h0 := (PiLp.continuous_apply 2 (fun _ : Fin 4 ↦ ℝ) 0).continuousAt (x:=p)
  rcases lt_or_gt_of_ne hx with h|h
  · apply (sideGrad_differentiable hp ht 1 (Or.inl rfl) x).congr_of_eventuallyEq
    filter_upwards [h0.eventually (Ioi_mem_nhds h)] with u hu
    simp [gradient,show x<u 0 from hu]
  · apply (sideGrad_differentiable hp ht 2 (Or.inr rfl) x).congr_of_eventuallyEq
    filter_upwards [h0.eventually (Iio_mem_nhds h)] with u hu
    simp [gradient,not_lt_of_gt (show u 0<x from hu)]

local notation "pr" => PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 4 ↦ ℝ)

theorem normalizedParam_deriv_apply {p : V} (hp : p∈widthDomain)
    (i : Fin 4) (hi : i=1 ∨ i=2) (v : V) :
    fderiv ℝ (normalizedParam p i) p v=WithLp.toLp 2 ![v 0/p i,v i/p i,v 3] := by
  have h := (normalizedParam_deriv hp i hi).hasFDerivWithinAt (s:=univ)
  rw [hasFDerivWithinAt_piLp] at h
  ext j
  have hh := (h j).hasFDerivAt univ_mem
  have hs := side_pos hp i hi
  fin_cases j
  · have hd := (((pr 0).hasFDerivAt (x:=p)).sub_const (p 0)).const_mul (p i)⁻¹
    have hd' : HasFDerivAt (fun q : V ↦ (q 0-p 0)/p i) ((p i)⁻¹ • pr 0) p := by
      convert hd using 1
      funext q
      simp [div_eq_mul_inv,mul_comm]
    have he := hh.unique hd'
    simpa [div_eq_mul_inv,mul_comm] using congrArg (fun A : V →L[ℝ] ℝ ↦ A v) he
  · have hd := (((pr i).hasFDerivAt (x:=p)).log hs.ne').sub_const (log (p i))
    have hd' : HasFDerivAt (fun q : V ↦ log (q i/p i)) ((p i)⁻¹ • pr i) p := by
      apply hd.congr_of_eventuallyEq
      filter_upwards [widthDomain_open.mem_nhds hp] with q hq
      exact log_div (side_pos hq i hi).ne' hs.ne'
    have he := hh.unique hd'
    simpa [div_eq_mul_inv,mul_comm] using congrArg (fun A : V →L[ℝ] ℝ ↦ A v) he
  · exact congrArg (fun A : V →L[ℝ] ℝ ↦ A v) (hh.unique ((pr 3).hasFDerivAt (x:=p)))

noncomputable def normalizedRow (p : V) (i : Fin 4) (x : ℝ) (j : Fin 3) : V →L[ℝ] ℝ :=
  (Face.StudentT.hessianRow ((x-p 0)/p i) j).comp (fderiv ℝ (normalizedParam p i) p)

theorem coordinate_deriv {p : V} (hp : p∈chartDomain) (ht : p 3=0)
    (i : Fin 4) (hi : i=1 ∨ i=2) (x : ℝ) (j : Fin 3) :
    HasFDerivAt (fun q ↦ gradientCoord x (sideParam i q) j)
      (if j=0 then (p i)⁻¹ • normalizedRow p i x j else normalizedRow p i x j) p := by
  let y := (x-p 0)/p i
  have hd (j : Fin 3) : HasFDerivAt (fun q : V ↦ gradientCoord y (normalizedParam p i q) j)
      (normalizedRow p i x j) p := by
    have h' : HasFDerivAt (fun r ↦ gradientCoord y r j) (Face.StudentT.hessianRow y j) (normalizedParam p i p) := by
      rw [normalizedParam_truth (width_mem hp) ht i hi]
      exact Face.StudentT.gradientCoord_deriv_zero y j
    exact h'.comp p (normalizedParam_deriv (width_mem hp) i hi)
  fin_cases j
  · change HasFDerivAt (fun q ↦ gradientCoord x (sideParam i q) 0) (if (0:Fin 3)=0 then (p i)⁻¹ • normalizedRow p i x 0 else normalizedRow p i x 0) p
    rw [ite_eq_left (rfl : (0:Fin 3)=0)]
    have hh := (hd 0).const_mul (p i)⁻¹
    apply hh.congr_of_eventuallyEq
    filter_upwards [widthDomain_open.mem_nhds (width_mem hp)] with q hq
    have h := (normalized_gradient (width_mem hp) hq i hi x).1
    simpa [y,div_eq_mul_inv,mul_comm] using h
  · change HasFDerivAt (fun q ↦ gradientCoord x (sideParam i q) 1) (if (1:Fin 3)=0 then (p i)⁻¹ • normalizedRow p i x 1 else normalizedRow p i x 1) p
    rw [ite_eq_right (by decide : (1:Fin 3)≠0)]
    apply (hd 1).congr_of_eventuallyEq
    filter_upwards [widthDomain_open.mem_nhds (width_mem hp)] with q hq
    exact (normalized_gradient (width_mem hp) hq i hi x).2.1
  · change HasFDerivAt (fun q ↦ gradientCoord x (sideParam i q) 2) (if (2:Fin 3)=0 then (p i)⁻¹ • normalizedRow p i x 2 else normalizedRow p i x 2) p
    rw [ite_eq_right (by decide : (2:Fin 3)≠0)]
    apply (hd 2).congr_of_eventuallyEq
    filter_upwards [widthDomain_open.mem_nhds (width_mem hp)] with q hq
    exact (normalized_gradient (width_mem hp) hq i hi x).2.2

theorem normalizedRow_apply {p : V} (hp : p∈widthDomain)
    (i : Fin 4) (hi : i=1 ∨ i=2) (x : ℝ) (j : Fin 3) (v : V) :
    let z := (x-p 0)/p i
    normalizedRow p i x j v =
      ![-v 0/p i-(2*z)*(v i/p i)+(z-z^3)*v 3,
        -(2*z)*(v 0/p i)-(2*z^2)*(v i/p i)+(z^2-z^4)*v 3,
        (z-z^3)*(v 0/p i)+(z^2-z^4)*(v i/p i)+(z^4/2-z^6/3)*v 3] j := by
  dsimp only
  unfold normalizedRow
  rw [ContinuousLinearMap.comp_apply,normalizedParam_deriv_apply hp i hi]
  fin_cases j <;> simp [Face.StudentT.hessianRow,coordCLM_apply] <;> ring

noncomputable def sideScaleRow (p : V) (i : Fin 4) (x : ℝ) : V →L[ℝ] ℝ :=
  (p i)⁻¹ • normalizedRow p i x 1 -
    (((x-p 0)/p i)^2/(p i)^2) • pr i

noncomputable def widthRow (p : V) : V →L[ℝ] ℝ :=
  ((p 1+p 2)^2)⁻¹ • (pr 1+pr 2)

noncomputable def sideHessRow (p : V) (i : Fin 4) (x : ℝ) (j : Fin 4) : V →L[ℝ] ℝ :=
  ![(p i)⁻¹ • normalizedRow p i x 0,
    (if i=1 then sideScaleRow p i x else 0)+widthRow p,
    (if i=2 then sideScaleRow p i x else 0)+widthRow p,
    normalizedRow p i x 2] j

theorem width_deriv {p : V} (hp : p∈chartDomain) :
    HasFDerivAt (fun q : V ↦ -(q 1+q 2)⁻¹) (widthRow p) p := by
  have h := ((pr 1).hasFDerivAt (x:=p)).add ((pr 2).hasFDerivAt (x:=p))
  have hh := ((hasDerivAt_inv (add_pos hp.1 hp.2.1).ne').comp_hasFDerivAt p h).neg
  convert hh using 1
  · rfl
  · ext v
    simp [widthRow]
    ring

theorem sideScale_deriv {p : V} (hp : p∈chartDomain) (ht : p 3=0)
    (i : Fin 4) (hi : i=1 ∨ i=2) (x : ℝ) :
    HasFDerivAt (fun q : V ↦ (gradientCoord x (sideParam i q) 1+1)/q i)
      (sideScaleRow p i x) p := by
  have hg := coordinate_deriv hp ht i hi x 1
  rw [ite_eq_right (by decide : (1:Fin 3)≠0)] at hg
  have hinv := (hasDerivAt_inv (side_pos (width_mem hp) i hi).ne').comp_hasFDerivAt p
    ((pr i).hasFDerivAt (x:=p))
  have hh := (hg.const_add 1).mul hinv
  obtain ⟨_,h1,_⟩ := side_gradient hp ht i hi x
  convert hh using 1
  · funext q
    simp [div_eq_mul_inv, add_comm]
  · ext v
    simp [sideScaleRow,h1,div_eq_mul_inv]
    ring

theorem sideHessRow_deriv {p : V} (hp : p∈chartDomain) (ht : p 3=0)
    (i : Fin 4) (hi : i=1 ∨ i=2) (x : ℝ) (j : Fin 4) :
    HasFDerivAt (fun q ↦ sideGrad i x q j) (sideHessRow p i x j) p := by
  fin_cases j
  · have h := coordinate_deriv hp ht i hi x 0
    simpa [sideGrad,sideHessRow] using h
  · rcases hi with rfl|rfl
    · have h := (sideScale_deriv hp ht 1 (Or.inl rfl) x).add (width_deriv hp)
      convert h using 1
      · funext q
        simp [sideGrad,one_div,sub_eq_add_neg]
      · simp [sideHessRow]
    · convert width_deriv hp using 1
      · funext q
        simp [sideGrad,one_div,sub_eq_add_neg]
      · simp [sideHessRow]
  · rcases hi with rfl|rfl
    · convert width_deriv hp using 1
      · funext q
        simp [sideGrad,one_div,sub_eq_add_neg]
      · simp [sideHessRow]
    · have h := (sideScale_deriv hp ht 2 (Or.inr rfl) x).add (width_deriv hp)
      convert h using 1
      · funext q
        simp [sideGrad,one_div,sub_eq_add_neg]
      · simp [sideHessRow]
  · have h := coordinate_deriv hp ht i hi x 2
    simpa [sideGrad,sideHessRow] using h

noncomputable def hessianRow (p : V) (x : ℝ) (j : Fin 4) : V →L[ℝ] ℝ :=
  if x<p 0 then sideHessRow p 1 x j else sideHessRow p 2 x j

theorem hessianRow_deriv {p : V} (hp : p∈chartDomain) (ht : p 3=0)
    (x : ℝ) (hx : x≠p 0) (j : Fin 4) :
    HasFDerivAt (fun q ↦ gradient x q j) (hessianRow p x j) p := by
  have h0 := (PiLp.continuous_apply 2 (fun _ : Fin 4 ↦ ℝ) 0).continuousAt (x:=p)
  rcases lt_or_gt_of_ne hx with h|h
  · rw [hessianRow,ite_eq_left h]
    apply (sideHessRow_deriv hp ht 1 (Or.inl rfl) x j).congr_of_eventuallyEq
    filter_upwards [h0.eventually (Ioi_mem_nhds h)] with q hq
    simp [gradient,show x<q 0 from hq]
  · rw [hessianRow,ite_eq_right (not_lt_of_gt h)]
    apply (sideHessRow_deriv hp ht 2 (Or.inr rfl) x j).congr_of_eventuallyEq
    filter_upwards [h0.eventually (Iio_mem_nhds h)] with q hq
    simp [gradient,not_lt_of_gt (show q 0<x from hq)]

end Asymptotics.TwoPieceStudentNormalLocal
