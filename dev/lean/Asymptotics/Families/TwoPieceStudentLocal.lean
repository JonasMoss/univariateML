module

public import Asymptotics.Families.TwoPieceStudentBase
public import Asymptotics.Families.RelativeScoreLLN
import all Asymptotics.Families.StudentCommon
import all Asymptotics.Families.StudentRegular
import Mathlib.Analysis.Calculus.FDeriv.WithLp
import Mathlib.Analysis.InnerProductSpace.Adjoint
import Mathlib.Analysis.Analytic.Uniqueness

set_option linter.style.header false

/-! # C1 two-piece Student scores on the full reported domain -/
@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal NNReal InnerProductSpace

namespace Asymptotics.TwoPieceStudentRegular

local notation "pr" => PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 4 ↦ ℝ)

theorem side_pos {q : V} (hq : q∈localDomain) (i : Fin 4) (hi : i=1 ∨ i=2) : 0<q i := by
  rcases hi with rfl|rfl
  · exact hq.1
  · exact hq.2.1

theorem sideParam_smooth (i : Fin 4) (hi : i=1 ∨ i=2) :
    ContDiffOn ℝ 3 (sideParam i) localDomain := by
  have h (j : Fin 4) : ContDiff ℝ 3 (fun q : V ↦ q j) := (pr j).contDiff
  apply (PiLp.continuousLinearEquiv 2 ℝ (fun _ : Fin 3 ↦ ℝ)).symm.contDiff.comp_contDiffOn
  apply contDiffOn_pi.mpr
  intro j
  fin_cases j
  · exact (h 0).contDiffOn
  · exact (h i).contDiffOn.log (fun q hq ↦ (side_pos hq i hi).ne')
  · exact (h 3).contDiffOn

noncomputable def correction (i : Fin 4) (q : V) := log (2*q i/(q 1+q 2))

theorem correction_smooth (i : Fin 4) (hi : i=1 ∨ i=2) : ContDiffOn ℝ 3 (correction i) localDomain := by
  have h (j : Fin 4) : ContDiff ℝ 3 (fun q : V ↦ q j) := (pr j).contDiff
  exact ((contDiffOn_const.mul (h i).contDiffOn).div ((h 1).add (h 2)).contDiffOn (s:=localDomain)
    (fun q hq ↦ (add_pos hq.1 hq.2.1).ne')).log
    (fun q hq ↦ (div_pos (mul_pos two_pos (side_pos hq i hi)) (add_pos hq.1 hq.2.1)).ne')

noncomputable def Dside (i : Fin 4) (q : V) := fderiv ℝ (sideParam i) q
noncomputable def Cgrad (i : Fin 4) (q : V) : V :=
  (InnerProductSpace.toDual ℝ V).symm (fderiv ℝ (correction i) q)

theorem Dside_smooth (i : Fin 4) (hi : i=1 ∨ i=2) :
    ContDiffOn ℝ 2 (Dside i) localDomain :=
  (sideParam_smooth i hi).fderiv_of_isOpen localDomain_open (by norm_num)

theorem Cgrad_smooth (i : Fin 4) (hi : i=1 ∨ i=2) :
    ContDiffOn ℝ 2 (Cgrad i) localDomain :=
  (InnerProductSpace.toDual ℝ V).symm.toContinuousLinearEquiv.contDiff.comp_contDiffOn
    ((correction_smooth i hi).fderiv_of_isOpen localDomain_open (by norm_num))

theorem Dside_deriv {q : V} (hq : q∈localDomain) (i : Fin 4) (hi : i=1 ∨ i=2) :
    HasFDerivAt (sideParam i) (Dside i q) q :=
  (((sideParam_smooth i hi).differentiableOn (by norm_num) q hq).differentiableAt
    (localDomain_open.mem_nhds hq)).hasFDerivAt

theorem Dside_apply {q : V} (hq : q∈localDomain) (i : Fin 4) (hi : i=1 ∨ i=2) (v : V) :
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

theorem correction_deriv {q : V} (hq : q∈localDomain) (i : Fin 4) (hi : i=1 ∨ i=2) :
    HasFDerivAt (correction i) (innerSL ℝ (Cgrad i q)) q := by
  have h := (((correction_smooth i hi).differentiableOn (by norm_num) q hq).differentiableAt
    (localDomain_open.mem_nhds hq)).hasFDerivAt
  refine h.congr_fderiv ?_
  change _ = (InnerProductSpace.toDual ℝ V) (Cgrad i q)
  rw [Cgrad,LinearIsometryEquiv.apply_symm_apply]

theorem correction_inner {q : V} (hq : q∈localDomain) (i : Fin 4) (hi : i=1 ∨ i=2) (v : V) :
    ⟪Cgrad i q,v⟫_ℝ=v i/q i-(v 1+v 2)/(q 1+q 2) := by
  have ha := ((pr i).hasFDerivAt (x:=q)).log (side_pos hq i hi).ne'
  have hb := (((pr 1).hasFDerivAt (x:=q)).add ((pr 2).hasFDerivAt (x:=q))).log
    (add_pos hq.1 hq.2.1).ne'
  have h := (ha.sub hb).const_add (log 2)
  have he : (fun u : V ↦ log 2+(log (u i)-log (u 1+u 2)))=ᶠ[𝓝 q] correction i := by
    filter_upwards [localDomain_open.mem_nhds hq] with u hu
    rw [correction,log_div (mul_pos two_pos (side_pos hu i hi)).ne'
      (add_pos hu.1 hu.2.1).ne',log_mul two_ne_zero (side_pos hu i hi).ne']
    ring
  have hh := (correction_deriv hq i hi).unique (h.congr_of_eventuallyEq he.symm)
  have hv := congrArg (fun A : V →L[ℝ] ℝ ↦ A v) hh
  simpa [div_eq_mul_inv,mul_comm,mul_add,add_mul] using hv

noncomputable def naturalSideGrad (i : Fin 4) (x : ℝ) (q : V) : V :=
  (Dside i q).adjoint (StudentCommon.gradient x (sideParam i q))+Cgrad i q

theorem naturalSide_deriv {q : V} (hq : q∈localDomain) (i : Fin 4) (hi : i=1 ∨ i=2) (x : ℝ) :
    HasFDerivAt (sideLog i x) (innerSL ℝ (naturalSideGrad i x q)) q := by
  have h := ((StudentCommon.hasFDerivAt_logDensity x (show 0<(sideParam i q) 2 from hq.2.2.1)).comp q
    (Dside_deriv hq i hi)).add (correction_deriv hq i hi)
  refine h.congr_fderiv ?_
  ext v
  change ⟪StudentCommon.gradient x (sideParam i q),Dside i q v⟫_ℝ+⟪Cgrad i q,v⟫_ℝ=
    ⟪naturalSideGrad i x q,v⟫_ℝ
  rw [naturalSideGrad,inner_add_left,ContinuousLinearMap.adjoint_inner_left]

theorem naturalSide_inner {q : V} (hq : q∈localDomain) (i : Fin 4) (hi : i=1 ∨ i=2) (x : ℝ) (v : V) :
    ⟪naturalSideGrad i x q,v⟫_ℝ =
      StudentCommon.scoreCoord x (sideParam i q) 0*v 0+
      (StudentCommon.scoreCoord x (sideParam i q) 1+1)*(v i/q i)+
      StudentCommon.scoreCoord x (sideParam i q) 2*v 3-(v 1+v 2)/(q 1+q 2) := by
  rw [naturalSideGrad,inner_add_left,ContinuousLinearMap.adjoint_inner_left,Dside_apply hq i hi,
    correction_inner hq i hi]
  simp [StudentCommon.gradient,PiLp.inner_apply,Fin.sum_univ_three]
  ring

theorem naturalSide_mode {q : V} (hq : q∈localDomain) (i : Fin 4) (hi : i=1 ∨ i=2) (v : V) :
    ⟪naturalSideGrad i (q 0) q,v⟫_ℝ =
      deriv StudentCommon.normalizer (q 3)*v 3-(v 1+v 2)/(q 1+q 2) := by
  rw [naturalSide_inner hq i hi]
  simp [StudentCommon.scoreCoord,StudentCommon.residual,StudentCommon.denominator,sideParam]

theorem naturalSide_join {q : V} (hq : q∈localDomain) :
    naturalSideGrad 1 (q 0) q=naturalSideGrad 2 (q 0) q := by
  apply ext_inner_right ℝ
  intro v
  rw [naturalSide_mode hq 1 (Or.inl rfl),naturalSide_mode hq 2 (Or.inr rfl)]

noncomputable def naturalGrad (x : ℝ) (q : V) : V :=
  if x<q 0 then naturalSideGrad 1 x q else naturalSideGrad 2 x q

theorem natural_deriv {q : V} (hq : q∈localDomain) (x : ℝ) :
    HasFDerivAt (chartLog x) (innerSL ℝ (naturalGrad x q)) q := by
  have h0 := (PiLp.continuous_apply 2 (fun _ : Fin 4 ↦ ℝ) 0).continuousAt (x:=q)
  by_cases hL : x<q 0
  · rw [naturalGrad,if_pos hL]
    apply (naturalSide_deriv hq 1 (Or.inl rfl) x).congr_of_eventuallyEq
    filter_upwards [h0.eventually (Ioi_mem_nhds hL)] with u hu
    simp [chartLog,hu]
  by_cases hR : q 0<x
  · rw [naturalGrad,if_neg hL]
    apply (naturalSide_deriv hq 2 (Or.inr rfl) x).congr_of_eventuallyEq
    filter_upwards [h0.eventually (Iio_mem_nhds hR)] with u hu
    simp [chartLog,not_lt_of_ge hu.le]
  have he : x=q 0 := le_antisymm (le_of_not_gt hR) (le_of_not_gt hL)
  rw [naturalGrad,if_neg hL]
  let A := localDomain ∩ {u : V | x≤u 0}
  let B := localDomain ∩ {u : V | u 0≤x}
  have hU : A∪B=localDomain := by
    ext u; simp [A,B]; constructor
    · rintro (⟨h,_⟩|⟨h,_⟩) <;> exact h
    · intro h; exact (le_total x (u 0)).elim (fun hh ↦ Or.inl ⟨h,hh⟩) (fun hh ↦ Or.inr ⟨h,hh⟩)
  apply HasFDerivWithinAt.hasFDerivAt (s:=A∪B) _ (hU ▸ localDomain_open.mem_nhds hq)
  apply HasFDerivWithinAt.union
  · have hh := (naturalSide_deriv hq 1 (Or.inl rfl) x).hasFDerivWithinAt (s:=A)
    rw [show naturalSideGrad 1 x q=naturalSideGrad 2 x q by rw [he,naturalSide_join hq]] at hh
    apply hh.congr
    · intro u hu
      have hle : x≤u 0 := hu.2
      rcases hle.eq_or_lt with heq|hlt
      · rw [chartLog,if_neg (by linarith : ¬x<u 0),heq,sideLog_at_mode (local_subset hu.1)]
      · rw [chartLog,if_pos hlt]
    · rw [chartLog,if_neg hL,he,sideLog_at_mode (local_subset hq)]
  · apply (naturalSide_deriv hq 2 (Or.inr rfl) x).hasFDerivWithinAt.congr
    · intro u hu
      rw [chartLog,if_neg (not_lt_of_ge (show u 0≤x from hu.2))]
    · rw [chartLog,if_neg hL]

theorem naturalSide_differentiableAt {q : V} (hq : q∈localDomain) (i : Fin 4)
    (hi : i=1 ∨ i=2) (x : ℝ) : DifferentiableAt ℝ (naturalSideGrad i x) q := by
  have hD := ((Dside_smooth i hi).differentiableOn (by norm_num) q hq).differentiableAt
    (localDomain_open.mem_nhds hq)
  have hA : DifferentiableAt ℝ (fun q : V ↦ (Dside i q).adjoint) q :=
    (ContinuousLinearMap.adjoint (𝕜:=ℝ) (E:=V) (F:=S)).toContinuousLinearEquiv.differentiableAt.comp q hD
  have hG := (StudentCommon.hasFDerivAt_gradient x (show 0<(sideParam i q) 2 from hq.2.2.1)).differentiableAt.comp q
    (Dside_deriv hq i hi).differentiableAt
  have hC := ((Cgrad_smooth i hi).differentiableOn (by norm_num) q hq).differentiableAt
    (localDomain_open.mem_nhds hq)
  exact (hA.clm_apply hG).add hC

theorem naturalGrad_differentiableAt {q : V} (hq : q∈localDomain) (x : ℝ) (hx : x≠q 0) :
    DifferentiableAt ℝ (naturalGrad x) q := by
  have h0 := (PiLp.continuous_apply 2 (fun _ : Fin 4 ↦ ℝ) 0).continuousAt (x:=q)
  rcases lt_or_gt_of_ne hx with h|h
  · apply (naturalSide_differentiableAt hq 1 (Or.inl rfl) x).congr_of_eventuallyEq
    filter_upwards [h0.eventually (Ioi_mem_nhds h)] with u hu
    simp [naturalGrad,hu]
  · apply (naturalSide_differentiableAt hq 2 (Or.inr rfl) x).congr_of_eventuallyEq
    filter_upwards [h0.eventually (Iio_mem_nhds h)] with u hu
    simp [naturalGrad,not_lt_of_ge hu.le]

noncomputable def Dchart (p : V) : V →L[ℝ] V := fderiv ℝ chart p

theorem Dchart_smooth : ContDiffOn ℝ 2 Dchart domain :=
  chart_smooth.fderiv_of_isOpen domain_open (by norm_num)

theorem chart_deriv {p : V} (hp : p∈domain) : HasFDerivAt chart (Dchart p) p :=
  ((chart_smooth.differentiableOn (by norm_num) p hp).differentiableAt (domain_open.mem_nhds hp)).hasFDerivAt

noncomputable def gradient (x : ℝ) (p : V) : V :=
  (Dchart p).adjoint (naturalGrad x (chart p))

noncomputable def scoreCoord (x : ℝ) (p : V) (i : Fin 4) : ℝ := gradient x p i

theorem log_deriv (x : ℝ) {p : V} (hp : p∈domain) :
    HasFDerivAt (logDensity x) (innerSL ℝ (gradient x p)) p := by
  have h := (natural_deriv (chart_mem hp) x).comp p (chart_deriv hp)
  refine h.congr_fderiv ?_
  ext v
  change ⟪naturalGrad x (chart p),Dchart p v⟫_ℝ=
    ⟪(Dchart p).adjoint (naturalGrad x (chart p)),v⟫_ℝ
  exact (ContinuousLinearMap.adjoint_inner_left _ _ _).symm

noncomputable def hessian (x : ℝ) (p : V) : V →L[ℝ] V := fderiv ℝ (gradient x) p

theorem gradient_deriv (x : ℝ) {p : V} (hp : p∈domain) (hx : x≠chart p 0) :
    HasFDerivAt (gradient x) (hessian x p) p := by
  have hD := ((Dchart_smooth.differentiableOn (by norm_num) p hp).differentiableAt
    (domain_open.mem_nhds hp))
  have hA : DifferentiableAt ℝ (fun q : V ↦ (Dchart q).adjoint) p :=
    (ContinuousLinearMap.adjoint (𝕜:=ℝ) (E:=V) (F:=V)).toContinuousLinearEquiv.differentiableAt.comp p hD
  have hG := (naturalGrad_differentiableAt (chart_mem hp) x hx).comp p (chart_deriv hp).differentiableAt
  exact (hA.clm_apply hG).hasFDerivAt

theorem chart_deriv_injective {p : V} (hp : p∈domain) : Function.Injective (Dchart p) := by
  have hq := chart_mem hp
  have h := ((report_smooth.differentiableOn (by norm_num) (chart p) hq).differentiableAt
    (localDomain_open.mem_nhds hq)).hasFDerivAt
  have h' := h.comp p (chart_deriv hp)
  have he : (report ∘ chart)=ᶠ[𝓝 p] id := by
    filter_upwards [domain_open.mem_nhds hp] with q hq'
    exact report_chart hq'
  have hid := (h'.congr_of_eventuallyEq he.symm).unique (hasFDerivAt_id (𝕜:=ℝ) p)
  intro a b hab
  have ha := congrArg (fun A : V→L[ℝ] V ↦ A a) hid
  have hb := congrArg (fun A : V→L[ℝ] V ↦ A b) hid
  exact ha.symm.trans ((congrArg (fderiv ℝ report (chart p)) hab).trans hb)

theorem smooth_bounds {F : Type*} [NormedAddCommGroup F] [NormedSpace ℝ F]
    {D K : Set V} (hD : IsOpen D) (hK : IsCompact K) (hKD : K⊆D) (hconv : Convex ℝ K)
    {f : V → F} (hf : ContDiffOn ℝ 1 f D) :
    ∃ B>0, (∀ q∈K, ‖f q‖≤B) ∧ (∀ q t, q∈K → t∈K → ‖f q-f t‖≤B*‖q-t‖) := by
  obtain ⟨A,hA⟩ := (hK.image_of_continuousOn (hf.continuousOn.mono hKD)).isBounded.exists_norm_le
  obtain ⟨B,hB⟩ := (hK.image_of_continuousOn ((hf.continuousOn_fderiv_of_isOpen hD
    (by norm_num)).mono hKD)).isBounded.exists_norm_le
  let C := |A|+|B|+1
  refine ⟨C,by dsimp [C]; positivity,fun q hq ↦ ?_,fun q t hq ht ↦ ?_⟩
  · exact (hA _ (mem_image_of_mem _ hq)).trans (by dsimp [C]; linarith [le_abs_self A,abs_nonneg B])
  · exact Convex.norm_image_sub_le_of_norm_hasFDerivWithin_le (𝕜:=ℝ)
      (f:=f) (f':=fderiv ℝ f) (C:=C)
      (fun q hq ↦ ((hf.differentiableOn (by norm_num) q (hKD hq)).differentiableAt
        (hD.mem_nhds (hKD hq))).hasFDerivAt.hasFDerivWithinAt)
      (fun q hq ↦ (hB _ (mem_image_of_mem _ hq)).trans (by dsimp [C]; linarith [le_abs_self B,abs_nonneg A]))
      hconv ht hq


open StudentSmallDf (weight weight_one weight_continuous)

theorem student_score_bounds {K : Set S} (hK : IsCompact K)
    (hKD : K⊆StudentSmallDf.posDomain) {b : ℝ} (hb : 0<b) :
    ∃ C>0, (∀ x p,p∈K → ‖StudentCommon.gradient x p‖≤C*weight b x) ∧
      (∀ x p q,p∈K → q∈K →
        ‖StudentCommon.gradient x p-StudentCommon.gradient x q‖≤C*weight b x*‖p-q‖) := by
  by_cases hn : K.Nonempty
  · obtain ⟨p,hp,hmin⟩ := hK.exists_isMinOn hn (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 2).continuousOn
    obtain ⟨R,hR⟩ := hK.isBounded.exists_norm_le
    let T : Set S := Metric.closedBall 0 |R| ∩ {q | p 2≤q 2}
    have hT : IsCompact T := (isCompact_closedBall _ _).inter_right
      (isClosed_le continuous_const (PiLp.continuous_apply 2 _ 2))
    have hTD : T⊆StudentSmallDf.posDomain := fun q hq ↦ (show 0<p 2 from hKD hp).trans_le hq.2
    have hKT : K⊆T := by intro q hq; exact ⟨by simpa [dist_zero_right] using (hR q hq).trans (le_abs_self R),hmin hq⟩
    have hconv : Convex ℝ T := (convex_closedBall _ _).inter
      ((convex_Ici (p 2)).linear_preimage (PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 3 ↦ ℝ) 2).toLinearMap)
    obtain ⟨B,hB,hbound⟩ := StudentSmallDf.compact_derivative_envelopes hT hTD hb
    let C := 1+B
    refine ⟨C,by dsimp [C]; positivity,fun x q hq ↦ ?_,fun x q t hq ht ↦ ?_⟩
    · have h := (hbound x q (hKT hq)).2
      have hw := weight_one hb.le x
      dsimp [C]
      nlinarith only [h,sq_nonneg (‖StudentCommon.gradient x q‖-1),norm_nonneg (StudentCommon.gradient x q),
        mul_nonneg hB.le (show 0≤weight b x from zero_le_one.trans hw),hw]
    · exact Convex.norm_image_sub_le_of_norm_hasFDerivWithin_le
        (f:=StudentCommon.gradient x) (f':=StudentCommon.hessian x) (C:=C*weight b x) (𝕜:=ℝ)
        (fun u hu ↦ (StudentCommon.hasFDerivAt_gradient x (hTD hu)).hasFDerivWithinAt)
        (fun u hu ↦ ((hbound x u hu).1).trans (mul_le_mul_of_nonneg_right
          (by dsimp [C]; linarith) (zero_le_one.trans (weight_one hb.le x))))
        hconv (hKT ht) (hKT hq)
  · exact ⟨1,one_pos,fun x q hq ↦ False.elim (hn ⟨q,hq⟩),fun x q t hq ht ↦ False.elim (hn ⟨q,hq⟩)⟩

theorem naturalSide_bounds {K : Set V} (hK : IsCompact K) (hKD : K⊆localDomain)
    (hconv : Convex ℝ K) {b : ℝ} (hb : 0<b) (i : Fin 4) (hi : i=1 ∨ i=2) :
    ∃ C>0, (∀ x q,q∈K → ‖naturalSideGrad i x q‖≤C*weight b x) ∧
      (∀ x q t,q∈K → t∈K →
        ‖naturalSideGrad i x q-naturalSideGrad i x t‖≤C*weight b x*‖q-t‖) := by
  obtain ⟨A,hA,hAb,hAl⟩ := smooth_bounds localDomain_open hK hKD hconv
    ((sideParam_smooth i hi).of_le (by norm_num))
  obtain ⟨D,hD,hDb,hDl⟩ := smooth_bounds localDomain_open hK hKD hconv
    ((Dside_smooth i hi).of_le (by norm_num))
  obtain ⟨F,hF,hFb,hFl⟩ := smooth_bounds localDomain_open hK hKD hconv
    ((Cgrad_smooth i hi).of_le (by norm_num))
  obtain ⟨B,hB,hBb,hBl⟩ := student_score_bounds
    (hK.image_of_continuousOn ((sideParam_smooth i hi).continuousOn.mono hKD))
    (by rintro _ ⟨q,hq,rfl⟩; exact (hKD hq).2.2.1) hb
  let C := D*B*(A+2)+F
  have hC : 0<C := by dsimp [C]; positivity
  refine ⟨C,hC,fun x q hq ↦ ?_,fun x q t hq ht ↦ ?_⟩
  · unfold naturalSideGrad
    refine (norm_add_le _ _).trans ?_
    have h := (Dside i q).adjoint.le_opNorm (StudentCommon.gradient x (sideParam i q))
    rw [LinearIsometryEquiv.norm_map] at h
    have h' := mul_le_mul (hDb q hq) (hBb x (sideParam i q) (mem_image_of_mem _ hq)) (norm_nonneg _) hD.le
    have hF' := mul_le_mul_of_nonneg_left (weight_one hb.le x) hF.le
    dsimp [C]
    nlinarith only [h,h',hFb q hq,hF',show 0≤D*B*(A+1)*weight b x by positivity [zero_le_one.trans (weight_one hb.le x)]]
  · let g := fun q : V ↦ StudentCommon.gradient x (sideParam i q)
    have he : naturalSideGrad i x q-naturalSideGrad i x t=
      (Dside i q).adjoint (g q-g t)+((Dside i q).adjoint-(Dside i t).adjoint) (g t)+(Cgrad i q-Cgrad i t) := by
      simp only [naturalSideGrad,g,map_sub,ContinuousLinearMap.sub_apply]; abel
    rw [he]
    refine (norm_add_le _ _).trans ((add_le_add (norm_add_le _ _) le_rfl).trans ?_)
    have h1 := (Dside i q).adjoint.le_opNorm (g q-g t)
    rw [LinearIsometryEquiv.norm_map] at h1
    have h2 := ((Dside i q).adjoint-(Dside i t).adjoint).le_opNorm (g t)
    rw [← map_sub,LinearIsometryEquiv.norm_map,map_sub] at h2
    have hgl := hBl x (sideParam i q) (sideParam i t) (mem_image_of_mem _ hq) (mem_image_of_mem _ ht)
    have hgb := hgl.trans (mul_le_mul_of_nonneg_left (hAl q t hq ht)
      (by positivity [zero_le_one.trans (weight_one hb.le x)]))
    have h1' := mul_le_mul (hDb q hq) hgb (norm_nonneg _) hD.le
    have h2' := mul_le_mul (hDl q t hq ht) (hBb x (sideParam i t) (mem_image_of_mem _ ht)) (norm_nonneg _) (by positivity)
    change ‖Dside i q‖*‖g q-g t‖≤_ at h1'
    change ‖Dside i q-Dside i t‖*‖g t‖≤_ at h2'
    have h3 := hFl q t hq ht
    have h4 := mul_le_mul_of_nonneg_right (mul_le_mul_of_nonneg_left (weight_one hb.le x) hF.le) (norm_nonneg (q-t))
    dsimp [C]
    nlinarith only [h1,h2,h1',h2',h3,h4,
      show 0≤D*B*weight b x*‖q-t‖ by positivity [zero_le_one.trans (weight_one hb.le x)]]

theorem join_between {K : Set V} (hconv : Convex ℝ K) {q t : V}
    (hq : q∈K) (ht : t∈K) {x : ℝ} (hL : x<q 0) (hR : t 0≤x) :
    ∃ u∈K, u 0=x ∧ ‖q-u‖≤‖q-t‖ ∧ ‖t-u‖≤‖q-t‖ := by
  let a := (x-t 0)/(q 0-t 0)
  have hd : 0<q 0-t 0 := sub_pos.mpr (hR.trans_lt hL)
  have ha : 0≤a := div_nonneg (sub_nonneg.mpr hR) hd.le
  have ha1 : a≤1 := (div_le_one hd).2 (by linarith)
  let u := a • q + (1-a) • t
  have hu : u∈K := hconv hq ht ha (sub_nonneg.mpr ha1) (by ring)
  refine ⟨u,hu,?_,?_,?_⟩
  · change a*q 0+(1-a)*t 0=x
    dsimp [a]
    field_simp [hd.ne'] <;> ring
  · have he : q-u=(1-a) • (q-t) := by unfold u; module
    rw [he,norm_smul,Real.norm_of_nonneg (sub_nonneg.mpr ha1)]
    exact mul_le_of_le_one_left (norm_nonneg _) (by linarith)
  · have he : t-u=(-a) • (q-t) := by unfold u; module
    rw [he,norm_smul,Real.norm_eq_abs,abs_neg,abs_of_nonneg ha]
    exact mul_le_of_le_one_left (norm_nonneg _) ha1

theorem natural_bounds {K : Set V} (hK : IsCompact K) (hKD : K⊆localDomain)
    (hc : Convex ℝ K) {b : ℝ} (hb : 0<b) :
    ∃ B>0, (∀ x q,q∈K → ‖naturalGrad x q‖≤B*weight b x) ∧
      (∀ x q t,q∈K → t∈K →
        ‖naturalGrad x q-naturalGrad x t‖≤B*weight b x*‖q-t‖) := by
  obtain ⟨A,hA,hAb,hAl⟩ := naturalSide_bounds hK hKD hc hb 1 (Or.inl rfl)
  obtain ⟨B,hB,hBb,hBl⟩ := naturalSide_bounds hK hKD hc hb 2 (Or.inr rfl)
  have hw (x : ℝ) : 0≤weight b x := zero_le_one.trans (weight_one hb.le x)
  refine ⟨A+B,by positivity,fun x q hq ↦ ?_,fun x q t hq ht ↦ ?_⟩
  · unfold naturalGrad
    split
    · exact (hAb x q hq).trans (mul_le_mul_of_nonneg_right (by linarith) (hw x))
    · exact (hBb x q hq).trans (mul_le_mul_of_nonneg_right (by linarith) (hw x))
  · have hcross (q t : V) (hq : q∈K) (ht : t∈K) (hL : x<q 0) (hR : t 0≤x) :
        ‖naturalGrad x q-naturalGrad x t‖≤(A+B)*weight b x*‖q-t‖ := by
      obtain ⟨u,hu,hmode,hqu,htu⟩ := join_between hc hq ht hL hR
      have he : naturalSideGrad 1 x u=naturalSideGrad 2 x u := by rw [← hmode,naturalSide_join (hKD hu)]
      rw [naturalGrad,if_pos hL,naturalGrad,if_neg (not_lt_of_ge hR)]
      have hdiff : naturalSideGrad 1 x q-naturalSideGrad 2 x t=
        (naturalSideGrad 1 x q-naturalSideGrad 1 x u)+(naturalSideGrad 2 x u-naturalSideGrad 2 x t) := by rw [he]; abel
      rw [hdiff]
      have h1 := (hAl x q u hq hu).trans (mul_le_mul_of_nonneg_left hqu (by positivity [hw x]))
      have htu' : ‖u-t‖≤‖q-t‖ := (norm_sub_rev u t).trans_le htu
      have h2 := (hBl x u t hu ht).trans (mul_le_mul_of_nonneg_left
        htu' (by positivity [hw x]))
      exact (norm_add_le _ _).trans (by nlinarith only [h1,h2])
    by_cases hqL : x<q 0 <;> by_cases htL : x<t 0
    · rw [naturalGrad,if_pos hqL,naturalGrad,if_pos htL]
      exact (hAl x q t hq ht).trans (mul_le_mul_of_nonneg_right
        (mul_le_mul_of_nonneg_right (by linarith) (hw x)) (norm_nonneg _))
    · exact hcross q t hq ht hqL (le_of_not_gt htL)
    · rw [norm_sub_rev q t,norm_sub_rev (naturalGrad x q) _]
      exact hcross t q ht hq htL (le_of_not_gt hqL)
    · rw [naturalGrad,if_neg hqL,naturalGrad,if_neg htL]
      exact (hBl x q t hq ht).trans (mul_le_mul_of_nonneg_right
        (mul_le_mul_of_nonneg_right (by linarith) (hw x)) (norm_nonneg _))

theorem local_score_envelopes {p : V} (hp : p∈domain) {b : ℝ} (hb : 0<b) :
    ∃ r>0, Metric.closedBall p r⊆domain ∧
      ∃ B>0, (∀ x q,q∈Metric.closedBall p r → ‖gradient x q‖≤B*weight b x) ∧
        (∀ x q t,q∈Metric.closedBall p r → t∈Metric.closedBall p r →
          ‖gradient x q-gradient x t‖≤B*weight b x*‖q-t‖) := by
  obtain ⟨s,hs,hball⟩ := Metric.mem_nhds_iff.mp (localDomain_open.mem_nhds (chart_mem hp))
  let U := Metric.closedBall (chart p) (s/2)
  have hUD : U⊆localDomain := (Metric.closedBall_subset_ball (by linarith)).trans hball
  obtain ⟨B,hB,hBb,hBl⟩ := natural_bounds (isCompact_closedBall _ _) hUD (convex_closedBall _ _) hb
  have hnear : ∀ᶠ q in 𝓝 p, q∈domain ∧ chart q∈U := by
    have h := (chart_smooth.continuousOn p hp).continuousAt (domain_open.mem_nhds hp)
    have he : ∀ᶠ q in 𝓝 p, q∈domain := domain_open.mem_nhds hp
    have hf : ∀ᶠ q in 𝓝 p, chart q∈U := h (Metric.closedBall_mem_nhds _ (half_pos hs))
    exact he.and hf
  obtain ⟨r,hr,hsub⟩ := Metric.mem_nhds_iff.mp hnear
  let K := Metric.closedBall p (r/2)
  have hK : IsCompact K := isCompact_closedBall _ _
  have hKD : K⊆domain := fun q hq ↦ (hsub (Metric.closedBall_subset_ball (by linarith) hq)).1
  have hKU (q : V) (hq : q∈K) : chart q∈U :=
    (hsub (Metric.closedBall_subset_ball (by linarith) hq)).2
  obtain ⟨A,hA,hAb,hAl⟩ := smooth_bounds domain_open hK hKD (convex_closedBall _ _)
    (chart_smooth.of_le (by norm_num))
  obtain ⟨D,hD,hDb,hDl⟩ := smooth_bounds domain_open hK hKD (convex_closedBall _ _)
    (Dchart_smooth.of_le (by norm_num))
  let C := D*B*(A+2)
  refine ⟨r/2,half_pos hr,hKD,C,by dsimp [C]; positivity,fun x q hq ↦ ?_,fun x q t hq ht ↦ ?_⟩
  · unfold gradient
    refine ((Dchart q).adjoint.le_opNorm _).trans ?_
    rw [LinearIsometryEquiv.norm_map]
    have h := mul_le_mul (hDb q hq) (hBb x (chart q) (hKU q hq)) (norm_nonneg _) hD.le
    dsimp [C]
    nlinarith only [h,show 0≤D*B*(A+1)*weight b x by positivity [zero_le_one.trans (weight_one hb.le x)]]
  · let g := fun q : V ↦ naturalGrad x (chart q)
    have he : gradient x q-gradient x t=
      (Dchart q).adjoint (g q-g t)+((Dchart q).adjoint-(Dchart t).adjoint) (g t) := by
      simp only [gradient,g,map_sub,ContinuousLinearMap.sub_apply]; abel
    rw [he]
    refine (norm_add_le _ _).trans ?_
    have h1 := (Dchart q).adjoint.le_opNorm (g q-g t)
    rw [LinearIsometryEquiv.norm_map] at h1
    have h2 := ((Dchart q).adjoint-(Dchart t).adjoint).le_opNorm (g t)
    rw [← map_sub,LinearIsometryEquiv.norm_map,map_sub] at h2
    have hgl := hBl x (chart q) (chart t) (hKU q hq) (hKU t ht)
    have hgb := hgl.trans (mul_le_mul_of_nonneg_left (hAl q t hq ht)
      (by positivity [zero_le_one.trans (weight_one hb.le x)]))
    have h1' := mul_le_mul (hDb q hq) hgb (norm_nonneg _) hD.le
    have h2' := mul_le_mul (hDl q t hq ht) (hBb x (chart t) (hKU t ht)) (norm_nonneg _) (by positivity)
    change ‖Dchart q‖*‖g q-g t‖≤_ at h1'
    change ‖Dchart q-Dchart t‖*‖g t‖≤_ at h2'
    dsimp [C]
    nlinarith only [h1,h2,h1',h2',show 0≤D*B*weight b x*‖q-t‖ by positivity [zero_le_one.trans (weight_one hb.le x)]]

theorem naturalSide_observation_continuous {q : V} (hq : q∈localDomain)
    (i : Fin 4) : Continuous (fun x ↦ naturalSideGrad i x q) := by
  have h : Continuous (fun x ↦ StudentCommon.gradient x (sideParam i q)) :=
    (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).comp
      (continuous_pi fun j ↦ StudentCommon.scoreCoord_continuous _ hq.2.2.1 j)
  exact ((Dside i q).adjoint.continuous.comp h).add continuous_const

theorem natural_observation_continuous {q : V} (hq : q∈localDomain) :
    Continuous (fun x ↦ naturalGrad x q) := by
  rw [← continuousOn_univ,← Iic_union_Ici (a:=q 0)]
  apply ContinuousOn.union_of_isClosed _ _ isClosed_Iic isClosed_Ici
  · apply (naturalSide_observation_continuous hq 1).continuousOn.congr
    intro x hx
    change naturalGrad x q=naturalSideGrad 1 x q
    have hx' : x≤q 0 := hx
    rcases hx'.eq_or_lt with h|h
    · rw [h,naturalGrad,if_neg (lt_irrefl _),naturalSide_join hq]
    · rw [naturalGrad,if_pos h]
  · apply (naturalSide_observation_continuous hq 2).continuousOn.congr
    intro x hx
    change naturalGrad x q=naturalSideGrad 2 x q
    rw [naturalGrad,if_neg (not_lt_of_ge (show q 0≤x from hx))]

theorem gradient_continuous {p : V} (hp : p∈domain) : Continuous (fun x ↦ gradient x p) :=
  (Dchart p).adjoint.continuous.comp (natural_observation_continuous (chart_mem hp))

theorem gradient_measurable {p : V} (hp : p∈domain) : Measurable (fun x ↦ gradient x p) :=
  (gradient_continuous hp).measurable

theorem scoreCoord_continuous {p : V} (hp : p∈domain) (i : Fin 4) :
    Continuous (fun x ↦ scoreCoord x p i) :=
  (PiLp.continuous_apply 2 _ i).comp (gradient_continuous hp)

theorem gradient_joint : ContinuousOn (fun q : ℝ×V ↦ gradient q.1 q.2) (univ ×ˢ domain) := by
  intro q hq
  have hp : q.2∈domain := hq.2
  obtain ⟨r,hr,hsub,B,hB,hE,hL⟩ := local_score_envelopes hp (b:=1) one_pos
  apply ContinuousAt.continuousWithinAt
  rw [Metric.continuousAt_iff]
  intro ε hε
  have hc : ContinuousAt (fun z : ℝ×V ↦ B*weight 1 z.1*‖z.2-q.2‖) q :=
    ((continuous_const.mul ((weight_continuous 1).comp continuous_fst)).mul
      (continuous_snd.sub continuous_const).norm).continuousAt
  have hh := hc (Iio_mem_nhds (show B*weight 1 q.1*‖q.2-q.2‖<ε/2 by simp [hε]))
  have hobs := ((gradient_continuous hp).comp continuous_fst).continuousAt (x:=q)
  have ho := hobs (Metric.ball_mem_nhds (gradient q.1 q.2) (half_pos hε))
  have hP := continuous_snd.continuousAt (x:=q) (Metric.closedBall_mem_nhds q.2 hr)
  have hAll : ∀ᶠ z : ℝ×V in 𝓝 q,
      dist (gradient z.1 z.2) (gradient q.1 q.2)<ε := by
    filter_upwards [hh,ho,hP] with z hz hzo hzp
    have h1 := hL z.1 z.2 q.2 hzp (Metric.mem_closedBall_self hr.le)
    have h2 : dist (gradient z.1 q.2) (gradient q.1 q.2)<ε/2 := hzo
    have hz' : B*weight 1 z.1*‖z.2-q.2‖<ε/2 := hz
    calc
      _ ≤ dist (gradient z.1 z.2) (gradient z.1 q.2)+dist (gradient z.1 q.2) (gradient q.1 q.2) :=
        dist_triangle _ _ _
      _ < ε := by simp only [dist_eq_norm] at *; linarith
  exact Metric.mem_nhds_iff.mp hAll

/-- The score on each half is analytic in the observation. Equality on an open
half therefore extends to the symmetric Student score on the whole line. -/
theorem side_score_analytic {q : V} (hq : q∈localDomain) (i : Fin 4) (hi : i=1 ∨ i=2)
    (v : V) : AnalyticOnNhd ℝ (fun x ↦ ⟪naturalSideGrad i x q,v⟫_ℝ) univ := by
  intro x _
  let p := sideParam i q
  have ht : 0<p 2 := hq.2.2.1
  have hz : AnalyticAt ℝ (fun y ↦ StudentCommon.residual y p) x :=
    (analyticAt_id.sub analyticAt_const).mul analyticAt_const
  have hd : AnalyticAt ℝ (fun y ↦ StudentCommon.denominator y p) x :=
    analyticAt_const.add (analyticAt_const.mul (hz.pow 2))
  have hdn := (StudentCommon.denominator_pos x ht).ne'
  have hlog := hd.log (StudentCommon.denominator_pos x ht)
  have hs (j : Fin 3) : AnalyticAt ℝ (fun y ↦ StudentCommon.scoreCoord y p j) x := by
    fin_cases j
    · exact ((analyticAt_const.mul hz).mul analyticAt_const).div hd hdn
    · exact analyticAt_const.add ((analyticAt_const.mul (hz.pow 2)).div hd hdn)
    · exact (analyticAt_const.add (hlog.div analyticAt_const (by positivity : 2*(p 2)^2≠0))).sub
        ((analyticAt_const.mul (hz.pow 2)).div hd hdn)
  simp_rw [naturalSide_inner hq i hi]
  exact (((hs 0).mul analyticAt_const).add (((hs 1).add analyticAt_const).mul analyticAt_const)).add
    ((hs 2).mul analyticAt_const) |>.sub analyticAt_const

theorem naturalGrad_independent {q v : V} (hq : q∈localDomain) {k : ℝ}
    (h : ∀ x : ℝ, ⟪naturalGrad x q,v⟫_ℝ=k) : v=0 := by
  have hhalf (i : Fin 4) (hi : i=1 ∨ i=2) : ∀ x : ℝ, ⟪naturalSideGrad i x q,v⟫_ℝ=k := by
    let x₀ := if i=1 then q 0-1 else q 0+1
    have he : (fun x ↦ ⟪naturalSideGrad i x q,v⟫_ℝ) =ᶠ[𝓝 x₀] fun _ ↦ k := by
      rcases hi with rfl|rfl
      · have hx : x₀<q 0 := by dsimp [x₀]; norm_num
        filter_upwards [Iio_mem_nhds hx] with x hx
        have hh := h x
        rw [naturalGrad,if_pos (show x<q 0 from hx)] at hh
        exact hh
      · have hx : q 0<x₀ := by dsimp [x₀]; norm_num
        filter_upwards [Ioi_mem_nhds hx] with x hx
        have hh := h x
        rw [naturalGrad,if_neg (not_lt_of_gt (show q 0<x from hx))] at hh
        exact hh
    intro x
    exact (side_score_analytic hq i hi v).eqOn_of_preconnected_of_eventuallyEq
      analyticOnNhd_const isPreconnected_univ (mem_univ x₀) he (mem_univ x)
  have hv (i : Fin 4) (hi : i=1 ∨ i=2) :
      (WithLp.toLp 2 ![v 0,v i/q i,v 3] : StudentCommon.V)=0 := by
    apply StudentCommon.gradient_independent (show 0<(sideParam i q) 2 from hq.2.2.1)
      (k:=k-v i/q i+(v 1+v 2)/(q 1+q 2))
    intro x
    have hh := hhalf i hi x
    rw [naturalSide_inner hq i hi] at hh
    simp [StudentCommon.gradient,PiLp.inner_apply,Fin.sum_univ_three]
    linarith only [hh]
  have hL := hv 1 (Or.inl rfl)
  have hR := hv 2 (Or.inr rfl)
  have h0 := congrArg (fun u : StudentCommon.V ↦ u 0) hL
  have h1 := congrArg (fun u : StudentCommon.V ↦ u 1) hL
  have h2 := congrArg (fun u : StudentCommon.V ↦ u 1) hR
  have h3 := congrArg (fun u : StudentCommon.V ↦ u 2) hL
  change v 0=0 at h0
  change v 1/q 1=0 at h1
  change v 2/q 2=0 at h2
  change v 3=0 at h3
  have h1' := (div_eq_zero_iff.mp h1).resolve_right hq.1.ne'
  have h2' := (div_eq_zero_iff.mp h2).resolve_right hq.2.1.ne'
  ext i; fin_cases i <;> assumption

theorem gradient_independent {p v : V} (hp : p∈domain) {k : ℝ}
    (h : ∀ x : ℝ, ⟪gradient x p,v⟫_ℝ=k) : v=0 := by
  apply chart_deriv_injective hp
  rw [map_zero]
  apply naturalGrad_independent (chart_mem hp) (k:=k)
  intro x
  simpa [gradient,ContinuousLinearMap.adjoint_inner_left] using h x

end Asymptotics.TwoPieceStudentRegular
