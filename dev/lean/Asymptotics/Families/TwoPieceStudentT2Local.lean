module

public import Asymptotics.Families.TwoPieceStudentLocal
public import Asymptotics.Families.FaceHessianCommon
import all Asymptotics.Families.StudentCommon
import all Asymptotics.Families.StudentRegular
import Mathlib.Analysis.Calculus.FDeriv.WithLp
import Mathlib.Analysis.InnerProductSpace.Adjoint
import Mathlib.Analysis.Analytic.Uniqueness
import Mathlib.Analysis.Calculus.ParametricIntegral
import Mathlib.Analysis.Calculus.FDeriv.Measurable
import Mathlib.Analysis.InnerProductSpace.Calculus

set_option linter.style.header false

/-! # Ambient positive inverse-df chart through the two-piece t2 face -/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal NNReal InnerProductSpace
namespace Asymptotics.TwoPieceStudentT2Local

open TwoPieceStudentRegular (V S sideParam sideLog chartLog chartDensity kernel kernel_half kernel_even smooth_bounds student_score_bounds join_between)

local notation "pr" => PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 4 ↦ ℝ)

def domain : Set V := {q | 0<q 1 ∧ 0<q 2 ∧ 0<q 3 ∧ q 3<1}
theorem domain_open : IsOpen domain :=
  (isOpen_lt continuous_const (PiLp.continuous_apply 2 _ 1)).inter
    ((isOpen_lt continuous_const (PiLp.continuous_apply 2 _ 2)).inter
      ((isOpen_lt continuous_const (PiLp.continuous_apply 2 _ 3)).inter
       (isOpen_lt (PiLp.continuous_apply 2 _ 3) continuous_const)))

theorem sideLog_formula {q : V} (hq : q∈domain) (i : Fin 4)
    (hi : i=1 ∨ i=2) (x : ℝ) :
    sideLog i x q =
      -log (q 1+q 2)+log 2+
        (if q 3=0 then -log (2*π)/2-((x-q 0)/q i)^2/2
        else StudentCommon.normalizer (q 3)-((q 3)⁻¹+1)/2*log (1+q 3*((x-q 0)/q i)^2)) := by
  have hs : 0<q i := by rcases hi with rfl|rfl; exact hq.1; exact hq.2.1
  have hsum := add_pos hq.1 hq.2.1
  unfold sideLog Face.StudentT.logDensity StudentCommon.normalizer
  change (if q 3=0 then -log (q i)-log (2*π)/2-((x-q 0)*exp (-log (q i)))^2/2
    else -log (q i)-log (2*π)/2 +log (Gamma (((q 3)⁻¹+1)/2))-
      log (Gamma ((q 3)⁻¹/2))-log ((q 3)⁻¹/2)/2-
      ((q 3)⁻¹+1)*log (1+q 3*((x-q 0)*exp (-log (q i)))^2)/2) + _ = _
  rw [log_div (mul_pos two_pos hs).ne' hsum.ne',log_mul two_ne_zero hs.ne',exp_neg,exp_log hs]
  by_cases h : q 3=0 <;> simp only [h,ite_true,ite_false,div_eq_mul_inv] <;> ring

theorem sideDensity_eq {q : V} (hq : q∈domain) (i : Fin 4)
    (hi : i=1 ∨ i=2) (x : ℝ) :
    exp (sideLog i x q)=2/(q 1+q 2)*kernel (q 3) ((x-q 0)/q i) := by
  have hs : 0<q i := by rcases hi with rfl|rfl; exact hq.1; exact hq.2.1
  have hsum := add_pos hq.1 hq.2.1
  rw [sideLog_formula hq i hi]
  unfold kernel StudentCommon.density Face.StudentT.logDensity StudentCommon.normalizer
  change _ = 2/(q 1+q 2)*exp (if q 3=0 then -0-log (2*π)/2-
      (((x-q 0)/q i-0)*exp (-0))^2/2 else -0-log (2*π)/2+
      log (Gamma (((q 3)⁻¹+1)/2))-log (Gamma ((q 3)⁻¹/2))-log ((q 3)⁻¹/2)/2-
      ((q 3)⁻¹+1)*log (1+q 3*(((x-q 0)/q i-0)*exp (-0))^2)/2)
  simp only [neg_zero,zero_sub,sub_zero,exp_zero,mul_one]
  rw [exp_add,exp_add,exp_neg,exp_log hsum,exp_log two_pos]
  congr 1
  · ring
  · congr 1
    split <;> ring

theorem chart_integral {q : V} (hq : q∈domain) :
    (∫ x,chartDensity x q)=1 := by
  let f (x : ℝ) := kernel (q 3) (x/(if x<0 then q 1 else q 2))
  have he (x : ℝ) : chartDensity x q=2/(q 1+q 2)*f (x-q 0) := by
    unfold chartDensity chartLog f
    by_cases h : x<q 0
    · rw [ite_eq_left h,ite_eq_left (sub_neg.mpr h),sideDensity_eq hq 1 (Or.inl rfl)]
    · rw [ite_eq_right h,ite_eq_right (not_lt_of_ge (sub_nonneg.mpr (le_of_not_gt h))),sideDensity_eq hq 2 (Or.inr rfl)]
  simp_rw [he]
  rw [integral_const_mul,integral_sub_right_eq_self f (q 0)]
  have hhalf (b : ℝ) (hb : 0<b) : (∫ x in Ioi (0:ℝ), kernel (q 3) (x/b))=b/2 := by
    simp_rw [div_eq_mul_inv]
    rw [integral_comp_mul_right_Ioi _ _ (inv_pos.mpr hb),zero_mul,inv_inv,smul_eq_mul,kernel_half hq.2.2.1.le]
    ring
  have hL : (∫ x in Iio (0:ℝ), f x)=q 1/2 := by
    rw [setIntegral_congr_fun measurableSet_Iio (fun x hx ↦ by unfold f; rw [ite_eq_left (show x<0 from hx)])]
    rw [← integral_Iic_eq_integral_Iio,← hhalf (q 1) hq.1]
    have h := integral_comp_neg_Ioi 0 (fun x : ℝ ↦ kernel (q 3) (x/q 1))
    simpa [neg_div,kernel_even] using h.symm
  have hR : (∫ x in Ioi (0:ℝ), f x)=q 2/2 := by
    rw [setIntegral_congr_fun measurableSet_Ioi (fun x hx ↦ by unfold f; rw [ite_eq_right (not_lt_of_ge hx.le)])]
    exact hhalf (q 2) hq.2.1
  have hiL : IntegrableOn f (Iio 0) :=
    Integrable.of_integral_ne_zero (by rw [hL]; positivity [hq.1])
  have hiR : IntegrableOn f (Ioi 0) :=
    Integrable.of_integral_ne_zero (by rw [hR]; positivity [hq.2.1])
  have hiR' : IntegrableOn f (Ici 0) := (integrableOn_Ici_iff_integrableOn_Ioi).2 hiR
  have hi : Integrable f := by
    rw [← integrableOn_univ,← union_compl_self (Iio (0:ℝ)),integrableOn_union,compl_Iio]
    exact ⟨hiL,hiR'⟩
  rw [← integral_add_compl measurableSet_Iio hi,compl_Iio,integral_Ici_eq_integral_Ioi,hL,hR]
  field_simp [(add_pos hq.1 hq.2.1).ne'] <;> ring

theorem sideLog_at_mode {q : V} (hq : q∈domain) :
    sideLog 1 (q 0) q=sideLog 2 (q 0) q := by
  rw [sideLog_formula hq 1 (Or.inl rfl),sideLog_formula hq 2 (Or.inr rfl)]
  simp

theorem chartLog_continuous {q : V} (hq : q∈domain) : Continuous (fun x ↦ chartLog x q) := by
  have hc (i : Fin 4) : Continuous (fun x ↦ sideLog i x q) :=
    (StudentCommon.continuous_logDensity _ (show sideParam i q∈Face.StudentT.domain from ⟨hq.2.2.1.le,hq.2.2.2.le⟩)).add continuous_const
  rw [← continuousOn_univ,← Iic_union_Ici (a:=q 0)]
  apply ContinuousOn.union_of_isClosed _ _ isClosed_Iic isClosed_Ici
  · apply (hc 1).continuousOn.congr
    intro x hx
    have hx' : x≤q 0 := hx
    rcases hx'.eq_or_lt with h|h
    · rw [h]
      change chartLog (q 0) q=sideLog 1 (q 0) q
      rw [chartLog,ite_eq_right (lt_irrefl _),sideLog_at_mode hq]
    · change chartLog x q=sideLog 1 x q
      rw [chartLog,ite_eq_left h]
  · apply (hc 2).continuousOn.congr
    intro x hx
    change chartLog x q=sideLog 2 x q
    rw [chartLog,ite_eq_right (not_lt_of_ge (show q 0≤x from hx))]

theorem side_pos {q : V} (hq : q∈domain) (i : Fin 4) (hi : i=1 ∨ i=2) : 0<q i := by
  rcases hi with rfl|rfl
  · exact hq.1
  · exact hq.2.1

theorem sideParam_smooth (i : Fin 4) (hi : i=1 ∨ i=2) :
    ContDiffOn ℝ 3 (sideParam i) domain := by
  have h (j : Fin 4) : ContDiff ℝ 3 (fun q : V ↦ q j) := (pr j).contDiff
  apply (PiLp.continuousLinearEquiv 2 ℝ (fun _ : Fin 3 ↦ ℝ)).symm.contDiff.comp_contDiffOn
  apply contDiffOn_pi.mpr
  intro j
  fin_cases j
  · exact (h 0).contDiffOn
  · exact (h i).contDiffOn.log (fun q hq ↦ (side_pos hq i hi).ne')
  · exact (h 3).contDiffOn

noncomputable def correction (i : Fin 4) (q : V) := log (2*q i/(q 1+q 2))

theorem correction_smooth (i : Fin 4) (hi : i=1 ∨ i=2) : ContDiffOn ℝ 3 (correction i) domain := by
  have h (j : Fin 4) : ContDiff ℝ 3 (fun q : V ↦ q j) := (pr j).contDiff
  exact ((contDiffOn_const.mul (h i).contDiffOn).div ((h 1).add (h 2)).contDiffOn (s:=domain)
    (fun q hq ↦ (add_pos hq.1 hq.2.1).ne')).log
    (fun q hq ↦ (div_pos (mul_pos two_pos (side_pos hq i hi)) (add_pos hq.1 hq.2.1)).ne')

noncomputable def Dside (i : Fin 4) (q : V) := fderiv ℝ (sideParam i) q
noncomputable def Cgrad (i : Fin 4) (q : V) : V :=
  (InnerProductSpace.toDual ℝ V).symm (fderiv ℝ (correction i) q)

theorem Dside_smooth (i : Fin 4) (hi : i=1 ∨ i=2) :
    ContDiffOn ℝ 2 (Dside i) domain :=
  (sideParam_smooth i hi).fderiv_of_isOpen domain_open (by norm_num)

theorem Cgrad_smooth (i : Fin 4) (hi : i=1 ∨ i=2) :
    ContDiffOn ℝ 2 (Cgrad i) domain :=
  (InnerProductSpace.toDual ℝ V).symm.toContinuousLinearEquiv.contDiff.comp_contDiffOn
    ((correction_smooth i hi).fderiv_of_isOpen domain_open (by norm_num))

theorem Dside_deriv {q : V} (hq : q∈domain) (i : Fin 4) (hi : i=1 ∨ i=2) :
    HasFDerivAt (sideParam i) (Dside i q) q :=
  (((sideParam_smooth i hi).differentiableOn (by norm_num) q hq).differentiableAt
    (domain_open.mem_nhds hq)).hasFDerivAt

theorem Dside_apply {q : V} (hq : q∈domain) (i : Fin 4) (hi : i=1 ∨ i=2) (v : V) :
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

theorem correction_deriv {q : V} (hq : q∈domain) (i : Fin 4) (hi : i=1 ∨ i=2) :
    HasFDerivAt (correction i) (innerSL ℝ (Cgrad i q)) q := by
  have h := (((correction_smooth i hi).differentiableOn (by norm_num) q hq).differentiableAt
    (domain_open.mem_nhds hq)).hasFDerivAt
  refine h.congr_fderiv ?_
  change _ = (InnerProductSpace.toDual ℝ V) (Cgrad i q)
  rw [Cgrad,LinearIsometryEquiv.apply_symm_apply]

theorem correction_inner {q : V} (hq : q∈domain) (i : Fin 4) (hi : i=1 ∨ i=2) (v : V) :
    ⟪Cgrad i q,v⟫_ℝ=v i/q i-(v 1+v 2)/(q 1+q 2) := by
  have ha := ((pr i).hasFDerivAt (x:=q)).log (side_pos hq i hi).ne'
  have hb := (((pr 1).hasFDerivAt (x:=q)).add ((pr 2).hasFDerivAt (x:=q))).log
    (add_pos hq.1 hq.2.1).ne'
  have h := (ha.sub hb).const_add (log 2)
  have he : (fun u : V ↦ log 2+(log (u i)-log (u 1+u 2)))=ᶠ[𝓝 q] correction i := by
    filter_upwards [domain_open.mem_nhds hq] with u hu
    rw [correction,log_div (mul_pos two_pos (side_pos hu i hi)).ne'
      (add_pos hu.1 hu.2.1).ne',log_mul two_ne_zero (side_pos hu i hi).ne']
    ring
  have hh := (correction_deriv hq i hi).unique (h.congr_of_eventuallyEq he.symm)
  have hv := congrArg (fun A : V →L[ℝ] ℝ ↦ A v) hh
  simpa [div_eq_mul_inv,mul_comm,mul_add,add_mul] using hv

noncomputable def naturalSideGrad (i : Fin 4) (x : ℝ) (q : V) : V :=
  (Dside i q).adjoint (StudentCommon.gradient x (sideParam i q))+Cgrad i q

theorem naturalSide_deriv {q : V} (hq : q∈domain) (i : Fin 4) (hi : i=1 ∨ i=2) (x : ℝ) :
    HasFDerivAt (sideLog i x) (innerSL ℝ (naturalSideGrad i x q)) q := by
  have h := ((StudentCommon.hasFDerivAt_logDensity x (show 0<(sideParam i q) 2 from hq.2.2.1)).comp q
    (Dside_deriv hq i hi)).add (correction_deriv hq i hi)
  refine h.congr_fderiv ?_
  ext v
  change ⟪StudentCommon.gradient x (sideParam i q),Dside i q v⟫_ℝ+⟪Cgrad i q,v⟫_ℝ=
    ⟪naturalSideGrad i x q,v⟫_ℝ
  rw [naturalSideGrad,inner_add_left,ContinuousLinearMap.adjoint_inner_left]

theorem naturalSide_inner {q : V} (hq : q∈domain) (i : Fin 4) (hi : i=1 ∨ i=2) (x : ℝ) (v : V) :
    ⟪naturalSideGrad i x q,v⟫_ℝ =
      StudentCommon.scoreCoord x (sideParam i q) 0*v 0+
      (StudentCommon.scoreCoord x (sideParam i q) 1+1)*(v i/q i)+
      StudentCommon.scoreCoord x (sideParam i q) 2*v 3-(v 1+v 2)/(q 1+q 2) := by
  rw [naturalSideGrad,inner_add_left,ContinuousLinearMap.adjoint_inner_left,Dside_apply hq i hi,
    correction_inner hq i hi]
  simp [StudentCommon.gradient,PiLp.inner_apply,Fin.sum_univ_three]
  ring

theorem naturalSide_mode {q : V} (hq : q∈domain) (i : Fin 4) (hi : i=1 ∨ i=2) (v : V) :
    ⟪naturalSideGrad i (q 0) q,v⟫_ℝ =
      deriv StudentCommon.normalizer (q 3)*v 3-(v 1+v 2)/(q 1+q 2) := by
  rw [naturalSide_inner hq i hi]
  simp [StudentCommon.scoreCoord,StudentCommon.residual,StudentCommon.denominator,sideParam]

theorem naturalSide_join {q : V} (hq : q∈domain) :
    naturalSideGrad 1 (q 0) q=naturalSideGrad 2 (q 0) q := by
  apply ext_inner_right ℝ
  intro v
  rw [naturalSide_mode hq 1 (Or.inl rfl),naturalSide_mode hq 2 (Or.inr rfl)]

noncomputable def naturalGrad (x : ℝ) (q : V) : V :=
  if x<q 0 then naturalSideGrad 1 x q else naturalSideGrad 2 x q

theorem natural_deriv {q : V} (hq : q∈domain) (x : ℝ) :
    HasFDerivAt (chartLog x) (innerSL ℝ (naturalGrad x q)) q := by
  have h0 := (PiLp.continuous_apply 2 (fun _ : Fin 4 ↦ ℝ) 0).continuousAt (x:=q)
  by_cases hL : x<q 0
  · rw [naturalGrad,ite_eq_left hL]
    apply (naturalSide_deriv hq 1 (Or.inl rfl) x).congr_of_eventuallyEq
    filter_upwards [h0.eventually (Ioi_mem_nhds hL)] with u hu
    simp [chartLog,hu]
  by_cases hR : q 0<x
  · rw [naturalGrad,ite_eq_right hL]
    apply (naturalSide_deriv hq 2 (Or.inr rfl) x).congr_of_eventuallyEq
    filter_upwards [h0.eventually (Iio_mem_nhds hR)] with u hu
    simp [chartLog,not_lt_of_ge hu.le]
  have he : x=q 0 := le_antisymm (le_of_not_gt hR) (le_of_not_gt hL)
  rw [naturalGrad,ite_eq_right hL]
  let A := domain ∩ {u : V | x≤u 0}
  let B := domain ∩ {u : V | u 0≤x}
  have hU : A∪B=domain := by
    ext u; simp [A,B]; constructor
    · rintro (⟨h,_⟩|⟨h,_⟩) <;> exact h
    · intro h; exact (le_total x (u 0)).elim (fun hh ↦ Or.inl ⟨h,hh⟩) (fun hh ↦ Or.inr ⟨h,hh⟩)
  apply HasFDerivWithinAt.hasFDerivAt (s:=A∪B) _ (hU ▸ domain_open.mem_nhds hq)
  apply HasFDerivWithinAt.union
  · have hh := (naturalSide_deriv hq 1 (Or.inl rfl) x).hasFDerivWithinAt (s:=A)
    rw [show naturalSideGrad 1 x q=naturalSideGrad 2 x q by rw [he,naturalSide_join hq]] at hh
    apply hh.congr
    · intro u hu
      have hle : x≤u 0 := hu.2
      rcases hle.eq_or_lt with heq|hlt
      · rw [chartLog,ite_eq_right (by linarith : ¬x<u 0),heq,sideLog_at_mode hu.1]
      · rw [chartLog,ite_eq_left hlt]
    · rw [chartLog,ite_eq_right hL,he,sideLog_at_mode hq]
  · apply (naturalSide_deriv hq 2 (Or.inr rfl) x).hasFDerivWithinAt.congr
    · intro u hu
      rw [chartLog,ite_eq_right (not_lt_of_ge (show u 0≤x from hu.2))]
    · rw [chartLog,ite_eq_right hL]

theorem naturalSide_differentiableAt {q : V} (hq : q∈domain) (i : Fin 4)
    (hi : i=1 ∨ i=2) (x : ℝ) : DifferentiableAt ℝ (naturalSideGrad i x) q := by
  have hD := ((Dside_smooth i hi).differentiableOn (by norm_num) q hq).differentiableAt
    (domain_open.mem_nhds hq)
  have hA : DifferentiableAt ℝ (fun q : V ↦ (Dside i q).adjoint) q :=
    (ContinuousLinearMap.adjoint (𝕜:=ℝ) (E:=V) (F:=S)).toContinuousLinearEquiv.differentiableAt.comp q hD
  have hG := (StudentCommon.hasFDerivAt_gradient x (show 0<(sideParam i q) 2 from hq.2.2.1)).differentiableAt.comp q
    (Dside_deriv hq i hi).differentiableAt
  have hC := ((Cgrad_smooth i hi).differentiableOn (by norm_num) q hq).differentiableAt
    (domain_open.mem_nhds hq)
  exact (hA.clm_apply hG).add hC

theorem naturalGrad_differentiableAt {q : V} (hq : q∈domain) (x : ℝ) (hx : x≠q 0) :
    DifferentiableAt ℝ (naturalGrad x) q := by
  have h0 := (PiLp.continuous_apply 2 (fun _ : Fin 4 ↦ ℝ) 0).continuousAt (x:=q)
  rcases lt_or_gt_of_ne hx with h|h
  · apply (naturalSide_differentiableAt hq 1 (Or.inl rfl) x).congr_of_eventuallyEq
    filter_upwards [h0.eventually (Ioi_mem_nhds h)] with u hu
    simp [naturalGrad,hu]
  · apply (naturalSide_differentiableAt hq 2 (Or.inr rfl) x).congr_of_eventuallyEq
    filter_upwards [h0.eventually (Iio_mem_nhds h)] with u hu
    simp [naturalGrad,not_lt_of_ge hu.le]


open StudentSmallDf (weight weight_one weight_continuous)
theorem naturalSide_bounds {K : Set V} (hK : IsCompact K) (hKD : K⊆domain)
    (hconv : Convex ℝ K) {b : ℝ} (hb : 0<b) (i : Fin 4) (hi : i=1 ∨ i=2) :
    ∃ C>0, (∀ x q,q∈K → ‖naturalSideGrad i x q‖≤C*weight b x) ∧
      (∀ x q t,q∈K → t∈K →
        ‖naturalSideGrad i x q-naturalSideGrad i x t‖≤C*weight b x*‖q-t‖) := by
  obtain ⟨A,hA,hAb,hAl⟩ := smooth_bounds domain_open hK hKD hconv
    ((sideParam_smooth i hi).of_le (by norm_num))
  obtain ⟨D,hD,hDb,hDl⟩ := smooth_bounds domain_open hK hKD hconv
    ((Dside_smooth i hi).of_le (by norm_num))
  obtain ⟨F,hF,hFb,hFl⟩ := smooth_bounds domain_open hK hKD hconv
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

theorem natural_bounds {K : Set V} (hK : IsCompact K) (hKD : K⊆domain)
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
      rw [naturalGrad,ite_eq_left hL,naturalGrad,ite_eq_right (not_lt_of_ge hR)]
      have hdiff : naturalSideGrad 1 x q-naturalSideGrad 2 x t=
        (naturalSideGrad 1 x q-naturalSideGrad 1 x u)+(naturalSideGrad 2 x u-naturalSideGrad 2 x t) := by rw [he]; abel
      rw [hdiff]
      have h1 := (hAl x q u hq hu).trans (mul_le_mul_of_nonneg_left hqu (by positivity [hw x]))
      have htu' : ‖u-t‖≤‖q-t‖ := (norm_sub_rev u t).trans_le htu
      have h2 := (hBl x u t hu ht).trans (mul_le_mul_of_nonneg_left
        htu' (by positivity [hw x]))
      exact (norm_add_le _ _).trans (by nlinarith only [h1,h2])
    by_cases hqL : x<q 0 <;> by_cases htL : x<t 0
    · rw [naturalGrad,ite_eq_left hqL,naturalGrad,ite_eq_left htL]
      exact (hAl x q t hq ht).trans (mul_le_mul_of_nonneg_right
        (mul_le_mul_of_nonneg_right (by linarith) (hw x)) (norm_nonneg _))
    · exact hcross q t hq ht hqL (le_of_not_gt htL)
    · rw [norm_sub_rev q t,norm_sub_rev (naturalGrad x q) _]
      exact hcross t q ht hq htL (le_of_not_gt hqL)
    · rw [naturalGrad,ite_eq_right hqL,naturalGrad,ite_eq_right htL]
      exact (hBl x q t hq ht).trans (mul_le_mul_of_nonneg_right
        (mul_le_mul_of_nonneg_right (by linarith) (hw x)) (norm_nonneg _))

theorem naturalSide_observation_continuous {q : V} (hq : q∈domain)
    (i : Fin 4) : Continuous (fun x ↦ naturalSideGrad i x q) := by
  have h : Continuous (fun x ↦ StudentCommon.gradient x (sideParam i q)) :=
    (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).comp
      (continuous_pi fun j ↦ StudentCommon.scoreCoord_continuous _ hq.2.2.1 j)
  exact ((Dside i q).adjoint.continuous.comp h).add continuous_const

theorem natural_observation_continuous {q : V} (hq : q∈domain) :
    Continuous (fun x ↦ naturalGrad x q) := by
  rw [← continuousOn_univ,← Iic_union_Ici (a:=q 0)]
  apply ContinuousOn.union_of_isClosed _ _ isClosed_Iic isClosed_Ici
  · apply (naturalSide_observation_continuous hq 1).continuousOn.congr
    intro x hx
    change naturalGrad x q=naturalSideGrad 1 x q
    have hx' : x≤q 0 := hx
    rcases hx'.eq_or_lt with h|h
    · rw [h,naturalGrad,ite_eq_right (lt_irrefl _),naturalSide_join hq]
    · rw [naturalGrad,ite_eq_left h]
  · apply (naturalSide_observation_continuous hq 2).continuousOn.congr
    intro x hx
    change naturalGrad x q=naturalSideGrad 2 x q
    rw [naturalGrad,ite_eq_right (not_lt_of_ge (show q 0≤x from hx))]

theorem side_score_analytic {q : V} (hq : q∈domain) (i : Fin 4) (hi : i=1 ∨ i=2)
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

theorem naturalGrad_independent {q v : V} (hq : q∈domain) {k : ℝ}
    (h : ∀ x : ℝ, ⟪naturalGrad x q,v⟫_ℝ=k) : v=0 := by
  have hhalf (i : Fin 4) (hi : i=1 ∨ i=2) : ∀ x : ℝ, ⟪naturalSideGrad i x q,v⟫_ℝ=k := by
    let x₀ := if i=1 then q 0-1 else q 0+1
    have he : (fun x ↦ ⟪naturalSideGrad i x q,v⟫_ℝ) =ᶠ[𝓝 x₀] fun _ ↦ k := by
      rcases hi with rfl|rfl
      · have hx : x₀<q 0 := by dsimp [x₀]; norm_num
        filter_upwards [Iio_mem_nhds hx] with x hx
        have hh := h x
        rw [naturalGrad,ite_eq_left (show x<q 0 from hx)] at hh
        exact hh
      · have hx : q 0<x₀ := by dsimp [x₀]; norm_num
        filter_upwards [Ioi_mem_nhds hx] with x hx
        have hh := h x
        rw [naturalGrad,ite_eq_right (not_lt_of_gt (show q 0<x from hx))] at hh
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




noncomputable def density (x : ℝ) (p : V) := chartDensity x p
noncomputable def logDensity (x : ℝ) (p : V) := chartLog x p
noncomputable def gradient (x : ℝ) (p : V) := naturalGrad x p
noncomputable def scoreCoord (x : ℝ) (p : V) (i : Fin 4) := gradient x p i
noncomputable def hessian (x : ℝ) (p : V) : V →L[ℝ] V := fderiv ℝ (gradient x) p

theorem density_pos (x : ℝ) (p : V) : 0<density x p := exp_pos _
theorem logDensity_continuous {p : V} (hp : p∈domain) : Continuous (fun x ↦ logDensity x p) := chartLog_continuous hp
theorem density_continuous {p : V} (hp : p∈domain) : Continuous (fun x ↦ density x p) := (logDensity_continuous hp).rexp
theorem density_integral {p : V} (hp : p∈domain) : (∫ x,density x p)=1 := chart_integral hp
theorem gradient_continuous {p : V} (hp : p∈domain) : Continuous (fun x ↦ gradient x p) := natural_observation_continuous hp
theorem gradient_measurable {p : V} (hp : p∈domain) : Measurable (fun x ↦ gradient x p) := (gradient_continuous hp).measurable
theorem scoreCoord_continuous {p : V} (hp : p∈domain) (i : Fin 4) : Continuous (fun x ↦ scoreCoord x p i) :=
  (PiLp.continuous_apply 2 _ i).comp (gradient_continuous hp)
theorem log_deriv (x : ℝ) {p : V} (hp : p∈domain) : HasFDerivAt (logDensity x) (innerSL ℝ (gradient x p)) p := natural_deriv hp x
theorem gradient_deriv (x : ℝ) {p : V} (hp : p∈domain) (hx : x≠p 0) :
    HasFDerivAt (gradient x) (hessian x p) p := (naturalGrad_differentiableAt hp x hx).hasFDerivAt
theorem gradient_independent {p v : V} (hp : p∈domain) {k : ℝ}
    (h : ∀ x : ℝ, ⟪gradient x p,v⟫_ℝ=k) : v=0 := naturalGrad_independent hp h

noncomputable def law (p : V) : Measure ℝ := volume.withDensity (fun x ↦ ENNReal.ofReal (density x p))

theorem density_integrable {p : V} (hp : p∈domain) : Integrable (fun x ↦ density x p) :=
  Integrable.of_integral_ne_zero ((density_integral hp).trans_ne one_ne_zero)

theorem probability {p : V} (hp : p∈domain) : IsProbabilityMeasure (law p) := by
  constructor
  rw [law,withDensity_apply _ MeasurableSet.univ,Measure.restrict_univ,
    ← ofReal_integral_eq_lintegral_ofReal (density_integrable hp)
      (ae_of_all _ fun x ↦ (density_pos x p).le),density_integral hp,ENNReal.ofReal_one]

theorem law_null_iff {p : V} (hp : p∈domain) (S : Set ℝ) : law p S=0 ↔ volume S=0 := by
  rw [law,withDensity_apply_eq_zero (density_continuous hp).measurable.ennreal_ofReal]
  have he : {x | ENNReal.ofReal (density x p)≠0}=univ := by
    ext x
    simp [density_pos x p]
  rw [he,univ_inter]

theorem integrable_law_iff {p : V} (hp : p∈domain) (f : ℝ → ℝ) :
    Integrable f (law p) ↔ Integrable (fun x ↦ density x p*f x) := by
  rw [law,integrable_withDensity_iff_integrable_smul' (density_continuous hp).measurable.ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp only [ENNReal.toReal_ofReal (density_pos _ p).le,smul_eq_mul]

theorem sideDensity_upper (x : ℝ) {q : V} (hq : q∈domain) (i : Fin 4)
    (hi : i=1 ∨ i=2) :
    exp (sideLog i x q)≤2*StudentCommon.density (sideParam i q) x := by
  have hs : 0<q i := by rcases hi with rfl|rfl; exact hq.1; exact hq.2.1
  have hside : q i≤q 1+q 2 := by rcases hi with rfl|rfl; linarith [hq.2.1]; linarith [hq.1]
  have hsum := add_pos hq.1 hq.2.1
  rw [sideLog,exp_add,exp_log (div_pos (mul_pos two_pos hs) hsum)]
  have h : 2*q i/(q 1+q 2)≤2 := (div_le_iff₀ hsum).2 (by linarith)
  unfold StudentCommon.density
  nlinarith only [mul_le_mul_of_nonneg_left h (exp_pos (Face.StudentT.logDensity x (sideParam i q))).le]


theorem compact_density_envelope {K : Set V} (hK : IsCompact K) (hKD : K⊆domain) :
    ∃ a>(1/2:ℝ), ∃ C>0, ∀ x q,q∈K → density x q≤C*(1+x^2)^(-a) := by
  have hside (i : Fin 4) : sideParam i '' K⊆StudentSmallDf.posDomain := by
    rintro _ ⟨q,hq,rfl⟩
    exact (hKD hq).2.2.1
  obtain ⟨a,ha,A,hA,hL⟩ := StudentSmallDf.compact_density_envelope
    (hK.image_of_continuousOn (((sideParam_smooth 1 (Or.inl rfl)).continuousOn).mono hKD)) (hside 1)
  obtain ⟨b,hb,B,hB,hR⟩ := StudentSmallDf.compact_density_envelope
    (hK.image_of_continuousOn (((sideParam_smooth 2 (Or.inr rfl)).continuousOn).mono hKD)) (hside 2)
  refine ⟨min a b,lt_min ha hb,2*(A+B),by positivity,fun x q hq ↦ ?_⟩
  have hw (c : ℝ) (hc : min a b≤c) :
      (1+x^2)^(-c)≤(1+x^2)^(-min a b) :=
    rpow_le_rpow_of_exponent_le (by nlinarith [sq_nonneg x]) (neg_le_neg hc)
  unfold density chartDensity chartLog
  split
  · have h := (sideDensity_upper x (hKD hq) 1 (Or.inl rfl)).trans
      (mul_le_mul_of_nonneg_left (hL x _ (mem_image_of_mem _ hq)) two_pos.le)
    have hh := mul_le_mul_of_nonneg_left (hw a (min_le_left _ _)) hA.le
    nlinarith only [h,hh,show 0≤B*(1+x^2)^(-min a b) by positivity]
  · have h := (sideDensity_upper x (hKD hq) 2 (Or.inr rfl)).trans
      (mul_le_mul_of_nonneg_left (hR x _ (mem_image_of_mem _ hq)) two_pos.le)
    have hh := mul_le_mul_of_nonneg_left (hw b (min_le_right _ _)) hB.le
    nlinarith only [h,hh,show 0≤A*(1+x^2)^(-min a b) by positivity]

open StudentSmallDf (weighted_kernel_integrable)
theorem weight_integrable {p : V} (hp : p∈domain) {a C b : ℝ}
    (hC : 0<C) (hab : 1/2<a-b) (hD : ∀ x,density x p≤C*(1+x^2)^(-a)) :
    Integrable (weight b) (law p) := by
  rw [integrable_law_iff hp]
  apply ((weighted_kernel_integrable hab).const_mul C).mono'
    ((density_continuous hp).mul (weight_continuous b)).aestronglyMeasurable
  filter_upwards [] with x
  change ‖density x p*weight b x‖≤_
  rw [Real.norm_of_nonneg (mul_nonneg (density_pos x p).le (show 0≤weight b x from rpow_nonneg (by positivity) _))]
  calc
    _ ≤ (C*(1+x^2)^(-a))*weight b x := mul_le_mul_of_nonneg_right (hD x) (rpow_nonneg (by positivity) _)
    _ = _ := by ring


theorem local_score_envelopes {p : V} (hp : p∈domain) {b : ℝ} (hb : 0<b) :
    ∃ r>0, Metric.closedBall p r⊆domain ∧
      ∃ B>0, (∀ x q,q∈Metric.closedBall p r → ‖gradient x q‖≤B*weight b x) ∧
        (∀ x q t,q∈Metric.closedBall p r → t∈Metric.closedBall p r →
          ‖gradient x q-gradient x t‖≤B*weight b x*‖q-t‖) := by
  obtain ⟨r,hr,hsub⟩ := Metric.mem_nhds_iff.mp (domain_open.mem_nhds hp)
  have hs : Metric.closedBall p (r/2)⊆domain := (Metric.closedBall_subset_ball (by linarith)).trans hsub
  exact ⟨r/2,by positivity,hs,natural_bounds (isCompact_closedBall _ _) hs (convex_closedBall _ _) hb⟩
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


local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 4)
theorem weight_sq (b x : ℝ) : (weight b x)^2=weight (2*b) x := by
  unfold weight
  rw [pow_two,← Real.rpow_add (by positivity : 0<1+x^2)]
  congr 1 <;> ring

theorem joint_envelopes {p : V} (hp : p∈domain) :
    ∃ r>0, Metric.closedBall p r⊆domain ∧
      ∃ a b C B : ℝ, 0<C ∧ 0<B ∧ 0<b ∧ 1/2<a-2*b ∧
      (∀ x q, q∈Metric.closedBall p r → density x q≤C*(1+x^2)^(-a)) ∧
      (∀ x q, q∈Metric.closedBall p r → ‖gradient x q‖≤B*weight b x) ∧
      (∀ x q u, q∈Metric.closedBall p r → u∈Metric.closedBall p r →
        ‖gradient x q-gradient x u‖≤B*weight b x*‖q-u‖) := by
  obtain ⟨r,hr,hsub,B,hB,hE,hL⟩ := local_score_envelopes hp (b:=1) one_pos
  obtain ⟨a,ha,C,hC,hD⟩ := compact_density_envelope (isCompact_closedBall p r) hsub
  let b := (a-1/2)/4
  have hb : 0<b := by dsimp [b]; linarith
  obtain ⟨s,hs,hsub',D,hDpos,hE',hL'⟩ := local_score_envelopes hp hb
  have h1 : Metric.closedBall p (min r s)⊆Metric.closedBall p r :=
    Metric.closedBall_subset_closedBall (min_le_left _ _)
  have h2 : Metric.closedBall p (min r s)⊆Metric.closedBall p s :=
    Metric.closedBall_subset_closedBall (min_le_right _ _)
  exact ⟨min r s,lt_min hr hs,h1.trans hsub,a,b,C,D,hC,hDpos,hb,
    by dsimp [b]; linarith,fun x q hq ↦ hD x q (h1 hq),
    fun x q hq ↦ hE' x q (h2 hq),fun x q u hq hu ↦ hL' x q u (h2 hq) (h2 hu)⟩

theorem gradient_integrable {p : V} (hp : p∈domain) :
    Integrable (fun x ↦ gradient x p) (law p) := by
  obtain ⟨r,hr,hsub,a,b,C,B,hC,hB,hb,hab,hD,hE,hL⟩ := joint_envelopes hp
  exact ((weight_integrable hp hC (b:=b) (by linarith) (fun x ↦ hD x p (Metric.mem_closedBall_self hr.le))).const_mul B).mono' (gradient_continuous hp).aestronglyMeasurable
    (ae_of_all _ fun x ↦ hE x p (Metric.mem_closedBall_self hr.le))

theorem scoreCoord_square_integrable {p : V} (hp : p∈domain) (i : Fin 4) :
    Integrable (fun x ↦ (scoreCoord x p i)^2) (law p) := by
  obtain ⟨r,hr,hsub,a,b,C,B,hC,hB,hb,hab,hD,hE,hL⟩ := joint_envelopes hp
  apply ((weight_integrable hp hC (b:=2*b) hab (fun x ↦ hD x p (Metric.mem_closedBall_self hr.le))).const_mul (B^2)).mono'
    ((scoreCoord_continuous hp i).pow 2).aestronglyMeasurable
  filter_upwards [] with x
  change ‖(scoreCoord x p i)^2‖≤B^2*weight (2*b) x
  rw [Real.norm_of_nonneg (sq_nonneg _)]
  have hi := PiLp.norm_apply_le (gradient x p) i
  change ‖scoreCoord x p i‖ ≤ ‖gradient x p‖ at hi
  have hh := pow_le_pow_left₀ (norm_nonneg _) (hi.trans (hE x p (Metric.mem_closedBall_self hr.le))) 2
  rw [Real.norm_eq_abs,sq_abs] at hh
  nlinarith only [hh,show (B*weight b x)^2=B^2*weight (2*b) x by rw [mul_pow,weight_sq]]

theorem scoreCoord_memLp {p : V} (hp : p∈domain) (i : Fin 4) :
    MemLp (fun x ↦ scoreCoord x p i) 2 (law p) :=
  (memLp_two_iff_integrable_sq (scoreCoord_continuous hp i).aestronglyMeasurable).2
    (scoreCoord_square_integrable hp i)

theorem density_deriv (x : ℝ) {p : V} (hp : p∈domain) :
    HasFDerivAt (density x) (density x p • innerSL ℝ (gradient x p)) p :=
  (log_deriv x hp).exp

private noncomputable def scoreDensity (q : V) (x : ℝ) : V :=
  density x q • gradient x q

private theorem scoreDensity_measurable {q : V} (hq : q∈domain) : Measurable (scoreDensity q) :=
  (density_continuous hq).measurable.smul (gradient_measurable hq)

theorem centered_score {p : V} (hp : p ∈ domain) :
    (∫ x, gradient x p ∂law p) = 0 := by
  obtain ⟨r,hr,hball,a,b,C,B,hC,hB,hb,hab,hD,hE,hL⟩ := joint_envelopes hp
  let K := Metric.closedBall p r
  have hK : IsCompact K := isCompact_closedBall _ _
  have hpK : p ∈ K := Metric.mem_closedBall_self hr.le
  let F' (q : V) (x : ℝ) : V →L[ℝ] ℝ := density x q • innerSL ℝ (gradient x q)
  have hfm (q : V) (hq : q∈K) : Measurable (fun x ↦ density x q) := (density_continuous (hball hq)).measurable
  have hfmi : AEStronglyMeasurable (F' p) volume :=
    (((density_continuous hp).measurable).smul ((innerSL ℝ).continuous.measurable.comp
      (gradient_measurable hp))).aestronglyMeasurable
  let E (x : ℝ) := C*B*(weight b x*(1+x^2)^(-a))
  have hEi : Integrable E := (weighted_kernel_integrable (b:=b) (a:=a) (by linarith)).const_mul (C*B)
  have hbound (x : ℝ) (q : V) (hq : q ∈ K) : ‖F' q x‖ ≤ E x := by
    unfold F' E
    rw [norm_smul,Real.norm_of_nonneg (density_pos x q).le,innerSL_apply_norm]
    calc
      _ ≤ (C*(1+x^2)^(-a))*(B*weight b x) :=
        mul_le_mul (hD x q hq) (hE x q hq) (norm_nonneg _) (by positivity)
      _ = _ := by ring
  have hF'i : Integrable (F' p) := hEi.mono' hfmi (ae_of_all _ fun x ↦ hbound x p hpK)
  have hpD : p ∈ domain := hp
  have hder := hasFDerivAt_integral_of_dominated_of_fderiv_le
    (F := fun q x ↦ density x q) (F' := F') (μ := volume) (x₀ := p) (s := K)
    (Metric.closedBall_mem_nhds p hr)
    (Filter.eventually_of_mem (Metric.closedBall_mem_nhds p hr) fun q hq ↦ (hfm q hq).aestronglyMeasurable) (density_integrable hpD)
    hfmi (ae_of_all _ hbound) hEi
    (ae_of_all _ fun x q hq ↦ density_deriv x (hball hq))
  have heq : (fun q ↦ ∫ x, density x q) =ᶠ[𝓝 p] fun _ ↦ (1:ℝ) := by
    filter_upwards [Metric.closedBall_mem_nhds p hr] with q hq
    exact density_integral (hball hq)
  have hz := (hder.congr_of_eventuallyEq heq.symm).unique (hasFDerivAt_const 1 p)
  have hweighted : Integrable (scoreDensity p) := by
    apply hEi.mono' (scoreDensity_measurable hp).aestronglyMeasurable
    filter_upwards [] with x
    have hh := hbound x p hpK
    change ‖density x p • gradient x p‖ ≤ E x
    rw [norm_smul]
    simpa only [F',norm_smul,innerSL_apply_norm] using hh
  rw [law,integral_withDensity_eq_integral_toReal_smul ((density_continuous hp).measurable).ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  have hE' (x : ℝ) : (ENNReal.ofReal (density x p)).toReal = density x p :=
    ENNReal.toReal_ofReal (density_pos _ p).le
  simp only [hE']
  have hh := (innerSL ℝ).integral_comp_comm hweighted
  simp only [scoreDensity,map_smul] at hh
  change (∫ x,F' p x) = innerSL ℝ (∫ x,density x p • gradient x p) at hh
  rw [hz] at hh
  have hn := congrArg norm hh.symm
  rw [innerSL_apply_norm,norm_zero] at hn
  exact norm_eq_zero.mp hn

noncomputable def information (p : V) : Matrix (Fin 4) (Fin 4) ℝ :=
  fun i j ↦ covariance (fun x ↦ scoreCoord x p i) (fun x ↦ scoreCoord x p j) (law p)

theorem score_projection_memLp {p : V} (hp : p ∈ domain) (v : V) :
    MemLp (fun x ↦ ⟪gradient x p,v⟫_ℝ) 2 (law p) := by
  simp only [PiLp.inner_apply, Real.inner_apply]
  exact memLp_finsetSum _ fun i _ ↦ (scoreCoord_memLp hp i).mul_const (v i)

theorem score_projection_mean {p : V} (hp : p ∈ domain) (v : V) :
    (∫ x, ⟪gradient x p,v⟫_ℝ ∂law p) = 0 := by
  have h := (innerSL ℝ v).integral_comp_comm (gradient_integrable hp)
  rw [centered_score hp,map_zero] at h
  change (∫ x, ⟪v,gradient x p⟫_ℝ ∂law p) = 0 at h
  simpa only [real_inner_comm v] using h

theorem scoreCoord_mean {p : V} (hp : p ∈ domain) (i : Fin 4) :
    (∫ x, scoreCoord x p i ∂law p) = 0 := by
  have h := (PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 4 ↦ ℝ) i).integral_comp_comm (gradient_integrable hp)
  rw [centered_score hp,map_zero] at h
  simpa [scoreCoord] using h

theorem score_variance {p : V} (hp : p ∈ domain) (v : V) :
    Var[fun x ↦ ⟪gradient x p,v⟫_ℝ; law p] = ⟪op (information p) v,v⟫_ℝ := by
  let := probability hp
  have h := scoreCoord_memLp hp
  rw [← covariance_self (score_projection_memLp hp v).aemeasurable,
    real_inner_comm v (op (information p) v), Matrix.inner_toEuclideanCLM]
  simp only [PiLp.inner_apply, Real.inner_apply]
  change covariance (fun x ↦ ∑ i : Fin 4, scoreCoord x p i*v i)
    (fun x ↦ ∑ j : Fin 4, scoreCoord x p j*v j) (law p) = _
  rw [covariance_fun_sum_fun_sum (fun i ↦ (h i).mul_const (v i))
    (fun i ↦ (h i).mul_const (v i))]
  simp only [covariance_mul_const_left, covariance_mul_const_right, Matrix.mulVec, dotProduct,
    Finset.mul_sum, information]
  exact Finset.sum_congr rfl fun i _ ↦ Finset.sum_congr rfl fun j _ ↦ by ring


theorem information_posDef {p : V} (hp : p ∈ domain) :
    (information p).PosDef := by
  let := probability hp
  refine Matrix.posDef_iff_dotProduct_mulVec.mpr ⟨?_,?_⟩
  · ext i j
    simp [Matrix.conjTranspose_apply, information, covariance_comm]
  intro x hx
  let v : V := WithLp.toLp 2 x
  suffices hv : 0 < Var[fun y ↦ ⟪gradient y p,v⟫_ℝ; law p] by
    rw [score_variance hp, real_inner_comm, Matrix.inner_toEuclideanCLM] at hv
    simpa [v] using hv
  apply lt_of_le_of_ne' (variance_nonneg _ _)
  intro hzero
  have hae := ae_eq_integral_of_variance_eq_zero (score_projection_memLp hp v) hzero
  have hac : (volume : Measure ℝ) ≪ law p := fun A hA ↦ (law_null_iff hp A).mp hA
  have hc := gradient_continuous hp
  have he := Measure.eq_of_ae_eq (hac.ae_eq hae)
    (hc.inner continuous_const) continuous_const
  exact hx (congrArg WithLp.ofLp (gradient_independent hp (congrFun he)))

theorem scoreMoments {p : V} (hp : p ∈ domain) :
    ScoreMoments (law p) (fun x ↦ gradient x p) (information p) :=
  ⟨information_posDef hp,gradient_measurable hp,score_projection_memLp hp,
    score_projection_mean hp,score_variance hp⟩

theorem information_entry {p : V} (hp : p ∈ domain) (i j : Fin 4) :
    information p i j = ∫ x, scoreCoord x p i*scoreCoord x p j ∂law p := by
  let := probability hp
  unfold information
  rw [covariance_eq_sub (scoreCoord_memLp hp i) (scoreCoord_memLp hp j),
    scoreCoord_mean hp i,scoreCoord_mean hp j,zero_mul,sub_zero]
  rfl



noncomputable def safe (p q : V) : V :=
  WithLp.toLp 2 ![q 0,max (q 1) (p 1/2),max (q 2) (p 2/2),min ((p 3+1)/2) (max (q 3) (p 3/2))]

theorem safe_continuous (p : V) : Continuous (safe p) := by
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 4 ↦ ℝ)).comp
  apply continuous_pi
  intro i
  fin_cases i
  · exact PiLp.continuous_apply 2 _ 0
  · exact (PiLp.continuous_apply 2 _ 1).max continuous_const
  · exact (PiLp.continuous_apply 2 _ 2).max continuous_const
  · exact continuous_const.min ((PiLp.continuous_apply 2 _ 3).max continuous_const)

theorem safe_mem {p : V} (hp : p∈domain) (q : V) : safe p q∈domain :=
  ⟨(_root_.half_pos hp.1).trans_le (le_max_right _ _), (_root_.half_pos hp.2.1).trans_le (le_max_right _ _),
    lt_min (by linarith [hp.2.2.1]) ((_root_.half_pos hp.2.2.1).trans_le (le_max_right _ _)),
    (min_le_left _ _).trans_lt (by linarith [hp.2.2.2])⟩

theorem safe_eventually {p : V} (hp : p∈domain) : safe p =ᶠ[𝓝 p] id := by
  have h1 := (PiLp.continuous_apply 2 (fun _ : Fin 4 ↦ ℝ) 1).continuousAt.eventually
    (Ioi_mem_nhds (show p 1/2<p 1 by linarith [hp.1]))
  have h2 := (PiLp.continuous_apply 2 (fun _ : Fin 4 ↦ ℝ) 2).continuousAt.eventually
    (Ioi_mem_nhds (show p 2/2<p 2 by linarith [hp.2.1]))
  have h3 := (PiLp.continuous_apply 2 (fun _ : Fin 4 ↦ ℝ) 3).continuousAt.eventually
    (Ioi_mem_nhds (show p 3/2<p 3 by linarith [hp.2.2.1]))
  have h4 := (PiLp.continuous_apply 2 (fun _ : Fin 4 ↦ ℝ) 3).continuousAt.eventually
    (Iio_mem_nhds (show p 3<(p 3+1)/2 by linarith [hp.2.2.2]))
  filter_upwards [h1,h2,h3,h4] with q hq1 hq2 hq3 hq4
  ext i; fin_cases i
  · rfl
  · exact max_eq_left (le_of_lt hq1)
  · exact max_eq_left (le_of_lt hq2)
  · change min ((p 3+1)/2) (max (q 3) (p 3/2))=q 3
    rw [max_eq_left hq3.le,min_eq_right hq4.le]

theorem hessian_measurable {p : V} (hp : p∈domain) : Measurable (fun x ↦ hessian x p) := by
  have hc : Continuous (Function.uncurry (fun x q ↦ gradient x (safe p q))) := by
    rw [← continuousOn_univ]
    have hmap : Continuous (fun q : ℝ×V ↦ (q.1,safe p q.2)) :=
      continuous_fst.prodMk ((safe_continuous p).comp continuous_snd)
    have hm : MapsTo (fun q : ℝ×V ↦ (q.1,safe p q.2)) univ (univ ×ˢ domain) :=
      fun q _ ↦ ⟨mem_univ _,safe_mem hp _⟩
    have hh : ContinuousOn ((fun q : ℝ×V ↦ gradient q.1 q.2) ∘
        (fun q : ℝ×V ↦ (q.1,safe p q.2))) univ :=
      ContinuousOn.comp gradient_joint hmap.continuousOn hm
    exact hh
  have hm : Measurable (fun x : ℝ ↦ fderiv ℝ (fun q : V ↦ gradient x (safe p q)) p) :=
    (measurable_fderiv_with_param ℝ hc).comp (measurable_id.prodMk (measurable_const (a:=p)))
  have heq : (fun x : ℝ ↦ hessian x p) = (fun x : ℝ ↦ fderiv ℝ (fun q : V ↦ gradient x (safe p q)) p) := by
    funext x
    have he := safe_eventually hp
    have he' : (fun q ↦ gradient x (safe p q)) =ᶠ[𝓝 p] gradient x := by
      filter_upwards [he] with q hq
      rw [hq]; rfl
    exact (he'.fderiv_eq).symm
  rw [heq]; exact hm

theorem ae_off_join {p : V} (hp : p∈domain) {μ : Measure ℝ}
    (hn : ∀ x : ℝ, μ {x}=0) :
    ∀ᵐ x ∂μ, x≠p 0 := by
  rw [ae_iff]
  simpa using hn (p 0)



noncomputable def rankOne (x : ℝ) (p : V) : V →L[ℝ] V :=
  (innerSL ℝ (gradient x p)).smulRight (gradient x p)

private theorem rankOne_measurable {p : V} (hp : p∈domain) : Measurable (fun x ↦ rankOne x p) := by
  have hc := gradient_continuous hp
  apply Continuous.measurable
  exact ((ContinuousLinearMap.smulRightL ℝ V V).continuous.comp
    ((innerSL ℝ).continuous.comp hc)).clm_apply hc

private theorem norm_rankOne (x : ℝ) (p : V) :
    ‖rankOne x p‖ = ‖gradient x p‖^2 := by
  rw [rankOne,ContinuousLinearMap.norm_smulRight_apply,innerSL_apply_norm,pow_two]

theorem rankOne_integrable {p : V} (hp : p ∈ domain) :
    Integrable (fun x ↦ rankOne x p) (law p) := by
  obtain ⟨r,hr,hball,a,b,C,B,hC,hB,hb,hab,hD,hE,hL⟩ := joint_envelopes hp
  apply ((weight_integrable hp hC (b:=2*b) hab (fun x ↦ hD x p (Metric.mem_closedBall_self hr.le))).const_mul (B^2)).mono'
    (rankOne_measurable hp).aestronglyMeasurable
  filter_upwards [] with x
  rw [norm_rankOne]
  have h := pow_le_pow_left₀ (norm_nonneg _) (hE x p (Metric.mem_closedBall_self hr.le)) 2
  convert h using 1
  rw [mul_pow,weight_sq]

theorem hessian_integrable {p : V} (hp : p ∈ domain) :
    Integrable (fun x ↦ hessian x p) (law p) := by
  obtain ⟨r,hr,hball,a,b,C,B,hC,hB,hb,hab,hD,hE,hL⟩ := joint_envelopes hp
  apply ((weight_integrable hp hC (b:=b) (by linarith) (fun x ↦ hD x p (Metric.mem_closedBall_self hr.le))).const_mul B).mono'
    (hessian_measurable hp).aestronglyMeasurable
  filter_upwards [] with x
  apply norm_fderiv_le_of_lip' ℝ (by positivity [show 0≤weight b x from Real.rpow_nonneg (by positivity) _] : 0≤B*weight b x)
  filter_upwards [Metric.closedBall_mem_nhds p hr] with q hq
  exact hL x q p hq (Metric.mem_closedBall_self hr.le)

theorem integral_rankOne_eq {p : V} (hp : p ∈ domain) :
    (∫ x, rankOne x p ∂law p) = op (information p) := by
  ext v i
  rw [ContinuousLinearMap.integral_apply (rankOne_integrable hp) v]
  let prj := PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 4 ↦ ℝ) i
  have hi := (ContinuousLinearMap.apply ℝ V v).integrable_comp (rankOne_integrable hp)
  have he := prj.integral_comp_comm hi
  change (∫ x, rankOne x p v i ∂law p) = (∫ x, rankOne x p v ∂law p) i at he
  rw [← he]
  have hright : (op (information p) v) i = ∑ j : Fin 4, information p i j*v j := by
    rw [show (op (information p) v) i = ((information p)*ᵥ v.ofLp) i from
      congrFun (Matrix.ofLp_toEuclideanCLM _ _) i]
    rfl
  rw [hright]
  have hleft (x : ℝ) : rankOne x p v i =
      ∑ j : Fin 4, (scoreCoord x p i*scoreCoord x p j)*v j := by
    simp [rankOne,ContinuousLinearMap.smulRight_apply,PiLp.inner_apply,
      Real.inner_apply,scoreCoord,smul_eq_mul,Finset.sum_mul]
    exact Finset.sum_congr rfl fun j _ ↦ by ring
  simp_rw [hleft,information_entry hp]
  rw [integral_finsetSum]
  · exact Finset.sum_congr rfl fun j _ ↦ integral_mul_const _ _
  · intro j _
    exact ((scoreCoord_memLp hp i).integrable_mul (scoreCoord_memLp hp j)).mul_const _


theorem density_lip {p : V} {r C B a b : ℝ} (hr : 0<r)
    (hball : Metric.closedBall p r ⊆ domain) (hC : 0<C) (hB : 0<B)
    (hD : ∀ x q, q∈Metric.closedBall p r → density x q≤C*(1+x^2)^(-a))
    (hE : ∀ x q, q∈Metric.closedBall p r → ‖gradient x q‖≤B*weight b x)
    (x : ℝ) (q : V) (hq : q∈Metric.closedBall p r) :
    |density x q-density x p|≤C*B*(weight b x*(1+x^2)^(-a))*‖q-p‖ := by
  have hbound (t : V) (ht : t∈Metric.closedBall p r) :
      ‖density x t • innerSL ℝ (gradient x t)‖ ≤ C*B*(weight b x*(1+x^2)^(-a)) := by
    rw [norm_smul,Real.norm_of_nonneg (density_pos x t).le,innerSL_apply_norm]
    calc
      _ ≤ (C*(1+x^2)^(-a))*(B*weight b x) :=
        mul_le_mul (hD x t ht) (hE x t ht) (norm_nonneg _) (by positivity)
      _ = _ := by ring
  have h := Convex.norm_image_sub_le_of_norm_hasFDerivWithin_le
    (fun t ht ↦ (density_deriv x (hball ht)).hasFDerivWithinAt)
    hbound (convex_closedBall p r) (Metric.mem_closedBall_self hr.le) hq
  simpa [Real.norm_eq_abs] using h

noncomputable def weightedScore (q : V) (x : ℝ) := density x q • gradient x q
noncomputable def weightedDeriv (q : V) (x : ℝ) :=
  density x q • (hessian x q + rankOne x q)

theorem weightedScore_measurable {q : V} (hq : q∈domain) : Measurable (weightedScore q) :=
  (density_continuous hq).measurable.smul (gradient_measurable hq)

theorem weightedDeriv_measurable {q : V} (hq : q∈domain) : Measurable (weightedDeriv q) :=
  (density_continuous hq).measurable.smul ((hessian_measurable hq).add (rankOne_measurable hq))

theorem weightedScore_deriv (x : ℝ) {p : V} (hp : p∈domain)
    (hx : x≠p 0) :
    HasFDerivAt (fun q ↦ weightedScore q x) (weightedDeriv p x) p := by
  have h := (density_deriv x hp).smul (gradient_deriv x hp hx)
  refine h.congr_fderiv ?_
  ext v
  simp [weightedDeriv,rankOne,ContinuousLinearMap.add_apply,ContinuousLinearMap.smul_apply,
    ContinuousLinearMap.smulRight_apply,smul_add,smul_smul]

theorem weightedScore_centered {p : V} (hp : p∈domain) : (∫ x,weightedScore p x)=0 := by
  have h := centered_score hp
  rw [law,integral_withDensity_eq_integral_toReal_smul (density_continuous hp).measurable.ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)] at h
  simpa [weightedScore,ENNReal.toReal_ofReal (density_pos _ p).le] using h

theorem weightedScore_integrable {p : V} (hp : p∈domain) : Integrable (weightedScore p) := by
  have hh := gradient_integrable hp
  rw [law,integrable_withDensity_iff_integrable_smul' (density_continuous hp).measurable.ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)] at hh
  change Integrable (fun x ↦ density x p • gradient x p)
  simpa only [ENNReal.toReal_ofReal (density_pos _ p).le] using hh

theorem mean_hessian_rankOne {p : V} (hp : p ∈ domain) :
    (∫ x, hessian x p ∂law p) = -(∫ x, rankOne x p ∂law p) := by
  obtain ⟨r,hr,hball,a,b,C,B,hC,hB,hb,hab,hD,hE,hL⟩ := joint_envelopes hp
  let K := Metric.closedBall p r
  have hpK : p∈K := Metric.mem_closedBall_self hr.le
  let E (x : ℝ) := C*(B+B^2)*(weight (2*b) x*(1+x^2)^(-a))
  have hEi : Integrable E := (weighted_kernel_integrable hab).const_mul _
  have hbound (x : ℝ) (q : V) (hq : q∈K) :
      ‖weightedScore q x-weightedScore p x‖≤E x*‖q-p‖ := by
    have he : weightedScore q x-weightedScore p x=
        (density x q-density x p) • gradient x q+
        density x p • (gradient x q-gradient x p) := by
      unfold weightedScore
      rw [sub_smul,smul_sub]; abel
    rw [he]
    refine (norm_add_le _ _).trans ?_
    rw [norm_smul,norm_smul,Real.norm_eq_abs,Real.norm_of_nonneg (density_pos x p).le]
    have h1 := mul_le_mul (density_lip hr hball hC hB hD hE x q hq)
      (hE x q hq) (norm_nonneg _) (by positivity [show 0≤weight b x from Real.rpow_nonneg (by positivity) _])
    have h2 := mul_le_mul (hD x p hpK) (hL x q p hq hpK) (norm_nonneg _) (by positivity)
    have hw : weight b x≤weight (2*b) x :=
      Real.rpow_le_rpow_of_exponent_le (by nlinarith [sq_nonneg x]) (by linarith)
    have h3 := mul_le_mul_of_nonneg_left hw
      (show 0≤C*B*(1+x^2)^(-a)*‖q-p‖ by positivity)
    have hh := weight_sq b x
    dsimp [E]
    calc
      _ ≤ C*B*((weight b x)*(1+x^2)^(-a))*‖q-p‖*(B*weight b x)+
          (C*(1+x^2)^(-a))*(B*weight b x*‖q-p‖) := add_le_add h1 h2
      _ = C*B^2*(weight (2*b) x*(1+x^2)^(-a))*‖q-p‖+
          C*B*(1+x^2)^(-a)*‖q-p‖*weight b x := by rw [← hh]; ring
      _ ≤ _ := by nlinarith only [h3]
  have hae := ae_off_join hp (μ := volume) (fun x ↦ measure_singleton x)
  obtain ⟨hi,hder⟩ := hasFDerivAt_integral_of_dominated_loc_of_lip'
    (F := weightedScore) (F' := weightedDeriv p) (μ := volume) (x₀ := p) (s := K)
    (Metric.closedBall_mem_nhds p hr)
    (fun q hq ↦ (weightedScore_measurable (hball hq)).aestronglyMeasurable)
    (weightedScore_integrable hp) (weightedDeriv_measurable hp).aestronglyMeasurable
    (ae_of_all _ hbound) hEi (hae.mono fun x hx ↦ weightedScore_deriv x hp hx)
  have hEq : (fun q ↦ ∫ x,weightedScore q x) =ᶠ[𝓝 p] fun _ ↦ (0:V) := by
    filter_upwards [Metric.closedBall_mem_nhds p hr] with q hq
    exact weightedScore_centered (hball hq)
  have hz := (hder.congr_of_eventuallyEq hEq.symm).unique (hasFDerivAt_const 0 p)
  have hh : (∫ x,hessian x p+rankOne x p ∂law p)=0 := by
    rw [law,integral_withDensity_eq_integral_toReal_smul (density_continuous hp).measurable.ennreal_ofReal
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
    simpa [weightedDeriv,ENNReal.toReal_ofReal (density_pos _ p).le] using hz
  rw [integral_add (hessian_integrable hp) (rankOne_integrable hp)] at hh
  exact eq_neg_of_add_eq_zero_left hh

theorem mean_hessian {p : V} (hp : p∈domain) :
    (∫ x,hessian x p ∂law p) = -op (information p) := by
  rw [mean_hessian_rankOne hp,integral_rankOne_eq hp]

theorem information_symmetric {p : V} (hp : p∈domain) (v w : V) :
    ⟪op (information p) v,w⟫_ℝ=⟪op (information p) w,v⟫_ℝ := by
  rw [← integral_rankOne_eq hp,ContinuousLinearMap.integral_apply (rankOne_integrable hp) v,
    ContinuousLinearMap.integral_apply (rankOne_integrable hp) w]
  have hv := (ContinuousLinearMap.apply ℝ V v).integrable_comp (rankOne_integrable hp)
  have hw := (ContinuousLinearMap.apply ℝ V w).integrable_comp (rankOne_integrable hp)
  change Integrable (fun x ↦ rankOne x p v) (law p) at hv
  change Integrable (fun x ↦ rankOne x p w) (law p) at hw
  rw [real_inner_comm w (∫ x,rankOne x p v ∂law p),real_inner_comm v (∫ x,rankOne x p w ∂law p)]
  change (innerSL ℝ w) (∫ x,rankOne x p v ∂law p) =
    (innerSL ℝ v) (∫ x,rankOne x p w ∂law p)
  rw [← (innerSL ℝ w).integral_comp_comm hv,← (innerSL ℝ v).integral_comp_comm hw]
  apply integral_congr_ae
  filter_upwards [] with x
  simp [rankOne,ContinuousLinearMap.smulRight_apply,real_inner_smul_right,real_inner_comm w,
    real_inner_comm v, mul_comm]

theorem information_positive {p : V} (hp : p∈domain) (v : V) (hv : v≠0) :
    0<⟪op (information p) v,v⟫_ℝ := by
  rw [real_inner_comm,Matrix.inner_toEuclideanCLM]
  exact (Matrix.posDef_iff_dotProduct_mulVec.mp (information_posDef hp)).2 (x := v.ofLp)
    (fun h ↦ hv (WithLp.ofLp_injective 2 h))


def parameter (p : V) (hp : p∈domain) : InteriorPoint V := ⟨domain,domain_open,p,hp⟩

noncomputable def relativeLikelihood {p : V} (hp : p∈domain) :
    RelativeScoreLLN.LocalData (law p) (parameter p hp) logDensity gradient (fun x ↦ hessian x p) := by
  classical
  apply Classical.choice
  obtain ⟨r,hr,hball,a,b,C,B,hC,hB,hb,hab,hD,hE,hL⟩ := joint_envelopes hp
  refine ⟨{
    radius := r
    radius_pos := hr
    ball_subset := hball
    deriv_log := fun x q hq ↦ log_deriv x (hball hq)
    continuous_score := ?_
    measurable_score := fun q hq ↦ gradient_measurable (hball hq)
    measurable_hessian := hessian_measurable hp
    integrable_hessian := hessian_integrable hp
    deriv_score_ae := ?_
    envelope := fun x ↦ B*weight b x
    integrable_envelope := (weight_integrable hp hC (b:=b) (by linarith)
      (fun x ↦ hD x p (Metric.mem_closedBall_self hr.le))).const_mul B
    bound := ae_of_all _ fun x q hq ↦ hL x q p hq (Metric.mem_closedBall_self hr.le) }⟩
  · intro x
    exact (gradient_joint.comp (continuousOn_const.prodMk continuousOn_id)
      (fun q hq ↦ ⟨mem_univ _,hball hq⟩))
  · exact (ae_off_join hp (μ:=law p) (fun x ↦ (law_null_iff hp _).2 (measure_singleton x))).mono
      (fun x hx ↦ gradient_deriv x hp hx)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

open Asymptotics.Face Asymptotics.FaceHessianCommon

theorem local_event {p : V} (hp : p∈domain) (sample : IIDSample P (law p)) {ε : ℝ} (hε : 0<ε) :
    ∃ r>0, Tendsto (fun n ↦ P {w | ¬ ∀ h : V, ‖h‖≤Face.scale n*r →
      |contrast sample logDensity p n w h -
        criterion (op (information p)) (normalizedScore sample (fun x ↦ gradient x p) n w) h|
        ≤ ε*‖h‖^2}) atTop (𝓝 0) := by
  letI := probability hp
  let H := relativeLikelihood hp
  obtain ⟨r,hr,hrH,hE⟩ := RelativeScoreLLN.uniform_score H sample (op (information p))
    (mean_hessian hp) hε
  refine ⟨r,hr,?_⟩
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hE
    (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  apply measure_mono
  intro w hw hgood
  apply hw
  intro h hh
  let q := Face.localMap p n h
  have hdiff : q-p=(Face.scale n)⁻¹ • h := by simp [q,add_sub_cancel_left]
  have hq : q∈Metric.closedBall p r := by
    rw [Metric.mem_closedBall,dist_eq_norm,hdiff,norm_smul,Real.norm_of_nonneg (inv_nonneg.mpr (Face.scale_pos n).le)]
    rw [← div_eq_inv_mul]
    exact (div_le_iff₀ (Face.scale_pos n)).2 (by simpa [mul_comm] using hh)
  have he : Real.sqrt (n:ℝ) • (q-p)=h := by
    rw [hdiff,← Face.scale_eq hn,smul_smul,mul_inv_cancel₀ (Face.scale_pos n).ne',one_smul]
  have hb := RelativeScoreLLN.sample_expansion H sample (op (information p))
    (information_symmetric hp) hn w hr hrH hε.le hgood hq
  simp only [parameter] at hb
  rw [he] at hb
  exact hb

theorem joint_expansions {p : V} (hp : p∈domain) (sample : IIDSample P (law p)) {D : Set V} :
    let I := matrixInformation (information_posDef hp)
    UniformExpansion P (Face.localDomain D p) (contrast sample logDensity p)
      (op (information p)) (normalizedScore sample (fun x ↦ gradient x p)) ∧
    RelativeExpansion P (Face.localDomain D p) (contrast sample logDensity p)
      (op (information p)) (normalizedScore sample (fun x ↦ gradient x p)) I.curvature := by
  dsimp only
  have hscale : Tendsto Face.scale atTop atTop := by
    refine (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop).congr' ?_
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    exact (Face.scale_eq hn).symm
  constructor
  · intro R ε hε
    let R' := max 1 |R|
    have hR' : 0 < R' := zero_lt_one.trans_le (le_max_left _ _)
    let e := ε/(2*R'^2)
    have he : 0 < e := by positivity
    obtain ⟨r,hr,hE⟩ := local_event hp sample he
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hE
      (Eventually.of_forall fun _ ↦ zero_le)
    filter_upwards [hscale.eventually (eventually_gt_atTop (R'/r))] with n hnr
    apply measure_mono
    rintro w ⟨h,hh,hR,hbad⟩ hw
    have hR'' : ‖h‖ ≤ R' := hR.trans ((le_abs_self _).trans (le_max_right _ _))
    have hs : ‖h‖ ≤ Face.scale n*r := hR''.trans (le_of_lt ((div_lt_iff₀ hr).mp hnr))
    have hb := hw h hs
    have hsq := pow_le_pow_left₀ (norm_nonneg _) hR'' 2
    have hmul := mul_le_mul_of_nonneg_left hsq he.le
    have heq : e*R'^2 = ε/2 := by dsimp [e]; field_simp
    linarith [hbad.trans (hb.trans hmul),heq]
  · let I := matrixInformation (information_posDef hp)
    let κ := I.curvature
    have hk : 0 < κ := I.positive
    let e := κ/8
    have he : 0 < e := by positivity
    obtain ⟨r,hr,hE⟩ := local_event hp sample he
    refine ⟨r,hr,?_⟩
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hE
      (Eventually.of_forall fun _ ↦ zero_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    rintro w ⟨h,hh,hpos,hsmall,hbad⟩ hw
    have hb := hw h hsmall
    have hlt : e*‖h‖^2 < κ/4*‖h‖^2 :=
      mul_lt_mul_of_pos_right (by dsimp [e]; linarith) (sq_pos_of_pos hpos)
    exact (not_lt_of_ge (hbad.trans hb)) hlt

theorem chartLog_measurable : Measurable (fun z : ℝ×V ↦ logDensity z.1 z.2) := by
  have hside (i : Fin 4) : Measurable (fun z : ℝ×V ↦ sideLog i z.1 z.2) := by
    have hs : Measurable (sideParam i) := by unfold sideParam; fun_prop
    have hc : Measurable (fun q : V ↦ log (2*q i/(q 1+q 2))) := by fun_prop
    exact (Face.StudentT.logDensity_measurable.comp (measurable_fst.prodMk (hs.comp measurable_snd))).add
      (hc.comp measurable_snd)
  exact (hside 1).ite (measurableSet_lt measurable_fst
    (show Measurable (fun z : ℝ×V ↦ z.2 0) by fun_prop)) (hside 2)

theorem sample_measurable {p : V} (s : IIDSample P (law p)) (f : Ω → V)
    (hf : AEMeasurable f P) (n : ℕ) :
    AEMeasurable (fun ω ↦ sampleLogLikelihood s logDensity n ω (f ω)) P := by
  unfold sampleLogLikelihood
  exact Finset.aemeasurable_fun_sum _ fun i _ ↦ chartLog_measurable.comp_aemeasurable
    ((s.law i).aemeasurable.prodMk hf)

theorem mle_limit_of_consistent {p : V} (hp : p∈domain) {D : Set V} (hd : Convex ℝ D) (ht : p∈D)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s logDensity D m)
    (hc : Consistent P m.estimate p) :
    let I := matrixInformation (information_posDef hp)
    let b := argmax (C:=tangent D p) isClosed_closure (zero_mem_tangent _ _ ht) I
    TendstoInDistribution (rootNError m.estimate p) atTop
      (b ∘ (op (information p) : V → V)) (fun _ ↦ P)
      (multivariateGaussian 0 (information p)⁻¹) := by
  letI := probability hp
  let I := matrixInformation (information_posDef hp)
  have h := joint_expansions hp s (D:=D)
  exact (Face.local_mle_limit (sample:=s) (ℓ:=logDensity) (p:=p) hd ht I
    (FaceHessianCommon.score_clt (scoreMoments hp) s) h.1 h.2 m hm hc
    (fun n ↦ (sample_measurable s _ (m.measurable_estimate n).aemeasurable n).sub
      (sample_measurable s _ aemeasurable_const n))).1

end Asymptotics.TwoPieceStudentT2Local
