module

public import Asymptotics.Families.TwoPieceNormalBase
public import Asymptotics.Families.HuberLocal
import Mathlib.Analysis.Calculus.FDeriv.WithLp
import Mathlib.Analysis.InnerProductSpace.Adjoint
import Mathlib.Analysis.Calculus.ParametricIntegral

set_option linter.style.header false

/-! # C1 score for the two-piece normal and its reported-coordinate pullback -/
@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal NNReal InnerProductSpace
namespace Asymptotics.TwoPieceNormalRegular

open UnivariateML.TwoPieceNormal (halfMean)
open HuberRegular (BL)

local notation "pr" => PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 3 ↦ ℝ)

noncomputable def naturalCoord (x : ℝ) (p : V) (i : Fin 3) :=
  ![-leftPart x p/(p 1)^2+rightPart x p/(p 2)^2,
    -(p 1+p 2)⁻¹+(leftPart x p)^2/(p 1)^3,
    -(p 1+p 2)⁻¹+(rightPart x p)^2/(p 2)^3] i

noncomputable def naturalGradient (x : ℝ) (p : V) : V := WithLp.toLp 2 (naturalCoord x p)

theorem natural_deriv (x : ℝ) {p : V} (hp : p∈domain) :
    HasFDerivAt (naturalLog x) (innerSL ℝ (naturalGradient x p)) p := by
  have h0 := (pr 0).hasFDerivAt (x:=p)
  have h1 := (pr 1).hasFDerivAt (x:=p)
  have h2 := (pr 2).hasFDerivAt (x:=p)
  have hS := ((h1.add h2).log (add_pos hp.1 hp.2).ne').neg.const_add (log halfMean)
  have hL := (HuberRegular.positivePart_deriv (p 0-x)).comp_hasFDerivAt p (h0.sub_const x)
  have hR := (HuberRegular.positivePart_deriv (x-p 0)).comp_hasFDerivAt p (h0.const_sub x)
  have ha := (hasDerivAt_inv (pow_ne_zero 2 hp.1.ne')).comp_hasFDerivAt p (h1.pow 2)
  have hb := (hasDerivAt_inv (pow_ne_zero 2 hp.2.ne')).comp_hasFDerivAt p (h2.pow 2)
  have h := (hS.sub (hL.mul ha)).sub (hR.mul hb)
  apply (h.congr_of_eventuallyEq ?_).congr_fderiv
  · ext v
    simp [naturalGradient,naturalCoord,PiLp.inner_apply,Fin.sum_univ_three,Real.inner_apply,
      leftPart,rightPart,ContinuousLinearMap.add_apply,ContinuousLinearMap.sub_apply,
      ContinuousLinearMap.smul_apply,ContinuousLinearMap.neg_apply]
    field_simp [hp.1.ne',hp.2.ne',(add_pos hp.1 hp.2).ne']
    <;> ring
  · filter_upwards [domain_open.mem_nhds hp] with q hq
    unfold naturalLog leftPart rightPart
    rw [log_div half_pos.ne' (add_pos hq.1 hq.2).ne']
    simp only [Pi.add_apply,Pi.sub_apply,Pi.neg_apply,Pi.mul_apply,Function.comp_apply,PiLp.proj_apply]
    ring

theorem naturalCoord_continuous (p : V) (i : Fin 3) : Continuous (fun x ↦ naturalCoord x p i) := by
  fin_cases i <;> simp only [naturalCoord,Matrix.cons_val_zero,Matrix.cons_val_one,Matrix.cons_val_two,
    Matrix.head_cons,Matrix.tail_cons] <;> unfold leftPart rightPart <;> fun_prop

theorem naturalGradient_continuous (p : V) : Continuous (fun x ↦ naturalGradient x p) :=
  (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).comp (continuous_pi fun i ↦ naturalCoord_continuous p i)

theorem naturalCoord_differentiableAt (x : ℝ) {p : V} (hp : p∈domain)
    (hx : x≠p 0) (i : Fin 3) : DifferentiableAt ℝ (fun q ↦ naturalCoord x q i) p := by
  have hc (i : Fin 3) : DifferentiableAt ℝ (fun q : V ↦ q i) p := (pr i).differentiableAt
  have hl : DifferentiableAt ℝ (leftPart x) p := by
    have h := (hc 0).sub_const x
    rcases lt_or_gt_of_ne (sub_ne_zero.mpr (Ne.symm hx)) with hn|hn
    · apply (differentiableAt_const (0:ℝ)).congr_of_eventuallyEq
      filter_upwards [h.continuousAt (Iio_mem_nhds hn)] with q hq
      exact max_eq_right hq.le
    · apply h.congr_of_eventuallyEq
      filter_upwards [h.continuousAt (Ioi_mem_nhds hn)] with q hq
      exact max_eq_left hq.le
  have hr : DifferentiableAt ℝ (rightPart x) p := by
    have h := (hc 0).const_sub x
    rcases lt_or_gt_of_ne (sub_ne_zero.mpr hx) with hn|hn
    · apply (differentiableAt_const (0:ℝ)).congr_of_eventuallyEq
      filter_upwards [h.continuousAt (Iio_mem_nhds hn)] with q hq
      exact max_eq_right hq.le
    · apply h.congr_of_eventuallyEq
      filter_upwards [h.continuousAt (Ioi_mem_nhds hn)] with q hq
      exact max_eq_left hq.le
  have ha := hc 1
  have hb := hc 2
  have hnormal := ((ha.add hb).inv (add_pos hp.1 hp.2).ne').neg
  have hai2 : DifferentiableAt ℝ (fun q : V ↦ ((q 1)^2)⁻¹) p :=
    (ha.pow 2).inv (pow_ne_zero _ hp.1.ne')
  have hbi2 : DifferentiableAt ℝ (fun q : V ↦ ((q 2)^2)⁻¹) p :=
    (hb.pow 2).inv (pow_ne_zero _ hp.2.ne')
  have hai3 : DifferentiableAt ℝ (fun q : V ↦ ((q 1)^3)⁻¹) p :=
    (ha.pow 3).inv (pow_ne_zero _ hp.1.ne')
  have hbi3 : DifferentiableAt ℝ (fun q : V ↦ ((q 2)^3)⁻¹) p :=
    (hb.pow 3).inv (pow_ne_zero _ hp.2.ne')
  fin_cases i
  · change DifferentiableAt ℝ (fun q : V ↦ -leftPart x q/(q 1)^2+rightPart x q/(q 2)^2) p
    apply ((hl.neg.mul hai2).add (hr.mul hbi2)).congr_of_eventuallyEq
    filter_upwards [] with q
    simp [div_eq_mul_inv]
  · change DifferentiableAt ℝ (fun q : V ↦ -(q 1+q 2)⁻¹+(leftPart x q)^2/(q 1)^3) p
    apply (hnormal.add ((hl.pow 2).mul hai3)).congr_of_eventuallyEq
    filter_upwards [] with q
    simp [div_eq_mul_inv]
  · change DifferentiableAt ℝ (fun q : V ↦ -(q 1+q 2)⁻¹+(rightPart x q)^2/(q 2)^3) p
    apply (hnormal.add ((hr.pow 2).mul hbi3)).congr_of_eventuallyEq
    filter_upwards [] with q
    simp [div_eq_mul_inv]

theorem naturalGradient_differentiableAt (x : ℝ) {p : V} (hp : p∈domain) (hx : x≠p 0) :
    DifferentiableAt ℝ (naturalGradient x) p := by
  rw [← differentiableWithinAt_univ,differentiableWithinAt_piLp]
  intro i
  exact (naturalCoord_differentiableAt x hp hx i).differentiableWithinAt

noncomputable def Dchart (p : V) : V →L[ℝ] V := fderiv ℝ chart p

theorem Dchart_smooth : ContDiffOn ℝ 2 Dchart domain :=
  chart_smooth.fderiv_of_isOpen domain_open (by norm_num)

theorem chart_deriv {p : V} (hp : p∈domain) : HasFDerivAt chart (Dchart p) p :=
  ((chart_smooth.differentiableOn (by norm_num) p hp).differentiableAt (domain_open.mem_nhds hp)).hasFDerivAt

noncomputable def gradient (x : ℝ) (p : V) : V :=
  (Dchart p).adjoint (naturalGradient x (chart p))

noncomputable def scoreCoord (x : ℝ) (p : V) (i : Fin 3) : ℝ := gradient x p i

theorem log_deriv (x : ℝ) {p : V} (hp : p∈domain) :
    HasFDerivAt (logDensity x) (innerSL ℝ (gradient x p)) p := by
  have h := (natural_deriv x (chart_mem hp)).comp p (chart_deriv hp)
  refine h.congr_fderiv ?_
  ext v
  change ⟪naturalGradient x (chart p),Dchart p v⟫_ℝ=
    ⟪(Dchart p).adjoint (naturalGradient x (chart p)),v⟫_ℝ
  exact (ContinuousLinearMap.adjoint_inner_left _ _ _).symm

theorem gradient_continuous (p : V) : Continuous (fun x ↦ gradient x p) :=
  (Dchart p).adjoint.continuous.comp (naturalGradient_continuous (chart p))

theorem gradient_measurable (p : V) : Measurable (fun x ↦ gradient x p) :=
  (gradient_continuous p).measurable

theorem scoreCoord_continuous (p : V) (i : Fin 3) : Continuous (fun x ↦ scoreCoord x p i) :=
  (PiLp.continuous_apply 2 _ i).comp (gradient_continuous p)

noncomputable def hessian (x : ℝ) (p : V) : V →L[ℝ] V := fderiv ℝ (gradient x) p

theorem gradient_deriv (x : ℝ) {p : V} (hp : p∈domain) (hx : x≠chart p 0) :
    HasFDerivAt (gradient x) (hessian x p) p := by
  have hD := ((Dchart_smooth.differentiableOn (by norm_num) p hp).differentiableAt
    (domain_open.mem_nhds hp))
  have hA : DifferentiableAt ℝ (fun q : V ↦ (Dchart q).adjoint) p :=
    (ContinuousLinearMap.adjoint (𝕜:=ℝ) (E:=V) (F:=V)).toContinuousLinearEquiv.differentiableAt.comp p hD
  have hG := (naturalGradient_differentiableAt x (chart_mem hp) hx).comp p (chart_deriv hp).differentiableAt
  exact (hA.clm_apply hG).hasFDerivAt

theorem chart_deriv_surjective {p : V} (hp : p∈domain) : Function.Surjective (Dchart p) := by
  have hq := chart_mem hp
  have h := ((report_smooth.differentiableOn (by norm_num) (chart p) hq).differentiableAt
    (domain_open.mem_nhds hq)).hasFDerivAt
  have h' := (chart_deriv (report_mem hq)).comp (chart p) h
  have he : (chart ∘ report)=ᶠ[𝓝 (chart p)] id := by
    filter_upwards [domain_open.mem_nhds hq] with q hq'
    exact chart_report hq'
  have hid := (h'.congr_of_eventuallyEq he.symm).unique (hasFDerivAt_id (𝕜:=ℝ) (chart p))
  rw [report_chart hp] at hid
  intro v
  refine ⟨fderiv ℝ report (chart p) v,?_⟩
  exact congrArg (fun A : V →L[ℝ] V ↦ A v) hid

theorem naturalGradient_independent {p v : V} (hp : p∈domain) {k : ℝ}
    (h : ∀ x,⟪naturalGradient x p,v⟫_ℝ=k) : v=0 := by
  have h0 := h (p 0)
  simp [naturalGradient,naturalCoord,PiLp.inner_apply,Fin.sum_univ_three,Real.inner_apply,
    leftPart,rightPart] at h0
  have hL (t : ℝ) (ht : 0<t) := h (p 0-t)
  have hL' (t : ℝ) (ht : 0<t) :
      (-t/(p 1)^2)*v 0+(-(p 1+p 2)⁻¹+t^2/(p 1)^3)*v 1-(p 1+p 2)⁻¹*v 2=k := by
    have hh := hL t ht
    have he : leftPart (p 0-t) p=t := by unfold leftPart; rw [show p 0-(p 0-t)=t by ring,max_eq_left ht.le]
    have he' : rightPart (p 0-t) p=0 := by unfold rightPart; rw [max_eq_right (by linarith)]
    simp [naturalGradient,naturalCoord,PiLp.inner_apply,Fin.sum_univ_three,Real.inner_apply,he,he'] at hh
    linarith only [hh]
  have h1 := hL' 1 one_pos
  have h2 := hL' 2 (by norm_num)
  have hz1 : ((p 1)^3)⁻¹*v 1=0 := by
    norm_num at h1 h2
    have hz : (1/(p 1)^3)*v 1=0 := by linear_combination (h2-2*h1+h0)/2
    simpa [one_div] using hz
  have hv1 : v 1=0 := (mul_eq_zero.mp hz1).resolve_left (inv_ne_zero (pow_ne_zero _ hp.1.ne'))
  have hv0 : v 0=0 := by
    rw [hv1] at h0 h1
    have hz : (-(1/(p 1)^2))*v 0=0 := by linear_combination h1-h0
    exact (mul_eq_zero.mp hz).resolve_left (neg_ne_zero.mpr (div_ne_zero one_ne_zero (pow_ne_zero _ hp.1.ne')))
  have h3 := h (p 0+1)
  have he : leftPart (p 0+1) p=0 := by unfold leftPart; rw [max_eq_right (by linarith)]
  have he' : rightPart (p 0+1) p=1 := by unfold rightPart; rw [show p 0+1-p 0=1 by ring]; norm_num
  simp [naturalGradient,naturalCoord,PiLp.inner_apply,Fin.sum_univ_three,Real.inner_apply,he,he',hv0,hv1] at h3
  have hv2 : v 2=0 := by
    rw [hv1] at h0
    have hz : (1/(p 2)^3)*v 2=0 := by linear_combination h3-h0
    exact (mul_eq_zero.mp hz).resolve_left (div_ne_zero one_ne_zero (pow_ne_zero _ hp.2.ne'))
  ext i; fin_cases i <;> assumption

theorem gradient_independent {p v : V} (hp : p∈domain) {k : ℝ}
    (h : ∀ x,⟪gradient x p,v⟫_ℝ=k) : v=0 := by
  have h' : ∀ x,⟪naturalGradient x (chart p),Dchart p v⟫_ℝ=k := by
    intro x
    rw [← ContinuousLinearMap.adjoint_inner_left]
    exact h x
  have hz := naturalGradient_independent (chart_mem hp) h'
  have hinj := (LinearMap.injective_iff_surjective (f:=(Dchart p).toLinearMap)).2
    (chart_deriv_surjective hp)
  exact hinj (hz.trans (map_zero (Dchart p)).symm)

theorem natural_score_envelopes {K : Set V} (hK : IsCompact K) (hKD : K⊆domain) :
    ∃ B>0, (∀ x q,q∈K → ‖naturalGradient x q‖≤B*(1+|x|)^2) ∧
      (∀ x q t,q∈K → t∈K → ‖naturalGradient x q-naturalGradient x t‖≤B*(1+|x|)^2*‖q-t‖) := by
  have hc (i : Fin 3) : BL K (fun _ p ↦ p i) 0 := HuberRegular.BL.coord hK i
  have hL : BL K leftPart 1 := ((hc 0).raise (by decide : 0≤1)).sub (HuberRegular.BL.obs K) |>.maxZero
  have hR : BL K rightPart 1 := (HuberRegular.BL.obs K).sub ((hc 0).raise (by decide : 0≤1)) |>.maxZero
  have ha : BL K (fun _ p ↦ (p 1)⁻¹) 0 :=
    HuberRegular.BL.scalar hK hKD 1 (fun p hp ↦ (hKD hp).1) _ (contDiffOn_id.inv (fun s hs ↦ (show 0<s from hs).ne'))
  have hb : BL K (fun _ p ↦ (p 2)⁻¹) 0 :=
    HuberRegular.BL.scalar hK hKD 2 (fun p hp ↦ (hKD hp).2) _ (contDiffOn_id.inv (fun s hs ↦ (show 0<s from hs).ne'))
  have hsum : BL K (fun _ p ↦ -(p 1+p 2)⁻¹) 0 := by
    obtain ⟨C,hC,hbnd,hlip⟩ := (hc 1).add (hc 2)
    by_cases hne : K.Nonempty
    · obtain ⟨p,hp,hmin⟩ := hK.exists_isMinOn hne
        (((PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 1).add
          (PiLp.continuous_apply 2 _ 2)).continuousOn)
      let a := p 1+p 2
      have ha : 0<a := add_pos (hKD hp).1 (hKD hp).2
      have hlow (q : V) (hq : q∈K) : a≤q 1+q 2 := hmin hq
      refine ⟨a⁻¹+C/a^2,by positivity,fun x q hq ↦ ?_,fun x q t hq ht ↦ ?_⟩
      · simp only [abs_neg,pow_zero,mul_one]
        rw [abs_of_pos (inv_pos.mpr (add_pos (hKD hq).1 (hKD hq).2))]
        have h := inv_anti₀ ha (hlow q hq)
        linarith [show 0≤C/a^2 by positivity]
      · simp only [pow_zero,mul_one]
        have hq' := add_pos (hKD hq).1 (hKD hq).2
        have ht' := add_pos (hKD ht).1 (hKD ht).2
        have he : -(q 1+q 2)⁻¹- -(t 1+t 2)⁻¹ =
            ((q 1+q 2)-(t 1+t 2))/((q 1+q 2)*(t 1+t 2)) := by
          field_simp [hq'.ne',ht'.ne']; ring
        rw [he,abs_div,abs_of_pos (mul_pos hq' ht')]
        have hden := mul_le_mul (hlow q hq) (hlow t ht) ha.le hq'.le
        calc
          _ ≤ |(q 1+q 2)-(t 1+t 2)|/a^2 :=
            div_le_div_of_nonneg_left (abs_nonneg _) (sq_pos_of_pos ha) (by simpa [pow_two] using hden)
          _ ≤ (C*‖q-t‖)/a^2 := div_le_div_of_nonneg_right (by simpa using hlip x q t hq ht) (by positivity)
          _ = (C/a^2)*‖q-t‖ := by ring
          _ ≤ (a⁻¹+C/a^2)*‖q-t‖ :=
            mul_le_mul_of_nonneg_right (le_add_of_nonneg_left (inv_nonneg.mpr ha.le)) (norm_nonneg _)
    · exact ⟨1,one_pos,fun x q hq ↦ False.elim (hne ⟨q,hq⟩),fun x q t hq ht ↦ False.elim (hne ⟨q,hq⟩)⟩
  have ha2 : BL K (fun _ p ↦ ((p 1)^2)⁻¹) 0 := by
    convert ha.mul ha using 1
    funext x p
    rw [← mul_inv,pow_two]
  have hb2 : BL K (fun _ p ↦ ((p 2)^2)⁻¹) 0 := by
    convert hb.mul hb using 1
    funext x p
    rw [← mul_inv,pow_two]
  have ha3 : BL K (fun _ p ↦ ((p 1)^3)⁻¹) 0 := by
    convert ha2.mul ha using 1
    funext x p
    rw [← mul_inv]; congr 1
  have hb3 : BL K (fun _ p ↦ ((p 2)^3)⁻¹) 0 := by
    convert hb2.mul hb using 1
    funext x p
    rw [← mul_inv]; congr 1
  have h0 : BL K (fun x p ↦ naturalCoord x p 0) 2 := by
    have h := ((hL.neg.mul ha2).add (hR.mul hb2)).raise (by decide : 1+0≤2)
    convert h using 1
    funext x p
    simp [naturalCoord,div_eq_mul_inv]
  have h1 : BL K (fun x p ↦ naturalCoord x p 1) 2 := by
    have h := (hsum.raise (by decide : 0≤2)).add ((hL.mul hL).mul ha3)
    convert h using 1
    funext x p
    simp [naturalCoord,div_eq_mul_inv,pow_two]
  have h2 : BL K (fun x p ↦ naturalCoord x p 2) 2 := by
    have h := (hsum.raise (by decide : 0≤2)).add ((hR.mul hR).mul hb3)
    convert h using 1
    funext x p
    simp [naturalCoord,div_eq_mul_inv,pow_two]
  obtain ⟨A,hA,hA0,hA1⟩ := h0
  obtain ⟨B,hB,hB0,hB1⟩ := h1
  obtain ⟨D,hD,hD0,hD1⟩ := h2
  refine ⟨A+B+D,by positivity,fun x p hp ↦ ?_,fun x p q hp hq ↦ ?_⟩
  · have h := HuberRegular.norm_le_sum (naturalGradient x p)
    rw [Fin.sum_univ_three] at h
    change ‖naturalGradient x p‖≤|naturalCoord x p 0|+|naturalCoord x p 1|+|naturalCoord x p 2| at h
    nlinarith only [h,hA0 x p hp,hB0 x p hp,hD0 x p hp]
  · have h := HuberRegular.norm_le_sum (naturalGradient x p-naturalGradient x q)
    rw [Fin.sum_univ_three] at h
    change ‖naturalGradient x p-naturalGradient x q‖≤|naturalCoord x p 0-naturalCoord x q 0|+
      |naturalCoord x p 1-naturalCoord x q 1|+|naturalCoord x p 2-naturalCoord x q 2| at h
    nlinarith only [h,hA1 x p q hp hq,hB1 x p q hp hq,hD1 x p q hp hq]

theorem smooth_bounds {F : Type*} [NormedAddCommGroup F] [NormedSpace ℝ F]
    {K : Set V} (hK : IsCompact K) (hKD : K⊆domain) (hconv : Convex ℝ K)
    {f : V → F} (hf : ContDiffOn ℝ 1 f domain) :
    ∃ B>0, (∀ q∈K, ‖f q‖≤B) ∧ (∀ q t, q∈K → t∈K → ‖f q-f t‖≤B*‖q-t‖) := by
  obtain ⟨A,hA⟩ := (hK.image_of_continuousOn (hf.continuousOn.mono hKD)).isBounded.exists_norm_le
  obtain ⟨B,hB⟩ := (hK.image_of_continuousOn ((hf.continuousOn_fderiv_of_isOpen domain_open
    (by norm_num)).mono hKD)).isBounded.exists_norm_le
  let C := |A|+|B|+1
  refine ⟨C,by dsimp [C]; positivity,fun q hq ↦ ?_,fun q t hq ht ↦ ?_⟩
  · exact (hA _ (mem_image_of_mem _ hq)).trans (by dsimp [C]; linarith [le_abs_self A,abs_nonneg B])
  · exact Convex.norm_image_sub_le_of_norm_hasFDerivWithin_le (𝕜:=ℝ)
      (f:=f) (f':=fderiv ℝ f) (C:=C)
      (fun q hq ↦ ((hf.differentiableOn (by norm_num) q (hKD hq)).differentiableAt
        (domain_open.mem_nhds (hKD hq))).hasFDerivAt.hasFDerivWithinAt)
      (fun q hq ↦ (hB _ (mem_image_of_mem _ hq)).trans (by dsimp [C]; linarith [le_abs_self B,abs_nonneg A]))
      hconv ht hq

theorem score_envelopes {K : Set V} (hK : IsCompact K) (hKD : K⊆domain) (hconv : Convex ℝ K) :
    ∃ B>0, (∀ x q,q∈K → ‖gradient x q‖≤B*(1+|x|)^2) ∧
      (∀ x q t,q∈K → t∈K → ‖gradient x q-gradient x t‖≤B*(1+|x|)^2*‖q-t‖) := by
  obtain ⟨A,hA,hAb,hAl⟩ := smooth_bounds hK hKD hconv (chart_smooth.of_le (by norm_num))
  obtain ⟨D,hD,hDb,hDl⟩ := smooth_bounds hK hKD hconv (Dchart_smooth.of_le (by norm_num))
  obtain ⟨B,hB,hBb,hBl⟩ := natural_score_envelopes
    (hK.image_of_continuousOn (chart_smooth.continuousOn.mono hKD))
    (by rintro _ ⟨q,hq,rfl⟩; exact chart_mem (hKD hq))
  let C := D*B*(A+2)
  have hC : 0<C := by dsimp [C]; positivity
  refine ⟨C,hC,fun x q hq ↦ ?_,fun x q t hq ht ↦ ?_⟩
  · unfold gradient
    refine ((Dchart q).adjoint.le_opNorm _).trans ?_
    rw [LinearIsometryEquiv.norm_map]
    have h := mul_le_mul (hDb q hq) (hBb x (chart q) (mem_image_of_mem _ hq)) (norm_nonneg _) hD.le
    dsimp [C]
    nlinarith only [h,show 0≤D*B*(A+1)*(1+|x|)^2 by positivity]
  · let g := fun q : V ↦ naturalGradient x (chart q)
    have he : gradient x q-gradient x t=
      (Dchart q).adjoint (g q-g t)+((Dchart q).adjoint-(Dchart t).adjoint) (g t) := by
      simp only [gradient,g,map_sub,ContinuousLinearMap.sub_apply]; abel
    rw [he]
    refine (norm_add_le _ _).trans ?_
    have h1 := (Dchart q).adjoint.le_opNorm (g q-g t)
    rw [LinearIsometryEquiv.norm_map] at h1
    have h2 := ((Dchart q).adjoint-(Dchart t).adjoint).le_opNorm (g t)
    rw [← map_sub,LinearIsometryEquiv.norm_map,map_sub] at h2
    have hgl := hBl x (chart q) (chart t) (mem_image_of_mem _ hq) (mem_image_of_mem _ ht)
    have hgb := (hgl.trans (mul_le_mul_of_nonneg_left (hAl q t hq ht) (by positivity)))
    have h1' := mul_le_mul (hDb q hq) hgb (norm_nonneg _) hD.le
    have h2' := mul_le_mul (hDl q t hq ht) (hBb x (chart t) (mem_image_of_mem _ ht)) (norm_nonneg _) (by positivity)
    change ‖g q-g t‖≤_ at hgb
    change ‖Dchart q‖*‖g q-g t‖≤_ at h1'
    change ‖Dchart q-Dchart t‖*‖g t‖≤_ at h2'
    dsimp [C]
    nlinarith only [h1,h2,h1',h2',show 0≤D*B*(1+|x|)^2*‖q-t‖ by positivity]

theorem local_score_envelopes {p : V} (hp : p∈domain) :
    ∃ r > (0:ℝ), Metric.closedBall p r ⊆ domain ∧
      ∃ B > (0:ℝ), (∀ x q, q∈Metric.closedBall p r →
        ‖gradient x q‖≤B*(1+|x|)^2) ∧
      (∀ x q t, q∈Metric.closedBall p r → t∈Metric.closedBall p r →
        ‖gradient x q-gradient x t‖≤B*(1+|x|)^2*‖q-t‖) := by
  obtain ⟨r,hr,hball⟩ := Metric.mem_nhds_iff.mp (domain_open.mem_nhds hp)
  have hsub : Metric.closedBall p (r/2) ⊆ domain :=
    (Metric.closedBall_subset_ball (by linarith)).trans hball
  obtain ⟨B,hB,hE,hL⟩ := score_envelopes (isCompact_closedBall p (r/2)) hsub (convex_closedBall p (r/2))
  exact ⟨r/2,_root_.half_pos hr,hsub,B,hB,hE,hL⟩

noncomputable def rem (p q : V) (x : ℝ) :=
  C1RemainderCommon.remainder (logDensity x) p (innerSL ℝ (gradient x p)) q

theorem remainder_class {p : V} (hp : p∈domain) :
    ∃ r > (0:ℝ), Metric.closedBall p r ⊆ domain ∧
      (∀ x, Continuous (fun q : Metric.closedBall p r ↦ rem p q x)) ∧
      (∀ q : Metric.closedBall p r, Measurable (rem p q)) ∧
      (∀ q : Metric.closedBall p r, MemLp (rem p q) 4 (law p)) ∧
      ∃ K : ℝ≥0, ∀ q t : Metric.closedBall p r,
        (∫ x,(rem p q x-rem p t x)^4 ∂law p)≤(K:ℝ)^4*dist q t^4 := by
  obtain ⟨r,hr,hsub,B,hB,hE,hL⟩ := local_score_envelopes hp
  let L (x : ℝ) := B*(1+|x|)^2
  have hn (x : ℝ) : 0≤L x := by unfold L; positivity
  have hm : AEStronglyMeasurable L (law p) := by unfold L; fun_prop
  have h4 : Integrable (fun x ↦ (L x)^4) (law p) := by
    convert (weight_integrable hp 8).const_mul (B^4) using 1
    funext x
    unfold L
    ring
  have hLp : MemLp L 4 (law p) := by
    apply (integrable_norm_rpow_iff hm (by norm_num : (4:ℝ≥0∞)≠0) (by norm_num : (4:ℝ≥0∞)≠∞)).mp
    simpa [Real.norm_of_nonneg (hn _),Real.rpow_natCast] using h4
  have h4' : Integrable (fun x ↦ (2*L x)^4) (law p) := by
    convert h4.const_mul (2^4) using 1 <;> funext x <;> ring
  refine ⟨r,hr,hsub,?_⟩
  apply C1RemainderCommon.remainder_class hr logDensity
    (fun x q ↦ innerSL ℝ (gradient x q)) L hn hLp h4'
  · exact fun q _ ↦ (logDensity_continuous q).measurable
  · exact fun v ↦ ((gradient_continuous p).inner continuous_const).measurable
  · exact fun x q hq ↦ log_deriv x (hsub hq)
  · intro x q hq
    rw [← map_sub,innerSL_apply_norm]
    exact hL x q p hq (Metric.mem_closedBall_self hr.le)

local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 3)

theorem gradient_integrable {p : V} (hp : p∈domain) :
    Integrable (fun x ↦ gradient x p) (law p) := by
  obtain ⟨r,hr,hsub,B,hB,hE,hL⟩ := local_score_envelopes hp
  exact ((weight_integrable hp 2).const_mul B).mono' (gradient_continuous p).aestronglyMeasurable
    (ae_of_all _ fun x ↦ hE x p (Metric.mem_closedBall_self hr.le))

theorem scoreCoord_square_integrable {p : V} (hp : p∈domain) (i : Fin 3) :
    Integrable (fun x ↦ (scoreCoord x p i)^2) (law p) := by
  obtain ⟨r,hr,hsub,B,hB,hE,hL⟩ := local_score_envelopes hp
  apply ((weight_integrable hp 4).const_mul (B^2)).mono'
    ((scoreCoord_continuous p i).pow 2).aestronglyMeasurable
  filter_upwards [] with x
  change ‖(scoreCoord x p i)^2‖≤B^2*(1+|x|)^4
  rw [Real.norm_of_nonneg (sq_nonneg _)]
  have hi := PiLp.norm_apply_le (gradient x p) i
  change ‖scoreCoord x p i‖ ≤ ‖gradient x p‖ at hi
  have hh := pow_le_pow_left₀ (norm_nonneg _) (hi.trans (hE x p (Metric.mem_closedBall_self hr.le))) 2
  rw [Real.norm_eq_abs,sq_abs] at hh
  nlinarith only [hh,show (B*(1+|x|)^2)^2=B^2*(1+|x|)^4 by ring]

theorem scoreCoord_memLp {p : V} (hp : p∈domain) (i : Fin 3) :
    MemLp (fun x ↦ scoreCoord x p i) 2 (law p) :=
  (memLp_two_iff_integrable_sq (scoreCoord_continuous p i).aestronglyMeasurable).2
    (scoreCoord_square_integrable hp i)

theorem density_deriv (x : ℝ) {p : V} (hp : p∈domain) :
    HasFDerivAt (density x) (density x p • innerSL ℝ (gradient x p)) p :=
  (log_deriv x hp).exp

private noncomputable def scoreDensity (q : V) (x : ℝ) : V :=
  density x q • gradient x q

private theorem scoreDensity_measurable (q : V) : Measurable (scoreDensity q) :=
  (density_continuous q).measurable.smul (gradient_measurable q)

theorem centered_score {p : V} (hp : p ∈ domain) :
    (∫ x, gradient x p ∂law p) = 0 := by
  obtain ⟨r,hr,hball,B,hB,hE,hL⟩ := local_score_envelopes hp
  obtain ⟨C,a,hC,ha,hD⟩ := compact_density_envelope (isCompact_closedBall p r) hball
  let K := Metric.closedBall p r
  have hK : IsCompact K := isCompact_closedBall _ _
  have hpK : p ∈ K := Metric.mem_closedBall_self hr.le
  let F' (q : V) (x : ℝ) : V →L[ℝ] ℝ := density x q • innerSL ℝ (gradient x q)
  have hfm (q : V) : Measurable (fun x ↦ density x q) := (density_continuous q).measurable
  have hfmi : AEStronglyMeasurable (F' p) volume :=
    (((density_continuous p).measurable).smul ((innerSL ℝ).continuous.measurable.comp
      (gradient_measurable p))).aestronglyMeasurable
  let E (x : ℝ) := C*B*((1+|x|)^2*exp (-a*|x|))
  have hEi : Integrable E := (Asymptotics.Burr.integrable_tail_pow 2 ha).const_mul (C*B)
  have hbound (x : ℝ) (q : V) (hq : q ∈ K) : ‖F' q x‖ ≤ E x := by
    unfold F' E
    rw [norm_smul,Real.norm_of_nonneg (density_pos x q).le,innerSL_apply_norm]
    calc
      _ ≤ (C*exp (-a*|x|))*(B*(1+|x|)^2) :=
        mul_le_mul (hD x q hq) (hE x q hq) (norm_nonneg _) (by positivity)
      _ = _ := by ring
  have hF'i : Integrable (F' p) := hEi.mono' hfmi (ae_of_all _ fun x ↦ hbound x p hpK)
  have hpD : p ∈ domain := hp
  have hder := hasFDerivAt_integral_of_dominated_of_fderiv_le
    (F := fun q x ↦ density x q) (F' := F') (μ := volume) (x₀ := p) (s := K)
    (Metric.closedBall_mem_nhds p hr)
    (Eventually.of_forall fun q ↦ (hfm q).aestronglyMeasurable) (density_integrable hpD)
    hfmi (ae_of_all _ hbound) hEi
    (ae_of_all _ fun x q hq ↦ density_deriv x (hball hq))
  have heq : (fun q ↦ ∫ x, density x q) =ᶠ[𝓝 p] fun _ ↦ (1:ℝ) := by
    filter_upwards [Metric.closedBall_mem_nhds p hr] with q hq
    exact density_integral (hball hq)
  have hz := (hder.congr_of_eventuallyEq heq.symm).unique (hasFDerivAt_const 1 p)
  have hweighted : Integrable (scoreDensity p) := by
    apply hEi.mono' (scoreDensity_measurable p).aestronglyMeasurable
    filter_upwards [] with x
    have hh := hbound x p hpK
    change ‖density x p • gradient x p‖ ≤ E x
    rw [norm_smul]
    simpa only [F',norm_smul,innerSL_apply_norm] using hh
  rw [law,integral_withDensity_eq_integral_toReal_smul ((density_continuous p).measurable).ennreal_ofReal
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

noncomputable def information (p : V) : Matrix (Fin 3) (Fin 3) ℝ :=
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

theorem scoreCoord_mean {p : V} (hp : p ∈ domain) (i : Fin 3) :
    (∫ x, scoreCoord x p i ∂law p) = 0 := by
  have h := (PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 3 ↦ ℝ) i).integral_comp_comm (gradient_integrable hp)
  rw [centered_score hp,map_zero] at h
  simpa [scoreCoord] using h

theorem score_variance {p : V} (hp : p ∈ domain) (v : V) :
    Var[fun x ↦ ⟪gradient x p,v⟫_ℝ; law p] = ⟪op (information p) v,v⟫_ℝ := by
  let := probability hp
  have h := scoreCoord_memLp hp
  rw [← covariance_self (score_projection_memLp hp v).aemeasurable,
    real_inner_comm v (op (information p) v), Matrix.inner_toEuclideanCLM]
  simp only [PiLp.inner_apply, Real.inner_apply]
  change covariance (fun x ↦ ∑ i : Fin 3, scoreCoord x p i*v i)
    (fun x ↦ ∑ j : Fin 3, scoreCoord x p j*v j) (law p) = _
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
  have hac : (volume : Measure ℝ) ≪ law p := fun A hA ↦ (law_null_iff p A).mp hA
  have hc := gradient_continuous p
  have he := Measure.eq_of_ae_eq (hac.ae_eq hae)
    (hc.inner continuous_const) continuous_const
  exact hx (congrArg WithLp.ofLp (gradient_independent hp (congrFun he)))

theorem scoreMoments {p : V} (hp : p ∈ domain) :
    ScoreMoments (law p) (fun x ↦ gradient x p) (information p) :=
  ⟨information_posDef hp,gradient_measurable p,score_projection_memLp hp,
    score_projection_mean hp,score_variance hp⟩

theorem information_entry {p : V} (hp : p ∈ domain) (i j : Fin 3) :
    information p i j = ∫ x, scoreCoord x p i*scoreCoord x p j ∂law p := by
  let := probability hp
  unfold information
  rw [covariance_eq_sub (scoreCoord_memLp hp i) (scoreCoord_memLp hp j),
    scoreCoord_mean hp i,scoreCoord_mean hp j,zero_mul,sub_zero]
  rfl



end Asymptotics.TwoPieceNormalRegular
