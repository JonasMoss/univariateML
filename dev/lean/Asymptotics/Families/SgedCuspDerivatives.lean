module

public import Asymptotics.Families.SgedRegularLimit

set_option linter.style.header false

@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace InnerProductSpace Matrix
open scoped ENNReal InnerProductSpace ContDiff

namespace Asymptotics.SgedRegular
local notation "pr" => PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 4 ↦ ℝ)

theorem scaledLoss_C1 {p : V} (hp : p ∈ domain) (w : W) :
    ContDiffAt ℝ 1 (Function.uncurry scaledLoss) (w,p) := by
  have hp' := hp
  have hm : ContDiffAt ℝ 1 (fun q : W × V ↦ mode q.2) (w,p) :=
    ((mode_contDiffAt hp').of_le (by norm_num)).comp (w,p) (g := mode) (f := Prod.snd) contDiffAt_snd
  have hv : ContDiffAt ℝ 1 (fun q : W × V ↦ q.2 2) (w,p) :=
    (pr 2).contDiff.contDiffAt.comp (w,p) contDiffAt_snd
  have harg : ContDiffAt ℝ 1 (fun q : W × V ↦ arg q.1 q.2) (w,p) :=
    (contDiffAt_fst.fst.sub (contDiffAt_fst.snd.mul hm)).prodMk hv
  have hU (left : Bool) : ContDiffAt ℝ 1 (fun q : W × V ↦ SgedPower.U left 0 (arg q.1 q.2)) (w,p) :=
    ((SgedPower.U_contDiffOn_one left).contDiffAt
      ((SgedPower.region_open 1).mem_nhds (show arg w p ∈ SgedPower.region 1 from hp.2.1))).comp (w,p) (g := SgedPower.U left 0) (f := fun q : W × V ↦ arg q.1 q.2) harg
  have hC (left : Bool) : ContDiffAt ℝ 1 (fun q : W × V ↦ coef left q.2) (w,p) :=
    ((coef_contDiffAt hp' left).of_le (by norm_num)).comp (w,p) contDiffAt_snd
  exact ((hC true).mul (hU true)).add ((hC false).mul (hU false))

theorem scaledLoss_param_C1 {p : V} (hp : p ∈ domain) (w : W) :
    ContDiffAt ℝ 1 (scaledLoss w) p :=
  (scaledLoss_C1 hp w).comp p (contDiffAt_const.prodMk contDiffAt_id)

theorem scaledGrad_joint_continuousAt {p : V} (hp : p ∈ domain) (w : W) :
    ContinuousAt (fun q : W × V ↦ scalarGrad (scaledLoss q.1) q.2) (w,p) := by
  let f (q : W × V) (u : V) := scaledLoss q.1 u
  have hf : ContDiffAt ℝ 1 (Function.uncurry f) ((w,p),p) := by
    exact (scaledLoss_C1 hp w).comp ((w,p),p) (contDiffAt_fst.fst.prodMk contDiffAt_snd)
  have h := hf.fderiv (g := Prod.snd) contDiffAt_snd (m := 0) (by norm_num)
  exact ((toDual ℝ V).symm.toContinuousLinearEquiv.contDiff.contDiffAt.comp (w,p) h).continuousAt

theorem log_deriv_C1 (x : ℝ) {p : V} (hp : p ∈ domain) :
    HasFDerivAt (logDensity x) (innerSL ℝ (score x p)) p := by
  have hA := grad_deriv ((base_contDiffAt (hp)).differentiableAt (by norm_num))
  have hF := grad_deriv ((scaledLoss_param_C1 hp (warg x)).differentiableAt (by norm_num))
  have h := hA.sub ((T_deriv x p).mul hF)
  have he : (fun q : V ↦ base q-T x q*scaledLoss (warg x) q) =ᶠ[𝓝 p] logDensity x := by
    filter_upwards [domain_open.mem_nhds hp] with q hq
    exact (logDensity_rescaled x (hq)).symm
  apply (h.congr_of_eventuallyEq he.symm).congr_fderiv
  ext u
  simp [score,smul_apply,T]

theorem score_continuous_obs_C1 {p : V} (hp : p ∈ domain) :
    Continuous (fun x ↦ score x p) := by
  have hG : Continuous (fun x ↦ scalarGrad (scaledLoss (warg x)) p) := by
    apply continuous_iff_continuousAt.mpr
    intro x
    exact (scaledGrad_joint_continuousAt hp (warg x)).comp (f := fun y : ℝ ↦ (warg y,p)) (x := x)
      (continuous_warg.prodMk continuous_const).continuousAt
  have hL : Continuous (fun x ↦ scaledLoss (warg x) p) := by
    apply continuous_iff_continuousAt.mpr
    intro x
    exact (scaledLoss_C1 hp (warg x)).continuousAt.comp (f := fun y : ℝ ↦ (warg y,p)) (x := x)
      (continuous_warg.prodMk continuous_const).continuousAt
  have hT := T_continuous_obs p
  have hlog := continuous_R.log (fun x ↦ (R_pos x).ne')
  unfold score Tgrad
  fun_prop

theorem score_direction_C1 {p : V} (hp : p ∈ domain) (h : V) (x : ℝ) :
    ⟪score x p,h⟫ =
      fderiv ℝ base p h -
      ∑ left : Bool, (fderiv ℝ (coef left) p h*SgedPower.U left 0 (x-mode p,p 2)+
        coef left p*(-SgedPower.sign left*p 2*SgedPower.U left 0 (x-mode p,p 2-1)*
          (fderiv ℝ chart p h).2.1+SgedPower.U left 1 (x-mode p,p 2)*h 2)) := by
  have hp' := hp
  have hmode := (mode_contDiffAt hp').differentiableAt (by norm_num)
  have hv : 1 < p 2 := hp'.2.1
  have harg := ((hmode.hasFDerivAt.const_sub x).prodMk ((pr 2).hasFDerivAt (x := p)))
  have hU (left : Bool) := (SgedPower.U_deriv left (x-mode p,p 2) hv).comp p harg
  have hC (left : Bool) := (coef_contDiffAt hp' left).differentiableAt (by norm_num)
  have hA := (base_contDiffAt hp').differentiableAt (by norm_num)
  have hder := hA.hasFDerivAt.sub
    (((hC true).hasFDerivAt.mul (hU true)).add ((hC false).hasFDerivAt.mul (hU false)))
  have he : (fun q : V ↦ base q-(coef true q*SgedPower.U true 0 (x-mode q,q 2)+
      coef false q*SgedPower.U false 0 (x-mode q,q 2))) =ᶠ[𝓝 p] logDensity x := by
    filter_upwards [domain_open.mem_nhds hp'] with q hq
    rw [logDensity_unscaled x hq]
    simp [scaledLoss,arg]
  have hh := ((hder.congr_of_eventuallyEq he.symm).unique (log_deriv_C1 x hp))
  have h' := congrArg (fun L : V →L[ℝ] ℝ ↦ L h) hh
  simp [ContinuousLinearMap.comp_apply,ContinuousLinearMap.smul_apply,ContinuousLinearMap.add_apply,
    ContinuousLinearMap.sub_apply,ContinuousLinearMap.neg_apply,mode_deriv_coord hp' h] at h'
  rw [← h']
  simp [Fintype.sum_bool]
  ring

theorem score_independent_C1 {p v : V} (hp : p ∈ domain)
    {k : ℝ} (h : ∀ x, ⟪score x p,v⟫ = k) : v = 0 := by
  have hp' := hp
  have hv : 0 < p 2 := by linarith [hp.2.1]
  have hv1 : 0 < p 2-1 := by linarith [hp.2.1]
  let d := fderiv ℝ chart p v
  let a := fderiv ℝ base p v
  let cL := coef true p
  let cR := coef false p
  let dL := fderiv ℝ (coef true) p v
  let dR := fderiv ℝ (coef false) p v
  have hcL : 0 < cL := rpow_pos_of_pos (sideWidth_pos hp' true) _
  have hcR : 0 < cR := rpow_pos_of_pos (sideWidth_pos hp' false) _
  have hk : a = k := by
    have hh := h (mode p)
    rw [score_direction_C1 hp v,sub_self] at hh
    simp only [Fintype.sum_bool,SgedPower.U_zero _ _ hv,SgedPower.U_zero _ _ hv1,
      mul_zero,zero_mul,add_zero,sub_zero] at hh
    exact hh
  have hright (t : ℝ) (ht : 0 < t) :
      (-cR*p 2*d.2.1)*t^(p 2-1)+dR*t^(p 2)+(cR*v 2)*(t^(p 2)*log t) = 0 := by
    have hh := h (mode p+t)
    rw [score_direction_C1 hp v,add_sub_cancel_left] at hh
    simp only [Fintype.sum_bool] at hh
    simp only [SgedPower.U_eq true 0 (t,p 2) hv,SgedPower.U_eq false 0 (t,p 2) hv,
      SgedPower.U_eq true 0 (t,p 2-1) hv1,SgedPower.U_eq false 0 (t,p 2-1) hv1,
      SgedPower.U_eq true 1 (t,p 2) hv,SgedPower.U_eq false 1 (t,p 2) hv] at hh
    simp only [SgedPower.sign,ite_true,Bool.false_eq_true,ite_false,neg_one_mul,one_mul,
      max_eq_left ht.le,max_eq_right (neg_nonpos.mpr ht.le),zero_rpow hv.ne',
      zero_rpow hv1.ne',pow_zero,pow_one,mul_zero,zero_mul,add_zero,zero_add,
      abs_of_pos ht,mul_one] at hh
    change a-(dR*t^(p 2)+cR*(-p 2*t^(p 2-1)*d.2.1+t^(p 2)*log t*v 2)) = k at hh
    linear_combination hk-hh
  have hz := halfline_independent hp'.2.1 hright
  have hdmode : d.2.1 = 0 :=
    (mul_eq_zero.mp hz.1).resolve_left (mul_ne_zero (neg_ne_zero.mpr hcR.ne') hv.ne')
  have hdshape : v 2 = 0 := (mul_eq_zero.mp hz.2.2).resolve_left hcR.ne'
  have hdr : d.2.2.2 = 0 := by
    have hh := coef_deriv_coord hp' false v
    change dR = -cR*(v 2*log (sideWidth false p)+p 2*d.2.2.2/sideWidth false p) at hh
    rw [hz.2.1,hdshape,zero_mul,zero_add] at hh
    have he := (mul_eq_zero.mp hh.symm).resolve_left (neg_ne_zero.mpr hcR.ne')
    exact (mul_eq_zero.mp ((div_eq_zero_iff.mp he).resolve_right (sideWidth_pos hp' false).ne')).resolve_left hv.ne'
  have hdl : d.2.2.1 = 0 := by
    have hh := h (mode p-1)
    rw [score_direction_C1 hp v,show mode p-1-mode p = (-1:ℝ) by ring] at hh
    simp only [Fintype.sum_bool] at hh
    simp only [SgedPower.U_eq true 0 ((-1:ℝ),p 2) hv,SgedPower.U_eq false 0 ((-1:ℝ),p 2) hv,
      SgedPower.U_eq true 0 ((-1:ℝ),p 2-1) hv1,SgedPower.U_eq false 0 ((-1:ℝ),p 2-1) hv1,
      SgedPower.U_eq true 1 ((-1:ℝ),p 2) hv,SgedPower.U_eq false 1 ((-1:ℝ),p 2) hv] at hh
    have hdm : (fderiv ℝ chart p v).2.1 = 0 := hdmode
    norm_num [SgedPower.sign,zero_rpow hv.ne',zero_rpow hv1.ne',hdm,hdshape] at hh
    change a-dL = k at hh
    have hdL : dL = 0 := by linarith
    have h' := coef_deriv_coord hp' true v
    change dL = -cL*(v 2*log (sideWidth true p)+p 2*d.2.2.1/sideWidth true p) at h'
    rw [hdL,hdshape,zero_mul,zero_add] at h'
    have he := (mul_eq_zero.mp h'.symm).resolve_left (neg_ne_zero.mpr hcL.ne')
    exact (mul_eq_zero.mp ((div_eq_zero_iff.mp he).resolve_right (sideWidth_pos hp' true).ne')).resolve_left hv.ne'
  have hd1 : d.1 = 0 := (shape_deriv_coord hp' v).trans hdshape
  have hd : d = 0 := Prod.ext hd1 (Prod.ext hdmode (Prod.ext hdl hdr))
  apply chart_fderiv_injective hp'
  rw [map_zero]
  exact hd


theorem score_continuousAt_C1 (x : ℝ) {p : V} (hp : p ∈ domain) :
    ContinuousAt (score x) p := by
  have hg := (grad_contDiffAt (base_contDiffAt hp)).continuousAt
  have hG : ContinuousAt (scalarGrad (scaledLoss (warg x))) p :=
    (scaledGrad_joint_continuousAt hp (warg x)).comp
      (f := fun q : V ↦ (warg x,q)) (x := p) (continuousAt_const.prodMk continuousAt_id)
  have hL := (scaledLoss_param_C1 hp (warg x)).continuousAt
  have hT := (T_deriv x p).continuousAt
  have hTg := (Tgrad_deriv x p).continuousAt
  unfold score
  exact hg.sub ((hT.smul hG).add (hL.smul hTg))

end Asymptotics.SgedRegular
end
