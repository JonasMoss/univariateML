module

public import Asymptotics.Families.SgedReportedChart
public import Asymptotics.Families.SgedPower
public import Mathlib.Analysis.Calculus.Gradient.Basic
import Mathlib.Analysis.Calculus.ContDiff.Comp

set_option linter.style.header false

@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace InnerProductSpace Matrix
open scoped ENNReal InnerProductSpace ContDiff

namespace Asymptotics.SgedRegular

local notation "pr" => PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 4 ↦ ℝ)
abbrev W := ℝ × ℝ
def smoothDomain : Set V := {p | 0 < p 1 ∧ 2 < p 2 ∧ 0 < p 3}
theorem smoothDomain_open : IsOpen smoothDomain :=
  (isOpen_lt continuous_const (PiLp.continuous_apply 2 _ 1)).inter
    ((isOpen_lt continuous_const (PiLp.continuous_apply 2 _ 2)).inter
      (isOpen_lt continuous_const (PiLp.continuous_apply 2 _ 3)))
theorem smooth_to_domain {p : V} (hp : p ∈ smoothDomain) : p ∈ domain :=
  ⟨hp.1,by linarith [hp.2.1],hp.2.2⟩

noncomputable def mode (p : V) := (chart p).2.1
noncomputable def sideWidth (left : Bool) (p : V) := SgedKernel.sideWidth left (chart p)
noncomputable def base (p : V) := -log (SgedKernel.width (chart p))-log (Gamma (1+1/p 2))
noncomputable def coef (left : Bool) (p : V) := (sideWidth left p)^(-(p 2))
noncomputable def arg (w : W) (p : V) : ℝ × ℝ := (w.1-w.2*mode p,p 2)
noncomputable def scaledLoss (w : W) (p : V) : ℝ :=
  coef true p*SgedPower.U true 0 (arg w p)+coef false p*SgedPower.U false 0 (arg w p)

theorem mode_contDiffAt {p : V} (hp : p ∈ domain) : ContDiffAt ℝ 2 mode p :=
  (chart_contDiffAt (toFull hp)).snd.fst
theorem width_contDiffAt {p : V} (hp : p ∈ domain) (left : Bool) :
    ContDiffAt ℝ 2 (sideWidth left) p := by
  cases left
  · exact (chart_contDiffAt (toFull hp)).snd.snd.snd
  · exact (chart_contDiffAt (toFull hp)).snd.snd.fst
theorem sideWidth_pos {p : V} (hp : p ∈ domain) (left : Bool) : 0 < sideWidth left p := by
  cases left
  · exact (chart_mem (toFull hp)).2.2
  · exact (chart_mem (toFull hp)).2.1

theorem base_contDiffAt {p : V} (hp : p ∈ domain) : ContDiffAt ℝ 2 base p := by
  have hv : 0 < p 2 := by linarith [hp.2.1]
  have hw : ContDiffAt ℝ 2 (fun q : V ↦ SgedKernel.width (chart q)) p :=
    (width_contDiffAt hp true).add (width_contDiffAt hp false)
  have hG : ContDiffAt ℝ 2 (fun q : V ↦ Gamma (1+1/q 2)) p :=
    (gamma_contDiffAt (show 0 < 1+1/p 2 by positivity)).comp p (g := Real.Gamma) (f := fun q : V ↦ 1+1/q 2)
      (contDiffAt_const.add (contDiffAt_const.div (pr 2).contDiff.contDiffAt hv.ne'))
  exact (hw.log (SgedKernel.width_pos (chart_mem (toFull hp))).ne').neg.sub
    (hG.log (Gamma_pos_of_pos (show 0 < 1+1/p 2 by positivity)).ne')

theorem coef_contDiffAt {p : V} (hp : p ∈ domain) (left : Bool) :
    ContDiffAt ℝ 2 (coef left) p :=
  (width_contDiffAt hp left).rpow ((pr 2).contDiff.contDiffAt.neg) (sideWidth_pos hp left).ne'

theorem scaledLoss_contDiffAt {p : V} (hp : p ∈ smoothDomain) (w : W) :
    ContDiffAt ℝ 2 (Function.uncurry scaledLoss) (w,p) := by
  have hp' := smooth_to_domain hp
  have hm : ContDiffAt ℝ 2 (fun q : W × V ↦ mode q.2) (w,p) :=
    (mode_contDiffAt hp').comp (w,p) (g := mode) (f := Prod.snd) contDiffAt_snd
  have hv : ContDiffAt ℝ 2 (fun q : W × V ↦ q.2 2) (w,p) :=
    (pr 2).contDiff.contDiffAt.comp (w,p) contDiffAt_snd
  have harg : ContDiffAt ℝ 2 (fun q : W × V ↦ arg q.1 q.2) (w,p) :=
    (contDiffAt_fst.fst.sub (contDiffAt_fst.snd.mul hm)).prodMk hv
  have hU (left : Bool) : ContDiffAt ℝ 2 (fun q : W × V ↦ SgedPower.U left 0 (arg q.1 q.2)) (w,p) :=
    ((SgedPower.U_contDiffOn_two left).contDiffAt
      ((SgedPower.region_open 2).mem_nhds (show arg w p ∈ SgedPower.region 2 from hp.2.1))).comp (w,p) (g := SgedPower.U left 0) (f := fun q : W × V ↦ arg q.1 q.2) harg
  have hC (left : Bool) : ContDiffAt ℝ 2 (fun q : W × V ↦ coef left q.2) (w,p) :=
    (coef_contDiffAt hp' left).comp (w,p) contDiffAt_snd
  exact ((hC true).mul (hU true)).add ((hC false).mul (hU false))

/-- The growth factor is a fixed observation-dependent number, while
the rescaled residual stays in a compact set. -/
noncomputable def R (x : ℝ) := 1+|x|
noncomputable def warg (x : ℝ) : W := (x/R x,(R x)⁻¹)
theorem R_pos (x : ℝ) : 0 < R x := by unfold R; positivity
theorem R_ge_one (x : ℝ) : 1 ≤ R x := by unfold R; linarith [abs_nonneg x]

theorem logDensity_rescaled (x : ℝ) {p : V} (hp : p ∈ domain) :
    logDensity x p = base p-(R x)^(p 2)*scaledLoss (warg x) p := by
  have hR := R_pos x
  have hv : 0 < p 2 := by linarith [hp.2.1]
  have he : R x*(arg (warg x) p).1 = x-mode p := by
    unfold arg warg
    field_simp [hR.ne']
  have hL : (max ((chart p).2.1-x) 0/(chart p).2.2.1)^((chart p).1) =
      (R x)^(p 2)*(coef true p*SgedPower.U true 0 (arg (warg x) p)) := by
    rw [SgedPower.U_eq true 0 _ hv]
    simp only [pow_zero,mul_one,SgedPower.sign,ite_true,neg_one_mul]
    have h : max ((chart p).2.1-x) 0 = R x*max (-(arg (warg x) p).1) 0 := by
      rw [mul_max_of_nonneg _ _ hR.le,mul_zero,mul_neg,he]
      unfold mode
      congr 1
      ring
    rw [h]
    change (R x*max (-(arg (warg x) p).1) 0/sideWidth true p)^(p 2) = _
    rw [div_rpow (mul_nonneg hR.le (le_max_right _ _)) (sideWidth_pos hp true).le,
      mul_rpow hR.le (le_max_right _ _)]
    unfold coef
    rw [rpow_neg (sideWidth_pos hp true).le,div_eq_mul_inv]
    change _ = R x^(p 2)*((sideWidth true p^(p 2))⁻¹*max (-(arg (warg x) p).1) 0^(p 2))
    ring
  have hR' : (max (x-(chart p).2.1) 0/(chart p).2.2.2)^((chart p).1) =
      (R x)^(p 2)*(coef false p*SgedPower.U false 0 (arg (warg x) p)) := by
    rw [SgedPower.U_eq false 0 _ hv]
    simp only [pow_zero,mul_one,SgedPower.sign,Bool.false_eq_true,ite_false,one_mul]
    have h : max (x-(chart p).2.1) 0 = R x*max (arg (warg x) p).1 0 := by
      rw [mul_max_of_nonneg _ _ hR.le,mul_zero,he]
      rfl
    rw [h]
    change (R x*max (arg (warg x) p).1 0/sideWidth false p)^(p 2) = _
    rw [div_rpow (mul_nonneg hR.le (le_max_right _ _)) (sideWidth_pos hp false).le,
      mul_rpow hR.le (le_max_right _ _)]
    unfold coef
    rw [rpow_neg (sideWidth_pos hp false).le,div_eq_mul_inv]
    change _ = R x^(p 2)*((sideWidth false p^(p 2))⁻¹*max (arg (warg x) p).1 0^(p 2))
    ring
  unfold logDensity SgedKernel.logDensity SgedKernel.loss base scaledLoss
  rw [hL,hR']
  change -log (SgedKernel.width (chart p))-log (Gamma (1+1/p 2))-_ = _
  ring

noncomputable def scalarGrad (f : V → ℝ) (p : V) : V := (toDual ℝ V).symm (fderiv ℝ f p)
noncomputable def scalarHess (f : V → ℝ) (p : V) : V →L[ℝ] V := fderiv ℝ (scalarGrad f) p

theorem grad_deriv {f : V → ℝ} {p : V} (hf : DifferentiableAt ℝ f p) :
    HasFDerivAt f (innerSL ℝ (scalarGrad f p)) p := by
  apply hf.hasFDerivAt.congr_fderiv
  ext v
  unfold scalarGrad
  rw [show (innerSL ℝ ((toDual ℝ V).symm (fderiv ℝ f p))) v =
    ⟪(toDual ℝ V).symm (fderiv ℝ f p),v⟫ from rfl,toDual_symm_apply]

theorem grad_contDiffAt {f : V → ℝ} {p : V} (hf : ContDiffAt ℝ 2 f p) :
    ContDiffAt ℝ 1 (scalarGrad f) p :=
  ((toDual ℝ V).symm.toContinuousLinearEquiv.contDiff.contDiffAt).comp p
    (hf.fderiv_right (m := 1) (by norm_num))

theorem hess_deriv {f : V → ℝ} {p : V} (hf : ContDiffAt ℝ 2 f p) :
    HasFDerivAt (scalarGrad f) (scalarHess f p) p :=
  ((grad_contDiffAt hf).differentiableAt (by norm_num)).hasFDerivAt

theorem scaledLoss_param_contDiffAt {p : V} (hp : p ∈ smoothDomain) (w : W) :
    ContDiffAt ℝ 2 (scaledLoss w) p :=
  (scaledLoss_contDiffAt hp w).comp p (contDiffAt_const.prodMk contDiffAt_id)

theorem scaledGrad_joint_contDiffAt {p : V} (hp : p ∈ smoothDomain) (w : W) :
    ContDiffAt ℝ 1 (fun q : W × V ↦ scalarGrad (scaledLoss q.1) q.2) (w,p) := by
  let f (q : W × V) (u : V) := scaledLoss q.1 u
  have hf : ContDiffAt ℝ 2 (Function.uncurry f) ((w,p),p) := by
    exact (scaledLoss_contDiffAt hp w).comp ((w,p),p) (contDiffAt_fst.fst.prodMk contDiffAt_snd)
  have h := hf.fderiv (g := Prod.snd) contDiffAt_snd (m := 1) (by norm_num)
  exact ((toDual ℝ V).symm.toContinuousLinearEquiv.contDiff.contDiffAt).comp (w,p) h

theorem scaledHess_joint_continuousAt {p : V} (hp : p ∈ smoothDomain) (w : W) :
    ContinuousAt (fun q : W × V ↦ scalarHess (scaledLoss q.1) q.2) (w,p) := by
  let f (q : W × V) (u : V) := scalarGrad (scaledLoss q.1) u
  have hf : ContDiffAt ℝ 1 (Function.uncurry f) ((w,p),p) :=
    (scaledGrad_joint_contDiffAt hp w).comp ((w,p),p)
      (g := fun q : W × V ↦ scalarGrad (scaledLoss q.1) q.2)
      (f := fun q : (W × V) × V ↦ (q.1.1,q.2)) (contDiffAt_fst.fst.prodMk contDiffAt_snd)
  exact (hf.fderiv (g := Prod.snd) contDiffAt_snd (m := 0) (by norm_num)).continuousAt

noncomputable def shapeVec : V := EuclideanSpace.single 2 1
theorem shapeVec_norm : ‖shapeVec‖ = 1 := by simp [shapeVec]
theorem shapeVec_inner (u : V) : ⟪shapeVec,u⟫ = u 2 := by
  rw [real_inner_comm]
  simp [shapeVec,EuclideanSpace.inner_single_right]

noncomputable def T (x : ℝ) (p : V) := R x^(p 2)
noncomputable def Tgrad (x : ℝ) (p : V) := (T x p*log (R x)) • shapeVec
noncomputable def Thess (x : ℝ) (p : V) : V →L[ℝ] V :=
  (T x p*(log (R x))^2) • (innerSL ℝ shapeVec).smulRight shapeVec

theorem T_deriv (x : ℝ) (p : V) :
    HasFDerivAt (T x) (innerSL ℝ (Tgrad x p)) p := by
  have h := ((pr 2).hasFDerivAt (x := p)).const_rpow (R_pos x)
  apply h.congr_fderiv
  ext u
  simp [Tgrad,T,shapeVec_inner,smul_apply]

theorem Tgrad_deriv (x : ℝ) (p : V) :
    HasFDerivAt (Tgrad x) (Thess x p) p := by
  have h := ((T_deriv x p).mul_const (log (R x))).smul_const shapeVec
  apply h.congr_fderiv
  apply ContinuousLinearMap.ext
  intro u
  simp [Thess,Tgrad,ContinuousLinearMap.smulRight_apply,smul_apply,smul_smul,pow_two, mul_assoc, mul_comm,mul_left_comm]

noncomputable def score (x : ℝ) (p : V) :=
  scalarGrad base p-(T x p • scalarGrad (scaledLoss (warg x)) p+
    scaledLoss (warg x) p • Tgrad x p)

noncomputable def hessian (x : ℝ) (p : V) : V →L[ℝ] V :=
  let g := scalarGrad (scaledLoss (warg x)) p
  scalarHess base p-(T x p • scalarHess (scaledLoss (warg x)) p+
    scaledLoss (warg x) p • Thess x p+
    (innerSL ℝ (Tgrad x p)).smulRight g+(innerSL ℝ g).smulRight (Tgrad x p))

theorem log_deriv (x : ℝ) {p : V} (hp : p ∈ smoothDomain) :
    HasFDerivAt (logDensity x) (innerSL ℝ (score x p)) p := by
  have hA := grad_deriv ((base_contDiffAt (smooth_to_domain hp)).differentiableAt (by norm_num))
  have hF := grad_deriv ((scaledLoss_param_contDiffAt hp (warg x)).differentiableAt (by norm_num))
  have h := hA.sub ((T_deriv x p).mul hF)
  have he : (fun q : V ↦ base q-T x q*scaledLoss (warg x) q) =ᶠ[𝓝 p] logDensity x := by
    filter_upwards [smoothDomain_open.mem_nhds hp] with q hq
    exact (logDensity_rescaled x (smooth_to_domain hq)).symm
  apply (h.congr_of_eventuallyEq he.symm).congr_fderiv
  ext u
  simp [score,smul_apply,T]

theorem score_deriv (x : ℝ) {p : V} (hp : p ∈ smoothDomain) :
    HasFDerivAt (score x) (hessian x p) p := by
  have hA := hess_deriv (base_contDiffAt (smooth_to_domain hp))
  have hF := hess_deriv (scaledLoss_param_contDiffAt hp (warg x))
  have hV := grad_deriv ((scaledLoss_param_contDiffAt hp (warg x)).differentiableAt (by norm_num))
  have h := hA.sub (((T_deriv x p).smul hF).add (hV.smul (Tgrad_deriv x p)))
  apply h.congr_fderiv
  ext u i
  simp [hessian,ContinuousLinearMap.smulRight_apply,smul_apply,PiLp.smul_apply]
  ring

theorem continuous_R : Continuous R := by unfold R; fun_prop
theorem continuous_warg : Continuous warg := by
  unfold warg
  exact (continuous_id.div continuous_R (fun x ↦ (R_pos x).ne')).prodMk
    (continuous_R.inv₀ (fun x ↦ (R_pos x).ne'))

theorem T_continuous_obs (p : V) : Continuous (fun x ↦ T x p) := by
  unfold T
  exact continuous_R.rpow_const (fun x ↦ Or.inl (R_pos x).ne')

theorem score_continuous_obs {p : V} (hp : p ∈ smoothDomain) :
    Continuous (fun x ↦ score x p) := by
  have hG : Continuous (fun x ↦ scalarGrad (scaledLoss (warg x)) p) := by
    apply continuous_iff_continuousAt.mpr
    intro x
    exact (scaledGrad_joint_contDiffAt hp (warg x)).continuousAt.comp (f := fun y : ℝ ↦ (warg y,p)) (x := x)
      (continuous_warg.prodMk continuous_const).continuousAt
  have hL : Continuous (fun x ↦ scaledLoss (warg x) p) := by
    apply continuous_iff_continuousAt.mpr
    intro x
    exact (scaledLoss_contDiffAt hp (warg x)).continuousAt.comp (f := fun y : ℝ ↦ (warg y,p)) (x := x)
      (continuous_warg.prodMk continuous_const).continuousAt
  have hT := T_continuous_obs p
  have hlog := continuous_R.log (fun x ↦ (R_pos x).ne')
  unfold score Tgrad
  fun_prop

theorem hessian_continuous_obs {p : V} (hp : p ∈ smoothDomain) :
    Continuous (fun x ↦ hessian x p) := by
  have hG : Continuous (fun x ↦ scalarGrad (scaledLoss (warg x)) p) := by
    apply continuous_iff_continuousAt.mpr
    intro x
    exact (scaledGrad_joint_contDiffAt hp (warg x)).continuousAt.comp (f := fun y : ℝ ↦ (warg y,p)) (x := x)
      (continuous_warg.prodMk continuous_const).continuousAt
  have hH : Continuous (fun x ↦ scalarHess (scaledLoss (warg x)) p) := by
    apply continuous_iff_continuousAt.mpr
    intro x
    exact (scaledHess_joint_continuousAt hp (warg x)).comp (f := fun y : ℝ ↦ (warg y,p)) (x := x)
      (continuous_warg.prodMk continuous_const).continuousAt
  have hL : Continuous (fun x ↦ scaledLoss (warg x) p) := by
    apply continuous_iff_continuousAt.mpr
    intro x
    exact (scaledLoss_contDiffAt hp (warg x)).continuousAt.comp (f := fun y : ℝ ↦ (warg y,p)) (x := x)
      (continuous_warg.prodMk continuous_const).continuousAt
  have hT := T_continuous_obs p
  have hlog := continuous_R.log (fun x ↦ (R_pos x).ne')
  have hg : Continuous (fun x ↦ Tgrad x p) := by unfold Tgrad; fun_prop
  have hG1 : Continuous (fun x ↦ (innerSL ℝ (Tgrad x p)).smulRight
      (scalarGrad (scaledLoss (warg x)) p)) :=
    ((ContinuousLinearMap.smulRightL ℝ V V).continuous.comp
      ((innerSL ℝ).continuous.comp hg)).clm_apply hG
  have hG2 : Continuous (fun x ↦ (innerSL ℝ (scalarGrad (scaledLoss (warg x)) p)).smulRight
      (Tgrad x p)) :=
    ((ContinuousLinearMap.smulRightL ℝ V V).continuous.comp
      ((innerSL ℝ).continuous.comp hG)).clm_apply hg
  unfold hessian Thess
  exact continuous_const.sub ((((hT.smul hH).add (hL.smul
    ((hT.mul (hlog.pow 2)).smul continuous_const))).add hG1).add hG2)

theorem hessian_continuousAt (x : ℝ) {p : V} (hp : p ∈ smoothDomain) :
    ContinuousAt (hessian x) p := by
  have hB := (grad_contDiffAt (base_contDiffAt (smooth_to_domain hp))).continuousAt_fderiv (by norm_num)
  have hG := (grad_contDiffAt (scaledLoss_param_contDiffAt hp (warg x))).continuousAt
  have hH := (grad_contDiffAt (scaledLoss_param_contDiffAt hp (warg x))).continuousAt_fderiv (by norm_num)
  have hL := (scaledLoss_param_contDiffAt hp (warg x)).continuousAt
  have hT := (T_deriv x p).continuousAt
  have hg := (Tgrad_deriv x p).continuousAt
  have hG1 : ContinuousAt (fun q ↦ (innerSL ℝ (Tgrad x q)).smulRight
      (scalarGrad (scaledLoss (warg x)) q)) p :=
    ((ContinuousLinearMap.smulRightL ℝ V V).continuous.continuousAt.comp'
      ((innerSL ℝ).continuous.continuousAt.comp' hg)).clm_apply hG
  have hG2 : ContinuousAt (fun q ↦ (innerSL ℝ (scalarGrad (scaledLoss (warg x)) q)).smulRight
      (Tgrad x q)) p :=
    ((ContinuousLinearMap.smulRightL ℝ V V).continuous.continuousAt.comp'
      ((innerSL ℝ).continuous.continuousAt.comp' hG)).clm_apply hg
  change ContinuousAt (scalarHess base) p at hB
  change ContinuousAt (scalarHess (scaledLoss (warg x))) p at hH
  unfold hessian Thess
  exact hB.sub ((((hT.smul hH).add (hL.smul
    ((hT.mul continuousAt_const).smul continuousAt_const))).add hG1).add hG2)

end Asymptotics.SgedRegular
end
