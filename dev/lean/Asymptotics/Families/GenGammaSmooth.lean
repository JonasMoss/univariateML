module

public import Asymptotics.Families.GenGamma
import all Asymptotics.Families.GenGamma
public import Asymptotics.Special.Binet
import all Asymptotics.Special.Binet
import all UnivariateML.Family.Shape3GenGamma
import Mathlib.Analysis.Calculus.ContDiff.Deriv
public import Mathlib.Analysis.Calculus.Gradient.Basic
import Mathlib.Analysis.SpecialFunctions.Complex.Analytic

set_option linter.style.header false

@[expose] public section

open Set Filter Topology MeasureTheory Real RealInnerProductSpace InnerProductSpace
open scoped ContDiff

namespace Asymptotics.GenGamma

local notation "pr" => PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 3 ↦ ℝ)

theorem peak_binet (q : ℝ) : peak q = -log (2*π)/2-Binet.seam (q^2) := by
  by_cases hq : q = 0
  · simp [hq,peak,UnivariateML.GenGammaTwoPoint.logDensity,Binet.seam_zero] <;> ring
  rw [← Binet.gengamma_identity hq]
  unfold peak Binet.remainder
  simp [UnivariateML.GenGammaTwoPoint.logDensity,hq,log_abs]
  ring

private theorem transform_second_continuous :
    Continuous (fun a : ℝ ↦ ∫ u in Ioi (0:ℝ), exp (-u)*u^2*deriv (deriv Binet.kernel) (a*u)) := by
  obtain ⟨M,hM,hb⟩ := Binet.kernel_second_bounded
  have hc : Continuous (deriv (deriv Binet.kernel)) :=
    continuous_iff_continuousAt.mpr fun t ↦ (Binet.kernel_analytic t).deriv.deriv.continuousAt
  apply continuous_of_dominated (bound := fun u : ℝ ↦ exp (-u)*u^2*M)
  · intro a
    exact (Binet.weighted_integrable hc hb 2 a).aestronglyMeasurable
  · intro a
    filter_upwards [ae_restrict_mem measurableSet_Ioi] with u hu
    rw [norm_mul,Real.norm_eq_abs,abs_of_nonneg (by positivity : 0 ≤ exp (-u)*u^2)]
    exact mul_le_mul_of_nonneg_left (hb _) (by positivity)
  · exact (Binet.exp_power_integrable 2).mul_const M
  · exact ae_of_all _ fun u ↦ continuous_const.mul (hc.comp (continuous_id.mul_const u))

theorem seam_contDiff : ContDiff ℝ 2 Binet.seam := by
  rw [show (2 : ℕ∞ω) = 1+1 by rfl,contDiff_succ_iff_deriv]
  refine ⟨fun a ↦ (Binet.seam_hasDeriv a).differentiableAt,by simp,?_⟩
  rw [show (1 : ℕ∞ω) = 0+1 by rfl,contDiff_succ_iff_deriv]
  refine ⟨fun a ↦ (Binet.seam_hasDeriv_deriv a).differentiableAt,by simp,?_⟩
  rw [contDiff_zero]
  have he : deriv (deriv Binet.seam) = fun a ↦ 2*Binet.transformFirst a+
      a*(∫ u in Ioi (0:ℝ),exp (-u)*u^2*deriv (deriv Binet.kernel) (a*u)) :=
    funext fun a ↦ (Binet.seam_hasDeriv_deriv a).deriv
  rw [he]
  have hc : Continuous Binet.transformFirst := continuous_iff_continuousAt.mpr fun a ↦
    (Binet.transform_second a).continuousAt
  exact (hc.const_mul 2).add (continuous_id.mul transform_second_continuous)

theorem peak_contDiff : ContDiff ℝ 2 peak := by
  rw [show peak = fun q ↦ -log (2*π)/2-Binet.seam (q^2) from funext peak_binet]
  exact contDiff_const.sub (seam_contDiff.comp (contDiff_id.pow 2))

theorem peak_first_zero : HasDerivAt peak 0 0 := by
  rw [show peak = fun q ↦ -log (2*π)/2-Binet.seam (q^2) from funext peak_binet]
  simpa using Binet.gengamma_first.const_sub (-log (2*π)/2)

theorem peak_second_zero : HasDerivAt (deriv peak) (-1/6) 0 := by
  have he : deriv peak = fun q ↦ -deriv (fun t ↦ Binet.seam (t^2)) q := by
    funext q
    rw [show peak = fun q ↦ -log (2*π)/2-Binet.seam (q^2) from funext peak_binet]
    have hh : DifferentiableAt ℝ (fun t ↦ Binet.seam (t^2)) q :=
      (seam_contDiff.comp (contDiff_id.pow 2)).differentiable (by norm_num) q
    exact (hh.hasDerivAt.const_sub _).deriv
  rw [he]
  convert Binet.gengamma_second.neg using 1 <;> norm_num

noncomputable def expDefect (w : ℝ) : ℝ := dslope (dslope Real.exp 0) 0 w

theorem expDefect_analytic (w : ℝ) : AnalyticAt ℝ expDefect w :=
  (analyticAt_rexp (x := w)).dslope 0 |>.dslope 0

theorem expDefect_zero : expDefect 0 = 1/2 := Binet.B_zero

theorem expDefect_first_zero : deriv expDefect 0 = 1/6 := by
  rw [← Binet.C_zero, Binet.C,dslope_same]
  rfl

theorem expDefect_identity (w : ℝ) : w^2*expDefect w = exp w-1-w := by
  have h := Binet.B_identity w
  have h' := Binet.A_identity w
  change w*expDefect w = Binet.A w-1 at h
  nlinarith [congrArg (fun x : ℝ ↦ w*x) h]

theorem logDensity_smooth_formula {p : Parameter} (hp : p ∈ domain) (y : ℝ) :
    logDensity y p = -log (p 1)+peak (p 2)-
      ((y-p 0)/p 1)^2*expDefect (p 2*((y-p 0)/p 1)) := by
  have hs : 0 < p 1 := hp
  unfold logDensity
  rw [UnivariateML.Shape3GenGamma.log_density_eq hs]
  have he : UnivariateML.Shape3GenGamma.peak (p 2) = peak (p 2) := by
    unfold peak UnivariateML.Shape3GenGamma.peak
    by_cases hq : p 2=0 <;> simp [UnivariateML.GenGammaTwoPoint.logDensity,hq,
      UnivariateML.Shape3GenGamma.stirlingError,UnivariateML.Shape3GenGamma.stirlingMain] <;> ring
  rw [he]
  by_cases hq : p 2=0
  · simp [UnivariateML.Shape3GenGamma.loss,hq,expDefect_zero]
    ring
  · rw [UnivariateML.Shape3GenGamma.loss,ite_eq_right hq,← expDefect_identity]
    field_simp <;> ring

theorem logDensity_contDiffAt {p : Parameter} (hp : p ∈ domain) (y : ℝ) :
    ContDiffAt ℝ 2 (logDensity y) p := by
  have hs : 0 < p 1 := hp
  let z (r : Parameter) := (y-r 0)/r 1
  have hμ : ContDiff ℝ 2 (fun r : Parameter ↦ r 0) := (pr 0).contDiff
  have hσ : ContDiff ℝ 2 (fun r : Parameter ↦ r 1) := (pr 1).contDiff
  have hQ : ContDiff ℝ 2 (fun r : Parameter ↦ r 2) := (pr 2).contDiff
  have hz : ContDiffAt ℝ 2 z p := (contDiffAt_const.sub hμ.contDiffAt).div hσ.contDiffAt hs.ne'
  have harg := hQ.contDiffAt.mul hz
  have hdef : ContDiffAt ℝ 2 (fun r : Parameter ↦ expDefect (r 2*z r)) p :=
    ((expDefect_analytic (p 2*z p)).contDiffAt).comp p harg
  have hlog : ContDiffAt ℝ 2 (fun r : Parameter ↦ log (r 1)) p := by
    have hL : ContDiffAt ℝ 2 Real.log (p 1) := Real.contDiffAt_log.mpr hs.ne'
    exact hL.comp p hσ.contDiffAt
  have h := (hlog.neg.add (peak_contDiff.contDiffAt.comp p hQ.contDiffAt)).sub ((hz.pow 2).mul hdef)
  apply h.congr_of_eventuallyEq
  filter_upwards [(interior p hp).isOpen_domain.mem_nhds hp] with r hr
  exact logDensity_smooth_formula hr y

theorem hasFDerivAt_logDensity {p : Parameter} (hp : p ∈ domain) (y : ℝ) :
    HasFDerivAt (logDensity y) (innerSL ℝ (score y p)) p := by
  by_cases hq : p 2 ≠ 0
  · exact hasFDerivAt_logDensity_of_ne_zero hp hq y
  have hq : p 2 = 0 := not_not.mp hq
  have hs : 0 < p 1 := hp
  let z (r : Parameter) : ℝ := (y-r 0)/r 1
  have hμ := (pr 0).hasFDerivAt (x := p)
  have hσ := (pr 1).hasFDerivAt (x := p)
  have hQ := (pr 2).hasFDerivAt (x := p)
  have hz := ((hasFDerivAt_const y p).sub hμ).mul ((hasDerivAt_inv hs.ne').comp_hasFDerivAt p hσ)
  have hw := hQ.mul hz
  have hpeak : HasDerivAt peak 0 (p 2) := hq ▸ peak_first_zero
  have hB : HasDerivAt expDefect (1/6) (p 2*z p) := by
    rw [hq,zero_mul,← expDefect_first_zero]
    exact (expDefect_analytic 0).differentiableAt.hasDerivAt
  have h := ((hσ.log hs.ne').neg.add (hpeak.comp_hasFDerivAt p hQ)).sub
    ((hz.pow 2).mul (hB.comp_hasFDerivAt p hw))
  have he : logDensity y =ᶠ[𝓝 p] fun r ↦
      -log (r 1)+peak (r 2)-z r^2*expDefect (r 2*z r) := by
    filter_upwards [(interior p hp).isOpen_domain.mem_nhds hp] with r hr
    exact logDensity_smooth_formula hr y
  refine (h.congr_of_eventuallyEq (he.trans (Eventually.of_forall fun r ↦ by
    simp [z,div_eq_mul_inv]))).congr_fderiv ?_
  apply ContinuousLinearMap.ext
  intro v
  simp [score,hq,PiLp.inner_apply,Fin.sum_univ_three,expDefect_zero,z,div_eq_mul_inv]
  field_simp [hs.ne']
  ring

theorem score_eq_gradient {p : Parameter} (hp : p ∈ domain) (y : ℝ) :
    score y p = gradient (logDensity y) p := by
  unfold gradient
  rw [(hasFDerivAt_logDensity hp y).fderiv]
  exact ((toDual ℝ Parameter).symm_apply_apply _).symm

theorem score_contDiffAt {p : Parameter} (hp : p ∈ domain) (y : ℝ) :
    ContDiffAt ℝ 1 (score y) p := by
  have h := (logDensity_contDiffAt hp y).fderiv_right (m := 1) (by norm_num)
  have h' : ContDiffAt ℝ 1 (gradient (logDensity y)) p :=
    ((toDual ℝ Parameter).symm.toContinuousLinearEquiv.contDiff.contDiffAt).comp p h
  apply h'.congr_of_eventuallyEq
  filter_upwards [(interior p hp).isOpen_domain.mem_nhds hp] with r hr
  exact score_eq_gradient hr y

noncomputable def hessian (y : ℝ) (p : Parameter) : Parameter →L[ℝ] Parameter :=
  fderiv ℝ (score y) p

theorem score_deriv {p : Parameter} (hp : p ∈ domain) (y : ℝ) :
    HasFDerivAt (score y) (hessian y p) p :=
  ((score_contDiffAt hp y).differentiableAt (by norm_num)).hasFDerivAt

theorem hessian_continuousOn (y : ℝ) : ContinuousOn (hessian y) domain :=
  fun _ hp ↦ ((score_contDiffAt hp y).continuousAt_fderiv (by norm_num)).continuousWithinAt

theorem logDensity_joint_contDiffAt {p : Parameter} (hp : p ∈ domain) (y : ℝ) :
    ContDiffAt ℝ 2 (Function.uncurry logDensity) (y,p) := by
  have hs : 0 < p 1 := hp
  let z (r : ℝ × Parameter) := (r.1-r.2 0)/r.2 1
  have hμ : ContDiff ℝ 2 (fun r : ℝ × Parameter ↦ r.2 0) := (pr 0).contDiff.comp contDiff_snd
  have hσ : ContDiff ℝ 2 (fun r : ℝ × Parameter ↦ r.2 1) := (pr 1).contDiff.comp contDiff_snd
  have hQ : ContDiff ℝ 2 (fun r : ℝ × Parameter ↦ r.2 2) := (pr 2).contDiff.comp contDiff_snd
  have hz : ContDiffAt ℝ 2 z (y,p) :=
    (contDiffAt_fst.sub hμ.contDiffAt).div hσ.contDiffAt hs.ne'
  have harg := hQ.contDiffAt.mul hz
  have hdef : ContDiffAt ℝ 2 (fun r : ℝ × Parameter ↦ expDefect (r.2 2*z r)) (y,p) :=
    ((expDefect_analytic (p 2*z (y,p))).contDiffAt).comp (y,p) harg
  have hlog : ContDiffAt ℝ 2 (fun r : ℝ × Parameter ↦ log (r.2 1)) (y,p) := by
    have hL : ContDiffAt ℝ 2 Real.log (p 1) := Real.contDiffAt_log.mpr hs.ne'
    exact hL.comp (y,p) hσ.contDiffAt
  have h := (hlog.neg.add (peak_contDiff.contDiffAt.comp (y,p) hQ.contDiffAt)).sub ((hz.pow 2).mul hdef)
  apply h.congr_of_eventuallyEq
  filter_upwards [continuous_snd.continuousAt.eventually ((interior p hp).isOpen_domain.mem_nhds hp)] with r hr
  exact logDensity_smooth_formula hr r.1

theorem score_joint_contDiffAt {p : Parameter} (hp : p ∈ domain) (y : ℝ) :
    ContDiffAt ℝ 1 (Function.uncurry score) (y,p) := by
  let f (r : ℝ × Parameter) (q : Parameter) := logDensity r.1 q
  have hf : ContDiffAt ℝ 2 (Function.uncurry f) ((y,p),p) := by
    have hmap : ContDiffAt ℝ 2 (fun r : (ℝ × Parameter) × Parameter ↦ (r.1.1,r.2)) ((y,p),p) :=
      contDiffAt_fst.fst.prodMk contDiffAt_snd
    exact (logDensity_joint_contDiffAt hp y).comp ((y,p),p) hmap
  have h := hf.fderiv (g := Prod.snd) contDiffAt_snd (m := 1) (by norm_num)
  have h' := ((toDual ℝ Parameter).symm.toContinuousLinearEquiv.contDiff.contDiffAt).comp (y,p) h
  apply h'.congr_of_eventuallyEq
  filter_upwards [continuous_snd.continuousAt.eventually ((interior p hp).isOpen_domain.mem_nhds hp)] with r hr
  exact score_eq_gradient hr r.1

theorem hessian_continuous_data {p : Parameter} (hp : p ∈ domain) :
    Continuous (fun y ↦ hessian y p) := by
  apply continuous_iff_continuousAt.mpr
  intro y
  have h := (score_joint_contDiffAt hp y).fderiv (g := fun _ : ℝ ↦ p) contDiffAt_const (m := 0) (by norm_num)
  exact h.continuousAt

end Asymptotics.GenGamma
