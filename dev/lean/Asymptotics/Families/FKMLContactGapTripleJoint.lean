module

public import Asymptotics.Families.FKMLContactGapTripleFit
public import Asymptotics.Families.FKMLContactGapTripleLimit
public import Asymptotics.Families.FKMLContactRegularTriple
import Mathlib.Tactic

set_option linter.style.header false

/-! # Joint regular contact limits for location, scale and opposite shape

Issue #142. The fitted endpoint follows the minimum on the scale n.
On the square root scale the two location and scale errors coincide
up to the orientation sign.
-/

public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.Threshold
namespace Asymptotics.FKMLContact
open Triple

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) {t : ℝ} (ht : t ∈ Ico (-1:ℝ) (1/2)) {Q : ℕ → Ω → Chart}

private theorem step_meas (t : ℝ) : Measurable (fitStep t) := by
  change Measurable (WithLp.toLp 2 ∘ fun q : Chart ↦ ![q.1.2-1,q.2.2-t])
  apply (WithLp.measurable_toLp 2 (Fin 2 → ℝ)).comp
  apply measurable_pi_iff.mpr
  intro i
  fin_cases i <;> simp <;> fun_prop

include ht in
private theorem joint_step (hm : ∀ n, AEMeasurable (Q n) P)
    (he : TendstoInMeasure P (fun (n : ℕ) w ↦ √(n:ℝ) • fitStep t (Q n w) -
      optimum t (normalizedScore s (pairScore t) n w)) atTop (fun _ ↦ 0)) :
    TendstoInDistribution (fun (n : ℕ) w ↦ (spacing s t n w,√(n:ℝ) • fitStep t (Q n w)))
      atTop (fun z ↦ (z.1,optimum t z.2)) (fun _ ↦ P)
      (contactLaw.prod (multivariateGaussian 0 (info t))) := by
  have hg := pair_limit s ht
  have hp := continuous_optimum t
  have hx (n : ℕ) : AEMeasurable (fun w ↦ √(n:ℝ) • fitStep t (Q n w)) P := by
    exact (aemeasurable_const (b:=√(n:ℝ))).smul ((step_meas t).comp_aemeasurable (hm n))
  have hy (n : ℕ) : AEMeasurable (normalizedScore s (pairScore t) n) P :=
    ((moments ht).clt s).forall_aemeasurable n
  have hl := hg.continuous_comp_prodMk_of_tendstoInMeasure_const
    (show Continuous (fun z : (ℝ × V) × V ↦ (z.1.1,optimum t z.1.2+z.2)) by fun_prop)
    he (fun n ↦ (hx n).sub
      (hp.measurable.comp_aemeasurable (hy n)))
  exact hl.congr (fun _ ↦ ae_of_all _ fun _ ↦ by simp) (ae_of_all _ fun _ ↦ by simp)

include ht in
theorem regular_loc_scale_opposite_of_error (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t locScaleOpposite Q)
    (he : TendstoInMeasure P (fun (n : ℕ) w ↦ √(n:ℝ) • fitStep t (Q n w) -
      optimum t (normalizedScore s (pairScore t) n w)) atTop (fun _ ↦ 0)) :
    TendstoInDistribution (fun (n : ℕ) w ↦ ((n:ℝ)*((Q n w).1.1-(Q n w).1.2),
      √(n:ℝ)*((Q n w).1.1-1),√(n:ℝ)*((Q n w).1.2-1),√(n:ℝ)*((Q n w).2.2-t))) atTop
      (fun z ↦ (z.1,optimum t z.2 0,optimum t z.2 0,optimum t z.2 1)) (fun _ ↦ P)
      (contactLaw.prod (multivariateGaussian 0 (info t))) := by
  have hr : t ∈ Ico (-1:ℝ) 1 := ⟨ht.1,by linarith [ht.2]⟩
  have hl := joint_step s ht hm he
  have ha : Tendsto (fun n : ℕ ↦ √(n:ℝ)/(n:ℝ)) atTop (𝓝 0) := by
    apply (tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop).inv_tendsto_atTop.congr'
    filter_upwards [eventually_gt_atTop 0] with n hn
    change (√(n:ℝ))⁻¹ = _
    have hn' : (0:ℝ) < n := by exact_mod_cast hn
    field_simp
    rw [sq_sqrt hn'.le]
  have hd : TendstoInMeasure P (fun (n : ℕ) (_ : Ω) ↦ √(n:ℝ)/(n:ℝ)) atTop (fun _ ↦ 0) :=
    tendstoInMeasure_of_tendsto_ae (fun _ ↦ aestronglyMeasurable_const) (ae_of_all _ fun _ ↦ ha)
  have hc := hl.continuous_comp_prodMk_of_tendstoInMeasure_const
    (show Continuous (fun x : (ℝ × V) × ℝ ↦
      (x.1.1,x.1.2 0+x.2*x.1.1,x.1.2 0,x.1.2 1)) by fun_prop)
    hd (fun _ ↦ aemeasurable_const)
  have hx (n : ℕ) : AEMeasurable (fun w ↦ ((n:ℝ)*((Q n w).1.1-(Q n w).1.2),
      √(n:ℝ)*((Q n w).1.1-1),√(n:ℝ)*((Q n w).1.2-1),√(n:ℝ)*((Q n w).2.2-t))) P :=
    (aemeasurable_const.mul ((hm n).fst.fst.sub (hm n).fst.snd)).prodMk
      ((aemeasurable_const.mul ((hm n).fst.fst.sub aemeasurable_const)).prodMk
        ((aemeasurable_const.mul ((hm n).fst.snd.sub aemeasurable_const)).prodMk
          (aemeasurable_const.mul ((hm n).snd.snd.sub aemeasurable_const))))
  refine (limit_of_sub_tendstoInMeasure hc hx ?_).congr (fun _ ↦ ae_of_all _ fun _ ↦ rfl)
    (ae_of_all _ fun _ ↦ by simp)
  apply tendstoInMeasure_of_tendsto_ae
  · exact fun n ↦ ((hx n).sub (hc.forall_aemeasurable n)).aestronglyMeasurable
  filter_upwards [pin_ae hr s (f:=locScaleOpposite) rfl rfl h] with w hw
  apply tendsto_const_nhds.congr'
  filter_upwards [hw,eventually_gt_atTop 0] with n hn hn'
  have hn0 : (n:ℝ) ≠ 0 := by positivity
  symm
  apply sub_eq_zero.mpr
  simp [spacing,← hn,fitStep]
  field_simp
  ring

include ht in
theorem regular_loc_scale_opposite_right_of_error (hm : ∀ n, AEMeasurable (Q n) P)
    (h : RightFit s t locScaleOpposite Q)
    (he : TendstoInMeasure P (fun (n : ℕ) w ↦ √(n:ℝ) • fitStep t (FKMLTransition.reflected Q n w) -
      optimum t (normalizedScore (orientedRight s) (pairScore t) n w)) atTop (fun _ ↦ 0)) :
    TendstoInDistribution (fun (n : ℕ) w ↦ ((n:ℝ)*(2-(Q n w).1.1-(Q n w).1.2),
      √(n:ℝ)*((Q n w).1.1-1),√(n:ℝ)*((Q n w).1.2-1),√(n:ℝ)*((Q n w).2.1-t))) atTop
      (fun z ↦ (z.1,-optimum t z.2 0,optimum t z.2 0,optimum t z.2 1)) (fun _ ↦ P)
      (contactLaw.prod (multivariateGaussian 0 (info t))) := by
  have hl := regular_loc_scale_opposite_of_error (orientedRight s) ht
    (FKMLTransition.reflected_measurable hm) ((right_iff s).mp h) he
  refine (hl.continuous_comp (show Continuous (fun z : ℝ × ℝ × ℝ × ℝ ↦ (z.1,-z.2.1,z.2.2))
    by fun_prop)).congr (fun n ↦ ae_of_all _ fun w ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  simp only [Function.comp_apply,FKMLTransition.reflected,FKMLTransition.reflectChart]
  congr 2
  ring

end Asymptotics.FKMLContact
