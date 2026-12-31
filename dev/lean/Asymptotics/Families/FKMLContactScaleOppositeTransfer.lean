module

public import Asymptotics.Families.FKMLContactScaleOppositeSample
public import Asymptotics.Families.FKMLContactRegularOpposite
import all Asymptotics.Families.FKMLContactRegularCriticalTrial
import all Asymptotics.Edge.Poisson
import Mathlib.Tactic

set_option linter.style.header false

/-! # Scale and the free shape opposite an FKML contact

Issue #142. Transfer the critical and fractional opposite-endpoint limits
through the exact nonlinear displacement, retaining the contact spacing.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.Face Asymptotics.Threshold
open Asymptotics.Endpoint Asymptotics.Edge
namespace Asymptotics.FKMLContact

attribute [local instance] poissonLaw_probability

variable {Ω Ω' : Type*} [MeasurableSpace Ω] [MeasurableSpace Ω']
  {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure Ω'} [IsProbabilityMeasure ν]
  (s : IIDSample P unitLaw) {t : ℝ} {Q : ℕ → Ω → Chart}

private theorem scale_opposite_transfer {a : ℕ → ℝ} {Z : Ω' → ℝ × ℝ}
    (ht : t ∈ Ioo (0:ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t scaleOpposite Q)
    (hpin : ∀ᶠ i in highProbability P, 1-(Q i.1 i.2).1.2 = sampleMin (leftGaps s 1 t) i.1 i.2)
    (ha : Tendsto (fun n : ℕ ↦ a n/(n:ℝ)) atTop (𝓝 0))
    (hl : TendstoInDistribution (fun n w ↦ (spacing s t n w,a n * scaleOppositeShift s t Q n w))
      atTop Z (fun _ ↦ P) ν) :
    TendstoInDistribution (fun (n : ℕ) w ↦ ((n:ℝ)*(1-(Q n w).1.2),a n*((Q n w).2.2-t)))
      atTop (fun z ↦ ((Z z).1,-(Z z).2*t)) (fun _ ↦ P) ν := by
  have hr : t ∈ Ico (-1:ℝ) 1 := ⟨by linarith [ht.1],ht.2⟩
  have hf := fit_tendsto s ⟨hr.1,hr.2.le⟩ h
  have hu (n : ℕ) : AEMeasurable (fun w ↦ (a n/(n:ℝ),(Q n w).2.2)) P :=
    aemeasurable_const.prodMk (hm n).snd.snd
  have hc : TendstoInMeasure P (fun n w ↦ (a n/(n:ℝ),(Q n w).2.2)) atTop (fun _ ↦ (0,t)) := by
    apply tendstoInMeasure_of_tendsto_ae (fun n ↦ (hu n).aestronglyMeasurable)
    filter_upwards [hf] with w hw using ha.prodMk_nhds hw.snd_nhds.snd_nhds
  have hj := hl.continuous_comp_prodMk_of_tendstoInMeasure_const
    (show Continuous (fun x : (ℝ × ℝ) × ℝ × ℝ ↦
      (x.1.1,-t*x.2.1*x.1.1-x.1.2*x.2.2)) by fun_prop) hc hu
  have hx (n : ℕ) : AEMeasurable (fun w ↦ ((n:ℝ)*(1-(Q n w).1.2),a n*((Q n w).2.2-t))) P :=
    (aemeasurable_const.mul (aemeasurable_const.sub (hm n).fst.snd)).prodMk
      (aemeasurable_const.mul ((hm n).snd.snd.sub aemeasurable_const))
  refine (limit_of_sub_tendstoInMeasure hj hx ?_).congr
    (fun _ ↦ ae_of_all _ fun _ ↦ rfl) (ae_of_all _ fun z ↦ by simp)
  have hb : Consistent P (fun n w ↦ (Q n w).2.2) t := by
    apply tendstoInMeasure_of_tendsto_ae (fun n ↦ (hm n).snd.snd.aestronglyMeasurable)
    filter_upwards [hf] with w hw using hw.snd_nhds.snd_nhds
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  have he : ∀ᶠ i in highProbability P,
      ‖((i.1:ℝ)*(1-(Q i.1 i.2).1.2),a i.1*((Q i.1 i.2).2.2-t)) -
        (spacing s t i.1 i.2,-t*(a i.1/i.1)*spacing s t i.1 i.2 -
          a i.1*scaleOppositeShift s t Q i.1 i.2*(Q i.1 i.2).2.2)‖ < ε := by
    filter_upwards [hpin,(highProbability_tendsto hb).eventually_const_lt ht.1,
      highProbability_atTop P (eventually_gt_atTop 0)] with i hi hb' hn
    have hn' : 0 < (i.1:ℝ) := by exact_mod_cast hn
    rw [sub_eq_zero.mpr ?_,norm_zero]
    · exact hε
    simp only [spacing,scaleOppositeShift,hi,Prod.mk.injEq,true_and]
    field_simp
    ring
  simpa only [sub_zero,not_lt] using highProbability_iff.mp he

omit [IsProbabilityMeasure P] in
private theorem shift_meas (hm : ∀ n, AEMeasurable (Q n) P) (t : ℝ) (n : ℕ) :
    AEMeasurable (scaleOppositeShift s t Q n) P :=
  ((aemeasurable_const.mul (aemeasurable_const.sub (aemeasurable_sampleMin _ n))).div
    (hm n).snd.snd).sub aemeasurable_const

local notation "c" => (1/2:ℝ)

theorem critical_scale_opposite_of_error (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s c scaleOpposite Q)
    (hpin : ∀ᶠ i in highProbability P, 1-(Q i.1 i.2).1.2 = sampleMin (leftGaps s 1 c) i.1 i.2)
    (he : TendstoInMeasure P (fun n w ↦ criticalRate n * scaleOppositeShift s c Q n w -
      FKMLCritical.reference (rightGaps s 1 c) n w) atTop (fun _ ↦ 0)) :
    TendstoInDistribution (fun (n : ℕ) w ↦ ((n:ℝ)*(1-(Q n w).1.2),
      criticalRate n*((Q n w).2.2-c))) atTop
      (fun z : ℝ × ℝ ↦ (z.1,-z.2*c)) (fun _ ↦ P) (contactLaw.prod (gaussianReal 0 1)) := by
  refine scale_opposite_transfer s (Z := id) (by constructor <;> norm_num) hm h hpin
    CriticalScale.rate_ratio ?_
  have hl := critical_limit s
  have hx (n : ℕ) : AEMeasurable (fun w ↦ (spacing s c n w,criticalRate n*scaleOppositeShift s c Q n w)) P :=
    (hl.forall_aemeasurable n).fst.prodMk (aemeasurable_const.mul (shift_meas s hm c n))
  refine limit_of_sub_tendstoInMeasure hl hx ?_
  rw [tendstoInMeasure_iff_norm] at he ⊢
  intro ε hε
  simpa only [Prod.mk_sub_mk,sub_self,sub_zero,Prod.norm_def,norm_zero,
    max_eq_right (norm_nonneg _)] using he ε hε

theorem critical_scale_opposite_right_of_error (hm : ∀ n, AEMeasurable (Q n) P)
    (h : RightFit s c scaleOpposite Q)
    (hpin : ∀ᶠ i in highProbability P, 1-(Q i.1 i.2).1.2 = sampleMin (leftGaps (orientedRight s) 1 c) i.1 i.2)
    (he : TendstoInMeasure P (fun n w ↦ criticalRate n *
      scaleOppositeShift (orientedRight s) c (FKMLTransition.reflected Q) n w -
      FKMLCritical.reference (rightGaps (orientedRight s) 1 c) n w) atTop (fun _ ↦ 0)) :
    TendstoInDistribution (fun (n : ℕ) w ↦ ((n:ℝ)*(1-(Q n w).1.2),
      criticalRate n*((Q n w).2.1-c))) atTop
      (fun z : ℝ × ℝ ↦ (z.1,-z.2*c)) (fun _ ↦ P) (contactLaw.prod (gaussianReal 0 1)) := by
  exact critical_scale_opposite_of_error (orientedRight s) (FKMLTransition.reflected_measurable hm)
    ((right_iff s).mp h) hpin he

variable (ht : t ∈ Ioo (1/2:ℝ) 1)

include ht in
theorem fractional_scale_opposite_of_accurate (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t scaleOpposite Q)
    (hpin : ∀ᶠ i in highProbability P, 1-(Q i.1 i.2).1.2 = sampleMin (leftGaps s 1 t) i.1 i.2)
    (hY : ∀ ε > (0:ℝ), ∀ᶠ i in highProbability P,
      Accurate (rightGaps s 1 t) i.1 i.2 ((i.1:ℝ)^t * scaleOppositeShift s t Q i.1 i.2) ε) :
    TendstoInDistribution (fun (n : ℕ) w ↦ ((n:ℝ)*(1-(Q n w).1.2),
      (n:ℝ)^t*((Q n w).2.2-t))) atTop
      (fun z : PoissonSpace × ℝ ↦ (z.2,-poissonRoot (1/t) z.1*t))
      (fun _ ↦ P) ((poissonLaw (1/t)).prod contactLaw) := by
  have ha : Tendsto (fun n : ℕ ↦ (n:ℝ)^t / n) atTop (𝓝 0) := by
    apply ((tendsto_rpow_neg_atTop (sub_pos.mpr ht.2)).comp
      (tendsto_natCast_atTop_atTop (R:=ℝ))).congr'
    filter_upwards [eventually_gt_atTop 0] with n hn
    simp only [Function.comp_apply,neg_sub,rpow_sub (Nat.cast_pos.mpr hn : (0:ℝ)<n),rpow_one]
  refine scale_opposite_transfer s (a := fun n ↦ (n:ℝ)^t)
    (Z := fun z : PoissonSpace × ℝ ↦ (z.2,poissonRoot (1/t) z.1))
    ⟨by linarith [ht.1],ht.2⟩ hm h hpin ha ?_
  exact accurate_spacing_shift s ht (fun n ↦ aemeasurable_const.mul (shift_meas s hm t n)) hY

include ht in
theorem fractional_scale_opposite_right_of_accurate (hm : ∀ n, AEMeasurable (Q n) P)
    (h : RightFit s t scaleOpposite Q)
    (hpin : ∀ᶠ i in highProbability P, 1-(Q i.1 i.2).1.2 = sampleMin (leftGaps (orientedRight s) 1 t) i.1 i.2)
    (hY : ∀ ε > (0:ℝ), ∀ᶠ i in highProbability P,
      Accurate (rightGaps (orientedRight s) 1 t) i.1 i.2
        ((i.1:ℝ)^t * scaleOppositeShift (orientedRight s) t (FKMLTransition.reflected Q) i.1 i.2) ε) :
    TendstoInDistribution (fun (n : ℕ) w ↦ ((n:ℝ)*(1-(Q n w).1.2),
      (n:ℝ)^t*((Q n w).2.1-t))) atTop
      (fun z : PoissonSpace × ℝ ↦ (z.2,-poissonRoot (1/t) z.1*t))
      (fun _ ↦ P) ((poissonLaw (1/t)).prod contactLaw) := by
  exact fractional_scale_opposite_of_accurate (orientedRight s) ht
    (FKMLTransition.reflected_measurable hm) ((right_iff s).mp h) hpin hY

end Asymptotics.FKMLContact
