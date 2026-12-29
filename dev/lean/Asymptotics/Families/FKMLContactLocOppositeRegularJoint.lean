module

public import Asymptotics.Families.FKMLContactLocOpposite
public import Asymptotics.Families.FKMLContactRegular
import Mathlib.Tactic

set_option linter.style.header false

/-! # Joint regular FKML opposite-shape and pinned location laws

Issue #142. The Gaussian score limit is independent of the spacing.
Projection at the shape boundary preserves this independence.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.Threshold
namespace Asymptotics.FKMLContact

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) {t : ℝ} (ht : t ∈ Ico (-1:ℝ) (1/2)) {Q : ℕ → Ω → Chart}

include ht in
theorem regular_loc_opposite_of_error (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t locOpposite Q)
    (he : TendstoInMeasure P (fun (n : ℕ) w ↦ √(n:ℝ)*((Q n w).2.2-t) -
      Regular.project t (normalizedScore s (rightScore 1 t) n w)) atTop (fun _ ↦ 0)) :
    TendstoInDistribution (fun (n : ℕ) w ↦ ((n:ℝ)*((Q n w).1.1-1),√(n:ℝ)*((Q n w).2.2-t)))
      atTop (fun z ↦ (z.1,Regular.project t z.2)) (fun _ ↦ P)
      (contactLaw.prod (gaussianReal 0 (Regular.info t).toNNReal)) := by
  have hr : t ∈ Ico (-1:ℝ) 1 := ⟨ht.1,by linarith [ht.2]⟩
  have hS : Measurable (rightScore 1 t) :=
    (measurable_leftScore _ _).comp (measurable_const.sub measurable_id)
  have h₂ := rightScore_memLp_closed (a:=1) le_rfl ht.2
  have hc := centered_clt s hS h₂ (rightScore_contact_mean ht.2)
  have hg : TendstoInDistribution (fun n w ↦ (spacing s t n w,
      normalizedScore s (rightScore 1 t) n w)) atTop id (fun _ ↦ P)
      (contactLaw.prod (gaussianReal 0 (Regular.info t).toNNReal)) :=
    gap_score s ⟨hr.1,hr.2.le⟩ hS h₂ hc
  have hp := Regular.continuous_project t
  have hl := hg.continuous_comp_prodMk_of_tendstoInMeasure_const
    (show Continuous (fun z : (ℝ × ℝ) × ℝ ↦ (z.1.1,Regular.project t z.1.2+z.2)) by fun_prop)
    he (fun n ↦ (aemeasurable_const.mul ((hm n).snd.snd.sub aemeasurable_const)).sub
      (hp.measurable.comp_aemeasurable (hc.forall_aemeasurable n)))
  have hx (n : ℕ) : AEMeasurable
      (fun w ↦ ((n:ℝ)*((Q n w).1.1-1),√(n:ℝ)*((Q n w).2.2-t))) P :=
    (aemeasurable_const.mul ((hm n).fst.fst.sub aemeasurable_const)).prodMk
      (aemeasurable_const.mul ((hm n).snd.snd.sub aemeasurable_const))
  refine (limit_of_sub_tendstoInMeasure hl hx ?_).congr (fun _ ↦ ae_of_all _ fun _ ↦ rfl)
    (ae_of_all _ fun _ ↦ by simp)
  apply tendstoInMeasure_of_tendsto_ae
  · exact fun n ↦ ((hx n).sub (hl.forall_aemeasurable n)).aestronglyMeasurable
  filter_upwards [loc_opposite_pin s hr h,h] with w hw hf
  apply tendsto_const_nhds.congr'
  filter_upwards [hw,eventually_ge_atTop 3] with n hn hn'
  rw [(hf n hn').1.2.2.1 rfl] at hn
  simp [spacing,hn]

include ht in
theorem regular_loc_opposite_right_of_error (hm : ∀ n, AEMeasurable (Q n) P)
    (h : RightFit s t locOpposite Q)
    (he : TendstoInMeasure P (fun (n : ℕ) w ↦ √(n:ℝ)*((Q n w).2.1-t) -
      Regular.project t (normalizedScore (orientedRight s) (rightScore 1 t) n w))
      atTop (fun _ ↦ 0)) :
    TendstoInDistribution (fun (n : ℕ) w ↦ ((n:ℝ)*(1-(Q n w).1.1),√(n:ℝ)*((Q n w).2.1-t)))
      atTop (fun z ↦ (z.1,Regular.project t z.2)) (fun _ ↦ P)
      (contactLaw.prod (gaussianReal 0 (Regular.info t).toNNReal)) := by
  have hl := regular_loc_opposite_of_error (orientedRight s) ht
    (FKMLTransition.reflected_measurable hm) ((right_iff s).mp h) he
  refine hl.congr (fun n ↦ ae_of_all _ fun w ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  simp only [FKMLTransition.reflected,FKMLTransition.reflectChart,Prod.mk.injEq,and_true]
  ring

end Asymptotics.FKMLContact
