module

public import Asymptotics.Families.FKMLContactScaleOpposite
public import Asymptotics.Families.FKMLContactRegular
import Mathlib.Tactic

set_option linter.style.header false

/-! # Joint regular FKML opposite-shape and pinned scale laws

Issue #142. The Gaussian score limit is independent of the spacing.
Projection at the shape boundary preserves this independence.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.Threshold Asymptotics.Face
namespace Asymptotics.FKMLContact

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) {t : ℝ} (ht : t ∈ Ico (-1:ℝ) (1/2)) {Q : ℕ → Ω → Chart}

include ht in
theorem regular_scale_opposite_of_error (hm : ∀ n, AEMeasurable (Q n) P)
    (hpin : ∀ᶠ i in highProbability P, 1-(Q i.1 i.2).1.2 = sampleMin (leftGaps s 1 t) i.1 i.2)
    (he : TendstoInMeasure P (fun (n : ℕ) w ↦ √(n:ℝ)*((Q n w).2.2-t) -
      Regular.project t (normalizedScore s (rightScore 1 t) n w)) atTop (fun _ ↦ 0)) :
    TendstoInDistribution (fun (n : ℕ) w ↦ ((n:ℝ)*(1-(Q n w).1.2),√(n:ℝ)*((Q n w).2.2-t)))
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
      (fun w ↦ ((n:ℝ)*(1-(Q n w).1.2),√(n:ℝ)*((Q n w).2.2-t))) P :=
    (aemeasurable_const.mul (aemeasurable_const.sub (hm n).fst.snd)).prodMk
      (aemeasurable_const.mul ((hm n).snd.snd.sub aemeasurable_const))
  refine (limit_of_sub_tendstoInMeasure hl hx ?_).congr (fun _ ↦ ae_of_all _ fun _ ↦ rfl)
    (ae_of_all _ fun _ ↦ by simp)
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  have hδ : ∀ᶠ i in highProbability P,
      ‖(i.1:ℝ)*(1-(Q i.1 i.2).1.2) - spacing s t i.1 i.2‖ < ε := by
    filter_upwards [hpin] with i hi
    simpa [spacing,hi] using hε
  simpa [not_lt,Prod.norm_def] using highProbability_iff.mp hδ

include ht in
theorem regular_scale_opposite_right_of_error (hm : ∀ n, AEMeasurable (Q n) P)
    (hpin : ∀ᶠ i in highProbability P, 1-(Q i.1 i.2).1.2 =
      sampleMin (leftGaps (orientedRight s) 1 t) i.1 i.2)
    (he : TendstoInMeasure P (fun (n : ℕ) w ↦ √(n:ℝ)*((Q n w).2.1-t) -
      Regular.project t (normalizedScore (orientedRight s) (rightScore 1 t) n w))
      atTop (fun _ ↦ 0)) :
    TendstoInDistribution (fun (n : ℕ) w ↦ ((n:ℝ)*(1-(Q n w).1.2),√(n:ℝ)*((Q n w).2.1-t)))
      atTop (fun z ↦ (z.1,Regular.project t z.2)) (fun _ ↦ P)
      (contactLaw.prod (gaussianReal 0 (Regular.info t).toNNReal)) := by
  exact regular_scale_opposite_of_error (orientedRight s) ht
    (FKMLTransition.reflected_measurable hm) hpin he

end Asymptotics.FKMLContact
