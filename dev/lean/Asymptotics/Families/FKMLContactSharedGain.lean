module

public import Asymptotics.Families.FKMLContactScaleGain
import all Asymptotics.Families.FKMLContactLocationGain
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Common location and scale gains on a single FKML contact

The location-only fit and scale-only fit use the same exponential
spacing in physical units. Their joint law is concentrated on the
diagonal. Twice the difference of log gains tends to zero in probability.

## Deviations
Pointwise for correctly specified holds at any single contact.
The two models are nonnested. The conclusion concerns the unscaled
contrast and does not determine which fit wins at a finer scale.
-/

public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
open Asymptotics.FKMLUnits Asymptotics.Threshold Asymptotics.Face
namespace Asymptotics.FKMLContact

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) {t : ℝ} {Q T : ℕ → Ω → Chart}

private theorem scale_limit_of_error (ht : t ∈ Ico (-1 : ℝ) 1)
    {G : ℕ → Ω → ℝ} (hm : ∀ n, AEMeasurable (G n) P)
    (he : TendstoInMeasure P (fun n w ↦ G n w - (n : ℝ) * sampleMin (leftGaps s 1 t) n w / 2)
      atTop (fun _ ↦ 0)) :
    let := isProbabilityMeasure_expMeasure (by norm_num : 0 < (1/2:ℝ))
    TendstoInDistribution G atTop (fun z : ℝ ↦ z / 2) (fun _ ↦ P) (expMeasure (1/2)) := by
  let := isProbabilityMeasure_expMeasure (by norm_num : 0 < (1/2:ℝ))
  have hg := gap_limit s ⟨ht.1,ht.2.le⟩
  exact limit_of_sub_tendstoInMeasure
    (hg.continuous_comp (show Continuous (fun z : ℝ ↦ z / 2) by fun_prop)) hm he

@[expose] def SharedGain (P : Measure Ω) [IsProbabilityMeasure P] (G H : ℕ → Ω → ℝ) : Prop :=
  let := isProbabilityMeasure_expMeasure (by norm_num : 0 < (1/2:ℝ))
  TendstoInDistribution (fun n w ↦ (G n w,H n w)) atTop (fun z : ℝ ↦ (z / 2,z / 2))
    (fun _ ↦ P) (expMeasure (1/2)) ∧
  TendstoInMeasure P (fun n w ↦ 2 * (G n w - H n w)) atTop (fun _ ↦ 0)

private theorem shared_of_errors (ht : t ∈ Ico (-1 : ℝ) 1)
    {G H : ℕ → Ω → ℝ} (hm : ∀ n, AEMeasurable (G n) P) (hn : ∀ n, AEMeasurable (H n) P)
    (hx : TendstoInMeasure P (fun n w ↦ G n w - (n : ℝ) * sampleMin (leftGaps s 1 t) n w / 2)
      atTop (fun _ ↦ 0))
    (hy : TendstoInMeasure P (fun n w ↦ H n w - (n : ℝ) * sampleMin (leftGaps s 1 t) n w / 2)
      atTop (fun _ ↦ 0)) : SharedGain P G H := by
  let := isProbabilityMeasure_expMeasure (by norm_num : 0 < (1/2:ℝ))
  let X := fun (n : ℕ) w ↦ (n:ℝ) * sampleMin (leftGaps s 1 t) n w / 2
  have hsmall (ε : ℝ) (he : 0 < ε) : ∀ᶠ i in highProbability P,
      ‖G i.1 i.2 - X i.1 i.2‖ < ε ∧ ‖H i.1 i.2 - X i.1 i.2‖ < ε := by
    apply Eventually.and
    · simpa only [highProbability_iff,not_lt,sub_zero,X] using tendstoInMeasure_iff_norm.mp hx ε he
    simpa only [highProbability_iff,not_lt,sub_zero,X] using tendstoInMeasure_iff_norm.mp hy ε he
  constructor
  · have hz := (gap_limit s ⟨ht.1,ht.2.le⟩).continuous_comp
      (show Continuous (fun z : ℝ ↦ (z / 2,z / 2)) by fun_prop)
    refine limit_of_sub_tendstoInMeasure hz (fun n ↦ (hm n).prodMk (hn n)) ?_
    rw [tendstoInMeasure_iff_norm]
    intro ε he
    simpa only [Function.comp_apply,Prod.mk_sub_mk,sub_zero,Prod.norm_def,
      ← max_lt_iff,not_lt,X] using highProbability_iff.mp (hsmall ε he)
  rw [tendstoInMeasure_iff_norm]
  intro ε he
  suffices h : ∀ᶠ i in highProbability P, ‖2 * (G i.1 i.2 - H i.1 i.2)‖ < ε by
    simpa only [not_lt,sub_zero] using highProbability_iff.mp h
  filter_upwards [hsmall (ε/4) (by positivity)] with i hi
  simp only [norm_eq_abs,abs_lt] at hi ⊢
  constructor <;> linarith only [hi]

variable {μ σ : ℝ}

private theorem left_scale_error {hp : ((μ, σ), 1, t) ∈ domain}
    (ht : t ∈ Ico (-1 : ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : FKMLMixed.MultiFit s hp false scaleOnly Q) :
    TendstoInMeasure P (fun n w ↦ sampleGain s ((μ, σ), 1, t) Q n w -
      (n : ℝ) * sampleMin (leftGaps s 1 t) n w / 2) atTop (fun _ ↦ 0) := by
  obtain ⟨M,hM,hf,he⟩ := contact_left s hm h
  refine scale_gain_error s ht hM hf (sampleGain_measurable s _ hm) ?_
  exact physical_gain s false hp ht (standard_self 1 hp) h s
    (Eventually.of_forall fun _ _ ↦ rfl) hf he

theorem left_scale_gain {hp : ((μ, σ), 1, t) ∈ domain}
    (ht : t ∈ Ico (-1 : ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : FKMLMixed.MultiFit s hp false scaleOnly Q) :
    let := isProbabilityMeasure_expMeasure (by norm_num : 0 < (1/2:ℝ))
    TendstoInDistribution (sampleGain s ((μ, σ), 1, t) Q) atTop (fun z : ℝ ↦ z / 2)
      (fun _ ↦ P) (expMeasure (1/2)) :=
  scale_limit_of_error s ht (sampleGain_measurable s _ hm) (left_scale_error s ht hm h)

theorem left_shared_gain {hp : ((μ, σ), 1, t) ∈ domain}
    (ht : t ∈ Ico (-1 : ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : FKMLMixed.MultiFit s hp false scaleOnly Q)
    (hn : ∀ n, AEMeasurable (T n) P) (hg : FKMLMixed.MultiFit s hp false locationOnly T) :
    SharedGain P (sampleGain s ((μ, σ), 1, t) T) (sampleGain s ((μ, σ), 1, t) Q) := by
  refine shared_of_errors s ht (sampleGain_measurable s _ hn)
    (sampleGain_measurable s _ hm) (translation_error s ht (sampleGain_measurable s _ hn) ?_)
    (left_scale_error s ht hm h)
  obtain ⟨M,_,hf,he⟩ := contact_left s hn hg
  exact physical_translation s false hp ht (standard_self 1 hp) hg s
    (Eventually.of_forall fun _ _ ↦ rfl) hf he

private theorem right_scale_error {hp : ((μ, σ), t, 1) ∈ domain}
    (ht : t ∈ Ico (-1 : ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : FKMLMixed.MultiFit s hp true scaleOnly Q) :
    TendstoInMeasure P (fun n w ↦ sampleGain s ((μ, σ), t, 1) Q n w -
      (n : ℝ) * sampleMin (leftGaps (orientedRight s) 1 t) n w / 2) atTop (fun _ ↦ 0) := by
  obtain ⟨M,hM,hf,he⟩ := contact_right s hm h
  refine scale_gain_error (orientedRight s) ht (FKMLTransition.reflected_measurable hM)
    ((right_iff s).mp hf) (sampleGain_measurable s _ hm) ?_
  refine physical_gain s true hp ht ?_ h (orientedRight s) ?_ ((right_iff s).mp hf) ?_
  · simp [aligned,standard_self 1 hp,FKMLTransition.reflectChart,trueParam]
    norm_num
  · filter_upwards [sample_interior s] with w hw i
    change 1 - inside (s.obs i w) = 1 - s.obs i w
    rw [inside,ite_eq_left (hw i)]
  filter_upwards [he] with w hw
  filter_upwards [hw] with n hn
  unfold FKMLTransition.reflected
  rw [hn]
  rfl

theorem right_scale_gain {hp : ((μ, σ), t, 1) ∈ domain}
    (ht : t ∈ Ico (-1 : ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : FKMLMixed.MultiFit s hp true scaleOnly Q) :
    let := isProbabilityMeasure_expMeasure (by norm_num : 0 < (1/2:ℝ))
    TendstoInDistribution (sampleGain s ((μ, σ), t, 1) Q) atTop (fun z : ℝ ↦ z / 2)
      (fun _ ↦ P) (expMeasure (1/2)) :=
  scale_limit_of_error (orientedRight s) ht (sampleGain_measurable s _ hm)
    (right_scale_error s ht hm h)

theorem right_shared_gain {hp : ((μ, σ), t, 1) ∈ domain}
    (ht : t ∈ Ico (-1 : ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : FKMLMixed.MultiFit s hp true scaleOnly Q)
    (hn : ∀ n, AEMeasurable (T n) P) (hg : FKMLMixed.MultiFit s hp true locationOnly T) :
    SharedGain P (sampleGain s ((μ, σ), t, 1) T) (sampleGain s ((μ, σ), t, 1) Q) := by
  refine shared_of_errors (orientedRight s) ht (sampleGain_measurable s _ hn)
    (sampleGain_measurable s _ hm)
    (translation_error (orientedRight s) ht (sampleGain_measurable s _ hn) ?_)
    (right_scale_error s ht hm h)
  obtain ⟨M,_,hf,he⟩ := contact_right s hn hg
  refine physical_translation s true hp ht ?_ hg (orientedRight s) ?_ ((right_iff s).mp hf) ?_
  · simp [aligned,standard_self 1 hp,FKMLTransition.reflectChart,trueParam]
    norm_num
  · filter_upwards [sample_interior s] with w hw i
    change 1 - inside (s.obs i w) = 1 - s.obs i w
    rw [inside,ite_eq_left (hw i)]
  filter_upwards [he] with w hw
  filter_upwards [hw] with n hn
  unfold FKMLTransition.reflected
  rw [hn]
  rfl

end Asymptotics.FKMLContact
