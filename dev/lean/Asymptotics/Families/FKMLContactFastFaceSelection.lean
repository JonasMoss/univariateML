module

public import Asymptotics.Families.FKMLContactFastFaceResidual
import Asymptotics.Face.ExactSelection
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Exact upper-face selection with a fast opposite FKML endpoint

With a free contact shape and a fixed-interval shape direction, the
inward score decides exact equality with high probability. The score
has a nondegenerate Gaussian limit, so the probability tends to one
half for both physical orientations.

## Deviations
The opposite truth is in [1/2,1). With one physical coefficient free,
the opposite shape must also be free. The two linked pairs are excluded.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.Threshold Asymptotics.Endpoint
namespace Asymptotics.FKMLContact

open Asymptotics.FKMLJoint (Pair ShapeRange trialProb component numerator)
namespace FastFace

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {t : ℝ} {f : Free} {Q : ℕ → Ω → Chart}

private theorem decide (ht : t ∈ Ico (1/2:ℝ) 1) (hf : f.fast = true) (hu : Adjustable f)
    (hm : ∀ n, AEMeasurable (Q n) P) (h : GlobalFit s t f Q)
    {Y : ℕ → Ω → ℝ} (hy : ∀ n, AEMeasurable (Y n) P)
    (he : ∀ᵐ w ∂P, ∀ᶠ n in atTop, (Q n w).2.1 = Y n w) :
    (∀ᶠ i in highProbability P, Y i.1 i.2 = 1 ↔
      normalizedScore s (testScore f t) i.1 i.2 ≤ 0) ∧
    Tendsto (fun n ↦ P {w | Y n w = 1}) atTop (𝓝 (1 / 2)) := by
  let Z := normalizedScore s (testScore f t)
  have hS : Measurable (testScore f t) := by
    have hh := FKMLJoint.measurable_score 1 t
    exact (hh.fst.add (hh.snd.const_mul _)).neg
  have hc := centered_clt s hS (test_mem f ht) (test_mean f ht)
  have hv := (Real.toNNReal_pos.mpr (test_pos f ht)).ne'
  let := nullSingletonClass_gaussianReal (μ := 0) hv
  suffices hs : ∀ᶠ i in highProbability P, Y i.1 i.2 = 1 ↔ Z i.1 i.2 ≤ 0 from
    ⟨hs,ExactSelection.gaussian_probability hv hc (B:=fun n ↦ {w | Y n w = 1})
      (highProbability_iff.mp hs)⟩
  rw [highProbability_iff]
  apply ExactSelection.sign_bridge hc (measure_singleton _) (B:=fun n ↦ {w | Y n w = 1})
  intro η hη
  let G : ℕ → Set Ω := fun n ↦ {w | η < |Z n w| → (Y n w = 1 ↔ Z n w ≤ 0)}
  refine ⟨G,?_,fun _ _ hg ↦ hg⟩
  apply (highProbability_iff (P:=P) (Q:=fun i ↦ i.2 ∈ G i.1)).mp
  let := isProbabilityMeasure_expMeasure (by norm_num : 0 < (1/2:ℝ))
  apply highProbability_of_bounded (boundedInProbability_of_limit
    (gap_limit s ⟨(range ht).1,ht.2.le⟩))
  intro R hR
  refine highProbability_of_ae_imp (stable s ht hm h hf hu hη) ?_ ?_
  · intro n
    have h₁ := nullMeasurableSet_le ((aemeasurable_sampleMin (leftGaps s 1 t) n).const_mul (n:ℝ)).norm
      (aemeasurable_const (b:=R))
    have hZ : AEMeasurable (Z n) P := hc.forall_aemeasurable n
    have h₂ := nullMeasurableSet_lt (aemeasurable_const (b:=η)) hZ.norm
    have h₃ := nullMeasurableSet_eq_fun (hy n) (aemeasurable_const (b:=(1:ℝ)))
    have h₄ := nullMeasurableSet_le hZ (aemeasurable_const (b:=(0:ℝ)))
    simp only [G,iff_iff_implies_and_implies,imp_iff_not_or,ofPred_or,ofPred_and]
    exact h₁.compl.union (h₂.compl.union ((h₃.compl.union h₄).inter (h₄.compl.union h₃)))
  filter_upwards [he,Clearance.separated s (range ht) hR] with w hw hs
  filter_upwards [hw,hs] with n hn hs hi hx hz
  rw [← hn]
  exact hi (hs ((le_abs_self _).trans hx)) hz

end FastFace

open Asymptotics.FKMLUnits FastFace

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {t : ℝ} {f : Free} {Q : ℕ → Ω → Chart} {m σ : ℝ}

theorem left_fast_face {hp : ((m, σ), 1, t) ∈ domain}
    (ht : t ∈ Ico (1/2:ℝ) 1) (hf : f.fast = true) (hu : Adjustable f)
    (hm : ∀ n, AEMeasurable (Q n) P) (h : FKMLMixed.MultiFit s hp false f Q) :
    (∀ᶠ i in highProbability P, (Q i.1 i.2).2.1 = 1 ↔
      normalizedScore s (testScore f t) i.1 i.2 ≤ 0) ∧
    Tendsto (fun n ↦ P {w | (Q n w).2.1 = 1}) atTop (𝓝 (1 / 2)) := by
  obtain ⟨M,hM,hf',he⟩ := contact_left s hm h
  refine FastFace.decide s ht hf hu hM hf' (fun n ↦ (hm n).snd.fst) ?_
  filter_upwards [he] with w hw
  filter_upwards [hw] with n hn
  rw [hn]
  rfl

theorem right_fast_face {hp : ((m, σ), t, 1) ∈ domain}
    (ht : t ∈ Ico (1/2:ℝ) 1) (hf : f.fast = true) (hu : Adjustable f)
    (hm : ∀ n, AEMeasurable (Q n) P) (h : FKMLMixed.MultiFit s hp true f Q) :
    (∀ᶠ i in highProbability P, (Q i.1 i.2).2.2 = 1 ↔
      normalizedScore (orientedRight s) (testScore f t) i.1 i.2 ≤ 0) ∧
    Tendsto (fun n ↦ P {w | (Q n w).2.2 = 1}) atTop (𝓝 (1 / 2)) := by
  obtain ⟨M,hM,hf',he⟩ := contact_right s hm h
  refine FastFace.decide (orientedRight s) ht hf hu (FKMLTransition.reflected_measurable hM)
    ((right_iff s).mp hf') (fun n ↦ (hm n).snd.snd) ?_
  filter_upwards [he] with w hw
  filter_upwards [hw] with n hn
  unfold FKMLTransition.reflected
  rw [hn]
  rfl

end Asymptotics.FKMLContact
