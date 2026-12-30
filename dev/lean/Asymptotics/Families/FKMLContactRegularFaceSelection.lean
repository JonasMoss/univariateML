module

public import Asymptotics.Families.FKMLContactRegularFaceSlack
public import Asymptotics.Families.FKMLCanonical
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Exact regular face selection in physical units

Standardization leaves the two shapes unchanged, up to reflection.
Use one completion for both tests so that the intersection has the
same Gaussian driver as each marginal.

## Deviations
These are single-contact laws with a regular opposite shape and at
least one free physical coefficient. They apply to measurable global
maximizers on their correctly specified held slices.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.Threshold Asymptotics.Endpoint
namespace Asymptotics.FKMLContact

open Asymptotics.FKMLContact.Vector RealInnerProductSpace
namespace RegularFace

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {t : ℝ} {f : Free} {Q : ℕ → Ω → Chart}

open Asymptotics.FKMLUnits

variable {b : Bool} {m σ : ℝ} {Y : ℕ → Ω → ℝ × ℝ}

def event (b : Bool) (y : ℝ × ℝ) := if b then y.2 = -1 else y.1 = 1

private theorem physical (ht : t ∈ Ico (-1:ℝ) (1/2)) (hu : f.loc = true ∨ f.scale = true)
    (hm : ∀ n, AEMeasurable (Q n) P) (h : GlobalFit s t f Q)
    (hy : ∀ n, AEMeasurable (Y n) P) (he : ∀ᵐ w ∂P, ∀ᶠ n in atTop, (Q n w).2 = Y n w) :
    ∀ b, ∀ hb : Enabled t f b,
    TestedFace.Comparison P (face hb) (info t) (optimum t f) (normalizedScore s (scores t))
      (fun n ↦ {w | event b (Y n w)}) := by
  have ha : ∀ᶠ i in highProbability P, (Q i.1 i.2).2 = Y i.1 i.2 := by
    refine highProbability_of_ae_imp (Eventually.of_forall fun _ ↦ True.intro)
      (fun n ↦ nullMeasurableSet_eq_fun (hm n).snd (hy n)) ?_
    exact he.mono fun _ hw ↦ hw.mono fun _ hn _ ↦ hn
  intro b hb ε hε
  filter_upwards [ha,comparison s ht hb hm h (slack s ht hb hu hm h) ε hε] with i hi hc
  simp only [← hi]
  exact hc

private theorem result (ht : t ∈ Ico (-1:ℝ) (1/2)) (hb : Enabled t f b)
    (hc : TestedFace.Comparison P (face hb) (info t) (optimum t f) (normalizedScore s (scores t))
      (fun n ↦ {w | event b (Y n w)})) :
    (∀ᶠ i in highProbability P, event b (Y i.1 i.2) ↔ coord b (predicted s t f i.1 i.2) = 0) ∧
    Tendsto (fun n ↦ P {w | event b (Y n w)}) atTop (𝓝 (mass t f b)) := by
  have hp := (moments ht).posDef
  have hz := (moments ht).clt s
  exact ⟨hc.agree hp (continuous_optimum t f) (optimal ht hb) hz,
    hc.probability hp (continuous_optimum t f) (optimal ht hb) hz⟩

private theorem left_comparison {hp : ((m, σ), 1, t) ∈ domain}
    (ht : t ∈ Ico (-1:ℝ) (1/2)) (hu : f.loc = true ∨ f.scale = true)
    (hm : ∀ n, AEMeasurable (Q n) P) (h : FKMLMixed.MultiFit s hp false f Q) :
    ∀ b, ∀ hb : Enabled t f b,
    TestedFace.Comparison P (face hb) (info t) (optimum t f) (normalizedScore s (scores t))
      (fun n ↦ {w | event b (Q n w).2}) := by
  obtain ⟨M,hM,hf,he⟩ := contact_left s hm h
  refine physical s (Y:=fun n w ↦ (Q n w).2) ht hu
    hM hf (fun n ↦ (hm n).snd) ?_
  filter_upwards [he] with w hw
  filter_upwards [hw] with n hn
  rw [hn]
  rfl

theorem left {hp : ((m, σ), 1, t) ∈ domain}
    (ht : t ∈ Ico (-1:ℝ) (1/2)) (hb : Enabled t f b) (hu : f.loc = true ∨ f.scale = true)
    (hm : ∀ n, AEMeasurable (Q n) P) (h : FKMLMixed.MultiFit s hp false f Q) :
    (∀ᶠ i in highProbability P, event b (Q i.1 i.2).2 ↔
      coord b (predicted s t f i.1 i.2) = 0) ∧
    Tendsto (fun n ↦ P {w | event b (Q n w).2}) atTop (𝓝 (mass t f b)) :=
  result s (Y:=fun n w ↦ (Q n w).2) ht hb (left_comparison s ht hu hm h b hb)

theorem left_joint {hp : ((m, σ), 1, t) ∈ domain}
    (ht : t ∈ Ico (-1:ℝ) (1/2)) (ha : Enabled t f false) (hb : Enabled t f true)
    (hm : ∀ n, AEMeasurable (Q n) P) (h : FKMLMixed.MultiFit s hp false f Q) :
    Tendsto (fun n ↦ P {w | (Q n w).2.1 = 1 ∧ (Q n w).2.2 = -1}) atTop (𝓝 (joint t f)) := by
  have hu : f.loc = true ∨ f.scale = true := (show f.fast = true ∧ _ from ha).2
  have hc := left_comparison s ht hu hm h
  exact (hc false ha).both (hc true hb) (moments ht).posDef (continuous_optimum t f)
    (optimal ht ha) (optimal ht hb) ((moments ht).clt s)

private theorem right_comparison {hp : ((m, σ), t, 1) ∈ domain}
    (ht : t ∈ Ico (-1:ℝ) (1/2)) (hu : f.loc = true ∨ f.scale = true)
    (hm : ∀ n, AEMeasurable (Q n) P) (h : FKMLMixed.MultiFit s hp true f Q) :
    ∀ b, ∀ hb : Enabled t f b,
    TestedFace.Comparison P (face hb) (info t) (optimum t f) (normalizedScore (orientedRight s) (scores t))
      (fun n ↦ {w | event b (Q n w).2.swap}) := by
  obtain ⟨M,hM,hf,he⟩ := contact_right s hm h
  refine physical (orientedRight s) (Y:=fun n w ↦ (Q n w).2.swap) ht hu
    (FKMLTransition.reflected_measurable hM) ((right_iff s).mp hf) (fun n ↦ (hm n).snd.snd.prodMk (hm n).snd.fst) ?_
  filter_upwards [he] with w hw
  filter_upwards [hw] with n hn
  unfold FKMLTransition.reflected
  rw [hn]
  rfl

theorem right {hp : ((m, σ), t, 1) ∈ domain}
    (ht : t ∈ Ico (-1:ℝ) (1/2)) (hb : Enabled t f b) (hu : f.loc = true ∨ f.scale = true)
    (hm : ∀ n, AEMeasurable (Q n) P) (h : FKMLMixed.MultiFit s hp true f Q) :
    (∀ᶠ i in highProbability P, event b (Q i.1 i.2).2.swap ↔
      coord b (predicted (orientedRight s) t f i.1 i.2) = 0) ∧
    Tendsto (fun n ↦ P {w | event b (Q n w).2.swap}) atTop (𝓝 (mass t f b)) :=
  result (orientedRight s) (Y:=fun n w ↦ (Q n w).2.swap) ht hb (right_comparison s ht hu hm h b hb)

theorem right_joint {hp : ((m, σ), t, 1) ∈ domain}
    (ht : t ∈ Ico (-1:ℝ) (1/2)) (ha : Enabled t f false) (hb : Enabled t f true)
    (hm : ∀ n, AEMeasurable (Q n) P) (h : FKMLMixed.MultiFit s hp true f Q) :
    Tendsto (fun n ↦ P {w | (Q n w).2.2 = 1 ∧ (Q n w).2.1 = -1}) atTop (𝓝 (joint t f)) := by
  have hu : f.loc = true ∨ f.scale = true := (show f.fast = true ∧ _ from ha).2
  have hc := right_comparison s ht hu hm h
  exact (hc false ha).both (hc true hb) (moments ht).posDef (continuous_optimum t f)
    (optimal ht ha) (optimal ht hb) ((moments ht).clt (orientedRight s))

end RegularFace
end Asymptotics.FKMLContact
