module

public import Asymptotics.Families.FKMLContactLinkedFaceRoot
import Asymptotics.Face.ExactSelection
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Exact FKML contact selection in the two linked physical pairs

The empirical endpoint root determines whether the contact shape
is one with probability tending to one. Held scale selects the
nonpositive side and held location selects the nonnegative side.

## Deviations
For fractional opposite shapes the result gives the Poisson root
probability. The critical mass is evaluated as one half.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.Threshold Asymptotics.Endpoint
namespace Asymptotics.FKMLContact

namespace LinkedFace

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {t : ℝ} {f : Free} {Q : ℕ → Ω → Chart}

variable {L : Bool}

attribute [local instance] poissonLaw_probability

private theorem stable (ht : t ∈ Ico (1/2:ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t (pairMask L) Q) {δ : ℝ} (hd : 0 < δ) :
    ∀ᶠ i in highProbability P, δ < |signed s L t i.1 i.2| →
      ((Q i.1 i.2).2.1 = 1 ↔ signed s L t i.1 i.2 ≤ 0) := by
  have hZ := boundedInProbability_of_limit (root_limit s ht)
  have hd' : 0 < δ/4 := by positivity
  rcases ht.1.eq_or_lt with he|he
  · subst t
    filter_upwards [away_zero s ht hm h hd hZ (by positivity : 0 < δ/4/4),free_critical s hd']
      with i hi hx
    apply hi
    simpa only [Drift,openAt,root,profileRate,↓reduceIte] using hx
  have ht' : t ∈ Ioo (1/2:ℝ) 1 := ⟨he,ht.2⟩
  apply highProbability_of_bounded (empirical_tight s ht')
  intro B hB
  obtain ⟨c,hc,hdrift⟩ := empirical_drift s ht' hd' hB
  filter_upwards [away_zero s ht hm h hd hZ hc,hdrift] with i hi hx hb
  apply hi
  simp only [Drift,openAt,root,profileRate,he.ne',↓reduceIte]
  exact ⟨hx.1,hx.2 ((le_abs_self _).trans hb)⟩

private theorem decide (ht : t ∈ Ico (1/2:ℝ) 1)
    (hm : ∀ n, AEMeasurable (Q n) P) (h : GlobalFit s t (pairMask L) Q)
    {Y : ℕ → Ω → ℝ} (hy : ∀ n, AEMeasurable (Y n) P)
    (he : ∀ᵐ w ∂P, ∀ᶠ n in atTop, (Q n w).2.1 = Y n w) :
    (∀ᶠ i in highProbability P, Y i.1 i.2 = 1 ↔ signed s L t i.1 i.2 ≤ 0) ∧
    Tendsto (fun n ↦ P {w | Y n w = 1}) atTop (𝓝 (mass L t)) := by
  have hc := signed_limit s L ht
  have h₀ := no_atom L ht
  have heq : ∀ᶠ i in highProbability P, (Q i.1 i.2).2.1 = Y i.1 i.2 := by
    refine highProbability_of_ae_imp (Eventually.of_forall fun _ ↦ True.intro)
      (fun n ↦ nullMeasurableSet_eq_fun (hm n).snd.fst (hy n)) ?_
    exact he.mono fun _ hw ↦ hw.mono fun _ hn _ ↦ hn
  rw [← mass_eq]
  suffices hs : ∀ᶠ i in highProbability P, Y i.1 i.2 = 1 ↔ signed s L t i.1 i.2 ≤ 0 from
    ⟨hs,ExactSelection.probability hc h₀ (B:=fun n ↦ {w | Y n w = 1})
      (highProbability_iff.mp hs)⟩
  rw [highProbability_iff]
  apply ExactSelection.sign_bridge hc h₀ (B:=fun n ↦ {w | Y n w = 1})
  intro δ hd
  let G := fun n ↦ {w | δ < |signed s L t n w| → (Y n w = 1 ↔ signed s L t n w ≤ 0)}
  refine ⟨G,?_,fun _ _ hg ↦ hg⟩
  apply (highProbability_iff (P:=P) (Q:=fun i ↦ i.2 ∈ G i.1)).mp
  filter_upwards [heq,stable s ht hm h hd] with i hi hh
  rw [hi] at hh
  exact hh

end LinkedFace

open Asymptotics.FKMLUnits LinkedFace

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {t : ℝ} {L : Bool} {Q : ℕ → Ω → Chart} {m σ : ℝ}

theorem left_linked_face {hp : ((m, σ), 1, t) ∈ domain}
    (ht : t ∈ Ico (1/2:ℝ) 1)
    (hm : ∀ n, AEMeasurable (Q n) P) (h : FKMLMixed.MultiFit s hp false (pairMask L) Q) :
    (∀ᶠ i in highProbability P, (Q i.1 i.2).2.1 = 1 ↔
      signed s L t i.1 i.2 ≤ 0) ∧
    Tendsto (fun n ↦ P {w | (Q n w).2.1 = 1}) atTop (𝓝 (mass L t)) := by
  obtain ⟨M,hM,hf',he⟩ := contact_left s hm h
  refine LinkedFace.decide s ht hM hf' (fun n ↦ (hm n).snd.fst) ?_
  filter_upwards [he] with w hw
  filter_upwards [hw] with n hn
  rw [hn]
  rfl

theorem right_linked_face {hp : ((m, σ), t, 1) ∈ domain}
    (ht : t ∈ Ico (1/2:ℝ) 1)
    (hm : ∀ n, AEMeasurable (Q n) P) (h : FKMLMixed.MultiFit s hp true (pairMask L) Q) :
    (∀ᶠ i in highProbability P, (Q i.1 i.2).2.2 = 1 ↔
      signed (orientedRight s) L t i.1 i.2 ≤ 0) ∧
    Tendsto (fun n ↦ P {w | (Q n w).2.2 = 1}) atTop (𝓝 (mass L t)) := by
  obtain ⟨M,hM,hf',he⟩ := contact_right s hm h
  refine LinkedFace.decide (orientedRight s) ht (FKMLTransition.reflected_measurable hM)
    ((right_iff s).mp hf') (fun n ↦ (hm n).snd.snd) ?_
  filter_upwards [he] with w hw
  filter_upwards [hw] with n hn
  unfold FKMLTransition.reflected
  rw [hn]
  rfl

end Asymptotics.FKMLContact
