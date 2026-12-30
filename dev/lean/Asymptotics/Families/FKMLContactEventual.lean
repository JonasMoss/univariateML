module

public import Asymptotics.Families.FKMLContactReflect
public import Asymptotics.Families.FKMLEventual
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-! # Eventual maximizing selections for the FKML contact models

Issue #142. Complete a sequence at sample sizes where it fails to maximize
by comparing its likelihood with a measurable maximizing selection.
The eventual identity holds along each sample path outside one null set.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal
namespace Asymptotics.FKMLContact

def Eventual {Ω : Type*} [MeasurableSpace Ω] (P : Measure Ω)
    (L : ℕ → Ω → Chart → EReal) (S : Set Chart) (Q : ℕ → Ω → Chart) :=
  ∀ᵐ w ∂P, ∀ᶠ n in atTop, Q n w ∈ S ∧ IsMaxOn (L n w) S (Q n w)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} (s : IIDSample P unitLaw)
  {r : ℝ} {f : Free} {Q : ℕ → Ω → Chart}

theorem measurable_holds (r : ℝ) (f : Free) : MeasurableSet (holds r f) := by
  unfold holds
  simp only [Set.ofPred_and]
  apply FKMLUnits.measurable_domain.inter
  repeat' apply MeasurableSet.inter
  · cases f.loc <;> simp; fun_prop
  · cases f.scale <;> simp; fun_prop
  · cases f.fast <;> simp; fun_prop
  · cases f.slow <;> simp; fun_prop

variable [IsProbabilityMeasure P] (hr : r ∈ Icc (-1:ℝ) 1)

include hr in
theorem complete_fit (hm : ∀ n, AEMeasurable (Q n) P)
    (h : Eventual P (logTotal s r) (holds r f) Q) :
    ∃ M : ℕ → Ω → Chart, (∀ n, AEMeasurable (M n) P) ∧ GlobalFit s r f M ∧
      ∀ᵐ w ∂P, ∀ᶠ n in atTop, M n w = Q n w := by
  obtain ⟨m,hfit,_⟩ := exists_fit s hr f
  exact FKMLUnits.complete (leftGaps s 1 r) (measurable_holds r f)
    (fun _ hz ↦ hz.1) m hfit hm h

open Asymptotics.FKMLTransition (reflectChart reflected mirror_twice reflected_measurable)

include hr in
theorem complete_right (hm : ∀ n, AEMeasurable (Q n) P)
    (h : Eventual P (rightTotal s r) (rightHolds r f) Q) :
    ∃ M : ℕ → Ω → Chart, (∀ n, AEMeasurable (M n) P) ∧ RightFit s r f M ∧
      ∀ᵐ w ∂P, ∀ᶠ n in atTop, M n w = Q n w := by
  have he : Eventual P (logTotal (orientedRight s) r) (holds r f) (reflected Q) := by
    filter_upwards [h] with w hw
    filter_upwards [hw] with n hn
    refine ⟨mirror_holds.mpr hn.1,?_⟩
    intro q hq
    have hy : reflectChart q ∈ rightHolds r f :=
      mirror_holds.mp (by rw [mirror_twice]; exact hq)
    change logTotal _ r n w q ≤ logTotal _ r n w (reflectChart (Q n w))
    have hu := mirror_total s hy.1 r n w
    rw [mirror_twice] at hu
    rw [hu,mirror_total s hn.1.1]
    exact hn.2 hy
  obtain ⟨M,hM,hf,heq⟩ := complete_fit (orientedRight s) hr (reflected_measurable hm) he
  refine ⟨reflected M,reflected_measurable hM,(right_iff s).mpr ?_,?_⟩
  · rw [show reflected (reflected M) = M by funext n w; exact mirror_twice _]
    exact hf
  filter_upwards [heq] with w hw
  filter_upwards [hw] with n hn
  exact (congrArg reflectChart hn).trans (mirror_twice _)

variable {Ω' E : Type*} [MeasurableSpace Ω'] {ν : Measure Ω'} [IsProbabilityMeasure ν]
  [NormedAddCommGroup E] [MeasurableSpace E] [BorelSpace E] [SecondCountableTopology E]
  {Y : Ω' → E} (T : ℕ → Ω → Chart → E)

/-- Transfer any joint report, including statistics of the original observations. -/
theorem transfer_eventual {F : (ℕ → Ω → Chart) → Prop}
    (hc : ∃ M : ℕ → Ω → Chart, (∀ n, AEMeasurable (M n) P) ∧ F M ∧
      ∀ᵐ w ∂P, ∀ᶠ n in atTop, M n w = Q n w)
    (hm : ∀ n, AEMeasurable (fun w ↦ T n w (Q n w)) P)
    (hl : ∀ M, (∀ n, AEMeasurable (M n) P) → F M →
      TendstoInDistribution (fun n w ↦ T n w (M n w)) atTop Y (fun _ ↦ P) ν) :
    TendstoInDistribution (fun n w ↦ T n w (Q n w)) atTop Y (fun _ ↦ P) ν :=
  FKMLUnits.Completion.limit (F := F) (Q := Q) T hc hm hl

end Asymptotics.FKMLContact
