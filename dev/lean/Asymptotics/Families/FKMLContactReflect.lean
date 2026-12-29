module

public import Asymptotics.Families.FKMLContactFit
import all Asymptotics.Confine.AffinityWindow
import Asymptotics.Families.FKMLStrongSelection
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-! # Reflection of the one-contact experiment

Issue #142. Work in units of true scale, with the contact endpoint first.
-/

@[expose] public section
noncomputable section
open Set Filter Topology MeasureTheory Real
open Asymptotics.FKMLFractional Asymptotics.FKMLJoint Asymptotics.Face
open Asymptotics.FKMLGlobal Asymptotics.Endpoint
namespace Asymptotics.FKMLContact

open Asymptotics.FKMLTransition (reflectChart reflected mirror_twice mirror_physical
  mirror_density continuous_reflectChart)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) {r : ℝ} {f : Free} (hr : r ∈ Icc (-1:ℝ) 1) {Q : ℕ → Ω → Chart}

/-- The fast flag always denotes the contact shape. -/
def rightHolds (r : ℝ) (f : Free) : Set Chart :=
  {q | q ∈ domain ∧ (f.loc = false → q.1.1 = 1) ∧ (f.scale = false → q.1.2 = 1) ∧
    (f.fast = false → q.2.2 = 1) ∧ (f.slow = false → q.2.1 = r)}

theorem mirror_holds {q : Chart} : reflectChart q ∈ holds r f ↔ q ∈ rightHolds r f := by
  have he : 2-q.1.1 = 1 ↔ q.1.1 = 1 := by constructor <;> intro h <;> linarith
  simp only [holds,rightHolds,mem_ofPred_eq,domain,reflectChart,he]
  tauto

def rightTruth (r : ℝ) : Chart := ((1,1),r,1)

def rightTotal (r : ℝ) (n : ℕ) (w : Ω) (q : Chart) :=
  ∑ j ∈ Finset.range n, logE (physical (rightTruth r) (inside (s.obs j w))) q

def RightFit (r : ℝ) (f : Free) (Q : ℕ → Ω → Chart) :=
  ∀ᵐ w ∂P, ∀ n ≥ 3, Q n w ∈ rightHolds r f ∧ IsMaxOn (rightTotal s r n w) (rightHolds r f) (Q n w)

omit [IsProbabilityMeasure P] in
theorem mirror_total {q : Chart} (hq : q ∈ domain) (r : ℝ) (n : ℕ) (w : Ω) :
    logTotal (orientedRight s) r n w (reflectChart q) = rightTotal s r n w q := by
  unfold logTotal extendedTotal rightTotal
  apply Finset.sum_congr rfl
  intro j _
  let u := inside (s.obs j w)
  have hu : 1-u ∈ Ioo (0:ℝ) 1 := ⟨sub_pos.mpr (inside_mem _).2,sub_lt_self _ (inside_mem _).1⟩
  change logE (gap 1 r (inside (1-u))) (reflectChart q) = logE (physical (rightTruth r) u) q
  rw [show inside (1-u) = 1-u from ite_eq_left hu,← true_gap (one_pos : (0:ℝ) < 1),
    show trueParam 1 r = reflectChart (rightTruth r) by norm_num [reflectChart,rightTruth,trueParam],
    mirror_physical]
  simp only [logE,AffinityWindow.logL,mirror_density hq]

omit [IsProbabilityMeasure P] in
theorem right_iff : RightFit s r f Q ↔ GlobalFit (orientedRight s) r f (reflected Q) := by
  constructor
  · intro h
    filter_upwards [h] with w hw n hn
    obtain ⟨hp,hm⟩ := hw n hn
    refine ⟨mirror_holds.mpr hp,?_⟩
    intro q hq
    have hy : reflectChart q ∈ rightHolds r f :=
      mirror_holds.mp (by rw [mirror_twice]; exact hq)
    change logTotal _ r n w q ≤ logTotal _ r n w (reflectChart (Q n w))
    have he := mirror_total s hy.1 r n w
    rw [mirror_twice] at he
    rw [he,mirror_total s hp.1]
    exact hm hy
  intro h
  filter_upwards [h] with w hw n hn
  obtain ⟨hp,hm⟩ := hw n hn
  have hx := mirror_holds.mp hp
  refine ⟨hx,?_⟩
  intro q hq
  change rightTotal s r n w q ≤ rightTotal s r n w (Q n w)
  rw [← mirror_total s hq.1,← mirror_total s hx.1]
  exact hm (mirror_holds.mpr hq)

include hr in
theorem exists_right_fit (f : Free) :
    ∃ m : EstimatorSequence Ω Chart, RightFit s r f m.estimate ∧
      ∀ᵐ w ∂P, Tendsto (fun n ↦ m.estimate n w) atTop (𝓝 (rightTruth r)) := by
  obtain ⟨m,h,hc⟩ := exists_fit (orientedRight s) hr f
  refine ⟨⟨reflected m.estimate,fun n ↦ continuous_reflectChart.measurable.comp
    (m.measurable_estimate n)⟩,?_,?_⟩
  · apply (right_iff s).mpr
    change GlobalFit _ r f (reflected (reflected m.estimate))
    rw [show reflected (reflected m.estimate) = m.estimate by
      funext n w; exact mirror_twice _]
    exact h
  filter_upwards [hc] with w hw
  have he := (continuous_reflectChart.tendsto _).comp hw
  rw [show reflectChart (trueParam 1 r) = rightTruth r by
    norm_num [reflectChart,trueParam,rightTruth]] at he
  exact he

end Asymptotics.FKMLContact
