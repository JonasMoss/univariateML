module

public import Asymptotics.Families.FKMLMixedLowerProbability
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Selection at minus one opposite a fast endpoint below contact

The endpoint rate changes at one half. In both regimes, the
Fisher projection of the slow score decides exact equality to the
lower bound with probability tending to one.

## Deviations
Fixed truth and measurable maximizing choices, with arbitrary
physical holds on the three other coordinates.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.Threshold Asymptotics.Endpoint
open RealInnerProductSpace
namespace Asymptotics.FKMLMixed.Lower

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {q z : Chart} {f : Free} {Q : ℕ → Ω → Chart}
  {n : ℕ} {w : Ω} {t r ε R : ℝ}

open FKMLCritical (projectClosed)

theorem selection (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ico (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2)) (he : (orient d q).2.2 = -1)
    (hf : f.slow = true) (hm : ∀ n, AEMeasurable (Q n) P) (hfit : MultiFit s hq d f Q) :
    (∀ᶠ i in highProbability P, (orient d (Q i.1 i.2)).2.2 = -1 ↔
      (projectClosed ht hr f (central s d q i.1 i.2)) 2 = 0) ∧
    Tendsto (fun n ↦ P {w | (orient d (Q n w)).2.2 = -1}) atTop (𝓝 (1 / 2)) := by
  let F := face (orient d q).2.1 f
  have hcmp : TestedFace.Comparison P F (info (orient d q).2.1 (orient d q).2.2)
      (projectClosed ht hr f) (central s d q) (fun n ↦ {w | (orient d (Q n w)).2.2 = -1}) := by
    intro ε hε
    rcases ht.1.eq_or_lt with eq|hlt
    · exact critical s d hq ht hr he eq.symm hf hm hfit hε
    exact fractional s d hq ht hr he hlt hf hm hfit hε
  have hp := (moments_closed ht hr).posDef
  have hZ := (moments_closed ht hr).clt (fromSide s d)
  have ho := optimal ht hr he hf
  have hc := cont ht hr f
  refine ⟨hcmp.agree hp hc ho hZ, ?_⟩
  rw [← F.half hp (by intro x hx; rfl) ho]
  exact hcmp.probability hp hc ho hZ

end Asymptotics.FKMLMixed.Lower
