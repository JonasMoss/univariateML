module

public import Asymptotics.Families.FKMLFractionalResidual
public import Asymptotics.Families.FKMLFractionalLocalization
public import Asymptotics.Families.FKMLJointReportGain
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Signed FKML endpoint score comparisons

## Deviations
These predicates record an aggregate score with its sign for use when
only a linear combination of the two scores vanishes.
-/

@[expose] public section
noncomputable section
open MeasureTheory ProbabilityTheory Filter Topology Set Asymptotics.Face
open Asymptotics.Edge Asymptotics.Endpoint Asymptotics.FKMLFractional

namespace Asymptotics.FKMLLinked

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {t r δ ε : ℝ}

def SignedControl (t r K C η x : ℝ) (G : ℝ → ℝ) (p : ℕ → ℝ) (n : ℕ) (h : ℝ) : Prop :=
  Interior t r p n h ∧ ∃ E : ℕ → ℝ, (∑ j ∈ Finset.range n, E j) = x ∧
    ∀ i < n, ∀ ρ : ℝ, 0 < ρ → ρ ≤ 1 →
      |E i - (poleTerm t r (p i) h + smoothTerm t r (p i))| ≤
      C * ρ ^ η * |poleTerm t r (p i) h - basePole t r (p i)| +
        C * ρ ^ (η - 1) * (K * logWindow n) * G (p i)

def SignedPaths (t r : ℝ) (s : IIDSample P unitLaw) (H X : ℕ → Ω → ℝ) : Prop :=
  ∃ K C η : ℝ, 0 < K ∧ 0 < C ∧ 0 < η ∧ ∃ G : ℝ → ℝ,
    Measurable G ∧ Integrable G unitLaw ∧ (∀ x, 0 ≤ G x) ∧
    ∀ᶠ i in highProbability P, SignedControl t r K C η (X i.1 i.2) G
      (fun j ↦ s.obs j i.2) i.1 (H i.1 i.2)

end Asymptotics.FKMLLinked
