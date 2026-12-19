module

public import Asymptotics.Families.GenBetaRidgeTag
public import Asymptotics.Families.GenBetaRidgeBulkGrid

set_option linter.style.header false

/-! # Events for the two competing parts of the empirical scan

A signed block index belongs to the first group if it has the
specified sign and lies to the left of the block cut.

## Deviations

The thresholds bound the signed scan on the retained grid. The bulk
coordinate has its own threshold.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.GenBetaRidge
noncomputable section

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

def signedPoint (z : Fin n → ℝ) (j : RaceIndex n) :=
  signs j.1 * scan z (retainedPower n j.2.1 j.2.2)

def contest (s : IIDSample P (expMeasure 1)) (r : ℝ) (e : Bool) (x y z : ℝ) (n : ℕ) :=
  {w | (∀ j : RaceIndex n, signedPoint (fun k : Fin n ↦ s.obs k w) j ≤
    level (if tag r e n j then x else y) n) ∧ bulk (fun k : Fin n ↦ s.obs k w) ≤ z}

def total (s : IIDSample P (expMeasure 1)) (x z : ℝ) (n : ℕ) :=
  {w | (∀ j : RaceIndex n, signedPoint (fun k : Fin n ↦ s.obs k w) j ≤ level x n) ∧
    bulk (fun k : Fin n ↦ s.obs k w) ≤ z}

def marked (r : ℝ) (e : Bool) (n : ℕ) (a q : ℝ) :=
  log a / log n ≤ r ∧ 0 < signs e * (q - 1)

theorem contest_diag (s : IIDSample P (expMeasure 1)) (r : ℝ) (e : Bool) (x z : ℝ) :
    contest s r e x x z = total s x z := by
  funext n
  simp [contest, total]

end
end Asymptotics.GenBetaRidge
end
