module

public import Asymptotics.Families.FKMLStretchBasic
public import Asymptotics.Families.FKMLShiftBridge
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Likelihood comparison with a scale-only reference

## Deviations
Issue #114. Location and fast shape are fixed. Both scale changes are
measured relative to the true scale.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory Filter Topology RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed

variable {q : Chart} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

def CompareSS (s : IIDSample P unitLaw) (d : Bool) (q : Chart) (Q B : ℕ → Ω → Chart) : Prop :=
  let z := orient d q
  ∃ c > (0 : ℝ), ∀ R > (0 : ℝ), ∀ ε > (0 : ℝ), ∀ᵐ w ∂P, ∀ᶠ n in atTop,
    |scaledShift d q B n w| ≤ R → |targetLS s d q n w| ≤ R →
      let m := (Q n w).1.2 / q.1.2 - 1
      let b := (B n w).1.2 / q.1.2 - 1
      let X := slowError d q Q n w
      let Y := targetLS s d q n w
      c * ((X - Y) ^ 2 + ∑ i ∈ Finset.range n,
        charge z.2.1 z.2.2 ((fromSide s d).obs i w) m b) ≤ ε * (1 + X ^ 2)

def lossSS (q : Chart) (p u : ℕ → ℝ) (n : ℕ) (m b x : ℝ) :=
  (∑ i ∈ Finset.range n, stretchNet q (p i) (u i) m b x) +
    n * info q.2.1 q.2.2 2 2 * x ^ 2 / 2

def DataSS (q : Chart) (p : ℕ → ℝ) (n : ℕ) (m b x y : ℝ) :=
  move q (stepSS m x) ∈ domain ∧
  (∀ i < n, 0 < density (physical q (p i)) (move q (stepSS m x))) ∧
  (∀ i < n, 0 < gap q.2.1 q.2.2 (p i) + m) ∧
  ∃ u : ℕ → ℝ, (∀ i < n, u i ∈ Ioo (0 : ℝ) 1 ∧
    gap q.2.1 q.2.2 (p i) + b = (1 + b) * gap q.2.1 q.2.2 (u i)) ∧
    info q.2.1 q.2.2 2 2 / 2 * (√(n : ℝ) * x - √(n : ℝ) * y) ^ 2 ≤
      lossSS q p u n m b x - lossSS q p u n b b y

def BoundSS (s : IIDSample P unitLaw) (q : Chart) : Prop :=
  ∃ c > (0 : ℝ), ∀ R > (0 : ℝ), ∀ ε > (0 : ℝ), ∃ δ > (0 : ℝ), ∃ K > (0 : ℝ),
    ∀ᵐ w ∂P, ∀ᶠ n : ℕ in atTop, ∀ m b x y : ℝ,
      |m| ≤ δ → |b| ≤ δ → |x| ≤ δ → |y| ≤ δ →
      |(n : ℝ) ^ q.2.1 * b| ≤ R → |√(n : ℝ) * y| ≤ R →
      DataSS q (fun i ↦ s.obs i w) n m b x y →
      c * ((√(n : ℝ) * x - √(n : ℝ) * y) ^ 2 +
        ∑ i ∈ Finset.range n, charge q.2.1 q.2.2 (s.obs i w) m b) ≤
      ε * ((n : ℝ) * (x ^ 2 + y ^ 2)) + K * n * b ^ 2

end Asymptotics.FKMLMixed
