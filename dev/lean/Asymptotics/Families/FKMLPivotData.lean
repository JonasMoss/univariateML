module

public import Asymptotics.Families.FKMLPivotNet
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Global comparison for a free fractional shape

## Deviations
Issue #114. The reference varies just one nuisance parameter. Its endpoint
must have clearance on the bounded windows used for comparison.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory Filter Topology RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed

variable {q : Chart} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

def pivotHolds (d k : Bool) (q : Chart) :=
  holds (if k then some q.1.1 else none) (if k then none else some q.1.2)
    (if d then some q.2.1 else none) (if d then none else some q.2.2)

def PivotFit (s : IIDSample P unitLaw) (hq : q ∈ domain) (d k : Bool)
    (Q : ℕ → Ω → Chart) :=
  ∀ᵐ w ∂P, ∀ᶠ n in atTop, Q n w ∈ domain ∩ pivotHolds d k q ∧
    IsMaxOn (extendedTotal (FKMLRegular.observed s hq) logE n w)
      (domain ∩ pivotHolds d k q) (Q n w)

def PivotBase (s : IIDSample P unitLaw) (hq : q ∈ domain) (k : Bool)
    (B : ℕ → Ω → Chart) :=
  let H := holds (if k then some q.1.1 else none) (if k then none else some q.1.2)
    (some q.2.1) (some q.2.2)
  ∀ᵐ w ∂P, ∀ᶠ n in atTop, B n w ∈ domain ∩ H ∧
    IsMaxOn (extendedTotal (FKMLRegular.observed s hq) logE n w) (domain ∩ H) (B n w)

def pivotCompare (s : IIDSample P unitLaw) (d : Bool) (q : Chart)
    (k : Bool) (Q B : ℕ → Ω → Chart) : Prop :=
  let z := orient d q
  ∀ R > (0 : ℝ), ∃ c > (0 : ℝ), ∀ ε > (0 : ℝ), ∀ᵐ w ∂P, ∀ᶠ n in atTop,
    |scaledShift d q B n w| ≤ R → |pivotTarget s d q k n w| ≤ R →
      |minLS s d q n w| ≤ R * (minLS s d q n w + scaledShift d q B n w) →
      let m := shift z (orient d (Q n w))
      let b := shift z (orient d (B n w))
      let X := pivotError d q Q n w
      let Y := pivotTarget s d q k n w
      c * ((X - Y) ^ 2 + ∑ i ∈ Finset.range n,
        charge z.2.1 z.2.2 ((fromSide s d).obs i w) m b) ≤ ε * (1 + X ^ 2)

def pivotLoss (k : Bool) (q : Chart) (p u : ℕ → ℝ) (n : ℕ) (m b x : ℝ) :=
  (∑ i ∈ Finset.range n, pivotNet k q (p i) (u i) m b x) +
    n * pivotInfo k q.2.1 q.2.2 * x ^ 2 / 2

def PivotData (k : Bool) (q : Chart) (p : ℕ → ℝ) (n : ℕ) (m b x y : ℝ) :=
  move q (pivotStep k q.2.1 m x) ∈ domain ∧
  (∀ i < n, 0 < density (physical q (p i)) (move q (pivotStep k q.2.1 m x))) ∧
  (∀ i < n, 0 < gap q.2.1 q.2.2 (p i) + m) ∧
  ∃ u : ℕ → ℝ, (∀ i < n, u i ∈ Ioo (0 : ℝ) 1 ∧
    gap q.2.1 q.2.2 (u i) = pivotGap k (gap q.2.1 q.2.2 (p i)) b) ∧
    pivotInfo k q.2.1 q.2.2 / 2 * (√(n : ℝ) * x - √(n : ℝ) * y) ^ 2 ≤
      pivotLoss k q p u n m b x - pivotLoss k q p u n b b y

def PivotBound (k : Bool) (s : IIDSample P unitLaw) (q : Chart) : Prop :=
  ∀ R > (0 : ℝ), ∃ c > (0 : ℝ), ∀ ε > (0 : ℝ), ∃ δ > (0 : ℝ), ∃ K > (0 : ℝ),
    ∀ᵐ w ∂P, ∀ᶠ n : ℕ in atTop, ∀ m b x y : ℝ,
      |m| ≤ δ → |b| ≤ δ → |x| ≤ δ → |y| ≤ δ →
      |(n : ℝ) ^ q.2.1 * b| ≤ R → |√(n : ℝ) * y| ≤ R →
      (∀ i < n, (1 + R)⁻¹ * gap q.2.1 q.2.2 (s.obs i w) ≤ gap q.2.1 q.2.2 (s.obs i w) + b) →
      PivotData k q (fun i ↦ s.obs i w) n m b x y →
      c * ((√(n : ℝ) * x - √(n : ℝ) * y) ^ 2 +
        ∑ i ∈ Finset.range n, charge q.2.1 q.2.2 (s.obs i w) m b) ≤
      ε * ((n : ℝ) * (x ^ 2 + y ^ 2)) + K * n * b ^ 2

end Asymptotics.FKMLMixed
