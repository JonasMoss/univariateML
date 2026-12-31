module

public import Asymptotics.Families.FKMLBothBasic
public import Asymptotics.Families.FKMLShiftCore
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Central interval for simultaneous fast and slow shape errors

## Deviations
Issue #114. The fast shape only varies on the interior of its allowed
range. The slow shape can be constrained below.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory Filter Topology RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed

variable {q : Chart} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

def bothCut (q : Chart) (d m x p : ℝ) :=
  (core d).indicator (FKMLRegular.residual q (stepBoth m x)) p

theorem both_core (s : IIDSample P unitLaw) (hq : q ∈ domain)
    (ht : q.2.1 ∈ Ioo (1 / 2 : ℝ) 1) (hr : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    {d ε : ℝ} (hd : 0 < d) (he : 0 < ε) :
    ∃ t > (0 : ℝ), t ≤ d ∧ ∃ r > (0 : ℝ), ∃ K > (0 : ℝ),
      ∀ᵐ w ∂P, ∀ᶠ n in atTop, ∀ m x : ℝ, |m| ≤ r → |x| ≤ r →
        |(∑ i ∈ Finset.range n, bothCut q t m x (s.obs i w)) +
          n * info q.2.1 q.2.2 2 2 * x ^ 2 / 2| ≤ n * (K * m ^ 2 + ε * x ^ 2) := by
  exact central_axis fastAxisBoth (by simp [fastAxisBoth]) s hq ht hr hd he

end Asymptotics.FKMLMixed
