module

public import Asymptotics.Families.GB2EdgeSlope

set_option linter.style.header false

/-! # Transporting the GB2 edge contact with one spacing

A shift of the contact by the same amount as the spacing changes only
the earlier penalties. This gives a finite formula for the derivative
even when the likelihood itself involves infinitely many marks.

## Deviations

The smooth derivative uses positive smoothing width. On the double
Pareto axis the argument uses only the first spacing after the minimum
and assumes a strictly positive displacement of the contact.
-/

@[expose] public section
open Real Filter Topology
namespace Asymptotics.GB2Edge
noncomputable section

def movedValue (x : Path) (p : Trial) (j : ℕ) (t : ℝ) :=
  limit (marks x) (some p) + (t - x j) - ∑ i ∈ Finset.range j,
    (penalty p.u p.k ((marks x i - marks x 0)/p.w - (p.b + (t - x j)/p.w)) -
      penalty p.u p.k ((marks x i - marks x 0)/p.w - p.b))

theorem smooth_deriv {p : Trial} (hu : 0 < p.u) (x : Path) (j : ℕ) :
    HasDerivAt (movedValue x p j) (1 - ∑ i ∈ Finset.range j,
      markSlope p (marks x i - marks x 0)) (x j) := by
  have h i := (markSlope_deriv hu (x j) (marks x i - marks x 0)).sub_const
    (penalty p.u p.k ((marks x i - marks x 0)/p.w - p.b))
  exact (((hasDerivAt_id' (x j)).sub_const (x j)).const_add (limit (marks x) (some p))).sub
    (HasDerivAt.fun_sum (u := Finset.range j) (fun i _ ↦ h i))

theorem kink_deriv {p : Trial} (hu : p.u = 0) (hb : 0 < p.b) (x : Path) :
    HasDerivAt (movedValue x p 1) (1 - 1 / p.w) (x 1) := by
  have hk : p.k = 1 := by simpa only [hu, zero_add] using p.unit
  have h := (hasDerivAt_id' (x 1)).sub_const (x 1)
  have ht := (h.div_const p.w).const_add p.b
  apply ((h.const_add (limit (marks x) (some p))).sub (ht.sub_const p.b)).congr_of_eventuallyEq
  have hh : 0 < p.b + (x 1 - x 1)/p.w := by simpa using hb
  filter_upwards [ht.continuousAt.eventually_const_lt hh] with t he
  simp [movedValue, penalty, hu, hk, max_eq_left hb.le, max_eq_left he.le]

end
end Asymptotics.GB2Edge
end
