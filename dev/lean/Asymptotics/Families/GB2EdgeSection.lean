module

public import Asymptotics.Families.GB2EdgeMarkChart
public import Asymptotics.Families.GB2EdgeResampleFour
public import Asymptotics.Families.GB2EdgeMove

set_option linter.style.header false

/-! # The centered three-mark section and its fixed tail

Replacing the first four spacings after the origin leaves the centered
tail fixed once their sum is fixed. The original strong law holds also
for the marks shifted by four indices.

## Deviations

The finite identities hold even for replacements outside the ordered
region. Only the original marks must satisfy the arrival assumptions
for the tail strong law.
-/

@[expose] public section
open Filter Topology
namespace Asymptotics.GB2Edge
noncomputable section

def tailMarks (x : Path) (i : ℕ) := marks x (i + 4)

theorem tail_arrival {x : Path} (h : Arrival (marks x)) : Arrival (tailMarks x) := by
  refine ⟨fun _ _ hij ↦ h.strict (Nat.add_lt_add_right hij 4),
    h.start.trans_le (h.strict.monotone (Nat.zero_le _)),?_⟩
  have ht := h.growth.comp (tendsto_add_atTop_nat 4)
  have hv : Tendsto (fun i : ℕ ↦ 4 / (i : ℝ)) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop tendsto_natCast_atTop_atTop
  have hs := ht.mul (hv.const_add 1)
  rw [add_zero, one_mul] at hs
  apply hs.congr'
  filter_upwards [eventually_gt_atTop (0 : ℕ)] with i hi
  change marks x (i + 4) / ((i + 4 : ℕ) : ℝ) * (1 + 4 / (i : ℝ)) =
    marks x (i + 4) / i
  push_cast
  have hpos : 0 < (i:ℝ) := Nat.cast_pos.mpr hi
  field_simp

theorem splice_tail (x : Path) (z : ℝ) (y : MarkVec) (i : ℕ) :
    marks (splice x z y) (i + 4) - marks (splice x z y) 0 =
      z + (tailMarks x i - tailMarks x 0) := by
  have h4 : marks x 4 = marks x 0 + x 1 + x 2 + x 3 + x 4 := by
    simp [marks,OrderedArrivals.times,Finset.sum_range_succ]
  unfold splice tailMarks
  simp [marks_update, Function.update_of_ne, h4, show 4 ≤ i + 4 by omega,
    show 3 ≤ i + 4 by omega, show 2 ≤ i + 4 by omega, show 1 ≤ i + 4 by omega]
  ring

theorem splice_three (x : Path) (z : ℝ) (y : MarkVec) :
    let E := marks (splice x z y)
    E 1 - E 0 = y.1 ∧ E 2 - E 0 = y.2.1 ∧ E 3 - E 0 = y.2.2 := by
  simp [marks,OrderedArrivals.times,Finset.sum_range_succ,splice,Function.update_of_ne]

end
end Asymptotics.GB2Edge
end
