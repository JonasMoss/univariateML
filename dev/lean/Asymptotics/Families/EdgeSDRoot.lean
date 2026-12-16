module

public import Asymptotics.Families.EdgeMomentFamilies

set_option linter.style.header false

/-! # Local broad width with standard deviation and shape held

For a narrow width below one, the standard deviation equation has
one positive root. Its displacement from one is linear in narrow
width up to an explicit quadratic remainder.

## Deviations

The local formula is totalized using real square root. It need not
describe the entire feasible set away from zero. For each negative
quadratic cross coefficient some narrow width above one yields two
distinct positive broad widths.
-/

@[expose] public section

open Real
namespace Asymptotics.ThinEdge

noncomputable def sdRoot (q a : ℝ) :=
  sqrt (1 + ((q / 2) ^ 2 - 1) * a ^ 2) - q / 2 * a

@[simp] theorem sdRoot_zero (q : ℝ) : sdRoot q 0 = 1 := by simp [sdRoot]

private theorem sdRadical_sq (q : ℝ) {a : ℝ} (ha : 0 ≤ a) (ha' : a ≤ 1) :
    sqrt (1 + ((q / 2) ^ 2 - 1) * a ^ 2) ^ 2 = 1 + ((q / 2) ^ 2 - 1) * a ^ 2 :=
  sq_sqrt (by nlinarith only [sq_nonneg (q / 2 * a), mul_le_mul_of_nonneg_left ha' ha, ha'])

theorem sdRoot_local {q a b : ℝ} (ha : 0 ≤ a) (ha' : a < 1) (hb : 0 < b) :
    b ^ 2 + q * a * b + a ^ 2 = 1 ↔ b = sdRoot q a := by
  have hs := sdRadical_sq q ha ha'.le
  unfold sdRoot
  constructor
  · intro he
    have ht : 0 < b + q / 2 * a := by
      apply pos_of_mul_pos_left _ hb.le
      nlinarith only [he, sq_nonneg b, mul_le_mul_of_nonneg_left ha'.le ha, ha']
    rw [eq_sub_iff_add_eq, ← sqrt_sq ht.le]
    congr 1
    nlinarith only [he]
  · intro he
    rw [he]
    nlinarith only [hs]

theorem sdRoot_remainder (q : ℝ) {a : ℝ} (ha : 0 ≤ a) (ha' : a ≤ 1) :
    |sdRoot q a - 1 + q / 2 * a| ≤ |(q / 2) ^ 2 - 1| * a ^ 2 := by
  let r := sqrt (1 + ((q / 2) ^ 2 - 1) * a ^ 2)
  have hr : 0 ≤ r := sqrt_nonneg _
  have hs : r ^ 2 = 1 + ((q / 2) ^ 2 - 1) * a ^ 2 := sdRadical_sq q ha ha'
  rw [show sdRoot q a - 1 + q / 2 * a = r - 1 by unfold sdRoot r; ring]
  calc
    _ ≤ |r - 1| * |r + 1| := le_mul_of_one_le_right (abs_nonneg _) (by
      rw [abs_of_nonneg (by linarith : 0 ≤ r + 1)]
      linarith)
    _ = _ := by
      rw [← abs_mul, show (r - 1) * (r + 1) = ((q / 2) ^ 2 - 1) * a ^ 2 by linarith,
        abs_mul, abs_of_nonneg (sq_nonneg a)]

theorem sdRoot_lip (q : ℝ) :
    ∃ K > 0, ∃ d > 0, ∀ a : ℝ, 0 ≤ a → a ≤ d → |sdRoot q a - 1| ≤ K * a := by
  refine ⟨|(q / 2) ^ 2 - 1| + |q / 2| + 1, by positivity, 1, one_pos, ?_⟩
  intro a ha ha'
  have hr := sdRoot_remainder q ha ha'
  have ht := abs_sub (sdRoot q a - 1 + q / 2 * a) (q / 2 * a)
  rw [add_sub_cancel_right, abs_mul, abs_of_nonneg ha] at ht
  have hx : a ^ 2 ≤ a := by nlinarith
  nlinarith only [ht, hr, ha, mul_le_mul_of_nonneg_left hx (abs_nonneg ((q / 2) ^ 2 - 1))]

theorem sdRoot_two {q : ℝ} (hq : q < 0) :
    ∃ a > (1 : ℝ), ∃ b > (0 : ℝ), b < sdRoot q a ∧
      b ^ 2 + q * a * b + a ^ 2 = 1 ∧
      sdRoot q a ^ 2 + q * a * sdRoot q a + a ^ 2 = 1 := by
  let a := sqrt (1 + (q / 2) ^ 2 / 2)
  have ha : a ^ 2 = 1 + (q / 2) ^ 2 / 2 := sq_sqrt (by positivity)
  have hq' : 0 < (q / 2) ^ 2 := sq_pos_of_ne_zero (by linarith)
  have hap : 1 < a := by nlinarith [show 0 ≤ a from sqrt_nonneg _]
  let r := sqrt (1 + ((q / 2) ^ 2 - 1) * a ^ 2)
  have ht : 0 < 1 + ((q / 2) ^ 2 - 1) * a ^ 2 := by
    nlinarith only [ha, hq', mul_lt_mul_of_pos_left (show 1 < a ^ 2 by nlinarith) hq']
  have hr : 0 < r := sqrt_pos.mpr ht
  have hs : r ^ 2 = 1 + ((q / 2) ^ 2 - 1) * a ^ 2 := sq_sqrt ht.le
  have hneg : q / 2 * a < 0 := mul_neg_of_neg_of_pos (by linarith) (by linarith)
  refine ⟨a, hap, -r - q / 2 * a, ?_, ?_, ?_, ?_⟩
  · nlinarith only [ha, hq', hs, hneg, hr]
  · change -r - q / 2 * a < r - q / 2 * a
    linarith only [hr]
  · nlinarith only [hs]
  · change (r - q / 2 * a) ^ 2 + q * a * (r - q / 2 * a) + a ^ 2 = 1
    nlinarith only [hs]

end Asymptotics.ThinEdge
