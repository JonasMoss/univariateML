module

public import Asymptotics.Families.GB2EdgePenalty
public import Mathlib.Algebra.Order.Floor.Ring
import Mathlib.Tactic.Linarith

set_option linter.style.header false

/-! # Controlling the GB2 endpoint location by a single rank

When the two relative widths sum to one, each observation before a
fixed rank costs at least the positive part of the scaled contact
minus the depth at that rank. Taking twice the total width as the
rank makes the contact cost grow faster than its likelihood reward.

## Deviations

The bounds are deterministic. The sequence result assumes the depth
law at one rank. Observations are sorted and numbered from zero.
-/

@[expose] public section
open Set Filter Topology
namespace Asymptotics.GB2Edge

theorem contact_bound {N j : ℕ} {Y : ℕ → ℝ} {u k w b c a : ℝ}
    (hu : 0 ≤ u) (hk : 0 ≤ k) (hwid : u + k = 1) (hw : 0 < w)
    (ha : 1 ≤ a) (hord : MonotoneOn Y (Iio N)) (hj : j < N) (hjw : 2 * w ≤ (j : ℝ) + 1)
    (hfit : a * (∑ i ∈ Finset.range N, penalty u k (Y i / w - b)) ≤ w * (b + c)) :
    -c ≤ b ∧ b ≤ 2 * (Y j / w) + c := by
  let P (i : ℕ) := penalty u k (Y i / w - b)
  have hP (i : ℕ) : 0 ≤ P i := penalty_nonneg hu hk _
  have hsum : 0 ≤ ∑ i ∈ Finset.range N, P i := Finset.sum_nonneg fun i _ ↦ hP i
  have hfit' : (∑ i ∈ Finset.range N, P i) ≤ w * (b + c) :=
    (le_mul_of_one_le_left hsum ha).trans hfit
  have hlow : b - Y j / w ≤ P j := by
    have h := penalty_lower hu hk (by rw [hwid]; exact one_pos) (Y j / w - b)
    rwa [hwid, one_mul, neg_sub] at h
  have hrank : 2 * w * (b - Y j / w) ≤ w * (b + c) := by
    calc
      _ ≤ 2 * w * P j := mul_le_mul_of_nonneg_left hlow (by positivity)
      _ ≤ ((j : ℝ) + 1) * P j := mul_le_mul_of_nonneg_right hjw (hP j)
      _ = ∑ _i ∈ Finset.range (j+1), P j := by simp
      _ ≤ ∑ i ∈ Finset.range (j+1), P i := by
        apply Finset.sum_le_sum
        intro i hi
        have hij := Nat.le_of_lt_succ (Finset.mem_range.mp hi)
        exact penalty_anti hu hk (sub_le_sub_right
          (div_le_div_of_nonneg_right (hord (hij.trans_lt hj) hj hij) hw.le) _)
      _ ≤ ∑ i ∈ Finset.range N, P i := Finset.sum_le_sum_of_subset_of_nonneg
        (Finset.range_mono hj) (fun i _ _ ↦ hP i)
      _ ≤ _ := hfit'
  have hb : 0 ≤ b+c := nonneg_of_mul_nonneg_right (hsum.trans hfit') hw
  have hupp : 2 * (b - Y j / w) ≤ b+c := by
    apply (mul_le_mul_iff_right₀ hw).mp
    linarith only [hrank]
  constructor <;> linarith only [hb, hupp]

theorem contact_bounds {N : ℕ → ℕ} {Y : ℕ → ℕ → ℝ} {u k w b c a : ℕ → ℝ} {C : ℝ}
    (hu : ∀ᶠ n in atTop, 0 ≤ u n) (hk : ∀ᶠ n in atTop, 0 ≤ k n)
    (hwid : ∀ᶠ n in atTop, u n + k n = 1) (tw : Tendsto w atTop atTop)
    (ha : ∀ᶠ n in atTop, 1 ≤ a n) (hord : ∀ᶠ n in atTop, MonotoneOn (Y n) (Iio (N n)))
    (tn : Tendsto (fun n ↦ (N n : ℝ) / w n) atTop atTop)
    (ty : Tendsto (fun n ↦ Y n ⌊2 * w n⌋₊ / w n) atTop (𝓝 2))
    (tc : Tendsto c atTop (𝓝 C))
    (hfit : ∀ᶠ n in atTop, a n * (∑ i ∈ Finset.range (N n),
      penalty (u n) (k n) (Y n i / w n - b n)) ≤ w n * (b n + c n)) :
    ∀ᶠ n in atTop, -C-1 ≤ b n ∧ b n ≤ 5+C := by
  filter_upwards [hu,hk,hwid,tw.eventually (eventually_gt_atTop 0),ha,hord,
    tn.eventually (eventually_gt_atTop 2),ty.eventually_lt_const (show (2:ℝ) < 9/4 by norm_num),
    tc.eventually_lt_const (show C < C+1/2 by linarith),hfit]
    with n hun hkn hwidn hwn han hordn htn hty htc hfitn
  have hj : ⌊2 * w n⌋₊ < N n :=
    (Nat.floor_lt (by positivity : 0 ≤ 2 * w n)).mpr ((lt_div_iff₀ hwn).mp htn)
  obtain ⟨hl,hr⟩ := contact_bound hun hkn hwidn hwn han hordn hj
    (Nat.lt_floor_add_one _).le hfitn
  constructor <;> linarith only [hl,hr,hty,htc]

end Asymptotics.GB2Edge
end
