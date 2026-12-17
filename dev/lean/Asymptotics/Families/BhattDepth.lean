module

public import Asymptotics.Families.BhattRace
public import Asymptotics.Families.LeftEMGEdgeUnique

set_option linter.style.header false

/-! # Radial depths on the uniform Bhattacharjee face

The distance from either endpoint in units of the full interval length
is half the radial deficit. On the common exponential path the scaled
depths converge at every fixed rank to arrivals of rate two. A linear
lower bound controls all ranks and an upper bound with a sharper slope
controls the first sixty-fourth of each row.

## Deviations

These deterministic statements assume a positive path with the growth
bounds in `LeftEMGEdgeUnique.good`. They concern radial ranks before
separating the signs. The affine intercepts can depend on the path.
-/

@[expose] public section
open Real Set Filter Topology
namespace Asymptotics.BhattDepth
open BhattRace (clock radius)
open LeftEMGEdgeUnique (good)
open Twopiece4GedRaceConvergence (gap)

noncomputable def depth (n i : ℕ) (x : ℕ → ℝ) := (n : ℝ) / 2 * (1 - radius n i x)

noncomputable def arrival (x : ℕ → ℝ) (i : ℕ) :=
  (∑ j ∈ Finset.range (i + 1), x j) / 2

variable {x : ℕ → ℝ} {n i j : ℕ}

theorem arrival_pos (hx : x ∈ good) (i : ℕ) : 0 < arrival x i :=
  div_pos (Finset.sum_pos (fun j _ ↦ hx.1 j) (by simp)) (by norm_num)

theorem arrival_strictMono (hx : x ∈ good) : StrictMono (arrival x) := by
  apply strictMono_nat_of_lt_succ
  intro i
  unfold arrival
  rw [Finset.sum_range_succ x (i + 1)]
  linarith only [hx.1 (i + 1)]

theorem arrival_mono (hx : x ∈ good) : Monotone (arrival x) :=
  (arrival_strictMono hx).monotone

private theorem denom (hi : i < n) : 0 < (n : ℝ) - i :=
  sub_pos.mpr (by exact_mod_cast hi)

theorem arrival_le_clock (hx : x ∈ good) (hi : i < n) :
    2 * arrival x i ≤ clock n i x := by
  rw [arrival, mul_div_cancel₀ _ (by norm_num : (2 : ℝ) ≠ 0), clock]
  apply Finset.sum_le_sum
  intro k hk
  have hki := Nat.le_of_lt_succ (Finset.mem_range.mp hk)
  rw [le_div_iff₀ (denom (hki.trans_lt hi)), mul_comm (n : ℝ)]
  exact mul_le_mul_of_nonneg_left (sub_le_self _ (Nat.cast_nonneg _)) (hx.1 k).le

theorem clock_pos (hx : x ∈ good) (hi : i < n) : 0 < clock n i x :=
  lt_of_lt_of_le (by positivity [arrival_pos hx i]) (arrival_le_clock hx hi)

private theorem clock_mono (hx : x ∈ good) (hij : i ≤ j) (hj : j < n) :
    clock n i x ≤ clock n j x := by
  apply Finset.sum_le_sum_of_subset_of_nonneg (Finset.range_subset_range.mpr
    (Nat.succ_le_succ hij))
  intro k hk _
  have hkj := Nat.le_of_lt_succ (Finset.mem_range.mp hk)
  exact div_nonneg (mul_nonneg (Nat.cast_nonneg _) (hx.1 k).le) (denom (hkj.trans_lt hj)).le

theorem depth_strict (hx : x ∈ good) (hij : i < j) (hj : j < n) :
    depth n i x < depth n j x := by
  have hn : 0 < (n : ℝ) := Nat.cast_pos.mpr (by omega)
  have h : clock n i x < clock n j x := by
    apply lt_of_lt_of_le _ (clock_mono hx (show i + 1 ≤ j from hij) hj)
    unfold clock
    rw [Finset.sum_range_succ _ (i + 1)]
    exact lt_add_of_pos_right _ (div_pos (mul_pos hn (hx.1 _)) (denom (by omega)))
  exact mul_lt_mul_of_pos_left
    (sub_lt_sub_left (exp_lt_exp.mpr (div_lt_div_of_pos_right (neg_lt_neg h) hn)) _)
    (by positivity : 0 < (n : ℝ) / 2)

theorem depth_mono (hx : x ∈ good) (hij : i ≤ j) (hj : j < n) :
    depth n i x ≤ depth n j x := by
  rcases hij.eq_or_lt with rfl | h
  · exact le_rfl
  · exact (depth_strict hx h hj).le

theorem depth_pos (hx : x ∈ good) (hi : i < n) : 0 < depth n i x := by
  have hn : 0 < (n : ℝ) := Nat.cast_pos.mpr (by omega)
  apply mul_pos (by positivity : 0 < (n : ℝ) / 2)
  exact sub_pos.mpr (exp_lt_one_iff.mpr (div_neg_of_neg_of_pos
    (neg_neg_of_pos (clock_pos hx hi)) hn))

theorem depth_lt (hi : i < n) : depth n i x < (n : ℝ) / 2 := by
  have hn : 0 < (n : ℝ) := Nat.cast_pos.mpr (by omega)
  unfold depth radius
  simpa only [mul_one] using mul_lt_mul_of_pos_left
    (sub_lt_self (1 : ℝ) (exp_pos (-clock n i x / n))) (show 0 < (n : ℝ) / 2 by positivity)

private theorem comparison (hx : x ∈ good) (hi : i < n) :
    (clock n i x / 2) / (1 + clock n i x / n) ≤ depth n i x ∧
      depth n i x ≤ clock n i x / 2 := by
  have hn : 0 < (n : ℝ) := Nat.cast_pos.mpr (by omega)
  let u := clock n i x / n
  have hu : 0 < u := div_pos (clock_pos hx hi) hn
  have hc : clock n i x / 2 = (n : ℝ) / 2 * u := by
    unfold u
    field_simp
  rw [depth, radius, neg_div, hc, mul_div_assoc]
  constructor
  · apply mul_le_mul_of_nonneg_left _ (by positivity)
    change u / (1 + u) ≤ 1 - exp (-u)
    rw [exp_neg, ← one_div, le_sub_comm]
    calc
      _ ≤ 1 / (1 + u) := one_div_le_one_div_of_le (by positivity)
        (by linarith only [add_one_le_exp u])
      _ = _ := by field_simp; ring
  · apply mul_le_mul_of_nonneg_left _ (by positivity)
    change 1 - exp (-u) ≤ u
    linarith only [add_one_le_exp (-u)]

theorem clock_limit (x : ℕ → ℝ) (i : ℕ) :
    Tendsto (fun n ↦ clock n i x) atTop (𝓝 (2 * arrival x i)) := by
  rw [arrival, mul_div_cancel₀ _ (by norm_num : (2 : ℝ) ≠ 0)]
  unfold clock
  apply tendsto_finsetSum
  intro j _
  have hj := (tendsto_const_nhds (x := (j : ℝ))).div_atTop tendsto_natCast_atTop_atTop
  have h := (tendsto_const_nhds (x := x j)).div (hj.const_sub 1) (by norm_num)
  rw [sub_zero, div_one] at h
  apply h.congr'
  filter_upwards [eventually_gt_atTop j] with n hn
  have hn' : 0 < (n : ℝ) := Nat.cast_pos.mpr (by omega)
  dsimp
  rw [show 1 - (j : ℝ) / n = (n - (j : ℝ)) / n by field_simp, div_div_eq_mul_div, mul_comm]

theorem depth_limit (hx : x ∈ good) (i : ℕ) :
    Tendsto (fun n ↦ depth n i x) atTop (𝓝 (arrival x i)) := by
  have h := clock_limit x i
  have hh := h.div_const 2
  rw [mul_div_cancel_left₀ _ (by norm_num : (2 : ℝ) ≠ 0)] at hh
  have hl := hh.div ((h.div_atTop tendsto_natCast_atTop_atTop).const_add 1) (by norm_num)
  rw [add_zero, div_one] at hl
  exact tendsto_of_tendsto_of_tendsto_of_le_of_le' hl hh
    ((eventually_gt_atTop i).mono fun _ hn ↦ (comparison hx hn).1)
    ((eventually_gt_atTop i).mono fun _ hn ↦ (comparison hx hn).2)

theorem arrival_succ (x : ℕ → ℝ) (i : ℕ) :
    arrival x (i + 1) = (gap x i + x 0) / 2 := by
  rw [arrival, Finset.sum_range_succ', gap]

theorem lower (hx : x ∈ good) :
    ∃ C : ℝ, 0 ≤ C ∧ (∀ n i : ℕ, i < n → (i : ℝ) / 10 - C ≤ depth n i x) ∧
      ∀ i : ℕ, (i : ℝ) / 10 - C ≤ arrival x i := by
  obtain ⟨B,hB⟩ := LeftEMGEdgePenalty.gap_bound hx.1 hx.2.1
  let C := |B| + 1
  have hC : 0 ≤ C := by unfold C; positivity
  have ha (i : ℕ) : (i : ℝ) / 10 - C ≤ arrival x i / 2 := by
    cases i with
    | zero => norm_num; linarith only [hC, arrival_pos hx 0]
    | succ k =>
      rw [arrival_succ, Nat.cast_add, Nat.cast_one]
      unfold C
      linarith only [hB k, hx.1 0, abs_nonneg B, le_abs_self B, Nat.cast_nonneg (α := ℝ) k]
  refine ⟨C,hC,?_,fun i ↦ by linarith only [ha i, arrival_pos hx i]⟩
  intro n i hi
  have hn : 0 < (n : ℝ) := Nat.cast_pos.mpr (by omega)
  have hi' : (i : ℝ) < n := by exact_mod_cast hi
  have hc := clock_pos hx hi
  apply le_trans _ (comparison hx hi).1
  rw [le_div_iff₀ (by positivity), mul_add, mul_one]
  have h := mul_le_mul_of_nonneg_right
    (show (i : ℝ) / 10 - C ≤ n / 4 by linarith only [hC, hi', hn])
    (show 0 ≤ clock n i x / n by positivity)
  rw [show (n : ℝ) / 4 * (clock n i x / n) = clock n i x / 4 by field_simp] at h
  linarith only [h, ha i, arrival_le_clock hx hi]

theorem arrival_upper (hx : x ∈ good) :
    ∃ A : ℝ, 0 ≤ A ∧ ∀ i : ℕ, arrival x i ≤ A + 9 / 16 * i := by
  obtain ⟨A,hA,ha⟩ := hx.2.2
  refine ⟨(A + x 0) / 2, by positivity [hx.1 0], ?_⟩
  intro i
  cases i with
  | zero =>
    simp [arrival]
    linarith
  | succ k =>
    rw [arrival_succ, Nat.cast_add, Nat.cast_one]
    linarith only [ha k]

theorem upper (hx : x ∈ good) :
    ∃ A : ℝ, 0 ≤ A ∧ ∀ n i : ℕ, i < n / 64 → depth n i x ≤ A + 4 / 7 * i := by
  obtain ⟨A,hA,ha⟩ := arrival_upper hx
  refine ⟨64 / 63 * A, by positivity, ?_⟩
  intro n i hi
  have hin : i < n := by omega
  apply le_trans (comparison hx hin).2
  suffices clock n i x ≤ 64 / 63 * (2 * arrival x i) by
    linarith only [this, ha i]
  rw [arrival, mul_div_cancel₀ _ (by norm_num : (2 : ℝ) ≠ 0), clock, Finset.mul_sum]
  apply Finset.sum_le_sum
  intro k hk
  have hki := Nat.le_of_lt_succ (Finset.mem_range.mp hk)
  have hk' : (64 : ℝ) * k ≤ n := by exact_mod_cast (show 64 * k ≤ n by omega)
  rw [div_le_iff₀ (denom (hki.trans_lt hin))]
  linarith only [mul_le_mul_of_nonneg_right hk' (hx.1 k).le]

end Asymptotics.BhattDepth
end
