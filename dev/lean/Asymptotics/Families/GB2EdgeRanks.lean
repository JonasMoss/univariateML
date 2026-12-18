module

public import Asymptotics.Endpoint.ArrivalSums
import Mathlib.Analysis.Asymptotics.SpecificAsymptotics
import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.Ring

set_option linter.style.header false

/-! # Centered exponential ranks at intermediate scales

Use Rényi's harmonic spacing representation of exponential order
statistics. Up to rank i the uncentered depths lie between the arrival
mark and that mark multiplied by n/(n-i). Thus on any diverging scale
below the sample size, the depth divided by the scale approaches the
rescaled rank. The scale and sample-size subsequence may depend on the path.

## Deviations

This is a deterministic result assuming the strong law for arrival
marks. The first point has index zero.
-/

@[expose] public section
open Real Set Filter Topology
namespace Asymptotics.GB2Edge
open OrderedArrivals
noncomputable section

def spacing (E : ℕ → ℝ) : ℕ → ℝ
  | 0 => E 0
  | i+1 => E (i+1) - E i

theorem times_spacing (E : ℕ → ℝ) : times (spacing E) = E := by
  funext i
  induction i with
  | zero => simp [times,spacing]
  | succ i ih =>
    unfold times at *
    rw [Finset.sum_range_succ, ih, spacing, add_sub_cancel]

theorem spacing_times (x : ℕ → ℝ) : spacing (times x) = x := by
  funext i
  cases i with
  | zero => simp [spacing,times]
  | succ i => simp only [spacing,times,Finset.sum_range_succ x (i+1),add_sub_cancel_left]

def depth (E : ℕ → ℝ) (n i : ℕ) :=
  coupled (spacing E) n i - coupled (spacing E) n 0

theorem depth_zero (E : ℕ → ℝ) (n : ℕ) : depth E n 0 = 0 := sub_self _

variable {E : ℕ → ℝ}

theorem coupled_zero (E : ℕ → ℝ) {n : ℕ} (hn : 0 < n) :
    coupled (spacing E) n 0 = E 0 := by
  simp [coupled, spacing, mul_div_cancel₀ _ (Nat.cast_pos.mpr hn : (0:ℝ) < n).ne']

theorem spacing_pos (h : StrictMono E) (h0 : 0 < E 0) (j : ℕ) : 0 < spacing E j := by
  cases j with
  | zero => exact h0
  | succ j => exact sub_pos.mpr (h (Nat.lt_succ_self j))

theorem depth_mono (h : StrictMono E) (h0 : 0 < E 0) (n : ℕ) :
    MonotoneOn (depth E n) (Iio n) := by
  intro i _ j _ hij
  apply sub_le_sub_right
  apply Finset.sum_le_sum_of_subset_of_nonneg (Finset.range_subset_range.mpr (Nat.succ_le_succ hij))
  intro k _ _
  exact mul_nonneg (Nat.cast_nonneg _) (div_nonneg (spacing_pos h h0 k).le (Nat.cast_nonneg _))

theorem depth_lower (h : StrictMono E) (h0 : 0 < E 0) {i n : ℕ} (hi : i < n) :
    E i - E 0 ≤ depth E n i := by
  rw [depth,coupled_zero E (Nat.zero_lt_of_lt hi)]
  apply sub_le_sub_right
  simpa only [times_spacing] using times_le_coupled (spacing_pos h h0) hi

private theorem coupled_upper (h : StrictMono E) (h0 : 0 < E 0) {i n : ℕ} (hi : i < n) :
    coupled (spacing E) n i ≤ (n : ℝ) * (E i / ((n-i:ℕ):ℝ)) := by
  let x := spacing E
  have he : E i = ∑ j ∈ Finset.range (i+1), x j := congrFun (times_spacing E).symm i
  rw [he, Finset.sum_div, Finset.mul_sum]
  apply Finset.sum_le_sum
  intro j hj
  have hji := Nat.le_of_lt_succ (Finset.mem_range.mp hj)
  exact mul_le_mul_of_nonneg_left (div_le_div_of_nonneg_left (spacing_pos h h0 j).le
    (Nat.cast_pos.mpr (Nat.sub_pos_of_lt hi)) (Nat.cast_le.mpr (Nat.sub_le_sub_left hji _)))
    (Nat.cast_nonneg n)

theorem depth_fixed (_hE : Tendsto (fun n ↦ E n / (n : ℝ)) atTop (𝓝 1)) (i : ℕ) :
    Tendsto (fun n ↦ depth E n i) atTop (𝓝 (E i - E 0)) := by
  simpa only [times_spacing,depth] using
    (coupled_tendsto (spacing E) i).sub (coupled_tendsto (spacing E) 0)

variable (h : StrictMono E) (h0 : 0 < E 0)
    (hE : Tendsto (fun n ↦ E n / (n : ℝ)) atTop (𝓝 1)) {N : ℕ → ℕ} (hN : Tendsto N atTop atTop)

include h h0 hE hN in
theorem depth_growth {w : ℕ → ℝ} (hw : Tendsto w atTop atTop)
    (hnw : Tendsto (fun n ↦ (N n : ℝ) / w n) atTop atTop) (v : ℝ) (hv : 0 < v) :
    Tendsto (fun n ↦ depth E (N n) ⌊w n*v⌋₊ / w n) atTop (𝓝 v) := by
  let j (n : ℕ) := ⌊w n*v⌋₊
  have t := hw.atTop_mul_const hv
  have tj : Tendsto j atTop atTop := tendsto_nat_floor_atTop.comp t
  have tJ : Tendsto (fun n ↦ (j n : ℝ) / w n) atTop (𝓝 v) := by
    have ht := (tendsto_nat_floor_div_atTop.comp t).mul_const v
    rw [one_mul] at ht
    apply ht.congr'
    filter_upwards [hw.eventually (eventually_gt_atTop 0)] with n hn
    change (j n : ℝ)/(w n*v) * v = _
    field_simp
  have te : Tendsto (fun n ↦ E (j n) / w n) atTop (𝓝 v) := by
    have ht := (hE.comp tj).mul tJ
    rw [one_mul] at ht
    apply ht.congr'
    filter_upwards [tj.eventually (eventually_gt_atTop 0)] with n hn
    have hj : 0 < (j n : ℝ) := Nat.cast_pos.mpr hn
    simp only [Function.comp_apply]
    field_simp
  have t0 := (tendsto_const_nhds (x := E 0)).div_atTop hw
  have tm := te.sub t0
  have tp := te.div ((tJ.div_atTop hnw).const_sub 1) (by simp)
  rw [sub_zero] at tm
  rw [sub_zero,div_one] at tp
  have hj : ∀ᶠ n in atTop, j n < N n := by
    filter_upwards [tJ.eventually_lt_const (lt_add_one v),
      hnw.eventually (eventually_gt_atTop (v+1)), hw.eventually (eventually_gt_atTop 0)]
      with n hl hr hn
    exact Nat.cast_lt.mp ((div_lt_div_iff_of_pos_right hn).mp (hl.trans hr))
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tm tp
  · filter_upwards [hj,hw.eventually (eventually_gt_atTop 0)] with n hi hn
    rw [← sub_div]
    exact div_le_div_of_nonneg_right (depth_lower h h0 hi) hn.le
  · filter_upwards [hj,hw.eventually (eventually_gt_atTop 0),
      hN.eventually (eventually_gt_atTop 0)] with n hi hn hNn
    rw [depth, coupled_zero E hNn]
    refine le_trans (div_le_div_of_nonneg_right
      ((sub_le_self _ h0.le).trans (coupled_upper h h0 hi)) hn.le) ?_
    rw [Nat.cast_sub hi.le]
    have hn' : 0 < (N n : ℝ) := Nat.cast_pos.mpr hNn
    apply le_of_eq
    rw [Pi.div_apply, div_div_div_cancel_right₀ hn.ne',
      show 1 - (j n : ℝ)/(N n : ℝ) = ((N n : ℝ) - (j n : ℝ))/(N n : ℝ) by
        rw [sub_div, div_self hn'.ne'], div_div_eq_mul_div]
    change (N n : ℝ) * (E (j n) / _) / _ = _
    ring

include h h0 hE hN in
theorem depth_growth_scaled {w ρ : ℕ → ℝ} (hw : Tendsto w atTop atTop)
    (hnw : Tendsto (fun n ↦ (N n : ℝ) / w n) atTop atTop) (hρ : Tendsto ρ atTop (𝓝 1))
    (v : ℝ) (hv : 0 < v) :
    Tendsto (fun n ↦ ρ n * depth E (N n) ⌊w n*v⌋₊ / w n) atTop (𝓝 v) := by
  simpa only [one_mul, mul_div_assoc] using (hρ.mul (depth_growth h h0 hE hN hw hnw v hv))

end
end Asymptotics.GB2Edge
end
