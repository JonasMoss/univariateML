module

public import Asymptotics.Families.GB2EdgeAxisScore
public import Asymptotics.Families.GB2EdgeAxisCost
public import Asymptotics.Families.GB2EdgeAxisNorm

set_option linter.style.header false

/-! # A finite-sample comparison with a double Pareto join

For sorted marks, center a double Pareto fit at mark j. The first j
penalties have a linear lower bound. At the join itself the strict
slope margin gives an additional cost proportional to the smoothing
width. This cost dominates the change in normalization near the axis.

## Deviations

The slope margin is an input to the finite inequality. Both contact
and the positive smoothing width of the competing fit are unrestricted.
-/

@[expose] public section
open Real Set Filter Topology
namespace Asymptotics.GB2Edge
noncomputable section

variable {y : ℕ → ℝ} {n j : ℕ} {u k δ τ r : ℝ}

private theorem penalty_difference (hy : MonotoneOn y (Iio n)) (hj : j < n)
    (hu : 0 < u) (hk : 0 < k) (hd : 0 < δ) (hl : δ ≤ τ) (hh : τ ≤ 1 - δ) (d : ℝ) :
    (j + τ) * (d - y j) + (δ * log 2 - (j + 1 : ℝ) * log (1+u/k))*u ≤
      k * ((∑ i ∈ Finset.range n, penalty u k (y i - d)) -
        ∑ i ∈ Finset.range n, penalty 0 k (y i - y j)) := by
  let C (i : ℕ) := k * (penalty u k (y i - d) - penalty 0 k (y i - y j))
  have hz (i : ℕ) (hi : j ≤ i) (hin : i < n) : penalty 0 k (y i - y j) = 0 := by
    have he := hy (mem_Iio.mpr hj) (mem_Iio.mpr hin) hi
    simp [penalty,he]
  have he : j * ((d - y j) - log (1+u/k)*u) ≤ ∑ i ∈ Finset.range j, C i := by
    have hc (a : ℝ) : j * a = ∑ _i ∈ Finset.range j, a := by simp
    rw [hc]
    apply Finset.sum_le_sum
    intro i hi
    have hji := Finset.mem_range.mp hi
    have hi' := hy (mem_Iio.mpr (hji.trans hj)) (mem_Iio.mpr hj) hji.le
    have h := earlier_cost hu hk (d - y i)
    rw [neg_sub] at h
    have hh' : k * penalty 0 k (y i - y j) = y j - y i := by
      simp [penalty, max_eq_left (sub_nonneg.mpr hi'), mul_div_cancel₀ _ hk.ne']
    unfold C
    rw [mul_sub,hh']
    linarith
  have hm : τ*(d-y j) + (δ * log 2 - log (1+u/k))*u ≤ C j := by
    have h := kink_cost (D := d-y j) hu hk hd hl hh
    rw [neg_sub] at h
    simpa only [C,hz j le_rfl hj,sub_zero] using h
  have htail : ∑ i ∈ Finset.range (j+1), C i ≤ ∑ i ∈ Finset.range n, C i := by
    apply Finset.sum_le_sum_of_subset_of_nonneg (Finset.range_subset_range.mpr hj)
    intro i hi hi'
    rw [Finset.mem_range] at hi hi'
    unfold C
    rw [hz i (by omega) hi,sub_zero]
    exact mul_nonneg hk.le (penalty_nonneg hu.le hk.le _)
  rw [← Finset.sum_sub_distrib, Finset.mul_sum]
  apply le_trans _ htail
  rw [Finset.sum_range_succ]
  linarith only [he,hm]

theorem join_dominates (hy : MonotoneOn y (Iio n)) (hj : j < n)
    (hu : 0 < u) (hk : 0 < k) (hr : 0 < r) (hd : 0 < δ)
    (hl : δ ≤ 1 / (1 / k + r) - j) (hh : 1 / (1 / k + r) - j ≤ 1 - δ)
    (hc : (correction r u k - correction r 0 k) / (r * u) <
      (1 / k + r) * (δ * log 2 - (j + 1 : ℝ) * log (1 + u / k))) (d : ℝ) :
    axisScore y n r d u k < axisScore y n r (y j) 0 k := by
  have ha : 0 < 1/k + r := by positivity
  have he := mul_le_mul_of_nonneg_left (penalty_difference hy hj hu hk hd hl hh d) ha.le
  rw [add_sub_cancel, mul_add, ← mul_assoc, mul_div_cancel₀ _ ha.ne', one_mul,
    ← mul_assoc (1/k+r) k, show (1/k+r)*k = 1+r*k by field_simp] at he
  rw [← div_div] at hc
  have h := (div_lt_iff₀ hu).mp hc
  rw [sub_div] at h
  unfold axisScore
  linarith only [h,he]

/-- Any contact loses eventually, provided the limiting width is strictly
between the two consecutive ranks. -/
theorem join_eventually {N : ℕ → ℕ} {u k : ℕ → ℝ} {K : ℝ}
    (hN : Tendsto N atTop atTop) (hn : ∀ i, 0 < N i)
    (hu : ∀ i, 0 < u i) (hk : ∀ i, 0 < k i)
    (tu : Tendsto u atTop (𝓝 0)) (tk : Tendsto k atTop (𝓝 K))
    (hl : (j : ℝ) < K) (hh : K < (j : ℝ) + 1) :
    ∀ᶠ i in atTop, ∀ (y : ℕ → ℝ), MonotoneOn y (Iio (N i)) → ∀ d : ℝ,
      axisScore y (N i) (1/N i) d (u i) (k i) <
        axisScore y (N i) (1/N i) (y j) 0 (k i) := by
  let r := fun i ↦ 1 / (N i : ℝ)
  have hr (i) : 0 < r i := div_pos one_pos (Nat.cast_pos.mpr (hn i))
  have tr : Tendsto r atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop (tendsto_natCast_atTop_atTop.comp hN)
  have hK := lt_of_le_of_lt (Nat.cast_nonneg _) hl
  let δ := min (K - j) (1 - (K - j)) / 2
  have hm : 0 < min (K - j) (1 - (K - j)) := lt_min (by linarith) (by linarith)
  have hd : 0 < δ := half_pos hm
  have h₁ : δ < K - j := (half_lt_self hm).trans_le (min_le_left _ _)
  have h₂ : K - j < 1 - δ := by
    have h : δ < 1 - (K - j) := (half_lt_self hm).trans_le (min_le_right _ _)
    linarith
  have ha := (tendsto_const_nhds (x := (1:ℝ)) |>.div tk hK.ne').add tr
  rw [add_zero] at ha
  have ht := ((tendsto_const_nhds (x := (1:ℝ))).div ha (by positivity)).sub_const (j:ℝ)
  rw [one_div_one_div] at ht
  have hb := ((tu.div tk hK.ne').const_add 1).log (by simp)
  have he := ha.mul ((hb.const_mul ((j:ℝ)+1)).const_sub (δ * log 2))
  simp only [zero_div,add_zero,log_one,mul_zero,sub_zero] at he
  have hc := kink_correction hr hu hk hK tr tu tk
  have hp : 0 < 1/K * (δ * log 2) := by have := log_pos (by norm_num : (1:ℝ) < 2); positivity
  filter_upwards [hN.eventually (eventually_gt_atTop j),ht.eventually_const_lt h₁,
    ht.eventually_lt_const h₂,hc.eventually_lt he hp]
    with i hi h₁i h₂i hci y hy d
  exact join_dominates hy hi (hu i) (hk i) (hr i) hd h₁i.le h₂i.le hci d

end
end Asymptotics.GB2Edge
end
