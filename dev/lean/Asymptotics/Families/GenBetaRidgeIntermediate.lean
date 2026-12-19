module

public import Asymptotics.Families.GenBetaRidgeResult

set_option linter.style.header false

/-! # Likelihood exclusion on the intermediate range of powers

A fixed large lower cutoff makes the cross term small relative to
the squared box radius. At the sparse cutoff the effective sample size
still dominates the squared radius. Concavity then bounds every trial,
including rates and shapes outside the box.

## Deviations

The likelihood bound is deterministic given a score bound. It does
not assert uniform control of the random scan or cover small powers.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.GenBetaRidge
noncomputable section

open ProbabilityTheory
open scoped ENNReal

variable {n : ℕ} {a R ρ C l q : ℝ}

/-- A radius for profiling between the compact and sparse ranges. -/
def outerRadius (n : ℕ) := 2 * (radius n) ^ (5 / 16 : ℝ)

theorem outerRadius_atTop : Tendsto outerRadius atTop atTop :=
  ((tendsto_rpow_atTop (show (0 : ℝ) < 5 / 16 by norm_num)).comp
    radius_atTop).const_mul_atTop (by norm_num)

private theorem outerRadius_sq :
    Tendsto (fun n ↦ (outerRadius n)^2 / (radius n) ^ (3 / 4 : ℝ)) atTop (𝓝 0) := by
  have h := ((tendsto_rpow_neg_atTop (show (0 : ℝ) < 1 / 8 by norm_num)).comp
    radius_atTop).const_mul 4
  rw [mul_zero] at h
  refine h.congr' ?_
  filter_upwards [radius_atTop.eventually (eventually_gt_atTop 0)] with n hn
  change 4 * radius n ^ (-(1 / 8 : ℝ)) = _
  rw [outerRadius, mul_pow, sq (radius n ^ (5 / 16 : ℝ)), ← Real.rpow_add hn,
    show -(1 / 8 : ℝ) = 5 / 16 + 5 / 16 - 3 / 4 by norm_num, Real.rpow_sub hn]
  ring

private theorem scale_lower {x M : ℝ} (hR : 0 < R) (hp : 0 < ρ)
    (hb : R ^ 2 ≤ ρ ^ 2 * M) (hx : M ≤ x) :
    1 ≤ ρ / R * sqrt x := by
  rw [div_mul_eq_mul_div, le_div_iff₀ hR, one_mul]
  have hx' : 0 ≤ x := by
    have := (sq_nonneg R).trans hb
    exact (nonneg_of_mul_nonneg_right this (by positivity)).trans hx
  apply le_of_sq_le_sq _ (by positivity)
  rw [mul_pow, sq_sqrt hx']
  exact hb.trans (mul_le_mul_of_nonneg_left hx (sq_nonneg _))

private theorem intermediate_scales (hp : 0 < ρ) (hn : 0 < n) (hR : 1 ≤ R)
    (ha : 1 ≤ a) (ha' : 1 / ρ ≤ a) (hi : info / ρ ^ 2 ≤ a) (hu : a ≤ sparseCutoff n)
    (hm : 0 < (radius n) ^ (3 / 4 : ℝ))
    (hb : R ^ 2 ≤ ρ ^ 2 * ((radius n) ^ (3 / 4 : ℝ) * min 1 info)) :
    Scales n a (ρ / R) ρ := by
  have ha₀ := zero_lt_one.trans_le ha
  have hr := zero_lt_one.trans_le hR
  have hn' : 0 < (n : ℝ) := by positivity
  have hu' := (le_div_iff₀ hm).mp hu
  have hd := info_pos
  refine ⟨hn, ha, by positivity, (div_le_iff₀ ha₀).mpr ?_, scale_lower hr hp hb ?_,
    scale_lower hr hp hb ?_, ?_⟩
  · linarith only [(div_le_iff₀ hp).mp ha']
  · exact (mul_le_of_le_one_right hm.le (min_le_left _ _)).trans
      ((le_mul_of_one_le_left hm.le ha).trans hu')
  · rw [le_div_iff₀ ha₀]
    have h := mul_le_mul_of_nonneg_left (min_le_right 1 info) hm.le
    linarith only [mul_le_mul_of_nonneg_right h ha₀.le, mul_le_mul_of_nonneg_right hu' hd.le]
  rw [sqrt_le_iff, mul_pow, sq_sqrt hn'.le]
  refine ⟨by positivity, (div_le_iff₀ ha₀).mpr ?_⟩
  linarith only [mul_le_mul_of_nonneg_left ((div_le_iff₀ (by positivity)).mp hi) hn'.le]

private theorem intermediate_bound (x : Fin n → ℝ) (hC : 0 < C) (hB : MixedBound C)
    (h : Scales n a (ρ / R) ρ) (hR : 1 ≤ R) (hp : 0 < ρ) (hs : ρ ≤ 1 / 2)
    (he : 16 * ((2 + 3 * C / info) * ρ) < 1)
    (hz : |bulk x| ≤ R / 2) (hx : |scan x a| ≤ R / 2) (hl : 0 < l) (hq : 0 < q) :
    gain x a l q - baseline x ≤ R ^ 2 := by
  have hr := zero_lt_one.trans_le hR
  have ha := zero_lt_one.trans_le h.power
  have hi := info_pos
  have hd : R * (ρ / R) = ρ := mul_div_cancel₀ _ hr.ne'
  have hs' := hd.le.trans hs
  have ht : 16 * tolerance C R (ρ / R) < R ^ 2 := by
    convert mul_lt_mul_of_pos_right he (sq_pos_of_pos hr) using 1
    · unfold tolerance
      field_simp
    · ring
  have hb := profile_transfer (local_concave x ha) (h.box_subset hs')
    (expansion_scales x hC hB h hR hs' hd.ge) hz hx hr (by unfold tolerance; positivity) ht
  obtain ⟨hm, hq'⟩ := coords_eq x h.sample ha hl hq
  have hu := hb.2 _ hm
  rw [hq'] at hu
  have hbase : 0 ≤ baseline x := by
    simpa [gain_one] using baseline_max x (baseline_sum_pos x h hR hs' hz) a 1 one_pos
  have hz' := pow_le_pow_left₀ (abs_nonneg _) hz 2
  have hx' := pow_le_pow_left₀ (abs_nonneg _) hx 2
  rw [sq_abs] at hz' hx'
  linarith [sq_nonneg R]

theorem intermediate :
    ∃ A ≥ (2 : ℝ), ∀ᶠ n : ℕ in atTop, ∀ (x : Fin n → ℝ) (a l q : ℝ),
      A ≤ a → a ≤ sparseCutoff n → |bulk x| ≤ outerRadius n / 2 →
      |scan x a| ≤ outerRadius n / 2 → 0 < l → 0 < q →
      gain x a l q - baseline x ≤ radius n / 2 := by
  obtain ⟨C, hC, hB⟩ := partition_bound
  have hi := info_pos
  let K := 2 + 3 * C / info
  have hk : 0 < K := by unfold K; positivity
  let ρ := min (1 / 2) (1 / (32 * K))
  have hp : 0 < ρ := by unfold ρ; positivity
  have he : 16 * (K * ρ) < 1 := by
    have h : ρ ≤ 1 / (32 * K) := min_le_right _ _
    linarith only [(le_div_iff₀ (by positivity)).mp h]
  refine ⟨max 2 (max (1 / ρ) (info / ρ ^ 2)), le_max_left _ _, ?_⟩
  filter_upwards [outerRadius_atTop.eventually (eventually_ge_atTop 1),
    radius_atTop.eventually (eventually_ge_atTop 1), eventually_gt_atTop (0 : ℕ),
    outerRadius_sq.eventually (ge_mem_nhds (show 0 < ρ ^ 2 * min 1 info by positivity)),
    outerRadius_sq.eventually (ge_mem_nhds (show (0 : ℝ) < 1 / 2 by norm_num))]
    with n hr hn hn' hb hx x a l q ha hu hz hs hl hq
  obtain ⟨ha, h1, h2⟩ := (max_le_iff.trans (and_congr_right' max_le_iff)).mp ha
  have hm : 0 < radius n ^ (3 / 4 : ℝ) := Real.rpow_pos_of_pos (zero_lt_one.trans_le hn) _
  have hh := intermediate_scales hp hn' hr (by linarith) h1 h2 hu hm
    (by linarith only [(div_le_iff₀ hm).mp hb])
  refine (intermediate_bound x hC hB hh hr hp (min_le_left _ _) he hz hs hl hq).trans ?_
  have ht : radius n ^ (3 / 4 : ℝ) ≤ radius n := by
    simpa using Real.rpow_le_rpow_of_exponent_le hn (show (3 / 4 : ℝ) ≤ 1 by norm_num)
  linarith only [ht, (div_le_iff₀ hm).mp hx]

end
end Asymptotics.GenBetaRidge
end
