module

public import Asymptotics.Families.EdgeMoment

set_option linter.style.header false

/-! # Cost of moving the broad scale to hard contact

On the mean constraint, a trial at the first observation with zero width
changes the broad scale by at most the narrow width plus a multiple of
the join displacement. A small scale slope makes the cost smaller than
the respective width and join margins.

## Deviations

These are deterministic bounds on a local window with positive broad
scale. They hold for any positive constant in the mean equation.
-/

public section

open Filter Real Topology
namespace Asymptotics.ThinEdge

theorem mean_log_shift {x y : ℝ} (hx : 1 / 2 ≤ x) (hy : 1 / 2 ≤ y) :
    |log x - log y| ≤ 2 * |x - y| := by
  have step {a b : ℝ} (ha : 1 / 2 ≤ a) (hb : 1 / 2 ≤ b) :
      log a - log b ≤ 2 * |a - b| := by
    have h : 0 < a := by linarith
    have h' : 0 < b := by linarith
    rw [← log_div h.ne' h'.ne']
    apply (log_le_sub_one_of_pos (div_pos h h')).trans
    rw [sub_le_iff_le_add, div_le_iff₀ h']
    nlinarith only [mul_le_mul_of_nonneg_left hb (abs_nonneg (a - b)), le_abs_self (a - b)]
  have hs := step hy hx
  rw [abs_sub_comm y x] at hs
  exact abs_le.mpr ⟨by linarith, step hx hy⟩

variable {c H D A Y B t u μ ε : ℝ} {n : ℕ}

theorem mean_scale_shift (hn : 0 < n) (hc : 0 < c) (hH : 0 < H)
    (ha : 0 ≤ A) (ht : 1 / 2 ≤ exp t) (hu : 1 / 2 ≤ exp u)
    (he : exp t = meanScale c H n D A) (hf : exp u = meanScale c H n Y 0)
    (hp : 0 < ε) (hw : 2 * ε ≤ 1 / 8) (hj : 2 * ε ≤ μ * (c * H)) :
    n * ε * |t - u| ≤ A / 8 + μ * |D - Y| := by
  have hn' : 0 < (n : ℝ) := by positivity
  have hh := mean_log_shift ht hu
  rw [log_exp, log_exp, he, hf, show meanScale c H n D A - meanScale c H n Y 0 =
    (A - (D - Y) / (c * H)) / n by unfold meanScale; ring, abs_div, abs_of_pos hn'] at hh
  apply (mul_le_mul_of_nonneg_left hh (by positivity : 0 ≤ n * ε)).trans
  rw [show n * ε * (2 * (|A - (D - Y) / (c * H)| / n)) =
    2 * ε * |A - (D - Y) / (c * H)| by field_simp]
  apply (mul_le_mul_of_nonneg_left (abs_sub _ _) (by positivity : 0 ≤ 2 * ε)).trans
  rw [abs_of_nonneg ha, abs_div, abs_of_pos (mul_pos hc hH), mul_add]
  apply add_le_add
  · linarith only [mul_le_mul_of_nonneg_right hw ha]
  rw [← mul_div_assoc, div_le_iff₀ (mul_pos hc hH)]
  linarith only [mul_le_mul_of_nonneg_right hj (abs_nonneg (D - Y))]

theorem mean_contact_near (hc : 0 < c) (hH : 0 < H) {δ : ℝ} (hd : 0 < δ) (B : ℝ) :
    ∀ᶠ n : ℕ in atTop, ∀ Y : ℝ, |Y| ≤ B →
      |Y / (n * c)| ≤ δ ∧ 1 / 2 ≤ meanScale c H n Y 0 ∧
      |log (meanScale c H n Y 0)| ≤ δ := by
  have ht : Tendsto (fun n : ℕ ↦ (B / c) / n) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop tendsto_natCast_atTop_atTop
  have hh : 0 < min δ (min (H / 2) (δ * H / 2)) := by positivity
  filter_upwards [ht.eventually (gt_mem_nhds hh), eventually_gt_atTop 0] with n h hn Y hy
  have hy' : |Y / (n * c)| < min δ (min (H / 2) (δ * H / 2)) := by
    rw [abs_div, abs_of_pos (by positivity : 0 < (n : ℝ) * c), mul_comm (n : ℝ) c, ← div_div]
    exact (div_le_div_of_nonneg_right (div_le_div_of_nonneg_right hy hc.le)
      (Nat.cast_nonneg n)).trans_lt h
  obtain ⟨h₁, h₂⟩ := lt_min_iff.mp hy'
  obtain ⟨h₂,h₃⟩ := lt_min_iff.mp h₂
  have he : |meanScale c H n Y 0 - 1| = |Y / (n * c)| / H := by
    rw [show meanScale c H n Y 0 - 1 = -(Y / (n * c) / H) by unfold meanScale; ring,
      abs_neg, abs_div _ H, abs_of_pos hH]
  have hl : 1 / 2 ≤ meanScale c H n Y 0 := by
    have hb : |meanScale c H n Y 0 - 1| ≤ 1 / 2 := by
      rw [he, div_le_iff₀ hH]
      linarith
    linarith [(abs_le.mp hb).1]
  refine ⟨h₁.le, hl, ?_⟩
  have hm := mean_log_shift hl (show (1 : ℝ) / 2 ≤ 1 by norm_num)
  rw [log_one, sub_zero, he] at hm
  apply hm.trans
  rw [← mul_div_assoc, div_le_iff₀ hH]
  linarith

end Asymptotics.ThinEdge
