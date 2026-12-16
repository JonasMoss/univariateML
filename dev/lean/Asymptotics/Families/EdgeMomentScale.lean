module

public import Asymptotics.Families.EdgeMomentGraph
public import Asymptotics.Families.EdgeMomentShift

set_option linter.style.header false

/-! # Scale equations at the edge rate

A bounded displacement of the broad scale at rate n implies a
vanishing root-n log scale, uniformly on each bounded edge window.
The mean restriction gives the displacement exactly.

## Deviations

The identity uses the oriented chart and a prescribed unit mean.
The displacement bound alone makes no exact selection claim.
-/

@[expose] public section

open MeasureTheory ProbabilityTheory Set Filter Topology Real
namespace Asymptotics.ThinEdge

variable {c H : ℝ} {b : ℕ → ℝ → ℝ → ℝ}

theorem smallScale_of_displacement
    (h : ∀ B : ℝ, 0 < B → ∃ K > 0, ∀ᶠ n : ℕ in atTop, ∀ D A : ℝ,
      |D| ≤ B → 0 ≤ A → A ≤ B → |b n D A - 1| ≤ K / n) :
    ∃ e : ℕ → ℝ, Tendsto e atTop (𝓝 0) ∧ SmallScale b e := by
  have hs := tendsto_sqrt_atTop.comp (tendsto_natCast_atTop_atTop (R := ℝ))
  have ht : Tendsto (fun n : ℕ ↦ sqrt (sqrt n)) atTop atTop := tendsto_sqrt_atTop.comp hs
  have he := ht.inv_tendsto_atTop
  refine ⟨_, he, ?_⟩
  intro B hB
  obtain ⟨K, hK, hb⟩ := h B hB
  have hk : Tendsto (fun n : ℕ ↦ K / n) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop tendsto_natCast_atTop_atTop
  filter_upwards [hb, eventually_gt_atTop 0, ht.eventually (eventually_ge_atTop (2 * K)),
    he.eventually (gt_mem_nhds hB), hk.eventually (gt_mem_nhds (by norm_num : (0:ℝ) < 1/2))]
      with n hn hn' hnK hnB hn₀ D A hD ha hA
  have hδ := hn D A hD ha hA
  have hp : 1 / 2 ≤ b n D A := by linarith [(abs_le.mp hδ).1]
  have hl := mean_log_shift hp (by norm_num : (1:ℝ)/2 ≤ 1)
  rw [log_one, sub_zero] at hl
  have hr : |sqrt n * log (b n D A)| ≤ (sqrt (sqrt n))⁻¹ := by
    rw [abs_mul, abs_of_nonneg (sqrt_nonneg _)]
    calc
      _ ≤ sqrt n * (2 * (K / n)) := mul_le_mul_of_nonneg_left
        (hl.trans (mul_le_mul_of_nonneg_left hδ (by norm_num))) (sqrt_nonneg _)
      _ = 2 * K / sqrt n := by
        have hsn : 0 < sqrt n := by positivity
        field_simp
        rw [sq_sqrt (Nat.cast_nonneg n)]
      _ ≤ sqrt (sqrt n) / sqrt n := div_le_div_of_nonneg_right hnK (sqrt_nonneg _)
      _ = _ := by
        have hsn : 0 < sqrt (sqrt n) := by positivity
        field_simp
        rw [sq_sqrt (sqrt_nonneg _)]
  refine ⟨_, hr, hr.trans hnB.le, ?_⟩
  rw [mul_div_cancel_left₀ _ (by positivity : sqrt n ≠ 0), exp_log (by linarith)]

theorem mean_smallScale (hc : 0 < c) (hH : 0 < H) :
    ∃ e : ℕ → ℝ, Tendsto e atTop (𝓝 0) ∧ SmallScale (meanScale c H) e := by
  apply smallScale_of_displacement
  intro B hB
  refine ⟨B + B / (c * H), by positivity, Eventually.of_forall ?_⟩
  intro n D A hD ha hA
  rw [meanScale, add_sub_cancel_left, abs_div, abs_of_nonneg (Nat.cast_nonneg n : (0 : ℝ) ≤ n)]
  apply div_le_div_of_nonneg_right _ (Nat.cast_nonneg n)
  apply (abs_sub _ _).trans
  rw [abs_of_nonneg ha, abs_div, abs_of_pos (mul_pos hc hH)]
  exact add_le_add hA (div_le_div_of_nonneg_right hD (mul_pos hc hH).le)

theorem meanScale_iff (hc : 0 < c) (hH : 0 < H) {n : ℕ} (hn : 0 < n) (D A b : ℝ) :
    b = meanScale c H n D A ↔ D / (n * c) + H * (b - A / n) = H := by
  have hn' : 0 < (n : ℝ) := by positivity
  unfold meanScale
  field_simp
  constructor <;> intro h <;> linarith

theorem meanScale_displacement (c H : ℝ) {n : ℕ} (hn : 0 < n) (D A : ℝ) :
    n * (meanScale c H n D A - 1) = A - D / (c * H) := by
  rw [meanScale, add_sub_cancel_left, mul_div_cancel₀ _ (by positivity : (n : ℝ) ≠ 0)]

end Asymptotics.ThinEdge
