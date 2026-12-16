module

public import Asymptotics.Families.EdgeEmpirical
import Mathlib.Analysis.SpecialFunctions.Log.Basic

set_option linter.style.header false

/-!
# Uniform lower bound on the edge width normalizer

The logarithmic penalty is at least the width divided by the total
rescaled width. This controls the loss from replacing the logarithmic
penalty by the linear term in the empirical edge criterion.

## Deviations

The upper bound on the bulk term is a hypothesis. This comparison does
not control that term or prove that fitted widths are small.
-/

@[expose] public section

namespace Asymptotics.ThinEdge

theorem log_width {ε : ℝ} (hε : 0 < ε) :
    ∃ δ : ℝ, 0 < δ ∧ ∀ {n : ℕ}, 0 < n → ∀ {b A : ℝ}, 0 < b → b ≤ 1 + δ →
      0 ≤ A → A ≤ δ * n → (1 - ε) * A ≤ n * Real.log (1 + A / (n * b)) := by
  refine ⟨ε / 2, by positivity, ?_⟩
  intro n hn b A hb hb' hA hA'
  have hn' : 0 < (n : ℝ) := by exact_mod_cast hn
  have hd : 0 < n * b + A := by positivity
  have hu : n * b + A ≤ n * (1 + ε) := by
    linarith [mul_le_mul_of_nonneg_left hb' hn'.le]
  have hc : 1 - ε ≤ 1 / (1 + ε) :=
    (le_div_iff₀ (by positivity : 0 < 1 + ε)).mpr (by nlinarith [sq_nonneg ε])
  calc
    _ ≤ 1 / (1 + ε) * A := mul_le_mul_of_nonneg_right hc hA
    _ = n * A / (n * (1 + ε)) := by field_simp
    _ ≤ n * A / (n * b + A) := div_le_div_of_nonneg_left (by positivity) hd hu
    _ = n * (1 - (1 + A / (n * b))⁻¹) := by
      rw [show 1 + A / (n * b) = (n * b + A) / (n * b) by field_simp, inv_div]
      field_simp
      ring
    _ ≤ _ := mul_le_mul_of_nonneg_left (Real.one_sub_inv_le_log_of_pos (by positivity)) hn'.le

noncomputable def sampleGain {n : ℕ} (L : ℝ → ℝ) (x : Fin n → ℝ) (D A b bulk : ℝ) :=
  bulk - n * Real.log (1 + A / (n * b)) - ∑ j : Fin n, L (max ((D - x j) / A) 0)

theorem sampleGain_le {n : ℕ} (L : ℝ → ℝ) (x : Fin n → ℝ) {D A b bulk ε U : ℝ}
    (hw : (1 - ε) * A ≤ n * Real.log (1 + A / (n * b))) (hb : bulk ≤ D + ε * |D| + U) :
    sampleGain L x D A b bulk ≤ empirical L x D A + ε * (|D| + A) + U := by
  unfold sampleGain empirical
  linarith

end Asymptotics.ThinEdge
end
