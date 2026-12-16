module

public import Asymptotics.Families.BroadExpansion
public import Asymptotics.Families.EdgeNormalizer

set_option linter.style.header false

/-!
# Uniform local approximation of the bulk and width terms

On bounded sets of the local coordinates the displacement contributes its
linear term, and the log scale contributes the ordinary quadratic expansion.
The logarithmic width penalty converges uniformly to the width, even with
the simultaneous change of scale.

## Deviations

The broad expansion at fixed shape is an input. The bounds here apply on
each fixed bounded set, without a claim of localization of the maximizers.
-/

public section

open Real Filter MeasureTheory Topology

namespace Asymptotics.ThinEdge

private theorem shrink (M : ℝ) {δ : ℝ} (hδ : 0 < δ) :
    ∀ᶠ n : ℕ in atTop, ∀ r : ℝ, |r| ≤ M → |r / Real.sqrt n| < δ := by
  have h : Tendsto (fun n : ℕ ↦ M / Real.sqrt n) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)
  filter_upwards [h.eventually (gt_mem_nhds hδ)] with n hn r hr
  rw [abs_div, abs_of_nonneg (sqrt_nonneg _)]
  exact lt_of_le_of_lt (div_le_div_of_nonneg_right hr (sqrt_nonneg _)) hn

theorem BroadExpansion.scaled {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {ν : Measure ℝ}
    {s : IIDSample P ν} {φ f : ℝ → ℝ} {c I : ℝ} (h : BroadExpansion s φ f c I)
    (hc : 0 < c) {M : ℝ} (hM : 0 < M) :
    ∀ᵐ ω ∂P, ∀ ε > (0 : ℝ), ∀ᶠ n : ℕ in atTop, ∀ D r : ℝ, |D| ≤ M → |r| ≤ M →
      |(∑ i : Fin n, broadGain φ (s.obs i ω) (D / (n * c)) (r / Real.sqrt n)) - D -
        r * ((∑ i : Fin n, f (s.obs i ω)) / Real.sqrt n) + I * r ^ 2 / 2| ≤ ε := by
  filter_upwards [h] with ω hw
  intro ε hε
  let B := M / c + M ^ 2
  have hB : 0 < B := by unfold B; positivity
  obtain ⟨δ, hδ, he⟩ := hw (ε / B) (div_pos hε hB)
  have hd : Tendsto (fun n : ℕ ↦ (M / c) / n) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop tendsto_natCast_atTop_atTop
  filter_upwards [he, hd.eventually (gt_mem_nhds hδ), shrink M hδ,
    eventually_gt_atTop (0 : ℕ)] with n he' hd' hr' hn D r hD hr
  have hn' : 0 < (n : ℝ) := by exact_mod_cast hn
  have hd0 : |D / (n * c)| < δ := by
    rw [abs_div, abs_of_pos (mul_pos hn' hc), mul_comm (n : ℝ), ← div_div]
    exact lt_of_le_of_lt (div_le_div_of_nonneg_right
      (div_le_div_of_nonneg_right hD hc.le) hn'.le) hd'
  have he0 := he' _ _ hd0 (hr' r hr)
  have heD : (n : ℝ) * (D / (n * c)) * c = D := by field_simp
  have her : (n : ℝ) * I * (r / Real.sqrt n) ^ 2 / 2 = I * r ^ 2 / 2 := by
    rw [div_pow, sq_sqrt hn'.le]
    field_simp
  rw [heD, her, div_mul_eq_mul_div, mul_div_assoc] at he0
  apply he0.trans
  calc
    _ = ε / B * (|D| / c + r ^ 2) := by
      rw [abs_div, abs_of_pos (mul_pos hn' hc), div_pow, sq_sqrt hn'.le]
      field_simp
    _ ≤ ε / B * B := by
      have hr2 := pow_le_pow_left₀ (abs_nonneg r) hr 2
      rw [sq_abs] at hr2
      exact mul_le_mul_of_nonneg_left
        (add_le_add (div_le_div_of_nonneg_right hD hc.le) hr2) (div_pos hε hB).le
    _ = ε := div_mul_cancel₀ _ hB.ne'

theorem scaled_normalizer {M : ℝ} (hM : 0 < M) {ε : ℝ} (he : 0 < ε) :
    ∀ᶠ n : ℕ in atTop, ∀ A r : ℝ, 0 ≤ A → A ≤ M → |r| ≤ M →
      |n * Real.log (1 + A / (n * Real.exp (r / Real.sqrt n))) - A| ≤ ε := by
  have heM := div_pos he hM
  obtain ⟨δ, hδ, hw⟩ := log_width heM
  have ht : Tendsto (fun n : ℕ ↦ M / (n : ℝ)) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop tendsto_natCast_atTop_atTop
  have ha : 0 < log (1 + δ) := log_pos (lt_add_of_pos_right 1 hδ)
  have hb : 0 < log (1 + ε / M) := log_pos (lt_add_of_pos_right 1 heM)
  filter_upwards [shrink M (lt_min ha hb), ht.eventually (gt_mem_nhds hδ),
    eventually_gt_atTop (0 : ℕ)] with n hr' hdn hn A r hA hAM hr
  have hn' : 0 < (n : ℝ) := by exact_mod_cast hn
  have hsmall : ε / M * A ≤ ε :=
    (mul_le_mul_of_nonneg_left hAM heM.le).trans_eq (div_mul_cancel₀ _ hM.ne')
  obtain ⟨hu, hl⟩ := lt_min_iff.mp (hr' r hr)
  have hu' := exp_le_exp.mpr ((le_abs_self _).trans hu.le)
  have hl' := exp_le_exp.mpr ((neg_le_abs _).trans hl.le)
  rw [exp_log (by positivity)] at hu' hl'
  apply abs_le.mpr
  constructor
  · have hbound := hw hn (exp_pos _) hu' hA (hAM.trans ((div_le_iff₀ hn').mp (le_of_lt hdn)))
    linarith only [hbound, hsmall]
  · have hlog := Real.log_le_sub_one_of_pos
      (show 0 < 1 + A / (n * Real.exp (r / Real.sqrt n)) by positivity)
    rw [add_sub_cancel_left] at hlog
    have hbound := mul_le_mul_of_nonneg_left hlog hn'.le
    rw [show (n : ℝ) * (A / (n * exp (r / Real.sqrt n))) =
      A * exp (-(r / Real.sqrt n)) by rw [exp_neg]; field_simp] at hbound
    linarith only [hbound, mul_le_mul_of_nonneg_left hl' hA, hsmall]

end Asymptotics.ThinEdge

end
