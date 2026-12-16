module

public import Asymptotics.Face.BoundProbability

set_option linter.style.header false

/-! # Likelihood gain from score and value expansions

At a displacement orthogonal to the fitted score, the linearized score
recovers the linear term of the value expansion. The resulting gain
depends only on the quadratic form at the displacement. This applies
to a zero fitted score and to complementary boundary solutions alike.

## Deviations

Tightness, orthogonality with high probability and both relative
remainder estimates are hypotheses. No measurability of failure sets
is required.
-/

@[expose] public section

open Set Filter Topology MeasureTheory
open scoped InnerProductSpace ENNReal

namespace Asymptotics

private theorem gain_bound {E : Type*} [NormedAddCommGroup E] [InnerProductSpace ℝ E]
    {x z g d : E} {δ L : ℝ} (hg : ⟪g, x⟫_ℝ = 0) (hr : ‖g - (z - d)‖ ≤ δ * ‖x‖)
    (hv : |L - ⟪z, x⟫_ℝ + ⟪d, x⟫_ℝ / 2| ≤ δ * ‖x‖ ^ 2) :
    |2 * L - ⟪d, x⟫_ℝ| ≤ 4 * δ * ‖x‖ ^ 2 := by
  have he := (abs_real_inner_le_norm (g - (z - d)) x).trans
    (mul_le_mul_of_nonneg_right hr (norm_nonneg x))
  rw [inner_sub_left,inner_sub_left,hg] at he
  obtain ⟨he₁,he₂⟩ := abs_le.mp he
  obtain ⟨hv₁,hv₂⟩ := abs_le.mp hv
  apply abs_le.mpr
  constructor <;> linarith only [he₁,he₂,hv₁,hv₂]

theorem score_gain {Ω E : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [NormedAddCommGroup E] [InnerProductSpace ℝ E]
    {x z g : ℕ → Ω → E} {A : E →L[ℝ] E} {L : ℕ → Ω → ℝ}
    (hb : BoundedInProbability P x)
    (hg : Tendsto (fun n ↦ P {ω | ⟪g n ω, x n ω⟫_ℝ ≠ 0}) atTop (𝓝 0))
    (hr : ∀ ε > (0 : ℝ), Tendsto (fun n ↦ P {ω |
      ¬ ‖g n ω - (z n ω - A (x n ω))‖ ≤ ε * ‖x n ω‖}) atTop (𝓝 0))
    (hv : ∀ ε > (0 : ℝ), Tendsto (fun n ↦ P {ω |
      ¬ |L n ω - ⟪z n ω, x n ω⟫_ℝ + ⟪A (x n ω), x n ω⟫_ℝ / 2| ≤ ε * ‖x n ω‖ ^ 2})
      atTop (𝓝 0)) :
    TendstoInMeasure P (fun n ω ↦ 2 * L n ω - ⟪A (x n ω), x n ω⟫_ℝ) atTop (fun _ ↦ 0) := by
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  refine tendsto_order.2 ⟨fun _ h ↦ Eventually.of_forall fun _ ↦ h.trans_le bot_le, ?_⟩
  intro η hη
  have hη' : 0 < η / 2 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  obtain ⟨R,hR,ht⟩ := hb _ hη'
  let δ := ε / (4 * (R ^ 2 + 1))
  have hδ : 0 < δ := by unfold δ; positivity
  have he : 4 * δ * R ^ 2 < ε := by
    calc
      _ < 4 * δ * (R ^ 2 + 1) := by linarith
      _ = ε := by unfold δ; field_simp
  have h : ∀ᶠ nw in Face.highProbability P, ‖x nw.1 nw.2‖ ≤ R →
      |2 * L nw.1 nw.2 - ⟪A (x nw.1 nw.2), x nw.1 nw.2⟫_ℝ| < ε := by
    have h₀ : ∀ᶠ nw in Face.highProbability P, ⟪g nw.1 nw.2, x nw.1 nw.2⟫_ℝ = 0 := hg
    have h₁ : ∀ᶠ nw in Face.highProbability P,
        ‖g nw.1 nw.2 - (z nw.1 nw.2 - A (x nw.1 nw.2))‖ ≤ δ * ‖x nw.1 nw.2‖ := hr δ hδ
    have h₂ : ∀ᶠ nw in Face.highProbability P, |L nw.1 nw.2 - ⟪z nw.1 nw.2, x nw.1 nw.2⟫_ℝ +
        ⟪A (x nw.1 nw.2), x nw.1 nw.2⟫_ℝ / 2| ≤ δ * ‖x nw.1 nw.2‖ ^ 2 := hv δ hδ
    filter_upwards [h₀,h₁,h₂] with nw hg' hr' hv' hR'
    exact (gain_bound hg' hr' hv').trans_lt ((mul_le_mul_of_nonneg_left
      (pow_le_pow_left₀ (norm_nonneg _) hR' 2) (by positivity)).trans_lt he)
  filter_upwards [ht,(Face.highProbability_iff.mp h).eventually (Iio_mem_nhds hη')] with n hn hn'
  refine lt_of_le_of_lt (le_trans (measure_mono ?_) (measure_union_le _ _))
    ((ENNReal.add_lt_add hn hn').trans_le (ENNReal.add_halves η).le)
  intro ω hω
  by_cases htail : R < ‖x n ω‖
  · exact Or.inl htail
  right
  intro hgood
  exact (hgood (le_of_not_gt htail)).not_ge (by simpa using hω)

end Asymptotics
