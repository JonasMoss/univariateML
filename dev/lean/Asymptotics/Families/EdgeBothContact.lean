module

public import Asymptotics.Families.EdgeBothFit
import Mathlib.Analysis.Calculus.ContDiff.RCLike

set_option linter.style.header false

/-! # Moving both regular coordinates to first contact

For a shape strictly above the lower bound, moving to the sample
minimum with zero thin width requires a change of log broad scale
and shape controlled by the local Lipschitz constant of the chart.

## Deviations

Only bounded scaled windows are considered. The argument requires
a local graph for both regular coordinates.
-/

public section

open Set Real Filter Topology
namespace Asymptotics.ThinEdge

variable {v c μ m : ℝ} {S : ℝ → ℝ → JointParam → Prop} {G : ℝ × ℝ → JointParam}

theorem BothChart.contact_cost (h : BothChart v S G) (hc : 0 < c) (hμ : 0 < μ) (hv : m < v)
    (hv₀ : 0 < v) :
    ∃ ε > 0, ∀ e > (0 : ℝ), ∀ B > (0 : ℝ), ∀ᶠ n : ℕ in atTop, ∀ D A Y : ℝ,
      ∀ r : JointParam, |D| ≤ B → 0 ≤ A → A ≤ B → |Y| ≤ B → ‖r‖ ≤ B →
      S (D / (n * c)) (A / n) (jointTrial v n r) →
      ∃ t : JointParam, m ≤ jointTrial v n t 1 ∧ 0 < jointTrial v n t 1 ∧
        S (Y / (n * c)) 0 (jointTrial v n t) ∧
        dist (jointTrial v n r) (jointPoint v).truth ≤ e ∧
        dist (jointTrial v n t) (jointPoint v).truth ≤ e ∧
        n * ε * dist (jointTrial v n r) (jointTrial v n t) ≤ A / 8 + μ * |D - Y| := by
  obtain ⟨K, U, hU, hK⟩ := h.2.1.exists_lipschitzOnWith
  let ε := min (1 / 8) (μ * c) / ((K : ℝ) + 1)
  have hε : 0 < ε := by unfold ε; positivity
  have hsmall : ε * K ≤ min (1 / 8) (μ * c) :=
    (mul_le_mul_of_nonneg_left (le_add_of_nonneg_right zero_le_one) hε.le).trans_eq
      (div_mul_cancel₀ _ (by positivity))
  refine ⟨ε, hε, ?_⟩
  intro e he B hB
  let z := (jointPoint v).truth
  have ht : Tendsto G (𝓝 (0, 0)) (𝓝 z) := by
    simpa only [z, h.1] using h.2.1.continuousAt.tendsto
  have hshape : ∀ᶠ p : ℝ × ℝ in 𝓝 (0, 0), max m 0 < G p 1 :=
    ht.eventually ((show Continuous (fun x : JointParam ↦ x 1) by fun_prop).continuousAt
      (lt_mem_nhds (max_lt hv hv₀)))
  have hh : ∀ᶠ p : ℝ × ℝ in 𝓝 (0, 0), p ∈ U ∧ max m 0 < G p 1 ∧ dist (G p) z < e ∧
      (0 ≤ p.2 → (S p.1 p.2 (G p) ↔ G p = G p)) := by
    filter_upwards [show ∀ᶠ p in 𝓝 (0, 0), p ∈ U from hU, hshape,
      ht.eventually (Metric.ball_mem_nhds _ he), (tendsto_id.prodMk_nhds ht).eventually h.2.2]
      with p hp hs hg heq
    exact ⟨hp, hs, hg, heq⟩
  have hf := (continuous_fst.tendsto ((0, 0), z)).eventually hh
  filter_upwards [line_window hc B (hf.and h.2.2), eventually_gt_atTop 0] with
      n hw hn D A Y r hD hA hAB hY hrB hS
  have hn' : 0 < (n : ℝ) := by positivity
  have ha₀ := div_nonneg hA hn'.le
  let P := (D / (n * c), A / n)
  let Q := (Y / (n * c), (0 : ℝ))
  obtain ⟨⟨hu, _, hp, _⟩, hs⟩ := hw D A hD hA hAB r hrB
  have hr : jointTrial v n r = G P := (hs ha₀).mp hS
  have hQ := (hw Y 0 hY le_rfl hB.le r hrB).1
  simp only [zero_div] at hQ
  let t := sqrt n • (G Q - z)
  have ht' : jointTrial v n t = G Q := by
    unfold t z
    rw [jointTrial, inv_smul_smul₀ (by positivity : sqrt n ≠ 0), add_sub_cancel]
  refine ⟨t, ?_⟩
  rw [ht', hr]
  refine ⟨(max_lt_iff.mp hQ.2.1).1.le, (max_lt_iff.mp hQ.2.1).2, (hQ.2.2.2 le_rfl).mpr trivial,
    hp.le, hQ.2.2.1.le, ?_⟩
  have hdist : dist P Q ≤ |D - Y| / (n * c) + A / n := by
    have hh : 0 ≤ |D - Y| / (n * c) := by positivity
    simp only [P, Q, Prod.dist_eq, Real.dist_eq, sub_zero,
      ← sub_div, abs_div, abs_of_pos (mul_pos hn' hc), abs_of_nonneg ha₀]
    exact max_le (le_add_of_nonneg_right ha₀) (le_add_of_nonneg_left hh)
  have h₁ := (hK.dist_le_mul P hu Q hQ.1).trans
    (mul_le_mul_of_nonneg_left hdist K.coe_nonneg)
  refine (mul_le_mul_of_nonneg_left h₁ (by positivity : 0 ≤ (n : ℝ) * ε)).trans ?_
  rw [show n * ε * (K * (|D - Y| / (n * c) + A / n)) =
      ε * K * A + (ε * K / c) * |D - Y| by field_simp; ring]
  apply add_le_add
  · rw [div_eq_mul_one_div, mul_comm A]
    exact mul_le_mul_of_nonneg_right (hsmall.trans (min_le_left ..)) hA
  exact mul_le_mul_of_nonneg_right ((div_le_iff₀ hc).mpr (hsmall.trans (min_le_right ..)))
    (abs_nonneg _)

end Asymptotics.ThinEdge
