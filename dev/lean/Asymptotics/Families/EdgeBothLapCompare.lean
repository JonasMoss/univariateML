module

public import Asymptotics.Families.EdgeBothLapGain

set_option linter.style.header false

/-! # The strict comparison selecting first contact at the half-Laplace law

The uncrossed gain has arbitrarily small slope near truth. Any wider
candidate must pay for a crossing of the minimum or for a shape change
that moves the join backwards. The crossing penalty remains effective
even for arbitrarily small crossings because the power loss is bounded
below by its linear counterpart minus the shape increment.

## Deviations

This deterministic comparison assumes the scaled width is bounded
and the likelihood has the stated upper bound. The window size and
comparison constants are fixed before taking the sample size large.
-/

public section

open Real Set Filter Topology
namespace Asymptotics.ThinEdge

private theorem power_penalty {z u : ℝ} (hz : 0 ≤ z) (hu : 1 ≤ u) :
    z - (u - 1) ≤ z ^ u := by
  rcases hz.eq_or_lt with rfl | hz
  · exact (sub_nonpos.mpr (sub_nonneg.mpr hu)).trans (rpow_nonneg le_rfl _)
  have hlog : -1 ≤ z * log z := by
    have h := mul_le_mul_of_nonneg_left (log_le_sub_one_of_pos (inv_pos.mpr hz)) hz.le
    rw [log_inv, mul_sub, mul_inv_cancel₀ hz.ne'] at h
    linarith
  have ht := mul_le_mul_of_nonneg_right hlog (sub_nonneg.mpr hu)
  calc
    z - (u - 1) ≤ z * (log z * (u - 1) + 1) := by linarith
    _ ≤ z * exp (log z * (u - 1)) := mul_le_mul_of_nonneg_left (add_one_le_exp _) hz.le
    _ = z ^ u := by
      rw [← rpow_def_of_pos hz, mul_comm, ← rpow_add_one hz.ne', sub_add_cancel]

private theorem width_cost {x z a ε n B : ℝ} (hx : x ≤ z * a) (hz : 0 ≤ z)
    (hn : 0 < n) (he : 0 < ε) (ha : n * a ≤ B) (hb : 2 * ε * B ≤ 1) :
    n * (2 * ε) * x ≤ z := by
  have h := mul_le_mul_of_nonneg_left ha (show 0 ≤ 2 * ε by positivity)
  calc
    n * (2 * ε) * x ≤ n * (2 * ε) * (z * a) :=
      mul_le_mul_of_nonneg_left hx (by positivity)
    _ = (2 * ε * (n * a)) * z := by ring
    _ ≤ z := mul_le_of_le_one_left hz (h.trans hb)

theorem lapGain_compare {B k : ℝ} (hB : 0 < B) (hk : 0 < k) :
    ∃ δ > 0, ∀ᶠ n : ℕ in atTop, ∀ M ∈ Icc (1 / 2 : ℝ) (3 / 2), ∀ a₀ a d u : ℝ,
      0 < a₀ → a₀ ≤ δ → 0 ≤ a → a ≤ δ → n * a ≤ B → d ≤ lapJoin a →
      1 ≤ u → u - 1 ≤ B * (lapJoin a - d) →
      n * lapGain M a₀ ≤ n * lapGain M a - n * k * (lapJoin a - d) -
        (max ((d - lapJoin a₀) / a) 0) ^ u →
      a = a₀ ∧ d = lapJoin a₀ := by
  let ε := min (k / 4) (1 / (2 * B))
  have he : 0 < ε := by unfold ε; positivity
  have hb : 2 * ε * B ≤ 1 := by
    have h := (le_div_iff₀ (by positivity : 0 < 2 * B)).mp
      (show ε ≤ 1 / (2 * B) from min_le_right ..)
    linarith
  obtain ⟨δ, hδ, hs⟩ := lapGain_step he
  refine ⟨δ, hδ, ?_⟩
  filter_upwards [tendsto_natCast_atTop_atTop.eventually (eventually_gt_atTop (2 * B / k))]
    with n hn M hM a₀ a d u h₀ h₀' ha ha' hB' hd hu hu' hmax
  have hn' : 0 < (n : ℝ) := lt_trans (by positivity) hn
  let z := max ((d - lapJoin a₀) / a) 0
  have hz : 0 ≤ z := le_max_right _ _
  have hc : n * k * (lapJoin a - d) ≤ n * (lapGain M a - lapGain M a₀) := by
    change _ ≤ _ - z ^ u at hmax
    linarith only [hmax, rpow_nonneg hz u]
  rcases lt_trichotomy a a₀ with h | h | h
  · exact (not_lt_of_ge ((mul_nonneg (by positivity) (sub_nonneg.mpr hd)).trans hc)
      (mul_neg_of_pos_of_neg hn' (sub_neg.mpr (hs M hM a a₀ ha h h₀').1))).elim
  · subst a
    rw [sub_self, mul_zero] at hc
    exact ⟨rfl, hd.antisymm (sub_nonpos.mp (nonpos_of_mul_nonpos_right hc (by positivity)))⟩
  have hj : a - a₀ ≤ lapJoin a - lapJoin a₀ := by
    have hw : lapWidth a ≤ lapWidth a₀ := sqrt_le_sqrt (by nlinarith)
    unfold lapJoin
    linarith
  have hp : d - lapJoin a₀ ≤ z * a :=
    (div_le_iff₀ (h₀.trans h)).mp (le_max_left _ _)
  have hc' := width_cost hp hz hn' he hB' hb
  have hgap : n * (2 * ε) + B ≤ n * k := by
    have he' := mul_le_mul_of_nonneg_left (show ε ≤ k / 4 from min_le_left ..) hn'.le
    linarith only [he', (div_lt_iff₀ hk).mp hn]
  have hcost := mul_le_mul_of_nonneg_right hgap (sub_nonneg.mpr hd)
  have hg := mul_le_mul_of_nonneg_left (hs M hM a₀ a h₀.le h ha').2 hn'.le
  have hj' := mul_le_mul_of_nonneg_left hj (show 0 ≤ n * (2 * ε) by positivity)
  have hpos := mul_pos (mul_pos hn' he) (sub_pos.mpr h)
  change _ ≤ _ - z ^ u at hmax
  linarith only [hj', hcost, hg, hmax, power_penalty hz hu, hu', hc', hpos]

end Asymptotics.ThinEdge
