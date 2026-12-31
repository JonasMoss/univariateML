module

public import Asymptotics.Families.FKMLContactRegularFaceLeft
public import Asymptotics.Families.FKMLContactRegularFaceRight
import all Asymptotics.Families.FKMLRegularWeightedSample
import Mathlib.Tactic

set_option linter.style.header false

/-!
# A common weight for the regular opposite tail at contact

Moving the contact decreases each probability. Thus the original
right tail can pay for both the shift and the second perturbation.

## Deviations
Only probabilities above a fixed positive cutoff are used here.
The estimate near zero comes from the logarithmic chart.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.Threshold Asymptotics.Endpoint
namespace Asymptotics.FKMLContact

open Asymptotics.FKMLContact.Vector RealInnerProductSpace
namespace RegularFace


variable {t d : ℝ}

/-- Use the original right tail to control any intermediate probability
whose right tail is at least half as large. -/
private theorem weight (hd : d ∈ Ioc (0 : ℝ) 1) (ht : t < 1 / 2) :
    ∃ W : ℝ → ℝ, Measurable W ∧ MemLp W 2 unitLaw ∧
      ∀ p ∈ Ioo (0 : ℝ) 1, 1 ≤ W p ∧
      ∀ v ∈ Ioo (0 : ℝ) 1, d ≤ v → (1 - p) / 2 ≤ 1 - v →
      ∀ a b : ℝ, -1 ≤ a → b ≤ t → Window.Ready a b v (W p) := by
  obtain ⟨c, hc, hc'⟩ := exists_between (max_lt (by norm_num : (0 : ℝ) < 1 / 2) ht)
  obtain ⟨hc₀, ht'⟩ := max_lt_iff.mp hc
  obtain ⟨K, hK, hk⟩ := Window.left_ready hd.1 hd.2 hc₀ ht'
  let B := K * (2 : ℝ) ^ c
  refine ⟨fun p ↦ 1 + B * (1 - p) ^ (-c), by fun_prop,
    (memLp_const _).add (((power_memLp hc').comp_measurePreserving reflection).const_mul B), ?_⟩
  intro p hp
  have h₀ := sub_pos.mpr hp.2
  have hB : 0 < B := by unfold B; positivity
  refine ⟨le_add_of_nonneg_right (by positivity), fun v hv hl hr a b ha hb ↦ ?_⟩
  have hi := (hk (1 - v) ⟨sub_pos.mpr hv.2, sub_lt_self _ hv.1⟩
    (by simpa using hl) b a hb ha).flip
  rw [sub_sub_cancel] at hi
  apply hi.mono hv
  have hx := rpow_le_rpow_of_nonpos (half_pos h₀) hr (neg_nonpos.mpr hc₀.le)
  rw [div_rpow h₀.le (by norm_num), rpow_neg (by norm_num : (0 : ℝ) ≤ 2), div_inv_eq_mul] at hx
  apply (mul_le_mul_of_nonneg_left hx hK.le).trans
  unfold B
  linarith

theorem weights (hd : d ∈ Ioc (0 : ℝ) 1) (ht : t ∈ Ico (-1 : ℝ) (1 / 2)) :
    ∃ W : ℝ → ℝ, Measurable W ∧ MemLp W 2 unitLaw ∧ ∃ r > (0 : ℝ),
      ∀ p ∈ Ioo (0 : ℝ) 1, 1 ≤ W p ∧ ∀ u ∈ Ioo (0 : ℝ) 1, u ≤ p → d ≤ u →
      ∀ x : V, ‖x‖ ≤ r → shifted t x ∈ domain → 4 * ‖x‖ * W p ≤ 1 / 100 →
      Window.Center (trueParam 1 t) u (shifted t x) (W p) := by
  obtain ⟨b, hb, hb'⟩ := exists_between ht.2
  obtain ⟨W, hm, hi, hw⟩ := weight ⟨half_pos hd.1, (half_le_self hd.1.le).trans hd.2⟩ hb'
  refine ⟨W, hm, hi, min (b - t) (1 / 4), by have := sub_pos.mpr hb; positivity, ?_⟩
  intro p hp
  obtain ⟨h₀, h₁⟩ := hw p hp
  refine ⟨h₀, fun u hu hle hdu x hx hz hs ↦ ?_⟩
  have hq : trueParam 1 t ∈ domain :=
    ⟨one_pos, ⟨by norm_num [trueParam], le_rfl⟩, ht.1, by change t ≤ 1; linarith [ht.2]⟩
  have hw₀ := h₁ u hu ((half_le_self hd.1.le).trans hdu) (by linarith [hp.2])
    1 t (by norm_num) hb.le
  obtain ⟨hx₁, hx₂⟩ := le_min_iff.mp hx
  have hl := (mul_le_mul_of_nonneg_right (step_bounds hx₂).2.2 (zero_le_one.trans h₀)).trans hs
  obtain ⟨v, hv, heq, hv₁, hv₂⟩ := Window.inverse hq hu hw₀ hl
  rw [move_step _ hz.1] at heq
  have hv₃ := Window.forward hu.1 hv.1 (hv₁.trans hl)
  have hv₄ := Window.forward (sub_pos.mpr hu.2) (sub_pos.mpr hv.2) (hv₂.trans hl)
  refine ⟨v, hv, heq, h₁ v hv (by linarith) (by linarith) _ _ hz.2.1.1 ?_⟩
  change t + x 2 ≤ b
  linarith [show x 2 ≤ ‖x‖ from (le_abs_self _).trans (PiLp.norm_apply_le x 2)]

end RegularFace
end Asymptotics.FKMLContact
