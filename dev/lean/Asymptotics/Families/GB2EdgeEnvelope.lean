module

public import Asymptotics.Families.GB2EdgePenalty
public import Mathlib.Analysis.SpecialFunctions.ImproperIntegrals
import Mathlib.Tactic.Linarith

set_option linter.style.header false

/-! # Exponential bounds for the GB2 edge penalty

After normalizing the total width to one, all directions have the same
exponential upper bound on the positive half-line. Shifting the contact
preserves integrability, including on both open axes.

## Deviations

The integrability statement uses a fixed real contact. The strict
positivity assertion requires positive smoothing width.
-/

@[expose] public section
open Real Set MeasureTheory
namespace Asymptotics.GB2Edge

variable {u k : ℝ}

theorem penalty_pos (hu : 0 < u) (hk : 0 ≤ k) (z : ℝ) :
    0 < penalty u k z := by
  rw [penalty, ite_eq_left hu]
  rcases hk.eq_or_lt with h|h
  · rw [← h, ite_eq_right (lt_irrefl _)]
    exact exp_pos _
  · rw [ite_eq_left h]
    exact mul_pos (div_pos hu h) (log_pos (lt_add_of_pos_right _ (by positivity)))

theorem penalty_exp_bound (hu : 0 ≤ u) (hk : 0 ≤ k) (hw : u + k = 1)
    {z : ℝ} (hz : 0 ≤ z) : penalty u k z ≤ exp (-z) := by
  rcases hu.eq_or_lt with h|h
  · subst u
    simp only [penalty, lt_self_iff_false, ite_false, max_eq_right (neg_nonpos.mpr hz), zero_div]
    exact (exp_pos _).le
  apply (penalty_upper hu hk hz).trans
  rw [exp_le_exp, div_le_iff₀ h]
  nlinarith [mul_nonneg hk hz, congrArg (fun r ↦ r*z) hw]

theorem penalty_shift_bound (hu : 0 ≤ u) (hk : 0 ≤ k) (hw : u + k = 1)
    (b : ℝ) {z : ℝ} (hz : 0 ≤ z) :
    penalty u k (z-b) ≤ (1 + penalty u k (-b)) * exp b * exp (-z) := by
  rw [mul_assoc, ← exp_add, ← sub_eq_add_neg]
  have hp := penalty_nonneg hu hk (-b)
  rcases le_total b z with h|h
  · have hb := penalty_exp_bound hu hk hw (sub_nonneg.mpr h)
    rw [neg_sub] at hb
    exact hb.trans (le_mul_of_one_le_left (exp_pos _).le (le_add_of_nonneg_right hp))
  · apply (penalty_anti hu hk (show -b ≤ z-b by linarith)).trans
    exact (le_add_of_nonneg_left zero_le_one).trans
      (le_mul_of_one_le_right (by positivity) (one_le_exp_iff.mpr (sub_nonneg.mpr h)))

theorem penalty_integrable (hu : 0 ≤ u) (hk : 0 ≤ k) (hw : u + k = 1) (b : ℝ) :
    IntegrableOn (fun z ↦ penalty u k (z-b)) (Ioi 0) volume := by
  have hm : Measurable (fun z : ℝ ↦ penalty u k (z-b)) :=
    (penalty_anti hu hk).measurable.comp
    (measurable_id.sub_const b : Measurable (fun z : ℝ ↦ z-b))
  apply ((integrableOn_exp_neg_Ioi 0).const_mul
    ((1 + penalty u k (-b)) * exp b)).mono' hm.aestronglyMeasurable
  filter_upwards [ae_restrict_mem measurableSet_Ioi] with z hz
  rw [Real.norm_of_nonneg (penalty_nonneg hu hk _)]
  exact penalty_shift_bound hu hk hw b (le_of_lt hz)

end Asymptotics.GB2Edge
end
