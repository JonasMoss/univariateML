module

public import Asymptotics.Face.BoundProbability

set_option linter.style.header false

/-!
# Locating scalar maximizers from local likelihood comparisons

A quasiconcave criterion with a quadratic approximation on bounded
intervals controls even a maximizing point outside the approximation
interval. Only the two points at distance ε from the quadratic optimum
need to be tested.

## Deviations

The order argument uses one real coordinate and an increasing local
chart. The probability argument assumes tightness of the reference
sequence. It does not require a rate for the uniform approximation.
-/

public section

open Set Filter Topology MeasureTheory
open scoped ENNReal

namespace Asymptotics

/-- A better value between the two test points prevents a maximizing
trial beyond either one. An additive constant can be subtracted before
approximating the criterion. -/
theorem scalar_peak {F c Q : ℝ → ℝ} {x b R ε κ C : ℝ}
    (hc : StrictMono c) (hb : |b| ≤ R) (hε : 0 < ε)
    (hp : 0 < c b) (hx : 0 < c x) (hm : IsMaxOn F (Ioi 0) (c x))
    (hu : ∀ {a z t : ℝ}, 0 < a → a ≤ z → z ≤ t → min (F a) (F t) ≤ F z)
    (hg : ∀ z, κ * |z - b| ^ 2 ≤ Q b - Q z)
    (ha : ∀ z, |z| ≤ R + ε → |F (c z) - C - Q z| < κ * ε ^ 2 / 2) :
    |x - b| < ε := by
  have hwin (z : ℝ) (hz : |z - b| = ε) : F (c z) < F (c b) := by
    have hbound := abs_add_le (z - b) b
    rw [sub_add_cancel, hz] at hbound
    have h := hg z
    rw [hz] at h
    linarith only [h, (abs_lt.mp (ha b (by linarith))).1, (abs_lt.mp (ha z (by linarith))).2]
  have hle : F (c b) ≤ F (c x) := hm hp
  refine abs_lt.mpr ⟨?_, ?_⟩
  · by_contra! h
    have hl := hu hx (hc.monotone (show x ≤ b - ε by linarith)) (hc.monotone (sub_le_self b hε.le))
    rw [min_eq_right hle] at hl
    exact (hwin _ (by rw [sub_right_comm, sub_self, zero_sub, abs_neg, abs_of_pos hε])).not_ge hl
  · by_contra! h
    have hl := hu hp (hc.monotone (le_add_of_nonneg_right hε.le))
      (hc.monotone (show b + ε ≤ x by linarith))
    rw [min_eq_left hle] at hl
    exact (hwin _ (by rw [add_sub_cancel_left, abs_of_pos hε])).not_ge hl

/-- Remove a fixed bound on a tight reference after proving the comparison
on each bounded event. -/
theorem sub_tendsto_of_tight_comparison {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {X b : ℕ → Ω → ℝ} (hb : BoundedInProbability P b)
    (h : ∀ R ≥ (0 : ℝ), ∀ ε > (0 : ℝ), ∀ᶠ nw in Face.highProbability P,
      |b nw.1 nw.2| ≤ R → |X nw.1 nw.2 - b nw.1 nw.2| < ε) :
    TendstoInMeasure P (fun n w ↦ X n w - b n w) atTop (fun _ ↦ 0) := by
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  refine tendsto_order.2 ⟨fun _ hq ↦ Eventually.of_forall fun _ ↦ hq.trans_le bot_le, ?_⟩
  intro η hη
  have hη' : 0 < η / 2 := ENNReal.div_pos_iff.mpr ⟨hη.ne', by simp⟩
  obtain ⟨R, hR, ht⟩ := hb _ hη'
  filter_upwards [ht, (Face.highProbability_iff.mp (h R hR ε hε)).eventually
    (Iio_mem_nhds hη')] with n hn he
  refine lt_of_le_of_lt (le_trans (measure_mono ?_) (measure_union_le _ _))
    ((ENNReal.add_lt_add hn he).trans_le (ENNReal.add_halves η).le)
  intro w hw
  by_cases hbw : R < ‖b n w‖
  · exact Or.inl hbw
  right
  intro hh
  exact (hh (not_lt.mp hbw)).not_ge (by simpa using hw)

end Asymptotics

end
