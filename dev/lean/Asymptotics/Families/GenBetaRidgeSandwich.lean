module

public import Asymptotics.Families.GenBetaRidgeThreshold
public import Asymptotics.Face.BoundProbability

set_option linter.style.header false

/-! # Transfer of the ridge distribution through random bounds

A fixed change of Gumbel coordinate absorbs an error of twice the
reciprocal log-log radius. A second lemma transfers convergence of
event probabilities when the inclusions at nearby levels hold with
probability tending to one.

## Deviations

We work with outer measure. No pathwise coupling or measurability of
the suprema is required.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.GenBetaRidge
open Face

private theorem level_small (x : ℝ) {δ : ℝ} (hδ : 0 < δ) :
    ∀ᶠ n in atTop, 2 * level x n ≤ δ * radius n := by
  filter_upwards [level_bound x, (level_top x).eventually (eventually_gt_atTop 0),
    ((level_top x).const_mul_atTop hδ).eventually (eventually_ge_atTop 6)] with n hb hp hn
  apply le_of_mul_le_mul_right _ hp
  linarith only [hb.1, mul_le_mul_of_nonneg_right hn (hp.le.trans hb.2)]

theorem large_level_gap {x y : ℝ} (h : x < y) :
    ∀ᶠ n in atTop, level x n + 2 / radius n ≤ level y n := by
  filter_upwards [level_sq x, level_sq y, level_small x (sub_pos.mpr h),
    level_small y (sub_pos.mpr h), (level_top x).eventually (eventually_gt_atTop 0),
    (level_top y).eventually (eventually_gt_atTop 0),
    radius_atTop.eventually (eventually_gt_atTop 0)] with n hx hy hx' hy' hp hq hr
  rw [← le_sub_iff_add_le']
  apply le_of_mul_le_mul_right _ (add_pos hq hp)
  rw [div_mul_eq_mul_div, div_le_iff₀ hr]
  have he : (level y n - level x n) * (level y n + level x n) = 2 * (y - x) := by
    linarith only [hx, hy]
  rw [he]
  linarith only [hx', hy']

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

private theorem hp_bound {U V : ℕ → Set Ω}
    (h : ∀ᶠ i in highProbability P, i.2 ∈ U i.1 → i.2 ∈ V i.1) :
    ∃ err : ℕ → ℝ, Tendsto err atTop (𝓝 0) ∧
      ∀ n, P.real (U n) ≤ P.real (V n) + err n := by
  let E n := {w | ¬ (w ∈ U n → w ∈ V n)}
  have he : Tendsto (fun n ↦ P (E n)) atTop (𝓝 0) := highProbability_iff.mp h
  refine ⟨fun n ↦ P.real (E n), ?_, fun n ↦ ?_⟩
  · simpa only [Function.comp_def, measureReal_def, ENNReal.toReal_zero] using
      (ENNReal.tendsto_toReal ENNReal.zero_ne_top).comp he
  refine le_trans (measureReal_mono ?_) (measureReal_union_le _ _)
  intro w hw
  exact or_iff_not_imp_left.mpr fun h' hv ↦ h' (hv hw)

theorem hp_sandwich {A : ℝ → ℕ → Set Ω} {B : ℕ → Set Ω} {F : ℝ → ℝ} {x : ℝ}
    (hf : ContinuousAt F x) (ha : ∀ y, Tendsto (fun n ↦ P.real (A y n)) atTop (𝓝 (F y)))
    (hu : ∀ y, x < y → ∀ᶠ i in highProbability P, i.2 ∈ B i.1 → i.2 ∈ A y i.1)
    (hl : ∀ y, y < x → ∀ᶠ i in highProbability P, i.2 ∈ A y i.1 → i.2 ∈ B i.1) :
    Tendsto (fun n ↦ P.real (B n)) atTop (𝓝 (F x)) := by
  rw [tendsto_order]
  constructor
  · intro z hz
    obtain ⟨y, hy, hy'⟩ := ((eventually_mem_nhdsWithin (s := Iio x)).and
      ((hf.tendsto.mono_left nhdsWithin_le_nhds).eventually (lt_mem_nhds hz))).exists
    obtain ⟨err, he, h⟩ := hp_bound (hl y hy)
    have ht := (ha y).sub he
    rw [sub_zero] at ht
    filter_upwards [ht.eventually (lt_mem_nhds hy')] with n hn
    exact hn.trans_le (sub_le_iff_le_add.mpr (h n))
  intro z hz
  obtain ⟨y, hy, hy'⟩ := ((eventually_mem_nhdsWithin (s := Ioi x)).and
    ((hf.tendsto.mono_left nhdsWithin_le_nhds).eventually (gt_mem_nhds hz))).exists
  obtain ⟨err, he, h⟩ := hp_bound (hu y hy)
  have ht := (ha y).add he
  rw [add_zero] at ht
  filter_upwards [ht.eventually (gt_mem_nhds hy')] with n hn
  exact (h n).trans_lt hn

end Asymptotics.GenBetaRidge
end
