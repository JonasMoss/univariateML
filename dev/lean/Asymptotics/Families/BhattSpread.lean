module

public import Asymptotics.Families.BhattHeldUniform
import Asymptotics.Basic.Empirical
import all Asymptotics.Threshold.Uniform

set_option linter.style.header false

/-! # Uniform sample spread for the Bhattacharjee face

Each outer quarter of the true uniform interval eventually contains at
least an eighth of the sample. For every proposed centre, one of those
quarters lies at least half the true half-width away.

## Deviations

These are almost-sure eventual bounds for a fixed nondegenerate uniform
truth. The sample size at which they start may depend on the path.
-/

public section

open Set Filter Topology MeasureTheory

namespace Asymptotics.BhattSpread
open Threshold

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {m a : ℝ}

private theorem quarter (ha : 0 < a) (s : IIDSample P (uniformLaw (m - a) (m + a)))
    {l r : ℝ} (hl : m - a ≤ l) (hr : r ≤ m + a) (hd : r - l = a / 2) :
    ∀ᵐ w ∂P, ∀ᶠ n : ℕ in atTop, (n : ℝ) * (a / 16) ≤
      ∑ i : Fin n, (Ioo l r).indicator (fun _ ↦ a / 2) (s.obs i.val w) := by
  have hab : m - a < m + a := by linarith
  let := uniformLaw_probability hab
  let f := (Ioo l r).indicator (fun _ ↦ a / 2)
  have hf : Measurable f := measurable_const.indicator measurableSet_Ioo
  have hi : Integrable f (uniformLaw (m - a) (m + a)) :=
    (integrable_const _).indicator measurableSet_Ioo
  have hmean : (∫ x, f x ∂uniformLaw (m - a) (m + a)) = a / 8 := by
    unfold f
    rw [integral_indicator measurableSet_Ioo, setIntegral_const, smul_eq_mul,
      uniform_mass hab hl hr (by linarith), hd, show m + a - (m - a) = 2 * a by ring]
    field_simp
    ring
  filter_upwards [s.empiricalMean_tendsto_ae hf hi] with w hw
  rw [hmean] at hw
  filter_upwards [hw.eventually (lt_mem_nhds (show a / 16 < a / 8 by linarith)),
    eventually_gt_atTop 0] with n hn hn0
  rw [empiricalMean, smul_eq_mul, ← Fin.sum_univ_eq_sum_range] at hn
  exact (le_inv_mul_iff₀ (Nat.cast_pos.mpr hn0 : (0 : ℝ) < n)).mp hn.le

/-- Eventual linear bounds for the absolute deviations, uniformly in the proposed centre. -/
theorem spread [IsProbabilityMeasure P] (ha : 0 < a)
    (s : IIDSample P (uniformLaw (m - a) (m + a))) :
    ∃ d M : ℝ, 0 < d ∧ ∀ᵐ w ∂P, ∀ᶠ n : ℕ in atTop,
      (∀ z : ℝ, (n : ℝ) * d ≤ ∑ i : Fin n, |s.obs i.val w - z|) ∧
      (∑ i : Fin n, |s.obs i.val w|) ≤ (n : ℝ) * M := by
  refine ⟨a / 16, a + |m|, by positivity, ?_⟩
  filter_upwards [quarter ha s (l := m - a) (r := m - a / 2) le_rfl (by linarith) (by ring),
    quarter ha s (l := m + a / 2) (r := m + a) (by linarith) le_rfl (by ring),
    Bhatt.uniform_sample_strict_cover s] with w hl hr hw
  filter_upwards [hl, hr] with n hL hR
  constructor
  · intro z
    rcases le_total m z with hz | hz
    · refine hL.trans (Finset.sum_le_sum fun i _ ↦ ?_)
      by_cases hi : s.obs i.val w ∈ Ioo (m - a) (m - a / 2)
      · rw [indicator_of_mem hi]
        exact le_trans (by linarith only [hi.2, hz]) (neg_le_abs _)
      · rw [indicator_of_notMem hi]
        exact abs_nonneg _
    · refine hR.trans (Finset.sum_le_sum fun i _ ↦ ?_)
      by_cases hi : s.obs i.val w ∈ Ioo (m + a / 2) (m + a)
      · rw [indicator_of_mem hi]
        exact le_trans (by linarith only [hi.1, hz]) (le_abs_self _)
      · rw [indicator_of_notMem hi]
        exact abs_nonneg _
  · calc
      _ ≤ ∑ _i : Fin n, (a + |m|) := by
        refine Finset.sum_le_sum fun i _ ↦ ?_
        simpa using (abs_sub_le (s.obs i.val w) m 0).trans (add_le_add (hw i.val).le le_rfl)
      _ = _ := by simp [nsmul_eq_mul, mul_add]

/-- A positive lower spread excludes a constant sample. -/
theorem distinct {n : ℕ} {d : ℝ} {x : Fin n → ℝ} (hn : 0 < n) (hd : 0 < d)
    (h : ∀ z : ℝ, (n : ℝ) * d ≤ ∑ i, |x i - z|) : ∃ i j, x i ≠ x j := by
  by_contra! he
  let j : Fin n := ⟨0, hn⟩
  have hzero : (n : ℝ) * d ≤ 0 := by simpa [fun i ↦ he i j] using h (x j)
  exact (mul_pos (Nat.cast_pos.mpr hn) hd).not_ge hzero

end Asymptotics.BhattSpread

end
