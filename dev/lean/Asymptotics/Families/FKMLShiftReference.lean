module

public import Asymptotics.Families.FKMLShiftBasic
import all Asymptotics.Families.FKMLMixedDrift
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Location score at a moving reference fit

## Deviations
Issue #114. The fast shape is on the left. The bound applies uniformly
on bounded fractional location windows, for observations outside any
fixed neighborhood of the fractional endpoint. Both shapes are fixed.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed

variable {t r p u d : ℝ}

private theorem reference_pole (ht : t ∈ Ico (1 / 2 : ℝ) 1)
    (hr : r ∈ Ico (-1 : ℝ) (1 / 2)) (hd : 0 < d)
    (hp : p ∈ Ioo (0 : ℝ) 1) (hp' : d ≤ p)
    (hm : |gap t r u - gap t r p| ≤ d / 2) :
    |basePole t r u - basePole t r p| ≤
      1 / (d / 2 * d) * |gap t r u - gap t r p| := by
  have hg : d ≤ gap t r p := hp'.trans
    ((self_le_rpow_of_le_one hp.1.le hp.2.le ht.2.le).trans
      (power_le_gap (by linarith [ht.1]) ⟨hr.1, by linarith [hr.2]⟩ ⟨hp.1.le, hp.2⟩))
  have hu : d / 2 ≤ gap t r u := by linarith [(abs_le.mp hm).1]
  have hx := hd.trans_le hg
  have hy := (half_pos hd).trans_le hu
  have he := exponent_closed ht
  have hβ : 0 < 1 / t - 1 := by linarith [he.1]
  have h_inv : (gap t r u)⁻¹ - (gap t r p)⁻¹ =
      (gap t r p - gap t r u) / (gap t r u * gap t r p) := by
    field_simp
  simp only [basePole, poleTerm, add_zero, ← mul_sub, sub_sub_sub_cancel_right]
  rw [h_inv, abs_mul, abs_of_pos hβ, abs_div, abs_of_pos (mul_pos hy hx), abs_sub_comm,
    ← mul_div_assoc, div_mul_eq_mul_div]
  gcongr
  linarith [he.2]

private theorem reference_point (ht : t ∈ Ico (1 / 2 : ℝ) 1)
    (hr : r ∈ Ico (-1 : ℝ) (1 / 2)) (hd : 0 < d) :
    ∃ C > (0 : ℝ), ∀ p ∈ Ioo (0 : ℝ) 1, d ≤ p → ∀ u ∈ Ioo (0 : ℝ) 1,
      |gap t r u - gap t r p| ≤ d / 2 → gap t r u - gap t r p ≤ (1 - p) ^ r / 2 →
      |locationScore t r u - locationScore t r p| ≤
        (C + 300 * weight r p) * |gap t r u - gap t r p| := by
  let q : Chart := ((0, 1), t, r)
  obtain ⟨C, hC, h⟩ := signed_increment_closed (q := q) ht hr zero_lt_one
  refine ⟨C + 2 * (1 / (d / 2 * d)), by positivity, fun p hp hp' u hu hm he ↦ ?_⟩
  have ht0 : 0 < t := by linarith [ht.1]
  have hloc (v : ℝ) : locationScore t r v = -t * FKMLFractionalDensity.score t r v := by
    rw [shift_eq, neg_mul, mul_div_cancel₀ _ ht0.ne', neg_neg]
  have hscore : FKMLFractionalDensity.score t r u - FKMLFractionalDensity.score t r p =
      (regularPart q u - regularPart q p) + (basePole t r u - basePole t r p) := by
    simp only [regularPart, q, basePole, poleTerm, add_zero]
    ring
  rw [hloc u, hloc p, ← mul_sub, abs_mul, abs_neg, abs_of_pos ht0, hscore]
  apply (mul_le_of_le_one_left (abs_nonneg _) ht.2.le).trans
  apply (abs_add_le _ _).trans
  have hreg : |regularPart q u - regularPart q p| ≤
      (C + 300 * weight r p) * |gap t r u - gap t r p| + |basePole t r u - basePole t r p| := by
    rw [abs_le]
    have hn := h p hp u hu (-1) (.inr rfl) (.inr (.inr he))
    have hp := h p hp u hu 1 (.inl rfl) (.inl rfl)
    dsimp only [q] at hn hp ⊢
    constructor <;> linarith only [hn, hp]
  linarith only [hreg, reference_pole ht hr hd hp hp' hm]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

/-- In the remaining sample the total location score increment is at most
linear in sample size and absolute reference displacement. The random index
from which this holds works for the whole window at once. -/
theorem reference_error_closed (s : IIDSample P unitLaw) (ht : t ∈ Ico (1 / 2 : ℝ) 1)
    (hr : r ∈ Ico (-1 : ℝ) (1 / 2)) {d R : ℝ} (hd : 0 < d) (hR : 0 < R) :
    ∃ K > (0 : ℝ), ∀ᵐ w ∂P, ∀ᶠ n : ℕ in atTop, ∀ b : ℝ, |(n : ℝ) ^ t * b| ≤ R →
      ∀ u : ℕ → ℝ, (∀ i < n, u i ∈ Ioo (0 : ℝ) 1 ∧
        gap t r (u i) = gap t r (s.obs i w) - t * b) →
      (∑ i ∈ Finset.range n, if d ≤ s.obs i w then
        |locationScore t r (u i) - locationScore t r (s.obs i w)| else 0) ≤ K * n * |b| := by
  obtain ⟨C, hC, h⟩ := reference_point ht hr hd
  obtain ⟨K, hK, hw⟩ := weight_control_closed s hr.2 ht hR hC
  have ht0 : 0 < t := by linarith [ht.1]
  have hl : Tendsto (fun n : ℕ ↦ R / (n : ℝ) ^ t) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop ((tendsto_rpow_atTop ht0).comp tendsto_natCast_atTop_atTop)
  refine ⟨K, hK, ?_⟩
  filter_upwards [hw, sample_interior s] with w hw' hp
  filter_upwards [hw', hl.eventually (ge_mem_nhds (half_pos hd)), eventually_gt_atTop 0]
    with n hn hδ hn' b hb u hu
  have hpow : 0 < (n : ℝ) ^ t := rpow_pos_of_pos (Nat.cast_pos.mpr hn') _
  rw [abs_mul, abs_of_pos hpow] at hb
  have hsmall : |b| ≤ d / 2 := ((le_div_iff₀' hpow).mpr hb).trans hδ
  apply le_trans _ (mul_le_mul_of_nonneg_right hn.1 (abs_nonneg _))
  rw [Finset.sum_mul]
  refine Finset.sum_le_sum fun i hi ↦ ?_
  have hi' : i < n := Finset.mem_range.mp hi
  have hnon : 0 ≤ C + 300 * weight r (s.obs i w) := by unfold weight; positivity
  split
  next hdi =>
    have hgap : |gap t r (u i) - gap t r (s.obs i w)| ≤ |b| := by
      rw [(hu i hi').2, sub_right_comm, sub_self, zero_sub, abs_neg, abs_mul, abs_of_pos ht0]
      exact mul_le_of_le_one_left (abs_nonneg _) ht.2.le
    have hlo := (le_abs_self _).trans hgap
    have hhi := hn.2 i hi' _ ((mul_le_mul_of_nonneg_left hlo hpow.le).trans hb)
    exact (h _ (hp i) hdi _ (hu i hi').1 (hgap.trans hsmall) hhi).trans
      (mul_le_mul_of_nonneg_left hgap hnon)
  exact mul_nonneg hnon (abs_nonneg _)

theorem reference_error (s : IIDSample P unitLaw) (ht : t ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : r ∈ Ico (-1 : ℝ) (1 / 2)) {d R : ℝ} (hd : 0 < d) (hR : 0 < R) :
    ∃ K > (0 : ℝ), ∀ᵐ w ∂P, ∀ᶠ n : ℕ in atTop, ∀ b : ℝ, |(n : ℝ) ^ t * b| ≤ R →
      ∀ u : ℕ → ℝ, (∀ i < n, u i ∈ Ioo (0 : ℝ) 1 ∧
        gap t r (u i) = gap t r (s.obs i w) - t * b) →
      (∑ i ∈ Finset.range n, if d ≤ s.obs i w then
        |locationScore t r (u i) - locationScore t r (s.obs i w)| else 0) ≤ K * n * |b| :=
  reference_error_closed s ⟨ht.1.le, ht.2⟩ hr hd hR

end Asymptotics.FKMLMixed
