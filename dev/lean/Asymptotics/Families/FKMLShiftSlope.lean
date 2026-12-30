module

public import Asymptotics.Families.FKMLSlowLimit
import all Asymptotics.Families.FKMLMixedDrift
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Slow-shape score increments near the fractional endpoint

## Deviations
Issue #114. The left shape is fractional and the right shape is below
one half. The increment bound is local to the fractional end and holds
with both shapes fixed at truth.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology
open Asymptotics.FKMLRegular Asymptotics.FKMLFractional
namespace Asymptotics.FKMLMixed

local notation "A" => FKMLFractionalDensity.score
local notation "K" => FKMLFractionalDensity.curvature
variable {t r p : ℝ}

private def slowTerm (r p : ℝ) := (1 - p) ^ (r - 1) * log (1 - p)

private def termSlope (r p : ℝ) :=
  -1 * (r - 1) * (1 - p) ^ (r - 1 - 1) * log (1 - p) +
    (1 - p) ^ (r - 1) * (-1 / (1 - p))

private theorem term_derivative (r : ℝ) (hp : p < 1) :
    HasDerivAt (slowTerm r) (termSlope r p) p := by
  have h := (hasDerivAt_id' p).const_sub 1
  have hn := (sub_pos.mpr hp).ne'
  exact (h.rpow_const (p := r - 1) (.inl hn)).mul (h.log hn)

private theorem velocity_derivative (r : ℝ) (hp : p ∈ Ico (0 : ℝ) 1) :
    HasDerivAt (fun v ↦ velocity r (1 - v)) (-slowTerm r p) p := by
  have hy : 1 - p ∈ Ioc (0 : ℝ) 1 := ⟨sub_pos.mpr hp.2, sub_le_self _ hp.1⟩
  simpa [slowTerm, Function.comp_def] using
    (velocity_deriv hy r).comp p ((hasDerivAt_id' p).const_sub 1)

/-- The velocity is second order at the opposite end, cancelling the
second-order singularity of the curvature. -/
private theorem velocity_small (r : ℝ) :
    ∃ d ∈ Ioc (0 : ℝ) (1 / 2), ∀ p ∈ Ioo (0 : ℝ) d,
      |termSlope r p| ≤ 2 ∧ |slowTerm r p| ≤ 2 * p ∧ |velocity r (1 - p)| ≤ 2 * p ^ 2 := by
  have hc : ContinuousAt (fun p ↦ |termSlope r p|) 0 := by
    unfold termSlope
    fun_prop (disch := simp)
  obtain ⟨δ, hδ, h⟩ := Metric.eventually_nhds_iff.mp
    (hc.eventually (gt_mem_nhds (show |termSlope r 0| < 2 by norm_num [termSlope])))
  let d := min δ (1 / 2)
  have hd : d ≤ 1 / 2 := min_le_right _ _
  have hb (p : ℝ) (hp : p ∈ Ico (0 : ℝ) d) : |termSlope r p| ≤ 2 := by
    apply le_of_lt
    apply h
    rw [Real.dist_eq, sub_zero, abs_of_nonneg hp.1]
    exact hp.2.trans_le (min_le_left _ _)
  have ht (p : ℝ) (hp : p ∈ Ico (0 : ℝ) d) : |slowTerm r p| ≤ 2 * p := by
    have hm (x : ℝ) (hx : x ∈ Icc 0 p) : x ∈ Ico (0 : ℝ) d :=
      ⟨hx.1, hx.2.trans_lt hp.2⟩
    have hder (x : ℝ) (hx : x ∈ Icc 0 p) :=
      (term_derivative r (show x < 1 by linarith [(hm x hx).2])).hasDerivWithinAt
        (s := Icc 0 p)
    have hbound (x : ℝ) (hx : x ∈ Icc 0 p) : ‖termSlope r x‖ ≤ 2 := hb x (hm x hx)
    have H := Convex.norm_image_sub_le_of_norm_hasDerivWithin_le hder hbound (convex_Icc _ _)
      (left_mem_Icc.mpr hp.1) (right_mem_Icc.mpr hp.1)
    simpa [slowTerm, abs_of_nonneg hp.1] using H
  refine ⟨d, ⟨lt_min hδ (by norm_num), hd⟩, fun p hp ↦
    ⟨hb p ⟨hp.1.le, hp.2⟩, ht p ⟨hp.1.le, hp.2⟩, ?_⟩⟩
  have hder (x : ℝ) (hx : x ∈ Icc 0 p) :=
    (velocity_derivative r (show x ∈ Ico (0 : ℝ) 1 from
      ⟨hx.1, by linarith [hx.2, hp.2]⟩)).hasDerivWithinAt (s := Icc 0 p)
  have hbound (x : ℝ) (hx : x ∈ Icc 0 p) : ‖-slowTerm r x‖ ≤ 2 * p := by
    rw [norm_neg, Real.norm_eq_abs]
    exact (ht x ⟨hx.1, hx.2.trans_lt hp.2⟩).trans (by linarith [hx.2])
  have H := Convex.norm_image_sub_le_of_norm_hasDerivWithin_le hder hbound (convex_Icc _ _)
    (left_mem_Icc.mpr hp.1.le) (right_mem_Icc.mpr hp.1.le)
  simpa [velocity, abs_of_pos hp.1, sq, mul_assoc] using H

private def scoreSlope (t r p : ℝ) :=
  termSlope r p * displacement t r p + 2 * slowTerm r p * locationScore t r p +
    velocity r (1 - p) * t * K t r p * jac t r p

private theorem score_derivative (ht : 0 < t) (hp : p ∈ Ioo (0 : ℝ) 1) :
    HasDerivAt (rightScore t r) (scoreSlope t r p) p := by
  have hloc (x : ℝ) : t * A t r x = -locationScore t r x := by
    rw [shift_eq, mul_div_cancel₀ _ ht.ne']
  have he : rightScore t r = fun x ↦ slowTerm r x * displacement t r x +
      velocity r (1 - x) * (t * A t r x) := by
    ext x
    rw [hloc]
    unfold rightScore leftScore displacement locationScore slowTerm
    rw [sub_sub_cancel, add_comm ((1 - x) ^ (r - 1)), neg_sub]
  rw [he]
  have hd := (term_derivative r hp.2).mul (displacement_deriv (a := t) (b := r) hp)
  have hk : HasDerivAt (A t r) (K t r p * jac t r p) p :=
    FKMLFractionalDensity.curvature_derivative ht hp
  refine (hd.add ((velocity_derivative r ⟨hp.1.le, hp.2⟩).mul
    (hk.const_mul t))).congr_deriv ?_
  unfold scoreSlope
  rw [hloc]
  ring

private theorem bounds (ht : t ∈ Ico (1 / 2 : ℝ) 1) (hr : r ∈ Ico (-1 : ℝ) (1 / 2))
    (hp : p ∈ Ioc (0 : ℝ) (1 / 2)) :
    |displacement t r p| ≤ 1 ∧ 1 / 2 ≤ jac t r p ∧ |locationScore t r p| ≤ 4 / p := by
  have h := hp.1
  have hy : 0 < 1 - p := by linarith [hp.2]
  have hp1 : p ≤ 1 := by linarith [hp.2]
  have hd : 1 ≤ p ^ (t - 1) + (1 - p) ^ (r - 1) :=
    (one_le_rpow_of_pos_of_le_one_of_nonpos h hp1 (sub_nonpos.mpr ht.2.le)).trans
      (le_add_of_nonneg_right (by positivity))
  refine ⟨?_, ?_, ?_⟩
  · unfold displacement
    rw [abs_neg, abs_of_nonneg (by positivity)]
    exact inv_le_one_of_one_le₀ hd
  · unfold jac
    exact ht.1.trans (le_mul_of_one_le_right (by linarith [ht.1]) hd)
  have hL : p ^ (-t) ≤ p⁻¹ := by
    rw [← Real.rpow_neg_one]
    exact rpow_le_rpow_of_exponent_ge h hp1 (by linarith [ht.2])
  have hR : (1 - p) ^ (-r) ≤ p⁻¹ := by
    refine le_trans ?_ (one_div_le_one_div_of_le h (by linarith [hp.2] : p ≤ 1 - p) |>.trans_eq
      (one_div p))
    rw [one_div, ← Real.rpow_neg_one]
    exact rpow_le_rpow_of_exponent_ge hy (by linarith) (by linarith [hr.2])
  apply (abs_sub _ _).trans
  apply (add_le_add (contribution_bound (b := t) (show r < 1 by linarith [hr.2])
    ⟨hy, sub_lt_self _ h⟩) (contribution_bound (b := r) ht.2 ⟨h, by linarith⟩)).trans
  calc
    _ ≤ 2 * p⁻¹ + 2 * p⁻¹ := by gcongr <;> linarith [ht.1, ht.2, hr.1, hr.2]
    _ = _ := by ring

private theorem curv_bound (ht : t ∈ Ico (1 / 2 : ℝ) 1) (hr : r ∈ Ico (-1 : ℝ) (1 / 2)) :
    ∃ C > (0 : ℝ), ∀ p ∈ Ioc (0 : ℝ) (1 / 2), |K t r p| ≤ C / p ^ 2 := by
  obtain ⟨C, hC, h⟩ := envelope ht ⟨hr.1, by linarith [hr.2]⟩ zero_lt_one
  refine ⟨C + 2, by linarith, fun p hp ↦ ?_⟩
  have hx := hp.1
  have hp1 : p < 1 := by linarith [hp.2]
  have hgap : p ≤ gap t r p :=
    (self_le_rpow_of_le_one hx.le hp1.le ht.2.le).trans (power_le_gap
      (by linarith [ht.1]) ⟨hr.1, by linarith [hr.2]⟩ ⟨hx.le, hp1⟩)
  have he := exponent_closed ht
  have hβ : 0 < 1 / t - 1 := by linarith [he.1]
  have hsmall : (1 / t - 1) / gap t r p ^ 2 ≤ 1 / p ^ 2 := by
    gcongr
    linarith [he.2]
  have hc : C ≤ C / p ^ 2 := by
    rw [le_div_iff₀ (by positivity)]
    exact mul_le_of_le_one_right (by linarith) (pow_le_one₀ hx.le hp1.le)
  have hbig := h p ⟨hx, hp1⟩ hp.2
  rw [abs_le] at hbig
  rw [abs_le, add_div, show 2 / p ^ 2 = 2 * (1 / p ^ 2) by ring]
  constructor <;> linarith only [hbig, hsmall, hc, div_nonneg hβ.le (sq_nonneg (gap t r p))]

private theorem slow_slope_bound (ht : t ∈ Ico (1 / 2 : ℝ) 1)
    (hr : r ∈ Ico (-1 : ℝ) (1 / 2)) :
    ∃ C > (0 : ℝ), ∃ d ∈ Ioo (0 : ℝ) 1, ∀ p ∈ Ioo (0 : ℝ) d,
      |scoreSlope t r p| ≤ C * jac t r p := by
  obtain ⟨M, hM, hm⟩ := curv_bound ht hr
  obtain ⟨d, hd, h⟩ := velocity_small r
  refine ⟨36 + 2 * M, by positivity, d, ⟨hd.1, by linarith [hd.2]⟩, fun p hp ↦ ?_⟩
  have hi : p ∈ Ioc (0 : ℝ) (1 / 2) := ⟨hp.1, hp.2.le.trans hd.2⟩
  obtain ⟨hD, hj, hl⟩ := bounds ht hr hi
  obtain ⟨h₁, h₂, h₃⟩ := h p hp
  have ht0 : 0 < t := by linarith [ht.1]
  have hj0 : 0 < jac t r p := by linarith
  have hp0 := hp.1
  have h₄ : |termSlope r p * displacement t r p| ≤ 2 := by
    rw [abs_mul]
    exact (mul_le_mul h₁ hD (abs_nonneg _) (by norm_num)).trans_eq (mul_one _)
  have h₅ : |2 * slowTerm r p * locationScore t r p| ≤ 16 := by
    rw [abs_mul, abs_mul, abs_of_pos (by norm_num : (0 : ℝ) < 2)]
    calc
      _ ≤ 2 * (2 * p) * (4 / p) := by gcongr
      _ = _ := by field_simp; ring
  have h₆ : |velocity r (1 - p) * t * K t r p * jac t r p| ≤ 2 * M * jac t r p := by
    simp only [abs_mul, abs_of_pos ht0, abs_of_pos hj0]
    calc
      _ ≤ (2 * p ^ 2) * 1 * (M / p ^ 2) * jac t r p := by
        have := hm p hi
        have := ht.2.le
        gcongr
      _ = _ := by field_simp
  unfold scoreSlope
  apply (abs_add_le _ _).trans
  apply (add_le_add ((abs_add_le _ _).trans (add_le_add h₄ h₅)) h₆).trans
  linarith only [hj]

/-- A shift measured in fast-end gap units changes the opposite shape score
by at most a constant times its size, even at arbitrarily small positive gaps. -/
theorem shift_slope_closed (ht : t ∈ Ico (1 / 2 : ℝ) 1) (hr : r ∈ Ico (-1 : ℝ) (1 / 2)) :
    ∃ C > (0 : ℝ), ∃ d > (0 : ℝ), ∀ p ∈ Ioo (0 : ℝ) d, ∀ u ∈ Ioo (0 : ℝ) d,
      |rightScore t r u - rightScore t r p| ≤ C * |gap t r u - gap t r p| := by
  obtain ⟨C, hC, d, hd, h⟩ := slow_slope_bound ht hr
  refine ⟨C, hC, d, hd.1, fun p hp u hu ↦ ?_⟩
  have ht0 : 0 < t := by linarith [ht.1]
  have hmono (s : ℝ) (hs : s = 1 ∨ s = -1) :
      MonotoneOn (fun v ↦ C * gap t r v - s * rightScore t r v) (Ioo 0 d) := by
    have hder (v : ℝ) (hv : v ∈ Ioo 0 d) :
        HasDerivAt (fun z ↦ C * gap t r z - s * rightScore t r z)
          (C * jac t r v - s * scoreSlope t r v) v := by
      have hi : v ∈ Ioo (0 : ℝ) 1 := ⟨hv.1, hv.2.trans hd.2⟩
      exact ((gap_deriv ht0 hi).const_mul C).sub ((score_derivative ht0 hi).const_mul s)
    have hf : DifferentiableOn ℝ (fun v ↦ C * gap t r v - s * rightScore t r v) (Ioo 0 d) :=
      fun v hv ↦ (hder v hv).differentiableAt.differentiableWithinAt
    apply monotoneOn_of_deriv_nonneg (convex_Ioo _ _) hf.continuousOn (hf.mono interior_subset)
    intro v hv
    rw [(hder v (interior_subset hv)).deriv]
    rcases hs with rfl|rfl <;> linarith [abs_le.mp (h v (interior_subset hv))]
  have h₁ := hmono 1 (.inl rfl)
  have h₂ := hmono (-1) (.inr rfl)
  rw [abs_le]
  rcases le_total p u with hpu|hpu
  · constructor <;> linarith only [h₁ hp hu hpu, h₂ hp hu hpu,
      mul_le_mul_of_nonneg_left (le_abs_self (gap t r u - gap t r p)) hC.le]
  constructor <;> linarith only [h₁ hu hp hpu, h₂ hu hp hpu,
    mul_le_mul_of_nonneg_left (neg_le_abs (gap t r u - gap t r p)) hC.le]

theorem shift_slope (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ico (-1 : ℝ) (1 / 2)) :
    ∃ C > (0 : ℝ), ∃ d > (0 : ℝ), ∀ p ∈ Ioo (0 : ℝ) d, ∀ u ∈ Ioo (0 : ℝ) d,
      |rightScore t r u - rightScore t r p| ≤ C * |gap t r u - gap t r p| :=
  shift_slope_closed ⟨ht.1.le, ht.2⟩ hr

end Asymptotics.FKMLMixed
