module

public import Asymptotics.Families.FKMLMixedScaleInfo
public import Asymptotics.Families.FKMLScaleFar
import all Asymptotics.Families.FKMLMixedScale
import all Asymptotics.Families.FKMLFractionalCentered
import all Asymptotics.Families.FKMLRegularScale
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Relative increments of the FKML gap and scale scores

## Deviations
Issue #114. The opposite shape is nonpositive. The gap displacement is
bounded relative to one plus the true gap, which can be unbounded.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory ProbabilityTheory Filter Topology
open Asymptotics.FKMLRegular Asymptotics.FKMLGlobal Asymptotics.FKMLFractional
namespace Asymptotics.FKMLMixed

local notation "A" => FKMLFractionalDensity.score
local notation "H" => FKMLFractionalDensity.curvature
variable {t r p u : ℝ}

private def longWeight (t r p : ℝ) := (1 + (if r = 0 then gap t r p else 0))^2

private theorem longWeight_int (ht : 0 < t) : Integrable (longWeight t r) unitLaw := by
  unfold longWeight
  by_cases hr : r = 0
  · subst r
    have h₁ := power_memLp (show -t < 1 / 2 by linarith)
    have h₂ := (reflected_tail_memLp (a := 0) (by norm_num)).comp_measurePreserving reflection
    simpa [gap, FKMLWindows.opposite, Function.comp_def, Pi.add_def, Pi.mul_def,
      tail] using ((memLp_const (1 : ℝ)).add (h₁.add (h₂.const_mul t))).integrable_sq
  simp [hr]

private theorem step_abs (ht : 0 < t) (hp : p ∈ Ioo (0 : ℝ) 1) (hu : u ∈ Ioo (0 : ℝ) 1)
    {K : ℝ} (hK : 0 ≤ K) (h : ∀ v ∈ uIcc p u, |H t r v| ≤ K) :
    |A t r u - A t r p| ≤ K * |gap t r u - gap t r p| := by
  have hmono (s : ℝ) (hs : s = 1 ∨ s = -1) :
      MonotoneOn (fun v ↦ K * gap t r v - s * A t r v) (uIcc p u) := by
    have hd (v : ℝ) (hv : v ∈ uIcc p u) :
        ∃ d ≥ (0 : ℝ), HasDerivAt (fun z ↦ K * gap t r z - s * A t r z) d v := by
      have hi := ordConnected_Ioo.uIcc_subset hp hu hv
      have ha : HasDerivAt (A t r) (H t r v * jac t r v) v :=
        FKMLFractionalDensity.curvature_derivative ht hi
      refine ⟨_,?_,((gap_deriv ht hi).const_mul K).sub (ha.const_mul s)⟩
      rw [← mul_assoc, ← sub_mul]
      apply mul_nonneg _ (jac_pos ht hi).le
      rcases hs with rfl|rfl <;> linarith [abs_le.mp (h v hv)]
    have hf : DifferentiableOn ℝ (fun v ↦ K * gap t r v - s * A t r v) (uIcc p u) :=
      fun v hv ↦ (hd v hv).choose_spec.2.differentiableAt.differentiableWithinAt
    apply monotoneOn_of_deriv_nonneg (convex_Icc _ _) hf.continuousOn (hf.mono interior_subset)
    intro v hv
    obtain ⟨d,hd',he⟩ := hd v (interior_subset hv)
    rwa [he.deriv]
  have h₁ := hmono 1 (.inl rfl)
  have h₂ := hmono (-1) (.inr rfl)
  rcases le_total p u with hpu|hpu
  · replace h₁ := h₁ left_mem_uIcc right_mem_uIcc hpu
    replace h₂ := h₂ left_mem_uIcc right_mem_uIcc hpu
    rw [abs_le]
    constructor <;> linarith [mul_le_mul_of_nonneg_left
      (le_abs_self (gap t r u - gap t r p)) hK]
  replace h₁ := h₁ right_mem_uIcc left_mem_uIcc hpu
  replace h₂ := h₂ right_mem_uIcc left_mem_uIcc hpu
  rw [abs_le]
  constructor <;> linarith [mul_le_mul_of_nonneg_left
    (neg_le_abs (gap t r u - gap t r p)) hK]

private theorem remote (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Icc (-1 : ℝ) 1)
    {C : ℝ} (hC : 0 < C)
    (h : ∀ v ∈ Ioo (0 : ℝ) 1, 1 / 2 ≤ v →
      (1 + gap t r v) * |A t r v| ≤ C * (1 + (if r = 0 then gap t r v else 0)) ∧
      (1 + gap t r v) ^ 2 * |H t r v| ≤ C * (1 + (if r = 0 then gap t r v else 0)) ^ 2)
    (hp : p ∈ Ioo (0 : ℝ) 1) (hu : u ∈ Ioo (0 : ℝ) 1)
    (hg : 6 ≤ gap t r p) (hd : |gap t r u - gap t r p| ≤ (1 + gap t r p) / 2) :
    |A t r u - A t r p| ≤ 16 * C * longWeight t r p / (1 + gap t r p)^2 *
      |gap t r u - gap t r p| ∧
    (1 + gap t r p) * |A t r p| ≤ C * longWeight t r p := by
  have ht0 : 0 < t := by linarith [ht.1]
  have hpg : 0 < gap t r p := by linarith
  have hfar (v : ℝ) (hv : v ∈ Ioo (0 : ℝ) 1) (hgv : 2 < gap t r v) : 1/2 ≤ v := by
    by_contra! hl
    have hh := gap_le_power_add ht0 hr ⟨hv.1.le, hl.le⟩
    nlinarith [rpow_le_one hv.1.le hv.2.le ht0.le, ht.2]
  constructor
  · apply step_abs ht0 hp hu (by unfold longWeight; positivity)
    intro v hv
    have hv' := ordConnected_Ioo.uIcc_subset hp hu hv
    have he : (1 + gap t r p) / 2 ≤ 1 + gap t r v ∧
        1 + gap t r v ≤ 2 * (1 + gap t r p) := by
      have hm := (gap_strictMonoOn ht0 r).monotoneOn
      rcases mem_uIcc.mp hv with hv|hv
      · constructor <;> linarith [hm hp hv' hv.1, hm hv' hu hv.2, abs_le.mp hd]
      · constructor <;> linarith [hm hu hv' hv.1, hm hv' hp hv.2, abs_le.mp hd]
    have hgv : 2 < gap t r v := by linarith
    have hh := (h v hv' (hfar _ hv' hgv)).2
    have he' : (1 + (if r = 0 then gap t r v else 0)) ^ 2 ≤ 4 * longWeight t r p := by
      unfold longWeight
      split
      · nlinarith [pow_le_pow_left₀ (by linarith : 0 ≤ 1 + gap t r v) he.2 2]
      norm_num
    rw [le_div_iff₀ (by positivity), mul_comm]
    calc
      _ ≤ (2 * (1 + gap t r v)) ^ 2 * |H t r v| := by gcongr; linarith
      _ ≤ _ := by linarith [mul_le_mul_of_nonneg_left he' hC.le]
  refine (h p hp (hfar _ hp (by linarith))).1.trans (mul_le_mul_of_nonneg_left ?_ hC.le)
  unfold longWeight
  split <;> nlinarith

private theorem remote_algebra {g y U V C W : ℝ}
    (hg : 0 < g) (hy : 0 < y) (hd : |y - g| ≤ (1 + g) / 2)
    (hC : 0 < C) (hW : 0 ≤ W) (h : |V - U| ≤ 16 * C * W / (1 + g) ^ 2 * |y - g|)
    (hu : (1 + g) * |U| ≤ C * W) :
    |(-1 - y * V) - (-1 - g * U)| ≤ 33 * C * W * (|y - g| / (1 + g)) ∧
    |V - U| ≤ 33 * C * W * (|y - g| / (1 + g)) := by
  have hv : |V - U| * (1 + g) ^ 2 ≤ 16 * C * W * |y - g| := by
    rwa [div_mul_eq_mul_div, le_div_iff₀ (by positivity)] at h
  have hd' := abs_nonneg (y - g)
  have hf := mul_nonneg (mul_nonneg hC.le hW) hd'
  constructor
  · rw [show (-1 - y * V) - (-1 - g * U) = -(y * (V-U) + U * (y-g)) by ring, abs_neg]
    apply (abs_add_le _ _).trans
    rw [abs_mul, abs_of_pos hy, abs_mul, ← mul_div_assoc, le_div_iff₀ (by positivity)]
    have he := mul_le_mul_of_nonneg_right (show y ≤ 2*(1+g) by linarith [abs_le.mp hd])
      (show 0 ≤ |V-U| * (1+g) by positivity)
    linarith only [he, hv, mul_le_mul_of_nonneg_right hu hd']
  rw [← mul_div_assoc, le_div_iff₀ (by positivity)]
  linarith only [hf, hv, mul_nonneg (abs_nonneg (V-U)) (show 0 ≤ g+g^2 by positivity)]

private theorem local_algebra {g y U V β C : ℝ} (hg : 0 < g) (hy : 0 < y)
    (hd : |y - g| ≤ (1 + g) / 2) (hg' : g ≤ 6) (hβ : β ∈ Icc (0 : ℝ) 1) (hC : 0 < C)
    (h : |(V - β * y⁻¹) - (U - β * g⁻¹)| ≤ C * |y - g| + |β * y⁻¹ - β * g⁻¹|) :
    let W := 7 * (11 * C + 2 * |β * g⁻¹| + |U| + 2)
    |(-1 - y * V) - (-1 - g * U)| ≤ W * (|y - g| / (1 + g)) ∧
      (4 ≤ g → |V - U| ≤ W * (|y - g| / (1 + g))) := by
  have hy' : y ≤ 11 := by linarith [abs_le.mp hd]
  have h₀ : 0 ≤ 11 * C + 2 * |β * g⁻¹| + |U| + 2 := by positivity
  have hx := abs_nonneg (y-g)
  have hb : 0 ≤ β := hβ.1
  dsimp only
  have hw : (11 * C + 2 * |β * g⁻¹| + |U| + 2) * |y - g| ≤
      7 * (11 * C + 2 * |β * g⁻¹| + |U| + 2) * (|y - g| / (1+g)) := by
    rw [← mul_div_assoc, le_div_iff₀ (by positivity)]
    linarith only [mul_le_mul_of_nonneg_right hg' (mul_nonneg h₀ hx)]
  constructor
  · apply (increment_algebra hg hy h).trans
    apply le_trans _ hw
    exact mul_le_mul_of_nonneg_right (by linarith [mul_le_mul_of_nonneg_right hy' hC.le]) hx
  intro hbig
  have hy1 : 1 ≤ y := by linarith [abs_le.mp hd]
  have he : |β * y⁻¹ - β * g⁻¹| ≤ |y - g| := by
    rw [show β * y⁻¹ - β * g⁻¹ = -(β * (y-g) / (g*y)) by field_simp; ring,
      abs_neg, abs_div, abs_mul, abs_of_nonneg hb, abs_of_pos (by positivity : 0 < g*y),
      div_le_iff₀ (by positivity), mul_comm β]
    exact mul_le_mul_of_nonneg_left (by nlinarith [hβ.2]) hx
  apply le_trans _ hw
  rw [show V - U = (V - β*y⁻¹ - (U - β*g⁻¹)) + (β*y⁻¹ - β*g⁻¹) by ring]
  apply (abs_add_le _ _).trans
  linarith [mul_nonneg (abs_nonneg U) hx, mul_nonneg (abs_nonneg (β*g⁻¹)) hx,
    mul_nonneg hC.le hx]

theorem scale_lipschitz (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Icc (-1 : ℝ) 0) :
    ∃ W : ℝ → ℝ, Measurable W ∧ Integrable W unitLaw ∧ (∀ p, 0 ≤ W p) ∧
      ∀ p ∈ Ioo (0 : ℝ) 1, ∀ u ∈ Ioo (0 : ℝ) 1,
      |gap t r u - gap t r p| ≤ (1 + gap t r p) / 2 →
      |S t r u - S t r p| ≤ W p * (|gap t r u - gap t r p| / (1 + gap t r p)) ∧
      (4 ≤ gap t r p →
        |A t r u - A t r p| ≤ W p * (|gap t r u - gap t r p| / (1 + gap t r p))) := by
  have ht0 : 0 < t := by linarith [ht.1]
  have ht' : t ∈ Ioo (0 : ℝ) 1 := ⟨ht0, ht.2⟩
  have hr' : r ∈ Ico (-1 : ℝ) (1 / 2) := ⟨hr.1, by linarith [hr.2]⟩
  have hr1 : r ∈ Icc (-1 : ℝ) 1 := ⟨hr.1, by linarith [hr.2]⟩
  obtain ⟨C,hC,h⟩ := regular_increment (q := ((0,1),t,r)) ht hr zero_lt_one
  obtain ⟨D,hD,hfar⟩ := scale_far ht hr
  let V := fun p ↦ 7 * (11 * C + 2 * |(1 / t - 1) * (gap t r p)⁻¹| + |A t r p| + 2)
  let W := fun p ↦ V p + 33 * D * longWeight t r p
  refine ⟨W,?_,?_,?_,fun p hp u hu hd ↦ ?_⟩
  · have hm := measurable_gap t r
    unfold W V longWeight FKMLFractionalDensity.score
    fun_prop
  · have hj := (inv_integrable ht' hr1).const_mul (1/t-1)
    have ha : Integrable (A t r) unitLaw := by
      have hs := (FKMLMixed.remainder_moment ht hr').2.1.add (basePole_integrable ht' hr1)
      simpa [remainder,Pi.add_def] using hs
    exact (((((integrable_const (11*C)).add (hj.abs.const_mul 2)).add ha.abs).add
      (integrable_const 2)).const_mul 7).add ((longWeight_int ht0).const_mul (33*D))
  · intro p
    unfold W V longWeight
    positivity
  have hg := (rpow_pos_of_pos hp.1 t).trans_le (power_le_gap ht0 hr1 ⟨hp.1.le,hp.2⟩)
  have hy := (rpow_pos_of_pos hu.1 t).trans_le (power_le_gap ht0 hr1 ⟨hu.1.le,hu.2⟩)
  have hW : 0 ≤ longWeight t r p := sq_nonneg _
  have hV : 0 ≤ V p := by unfold V; positivity
  have hx : 0 ≤ |gap t r u - gap t r p| / (1 + gap t r p) := by positivity
  unfold S
  rw [scale_gap ht0, scale_gap ht0]
  rcases le_total (gap t r p) 6 with he | he
  · have h₀ := h p hp u hu
    simp only [regularPart,basePole,poleTerm,add_zero,mul_sub,sub_sub_sub_cancel_right,
      one_mul] at h₀
    have he' := exponent ht
    have hβ : 1/t - 1 ∈ Icc (0 : ℝ) 1 :=
      ⟨by linarith [he'.1],by linarith [he'.2]⟩
    have ha := local_algebra hg hy hd he hβ hC (U := A t r p) (V := A t r u) h₀
    have hw := mul_le_mul_of_nonneg_right (show V p ≤ W p from
      le_add_of_nonneg_right (by positivity)) hx
    exact ⟨ha.1.trans hw, fun hl ↦ (ha.2 hl).trans hw⟩
  obtain ⟨hf, hf'⟩ := remote ht hr1 hD hfar hp hu he hd
  have ha := remote_algebra hg hy hd hD hW hf hf'
  have hw := mul_le_mul_of_nonneg_right
    (show 33 * D * longWeight t r p ≤ W p from le_add_of_nonneg_left hV) hx
  exact ⟨ha.1.trans hw, fun _ ↦ ha.2.trans hw⟩

end Asymptotics.FKMLMixed
