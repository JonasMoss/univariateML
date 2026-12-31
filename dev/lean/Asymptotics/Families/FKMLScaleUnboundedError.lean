module

public import Asymptotics.Families.FKMLScaleUnboundedInfo
public import Asymptotics.Families.FKMLMixedHeldPole
import all Asymptotics.Families.FKMLMixedScalePeak
import all Asymptotics.Families.FKMLFractionalCentered
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Endpoint score errors under a scale perturbation with an unbounded tail

## Deviations
Issue #114. Shapes are fixed. The absolute displacement of the fitted gap
need not be uniformly small. We use a relative displacement for large gaps.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.Face
open Asymptotics.FKMLRegular Asymptotics.Endpoint
namespace Asymptotics.FKMLMixed

local notation "A" => FKMLFractionalDensity.score

variable {q : Chart}

private theorem relative_gap {g y H ρ d : ℝ} (hg : 0 < g) (he : g + H = ρ * y)
    (h : |H| + |ρ - 1| = d) (hd : d ≤ 1 / 4) :
    |y - g| ≤ (1 + g) / 2 ∧ |y - g| / (1 + g) ≤ 2 * d := by
  have hr : 1 / 2 ≤ ρ := by linarith [(abs_le.mp (show |ρ-1| ≤ 1/4 by
    linarith [abs_nonneg H])).1]
  have ha : ρ * |y-g| ≤ d * (1+g) := by
    rw [← abs_of_pos (show 0 < ρ by linarith), ← abs_mul,
      show ρ * (y-g) = H - (ρ-1)*g by linarith]
    apply (abs_sub _ _).trans
    rw [abs_mul, abs_of_pos hg]
    nlinarith [abs_nonneg H, abs_nonneg (ρ-1), mul_nonneg (abs_nonneg H) hg.le]
  have hb : |y-g| ≤ 2*d*(1+g) := by
    linarith [mul_le_mul_of_nonneg_right hr (abs_nonneg (y-g))]
  exact ⟨by linarith [mul_le_mul_of_nonneg_right hd (show 0 ≤ 1+g by positivity)],
    (div_le_iff₀ (by positivity)).mpr hb⟩

private theorem far_pole {g H β : ℝ} (hg : 4 ≤ g) (hh : |H| ≤ 1 / 4)
    (hb : β ∈ Icc (0 : ℝ) 1) : |β * ((g+H)⁻¹ - g⁻¹)| ≤ |H| := by
  have hg' : 1 ≤ g + H := by linarith [(abs_le.mp hh).1]
  have hn : g ≠ 0 := by linarith
  have hm : g + H ≠ 0 := by linarith
  rw [abs_mul, abs_of_nonneg hb.1,
    show (g+H)⁻¹ - g⁻¹ = -H / ((g+H)*g) by field_simp; ring,
    abs_div, abs_neg]
  exact (mul_le_of_le_one_left (by positivity) hb.2).trans
    (div_le_self (abs_nonneg _) ((one_le_mul_of_one_le_of_one_le hg' (by linarith)).trans
      (le_abs_self _)))

theorem unbounded_error (ht : q.2.1 ∈ Ioo (1 / 2 : ℝ) 1) (hr : q.2.2 ∈ Icc (-1 : ℝ) 0)
    {k : ℝ} (hk : 0 < k) (hk' : k ≤ 1 / 2) :
    ∃ W : ℝ → ℝ, Measurable W ∧ Integrable W unitLaw ∧ (∀ p, 0 ≤ W p) ∧
      ∀ p ∈ Ioo (0 : ℝ) 1, ∀ u ∈ Ioo (0 : ℝ) 1, ∀ ρ H : ℝ,
        |H| + |ρ - 1| ≤ k / 4 →
        gap q.2.1 q.2.2 p + H = ρ * gap q.2.1 q.2.2 u →
        |A q.2.1 q.2.2 u - (poleTerm q.2.1 q.2.2 p H + remainder q.2.1 q.2.2 p)| +
          |S q.2.1 q.2.2 u - S q.2.1 q.2.2 p| ≤
          k * |poleTerm q.2.1 q.2.2 p H - basePole q.2.1 q.2.2 p| +
            (|H| + |ρ - 1|) * W p := by
  let t := q.2.1
  let r := q.2.2
  have ht' : t ∈ Ioo (0 : ℝ) 1 := ⟨by unfold t; linarith [ht.1], ht.2⟩
  have hr1 : r ∈ Icc (-1 : ℝ) 1 := ⟨hr.1, by unfold r; linarith [hr.2]⟩
  obtain ⟨C,hC,h⟩ := regular_increment ht hr (show 0 < k/4 by positivity)
  obtain ⟨G,hGm,hGi,hGp,hG⟩ := scale_lipschitz ht hr
  let Y := fun p ↦ (1/t-1)*(gap t r p)⁻¹
  let W := fun p ↦ 10*C + 2 * |Y p| + 1 + 4*G p
  refine ⟨W,?_,?_,fun p ↦ ?_,fun p hp u hu ρ H hd he ↦ ?_⟩
  · have hm := measurable_gap t r
    unfold W Y
    fun_prop
  · exact (((integrable_const (10*C)).add
      (((inv_integrable ht' hr1).const_mul (1/t-1)).abs.const_mul 2)).add
      (integrable_const 1)).add (hGi.const_mul 4)
  · unfold W
    have := hGp p
    positivity
  let δ := |H| + |ρ-1|
  have hδ : |ρ - 1| ≤ δ := le_add_of_nonneg_left (abs_nonneg _)
  have hH : |H| ≤ δ := le_add_of_nonneg_right (abs_nonneg _)
  have hs := hδ.trans hd
  have hρ : 0 < ρ := by linarith [(abs_le.mp hs).1]
  have hg := unbounded_gap_pos ht hr hp
  obtain ⟨h₁,h₂⟩ := relative_gap hg he (rfl : |H| + |ρ-1| = δ) (by linarith)
  obtain ⟨hS,hA⟩ := hG p hp u hu h₁
  have hGp' := hGp p
  have hG' := mul_le_mul_of_nonneg_left h₂ hGp'
  have hD : 0 ≤ δ := (abs_nonneg _).trans hδ
  have hN : 0 ≤ δ * (10*C + 2*|Y p|) := by positivity
  have hP := mul_nonneg hD hGp'
  let X := poleTerm t r p H - basePole t r p
  change |A t r u - (poleTerm t r p H + remainder t r p)| + _ ≤ k * |X| + δ * W p
  unfold W
  by_cases hfar : 4 ≤ gap t r p
  · have hX : |X| ≤ δ := by
      have hb : 1/t ∈ Ioo (1 : ℝ) 2 := exponent ht
      have hx : X = (1/t-1) * ((gap t r p + H)⁻¹ - (gap t r p)⁻¹) := by
        simp only [X, basePole, poleTerm, add_zero]
        ring
      rw [hx]
      exact (far_pole hfar (by linarith [abs_nonneg (ρ-1)]) ⟨by linarith [hb.1],
        by linarith [hb.2]⟩).trans hH
    rw [show A t r u - (poleTerm t r p H + remainder t r p) =
      A t r u - A t r p - X by unfold X remainder; ring]
    apply (add_le_add_left (abs_sub _ _) _).trans
    linarith only [hA hfar, hG', hS, hN, hX, mul_nonneg hk.le (abs_nonneg X)]
  have hx : X + Y p = (1/t-1)*(gap t r p + H)⁻¹ := by
    simp only [X,Y,poleTerm,basePole,add_zero]
    ring
  have hy : Y u = ρ * (X + Y p) := by
    rw [hx,he,mul_inv_rev]
    unfold Y
    field_simp
    rfl
  have hb : basePole t r u - basePole t r p = ρ*X + (ρ-1)*Y p := by
    calc
      _ = Y u - Y p := by simp only [Y,basePole,poleTerm,add_zero]; ring
      _ = _ := by rw [hy]; ring
  have heq : A t r u - (poleTerm t r p H + remainder t r p) =
      regularPart q u - regularPart q p + (ρ-1)*(X+Y p) := by
    change A t r u - (poleTerm t r p H + (A t r p - basePole t r p)) =
      (A t r u - Y u) - (A t r p - Y p) + _
    rw [hy]
    unfold X
    ring
  rw [heq]
  have hy' := h p hp u hu
  rw [hb] at hy'
  have hl : |gap t r u - gap t r p| ≤ 10*δ := by
    have hu' := (div_le_iff₀ (by positivity)).mp h₂
    linarith only [hu', mul_le_mul_of_nonneg_left (not_le.mp hfar).le hD]
  have he' := error_algebra hk hk' hρ hs hδ (W := 10*C)
    (hy'.trans (add_le_add_left (by linarith [mul_le_mul_of_nonneg_left hl hC.le]) _))
  linarith only [he', hS, hG', hP, hD]

end Asymptotics.FKMLMixed
