module

public import Asymptotics.Families.FKMLMixedScalePeak
import all Asymptotics.Families.FKMLWindows
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Single-observation scale score at fixed location

## Deviations
Issue #114. Both shapes are fixed, with a finite opposite endpoint of
shape strictly between zero and one half. Shrinking scale requires a
clearance estimate at that end. Enlarging scale needs no such estimate.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed

local notation "A" => FKMLFractionalDensity.score
variable {t r p u H : ℝ} {q : Chart}

/-- When scale increases and the fitted gap increases, both gaps lie
below one. This keeps the observation away from the opposite endpoint. -/
private theorem held_guard (ht : 0 < t) (hr : 0 < r)
    (hp : p ∈ Ioo (0 : ℝ) 1) (hu : u ∈ Ioo (0 : ℝ) 1)
    (hh : |H| * (2 + t / r) ≤ (1 - r / t) / 2)
    (he : gap t r p + H = (1 + H) * gap t r u)
    (hc : H < 0 → |H| * (2 + t / r) ≤ (1 - p) ^ r / 2) :
    |gap t r u - gap t r p| ≤ |H| * (2 + t / r) ∧
    gap t r u - gap t r p ≤ (1 - p) ^ r / 2 := by
  have hu' := gap_inside ht hr hu
  have hd : |gap t r u - gap t r p| ≤ |H| * (2 + t / r) := by
    rw [show gap t r u - gap t r p = H * (1 - gap t r u) by linarith, abs_mul]
    apply mul_le_mul_of_nonneg_left _ (abs_nonneg _)
    apply (abs_sub _ _).trans
    rw [abs_one, abs_of_pos hu'.1]
    linarith [hu'.2]
  refine ⟨hd, ?_⟩
  by_cases hs : H < 0
  · exact (le_abs_self _).trans (hd.trans (hc hs))
  by_cases h : gap t r u ≤ gap t r p
  · have : 0 < 1 - p := sub_pos.mpr hp.2
    exact (sub_nonpos.mpr h).trans (by positivity)
  have hy : gap t r u < 1 := by
    by_contra! h'
    linarith [mul_le_mul_of_nonneg_left h' (not_lt.mp hs)]
  have hx := (lt_of_not_ge h).trans hy
  unfold gap FKMLWindows.opposite at hx
  rw [ite_eq_right hr.ne'] at hx
  have h₁ : t * ((1 - (1 - p) ^ r) / r) < 1 := by
    linarith [Real.rpow_pos_of_pos hp.1 t]
  rw [← mul_div_assoc, div_lt_iff₀ hr] at h₁
  have h₂ : 1 - (1 - p) ^ r < r / t := (lt_div_iff₀ ht).mpr (by linarith)
  exact (le_abs_self _).trans (hd.trans (hh.trans (by linarith)))

/-- Pointwise error in the scale stationarity equation. The pole change
is measured at the true gap plus the relative scale shift. -/
theorem held_pole_error (ht : q.2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : q.2.2 ∈ Ioo (0 : ℝ) (1 / 2)) {k : ℝ} (hk : 0 < k) (hk' : k ≤ 1 / 2) :
    ∃ δ > (0 : ℝ), ∃ W : ℝ → ℝ, Measurable W ∧ Integrable W unitLaw ∧
      ∀ p ∈ Ioo (0 : ℝ) 1, ∀ u ∈ Ioo (0 : ℝ) 1, ∀ H : ℝ, |H| ≤ δ →
        gap q.2.1 q.2.2 p + H = (1 + H) * gap q.2.1 q.2.2 u →
        (H < 0 → |H| * (2 + q.2.1 / q.2.2) ≤ (1 - p) ^ q.2.2 / 2) →
        |(A q.2.1 q.2.2 u + score q.2.1 q.2.2 u 0) -
          (poleTerm q.2.1 q.2.2 p H + remainder q.2.1 q.2.2 p + score q.2.1 q.2.2 p 0)| ≤
          k * |poleTerm q.2.1 q.2.2 p H - basePole q.2.1 q.2.2 p| + |H| * W p := by
  have ht0 : 0 < q.2.1 := by linarith [ht.1]
  have hr0 := hr.1
  let L := 2 + q.2.1 / q.2.2
  have hL : 0 < L := by unfold L; positivity
  have hL' : 1 ≤ L := by unfold L; linarith [div_pos ht0 hr0]
  have hspan : 0 < 1 - q.2.2 / q.2.1 :=
    sub_pos.mpr ((div_lt_one ht0).mpr (hr.2.trans ht.1))
  obtain ⟨F,hFm,hFi,hF⟩ := scale_pole_error_of_guard ht hr hk hk'
  obtain ⟨G,hGm,hGi,hG⟩ := scale_increment ht hr
  refine ⟨min (k / 4) ((1 - q.2.2 / q.2.1) / 2 / L), by positivity,
    fun p ↦ L * (F p + |G p|), by fun_prop, (hFi.add hGi.abs).const_mul L, ?_⟩
  intro p hp u hu H hH he hc
  obtain ⟨hs, hδ⟩ := le_min_iff.mp hH
  have hρ : 0 < 1 + H := by linarith [(abs_le.mp hs).1]
  have hρ' : |1 + H - 1| ≤ k / 4 := by simpa using hs
  have hρ'' : |1 + H - 1| ≤ |H| * L := by
    simpa using mul_le_mul_of_nonneg_left hL' (abs_nonneg H)
  obtain ⟨hd,hg⟩ := held_guard ht0 hr0 hp hu ((le_div_iff₀ hL).mp hδ) he hc
  have ha := hF p hp u hu (1 + H) H (|H| * L) hρ hρ' hρ'' he hd hg
  have hb := (hG p hp u hu hg).trans
    (mul_le_mul (le_abs_self _) hd (abs_nonneg _) (abs_nonneg _))
  rw [add_sub_add_comm]
  exact (abs_add_le _ _).trans ((add_le_add ha hb).trans (by apply le_of_eq; ring))

end Asymptotics.FKMLMixed
