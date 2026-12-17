module

public import Asymptotics.Families.NIGIGExpansion
public import Asymptotics.Families.NIGSecondIGWindow
public import Asymptotics.Families.NIGLevyScoreInverse
import Mathlib.Tactic

set_option linter.style.header false

/-! # Sample support and reciprocal weights under Lévy truth

All polynomial powers of the reciprocal weight are integrable. In
particular the closest observation eventually lies outside any fixed
root-n window about the true threshold.

## Deviations

The observations are distances on the positive side of the threshold.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.NIGLevyExpansion
open NIGContinuationIGLaw NIGContinuationSampleWindow NIGIGExpansion

theorem weight_integrable {h : ℝ} (hh : 0 < h) (k : ℕ) :
    Integrable (fun x ↦ weight x^k) (law h 0) := by
  simp only [weight,add_pow,one_pow,one_mul]
  exact integrable_finsetSum _ (fun i _ ↦ (NIGLevyScore.inverse_integrable hh (k-i)).mul_const _)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

theorem safe_window {h R : ℝ} (hh : 0 < h) (hR : 0 < R) (s : IIDSample P (law h 0)) :
    ∀ᵐ ω ∂P, ∀ᶠ n : ℕ in atTop, ∀ i : ℕ, i < n → 2*R/sqrt (n:ℝ) ≤ s.obs i ω := by
  have hpos : ∀ᵐ ω ∂P, ∀ i, 0 < s.obs i ω := ae_all_iff.mpr fun i ↦
    ((s.law i).ae_iff (show Measurable (fun x : ℝ ↦ 0 < x) by fun_prop)).mpr
      (NIGLevyLaw.positive_side h)
  filter_upwards [hpos,maximum_rootN_small s measurable_inv (NIGLevyScore.inverse_integrable hh 4)
    (inv_pos.mpr (show 0 < 2*R by positivity))] with ω hp hw
  filter_upwards [hw,eventually_gt_atTop (0:ℕ)] with n hn hn0 i hi
  have hN : 0 < sqrt (n:ℝ) := sqrt_pos.mpr (by exact_mod_cast hn0)
  have he := hn i hi
  rw [abs_of_pos (inv_pos.mpr (hp i))] at he
  have := hp i
  field_simp at he ⊢
  linarith

theorem support_window {h : ℝ} (hh : 0 < h)
    (s : IIDSample P (law h 0)) :
    ∀ᵐ ω ∂P, ∀ R : ℝ, 0 < R → ∀ᶠ n : ℕ in atTop,
      ∀ i < n, R * (sqrt (n : ℝ))⁻¹ < s.obs i ω := by
  have hall := ae_all_iff.mpr fun k : ℕ ↦
    safe_window hh (R := (k : ℝ) + 1) (by positivity) s
  filter_upwards [hall] with ω hw
  intro R hR
  obtain ⟨k,hk⟩ := exists_nat_gt R
  filter_upwards [hw k, eventually_gt_atTop (0:ℕ)] with n hn hn'
  intro i hi
  apply lt_of_lt_of_le _ (hn i hi)
  rw [← div_eq_mul_inv]
  exact div_lt_div_of_pos_right (by linarith only [hk,hR]) (by positivity)

end Asymptotics.NIGLevyExpansion
