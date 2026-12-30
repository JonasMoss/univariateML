module
public import UnivariateML.Family.SichelIndex
import Mathlib.MeasureTheory.Integral.IntegralEqImproper
import Mathlib.Analysis.SpecialFunctions.ImproperIntegrals
import Mathlib.Analysis.SpecialFunctions.Gaussian.GaussianIntegral
import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.Ring
import Mathlib.Tactic.Positivity
import Mathlib.Tactic.FunProp
import Mathlib.Tactic.GCongr

set_option linter.style.header false

@[expose] public section
open Set MeasureTheory ProbabilityTheory Filter Topology Real
open scoped NNReal ENNReal

/-! # Finite boundary points of the Sichel family

The χ = 0 face is a gamma mixing law precisely for λ > 0.
The ψ = 0 face is an inverse-gamma law precisely for λ < 0.
Reciprocal substitution exchanges the two conditions.

## Deviations

The endpoint cell masses are given as ratios of ordinary integrals.
No evaluation of a Bessel function or change of the open fit domain
is needed.
-/

namespace UnivariateML.Sichel
open MixedPoisson

/-- Admissible finite limits, including the two proper open faces. -/
def regular (p : Parameter) : Prop :=
  0 ≤ p.chi ∧ 0 ≤ p.psi ∧ (0 < p.chi ∨ 0 < p.index) ∧ (0 < p.psi ∨ p.index < 0)

theorem domain_regular {p : Parameter} (hp : p ∈ domain) : regular p :=
  ⟨hp.1.le, hp.2.le, Or.inl hp.1, Or.inl hp.2⟩

private theorem reciprocal (l c d : ℝ) :
    Integrable (weight ⟨l, c, d⟩) base ↔ Integrable (weight ⟨-l, d, c⟩) base := by
  change IntegrableOn _ (Ioi (0:ℝ)) volume ↔ IntegrableOn _ (Ioi (0:ℝ)) volume
  rw [← integrableOn_Ioi_comp_rpow_iff' _ (by norm_num : (-1:ℝ) ≠ 0)]
  have he : EqOn (fun w : ℝ ↦ w ^ ((-1:ℝ) - 1) • weight ⟨l, c, d⟩ (w ^ (-1:ℝ)))
      (weight ⟨-l, d, c⟩) (Ioi 0) := by
    intro w hw
    simp only [smul_eq_mul, Real.rpow_neg_one, weight, inv_inv, Real.log_inv]
    rw [Real.rpow_def_of_pos (show 0 < w from hw), ← Real.exp_add]
    congr 1
    ring
  exact ⟨fun h ↦ h.congr_fun he measurableSet_Ioi, fun h ↦ h.congr_fun he.symm measurableSet_Ioi⟩

private theorem direct_zero {l c : ℝ} (hc : 0 ≤ c)
    (hi : Integrable (weight ⟨l, c, 0⟩) base) : l < 0 := by
  have h : Integrable (weight ⟨l, c, 0⟩) (volume.restrict (Ioi 1)) :=
    hi.mono_measure (Measure.restrict_mono_set _ (Ioi_subset_Ioi zero_le_one))
  suffices IntegrableOn (fun w : ℝ ↦ w ^ (l-1)) (Ioi 1) by
    linarith [(integrableOn_Ioi_rpow_iff zero_lt_one).mp this]
  refine (h.const_mul (Real.exp (c/2))).mono' (by fun_prop) ?_
  filter_upwards [ae_restrict_mem (μ := volume) measurableSet_Ioi] with w hw
  have hw' : 1 < w := hw
  have hp := zero_lt_one.trans hw'
  rw [Real.norm_of_nonneg (Real.rpow_nonneg hp.le _), Real.rpow_def_of_pos hp, weight,
    ← Real.exp_add, Real.exp_le_exp]
  simp only [zero_mul, zero_div, sub_zero]
  linarith [mul_le_of_le_one_right hc (inv_le_one_of_one_le₀ hw'.le)]

private theorem gamma_integrable {l d : ℝ} (hl : 0 < l) (hd : 0 < d) :
    Integrable (weight ⟨l, 0, d⟩) base := by
  have h := integrableOn_rpow_mul_exp_neg_mul_rpow
    (by linarith : -1 < l-1) zero_lt_one (half_pos hd)
  refine h.congr_fun ?_ measurableSet_Ioi
  intro w hw
  dsimp only
  rw [Real.rpow_one, Real.rpow_def_of_pos (show 0 < w from hw), ← Real.exp_add, weight]
  congr 1
  ring

theorem integrable_regular {p : Parameter} (hp : regular p) : Integrable (weight p) base := by
  rcases p with ⟨l, c, d⟩
  rcases hp with ⟨hc, hd, hc', hd'⟩
  change 0 ≤ c at hc
  change 0 ≤ d at hd
  change 0 < c ∨ 0 < l at hc'
  change 0 < d ∨ l < 0 at hd'
  rcases hc.eq_or_lt with h|h
  · subst c
    have hl := hc'.resolve_left (lt_irrefl _)
    exact gamma_integrable hl (hd'.resolve_right hl.not_gt)
  rcases hd.eq_or_lt with h'|h'
  · subst d
    apply (reciprocal _ _ _).mpr
    exact gamma_integrable (neg_pos.mpr (hd'.resolve_left (lt_irrefl _))) h
  exact integrable_weight ⟨h, h'⟩

theorem regular_of_integrable {p : Parameter} (hc : 0 ≤ p.chi) (hd : 0 ≤ p.psi)
    (hi : Integrable (weight p) base) : regular p := by
  rcases p with ⟨l, c, d⟩
  change 0 ≤ c at hc
  change 0 ≤ d at hd
  refine ⟨hc, hd, ?_, ?_⟩
  · rcases hc.eq_or_lt with h|h
    · subst c
      exact Or.inr (neg_neg_iff_pos.mp (direct_zero hd ((reciprocal _ _ _).mp hi)))
    exact Or.inl h
  · rcases hd.eq_or_lt with h|h
    · subst d
      exact Or.inr (direct_zero hc hi)
    exact Or.inl h

/-- Integral formula, also used on the proper gamma and inverse-gamma faces. -/
noncomputable def boundaryMass (p : Parameter) (k : ℕ) :=
  (∫ w, weight p w * pmf w k ∂base) / Z p

theorem regular_Z_pos {p : Parameter} (hp : regular p) : 0 < Z p := by
  rw [Z, integral_pos_iff_support_of_nonneg (fun w ↦ (weight_pos p w).le) (integrable_regular hp)]
  have hs : Function.support (weight p) = univ :=
    Set.eq_univ_of_forall fun w ↦ (weight_pos p w).ne'
  rw [hs, base, Measure.restrict_apply_univ]
  exact isOpen_Ioi.measure_pos volume nonempty_Ioi

end UnivariateML.Sichel
end
