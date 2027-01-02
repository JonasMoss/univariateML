module

public import Mathlib.Analysis.SpecialFunctions.Log.ENNRealLogExp
public import Mathlib.MeasureTheory.Constructions.BorelSpace.Real
import Mathlib.Tactic

set_option linter.style.header false

/-! # The likelihood ratio statistic with values in `[0, ∞]`

For a log likelihood `ℓ : Θ → [-∞, ∞]`, a model `M` and a null `F`, the statistic is
`D = 2 (sup_M ℓ - sup_F ℓ)`. The model is meant to be closed, with its limit laws as members.

## Convention for undefined values

If `sup_F ℓ` is `∞` or `-∞` the statistic is set to `∞`. This covers the two undefined
differences, `∞ - ∞` and `-∞ - (-∞)`. The remaining case `sup_F ℓ = -∞ < sup_M ℓ` gives
`∞` anyway. A sample with an undefined statistic is therefore counted as a rejection, so an upper
bound on a rejection probability also bounds the probability that the statistic is undefined.
It cannot hold because of a junk value. `lrStat_eq_sub` shows that outside these cases the
statistic is the plain difference. If the likelihood is unbounded over the model but not over
the null, then `D = ∞`.

## Deviations

None. `F ⊆ M` is not built in, and lemmas that need it assume it.
-/

public section

open Set MeasureTheory
open scoped ENNReal NNReal

namespace Asymptotics.Uniform

variable {Θ : Type*}

open Classical in
/-- Twice the gain in log likelihood from the null `F` to the model `M`, and `∞` if the
supremum over the null is infinite. -/
@[expose] noncomputable def lrStat (ℓ : Θ → EReal) (M F : Set Θ) : ℝ≥0∞ :=
  if (⨆ θ ∈ F, ℓ θ) = ⊤ ∨ (⨆ θ ∈ F, ℓ θ) = ⊥ then ∞
  else 2 * ((⨆ θ ∈ M, ℓ θ) - ⨆ θ ∈ F, ℓ θ).toENNReal

variable {ℓ : Θ → EReal} {M M' F F' : Set Θ} {θ₀ : Θ}

/-- Away from infinite null suprema the statistic is the plain difference, without truncation. -/
theorem lrStat_eq_sub (hF : F ⊆ M) (ht : (⨆ θ ∈ F, ℓ θ) ≠ ⊤) (hb : (⨆ θ ∈ F, ℓ θ) ≠ ⊥) :
    (lrStat ℓ M F : EReal) = 2 * ((⨆ θ ∈ M, ℓ θ) - ⨆ θ ∈ F, ℓ θ) := by
  have h : 0 ≤ (⨆ θ ∈ M, ℓ θ) - ⨆ θ ∈ F, ℓ θ :=
    (EReal.sub_nonneg (.inr ht) (.inr hb)).mpr (biSup_mono hF)
  rw [lrStat, ite_eq_right (by tauto), EReal.coe_ennreal_mul, EReal.coe_toENNReal h]
  rfl

/-- The event of a small statistic. Both infinite values of the null supremum are excluded. -/
theorem lrStat_le_iff {c : ℝ≥0} :
    lrStat ℓ M F ≤ c ↔ (⨆ θ ∈ F, ℓ θ) ≠ ⊤ ∧ (⨆ θ ∈ F, ℓ θ) ≠ ⊥ ∧
      (⨆ θ ∈ M, ℓ θ) ≤ ((c / 2 : ℝ) : EReal) + ⨆ θ ∈ F, ℓ θ := by
  by_cases h : (⨆ θ ∈ F, ℓ θ) = ⊤ ∨ (⨆ θ ∈ F, ℓ θ) = ⊥
  · simp only [lrStat, ite_eq_left h, top_le_iff, ENNReal.coe_ne_top, false_iff]
    tauto
  · obtain ⟨ht, hb⟩ := not_or.mp h
    rw [lrStat, ite_eq_right h, ← EReal.sub_le_iff_le_add (.inl hb) (.inl ht)]
    have hc : (c : ℝ≥0∞) = 2 * ENNReal.ofReal (c / 2 : ℝ) := by
      rw [← ENNReal.ofReal_ofNat, ← ENNReal.ofReal_mul (by norm_num), mul_div_cancel₀ _ two_ne_zero,
        ENNReal.ofReal_coe_nnreal]
    rw [hc, ENNReal.mul_le_mul_iff_right two_ne_zero ENNReal.ofNat_ne_top,
      ← EReal.real_coe_toENNReal]
    refine ⟨fun h ↦ ⟨ht, hb, ?_⟩, fun h ↦ EReal.toENNReal_le_toENNReal h.2.2⟩
    have h' := EReal.coe_ennreal_le_coe_ennreal_iff.mpr h
    rw [EReal.coe_toENNReal (EReal.coe_nonneg.mpr (by positivity)),
      EReal.coe_toENNReal_eq_max] at h'
    exact (le_max_right _ _).trans h'

/-- A larger model has a larger statistic. -/
theorem lrStat_mono_model (h : M ⊆ M') : lrStat ℓ M F ≤ lrStat ℓ M' F := by
  refine ENNReal.le_of_forall_nnreal_lt fun c hc ↦ ?_
  refine le_of_not_gt fun hlt ↦ hc.not_ge ?_
  rw [lrStat_le_iff]
  have := lrStat_le_iff.mp hlt.le
  exact ⟨this.1, this.2.1, (biSup_mono h).trans this.2.2⟩

/-- A larger null has a smaller statistic, as long as it stays inside the model. -/
theorem lrStat_anti_null (h : F ⊆ F') (hF : F' ⊆ M) : lrStat ℓ M F' ≤ lrStat ℓ M F := by
  refine ENNReal.le_of_forall_nnreal_lt fun c hc ↦ ?_
  refine le_of_not_gt fun hlt ↦ hc.not_ge ?_
  rw [lrStat_le_iff]
  obtain ⟨ht, hb, hle⟩ := lrStat_le_iff.mp hlt.le
  have hm : (⨆ θ ∈ F, ℓ θ) ≤ ⨆ θ ∈ F', ℓ θ := biSup_mono h
  refine ⟨fun h' ↦ ?_, fun h' ↦ hb (le_bot_iff.mp (h' ▸ hm)), hle.trans (by gcongr)⟩
  have h1 : (⊤ : EReal) ≤ ((c / 2 : ℝ) : EReal) + ⨆ θ ∈ F, ℓ θ :=
    (h' ▸ (biSup_mono hF : (⨆ θ ∈ F', ℓ θ) ≤ ⨆ θ ∈ M, ℓ θ)).trans hle
  exact (EReal.add_lt_top (EReal.coe_ne_top _) ht).not_ge h1

/-- The statistic for any function `φ` of the parameter is at most the statistic for the
full parameter. -/
theorem lrStat_fiber_le {Φ : Type*} (φ : Θ → Φ) (h₀ : θ₀ ∈ M) :
    lrStat ℓ M {θ ∈ M | φ θ = φ θ₀} ≤ lrStat ℓ M {θ₀} :=
  lrStat_anti_null (singleton_subset_iff.mpr ⟨h₀, rfl⟩) (sep_subset _ _)

/-- The statistic does not depend on the parameterization. -/
theorem lrStat_image {Θ' : Type*} (e : Θ' → Θ) (M F : Set Θ') :
    lrStat ℓ (e '' M) (e '' F) = lrStat (ℓ ∘ e) M F := by
  simp only [lrStat, iSup_image, Function.comp_apply]

/-- Only the values on the model and on the null matter. -/
theorem lrStat_congr {ℓ' : Θ → EReal} (hM : ∀ θ ∈ M, ℓ θ = ℓ' θ) (hF : ∀ θ ∈ F, ℓ θ = ℓ' θ) :
    lrStat ℓ M F = lrStat ℓ' M F := by
  simp only [lrStat, biSup_congr hM, biSup_congr hF]

/-- With a null inside the model, the statistic vanishes exactly if the null attains
the finite supremum over the model. -/
theorem lrStat_eq_zero_iff (hF : F ⊆ M) : lrStat ℓ M F = 0 ↔
    (⨆ θ ∈ M, ℓ θ) ≠ ⊤ ∧ (⨆ θ ∈ M, ℓ θ) ≠ ⊥ ∧ (⨆ θ ∈ F, ℓ θ) = ⨆ θ ∈ M, ℓ θ := by
  have h := lrStat_le_iff (ℓ := ℓ) (M := M) (F := F) (c := 0)
  simp only [ENNReal.coe_zero, nonpos_iff_eq_zero, NNReal.coe_zero, zero_div, EReal.coe_zero,
    zero_add] at h
  rw [h]
  have hm : (⨆ θ ∈ F, ℓ θ) ≤ ⨆ θ ∈ M, ℓ θ := biSup_mono hF
  constructor
  · rintro ⟨ht, hb, hle⟩
    have he := hm.antisymm hle
    exact ⟨he ▸ ht, he ▸ hb, he⟩
  · rintro ⟨ht, hb, he⟩
    exact ⟨he ▸ ht, he ▸ hb, he.ge⟩

/-- Rejection in terms of likelihoods: the fit beats the null by a factor above `exp (c / 2)`. -/
theorem lt_lrStat_log_iff {L : Θ → ℝ≥0∞} {c : ℝ≥0} :
    c < lrStat (fun θ ↦ ENNReal.log (L θ)) M F ↔
      (⨆ θ ∈ F, L θ) = ∞ ∨ (⨆ θ ∈ F, L θ) = 0 ∨
        ENNReal.ofReal (Real.exp (c / 2)) * (⨆ θ ∈ F, L θ) < ⨆ θ ∈ M, L θ := by
  have hs (A : Set Θ) : (⨆ θ ∈ A, ENNReal.log (L θ)) = ENNReal.log (⨆ θ ∈ A, L θ) := by
    simp only [← ENNReal.logOrderIso_apply, OrderIso.map_iSup]
  have he : ((c / 2 : ℝ) : EReal) = ENNReal.log (ENNReal.ofReal (Real.exp (c / 2))) := by
    rw [ENNReal.log_ofReal_of_pos (Real.exp_pos _), Real.log_exp]
  rw [← not_le, lrStat_le_iff, hs, hs, he, ← ENNReal.log_mul_add, ENNReal.log_le_log_iff]
  simp only [ne_eq, ENNReal.log_eq_top_iff, ENNReal.log_eq_bot_iff, ← not_lt]
  tauto

/-- The statistic is measurable if the model and the null are countable. Suprema over
other models have to be reduced to countable ones first. -/
theorem measurable_lrStat {Ω : Type*} [MeasurableSpace Ω] {ℓ : Ω → Θ → EReal}
    (hM : M.Countable) (hF : F.Countable) (hℓ : ∀ θ, Measurable fun ω ↦ ℓ ω θ) :
    Measurable fun ω ↦ lrStat (ℓ ω) M F := by
  have hm : Measurable fun ω ↦ ⨆ θ ∈ M, ℓ ω θ := .biSup M hM fun θ _ ↦ hℓ θ
  have hf : Measurable fun ω ↦ ⨆ θ ∈ F, ℓ ω θ := .biSup F hF fun θ _ ↦ hℓ θ
  exact Measurable.ite ((hf (measurableSet_singleton ⊤)).union (hf (measurableSet_singleton ⊥)))
    measurable_const ((hm.sub hf).ereal_toENNReal.const_mul 2)

end Asymptotics.Uniform

end
