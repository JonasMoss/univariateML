module

public import Asymptotics.Basic.SmoothOrthant
public import Asymptotics.Basic.PositiveTest
import all Asymptotics.Basic.SmoothOrthant

set_option linter.style.header false

/-! # One-sided comparison of orthant probabilities

Decreasing nonnegative scalar factors give a product with nonnegative
mixed second-order coefficients. An upper estimate on the difference
of its expectations transfers to a comparison at shifted thresholds.

## Deviations

The ordered smooth comparison is an explicit input. The width is
strictly positive, and both vectors live on the same probability space.
-/

public section
open Real Set MeasureTheory
namespace Asymptotics.LindebergReplace

theorem cutoff_antitone (b : ℝ) {h : ℝ} (hh : 0 < h) : Antitone (cutoff b h) := by
  intro x y hxy
  exact sub_le_sub_left (smoothTransition.monotone
    (div_le_div_of_nonneg_right (sub_le_sub hxy le_rfl) hh.le)) _

theorem orthant_upper :
    ∃ D > (0 : ℝ), ∀ {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
      {J : Type*} [Fintype J] {X Y : Ω → J → ℝ}, Measurable X → Measurable Y →
      ∀ b : J → ℝ, ∀ h : ℝ, 0 < h → ∀ ε : ℝ,
        (∀ F, PositiveTest F ((D / h) ^ 2) ((D / h) ^ 3) →
          (∫ ω, F (X ω) ∂P) - ∫ ω, F (Y ω) ∂P ≤ ε) →
        P.real {ω | ∀ j, X ω j ≤ b j} ≤ P.real {ω | ∀ j, Y ω j ≤ b j + h} + ε := by
  obtain ⟨D, hd, hs⟩ := cutoff_smooth
  refine ⟨D, hd, ?_⟩
  intro Ω _ P _ J _ X Y hx hy b h hh ε hc
  have ht : PositiveTest (smoothOrthant b h) ((D / h) ^ 2) ((D / h) ^ 3) :=
    positive_product (f := fun j ↦ cutoff (b j) h) (by positivity)
      (fun j ↦ hs (b j) h hh) (fun j x ↦ (cutoff_unit _ _ _).1)
      (fun j ↦ cutoff_antitone (b j) hh)
  have hl := real_le_integral (P := P) hx (orthant_measurable b) ht.measurable ht.bounded
    (orthant_lower hh)
  have hu := integral_le_real (P := P) hy (orthant_measurable fun j ↦ b j + h) ht.measurable
    ht.bounded (orthant_majorized (b := b) hh fun _ ↦ le_rfl)
  exact hl.trans ((sub_le_iff_le_add'.mp (hc _ ht)).trans (add_le_add hu le_rfl))

end Asymptotics.LindebergReplace
end
