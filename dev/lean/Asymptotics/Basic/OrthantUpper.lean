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

private theorem orthant_bound {Ω J : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] [Fintype J] {X Y : Ω → J → ℝ} (hx : Measurable X)
    (hy : Measurable Y) (b : J → ℝ) {h ε M C : ℝ} (hh : 0 < h)
    (ht : PositiveTest (smoothOrthant b h) M C)
    (hc : (∫ ω, smoothOrthant b h (X ω) ∂P) - ∫ ω, smoothOrthant b h (Y ω) ∂P ≤ ε) :
    P.real {ω | ∀ j, X ω j ≤ b j} ≤ P.real {ω | ∀ j, Y ω j ≤ b j + h} + ε := by
  have hi {Z : Ω → J → ℝ} (hz : Measurable Z) :
      Integrable (fun ω ↦ smoothOrthant b h (Z ω)) P :=
    (integrable_const (1 : ℝ)).mono' (ht.measurable.comp hz).aestronglyMeasurable
      (Filter.Eventually.of_forall fun ω ↦ by simpa using ht.bounded (Z ω))
  have hl : P.real (X ⁻¹' orthant b) ≤ ∫ ω, smoothOrthant b h (X ω) ∂P := by
    have hs := (orthant_measurable b).preimage hx
    rw [← integral_indicator_one hs]
    apply integral_mono ((integrable_const _).indicator hs) (hi hx)
    intro ω
    simpa [indicator, mem_preimage] using! orthant_lower (b := b) hh (X ω)
  let c := fun j ↦ b j + h
  have hu : (∫ ω, smoothOrthant b h (Y ω) ∂P) ≤ P.real (Y ⁻¹' orthant c) := by
    have hs := (orthant_measurable c).preimage hy
    rw [← integral_indicator_one hs]
    apply integral_mono (hi hy) ((integrable_const _).indicator hs)
    intro ω
    simpa [indicator, mem_preimage] using!
      orthant_majorized (b := b) (c := c) hh (fun _ ↦ le_rfl) (Y ω)
  exact hl.trans ((sub_le_iff_le_add'.mp hc).trans (add_le_add hu le_rfl))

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
  exact orthant_bound hx hy b hh ht (hc _ ht)

end Asymptotics.LindebergReplace
end
