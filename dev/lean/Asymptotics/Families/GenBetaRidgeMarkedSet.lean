module

public import Asymptotics.Families.GenBetaRidgeContest
import Mathlib.MeasureTheory.Function.SpecialFunctions.Basic

set_option linter.style.header false

/-! # Measurability of the mark and nesting of scan events

The mark uses only the fitted power and shape. Raising both contest
thresholds to a common level gives a containing event independently
of which coordinates carry the tag.

## Deviations

The mark is null measurable when the fitted parameters are measurable
almost everywhere. The inclusions hold for each sample size.
-/

public section
open Real Set MeasureTheory ProbabilityTheory
namespace Asymptotics.GenBetaRidge

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

theorem marked_null {a q : ℕ → Ω → ℝ}
    (ha : ∀ n, AEMeasurable (a n) P) (hq : ∀ n, AEMeasurable (q n) P)
    (r : ℝ) (e : Bool) (n : ℕ) :
    NullMeasurableSet {w | marked r e n (a n w) (q n w)} P :=
  (nullMeasurableSet_le ((ha n).log.div_const (log n)) (aemeasurable_const (b := r))).inter
    (nullMeasurableSet_lt aemeasurable_const (((hq n).sub_const 1).const_mul (signs e)))

private theorem level_le {u v : ℝ} (hu : u ≤ v) (n : ℕ) : level u n ≤ level v n :=
  sqrt_le_sqrt (mul_le_mul_of_nonneg_left (add_le_add le_rfl hu) (by norm_num))

theorem total_mono (s : IIDSample P (expMeasure 1)) {u v : ℝ} (hu : u ≤ v)
    (z : ℝ) (n : ℕ) : total s u z n ⊆ total s v z n :=
  fun _ h ↦ ⟨fun j ↦ (h.1 j).trans (level_le hu n), h.2⟩

theorem contest_sub (s : IIDSample P (expMeasure 1)) (r : ℝ) (e : Bool)
    {u v x : ℝ} (hu : u ≤ x) (hv : v ≤ x) (z : ℝ) (n : ℕ) :
    contest s r e u v z n ⊆ total s x z n := by
  intro w hw
  refine ⟨fun j ↦ (hw.1 j).trans (level_le ?_ n), hw.2⟩
  split
  · exact hu
  · exact hv

end Asymptotics.GenBetaRidge
end
