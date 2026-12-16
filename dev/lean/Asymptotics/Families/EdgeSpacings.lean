module

public import TauCeti.Probability.Distributions.Exponential.Basic
import TauCeti.MeasureTheory.Measure.PiWithDensity
public import Mathlib.Probability.Independence.InfinitePi

set_option linter.style.header false

/-!
# Positive exponential spacings with absolutely continuous finite prefixes

The coordinate projections of the canonical space have the finite product
exponential law. Absolute continuity follows from the individual densities.

## Deviations

The statement concerns finite prefixes of the raw spacings. Cumulative
arrival times require a further change of coordinates.
-/

public section

open MeasureTheory ProbabilityTheory

namespace Asymptotics.ThinEdge

/-- Canonical independent unit-rate exponential spacings. -/
noncomputable abbrev spacingLaw : Measure (ℕ → ℝ) :=
  Measure.infinitePi (fun _ : ℕ ↦ expMeasure 1)

instance spacingLaw_probability : IsProbabilityMeasure spacingLaw := by
  let _ := isProbabilityMeasure_expMeasure (r := 1) one_pos
  unfold spacingLaw
  infer_instance

theorem spacings_ac (k : ℕ) :
    QuasiMeasurePreserving (fun w : ℕ → ℝ ↦ fun j : Fin k ↦ w j.val) spacingLaw volume := by
  let _ := isProbabilityMeasure_expMeasure (r := 1) one_pos
  have hm : Measurable (fun w : ℕ → ℝ ↦ fun j : Fin k ↦ w j.val) :=
    Measurable.of_eval fun j ↦ measurable_pi_apply j.val
  refine ⟨hm.aemeasurable, ?_⟩
  rw [spacingLaw, Measure.map_infinitePi_infinitePi_of_inj Fin.val_injective,
    Measure.infinitePi_eq_pi, volume_pi]
  apply Measure.AbsolutelyContinuous.pi
  intro i
  rw [TauCeti.Probability.expMeasure_eq_withDensity]
  exact withDensity_absolutelyContinuous _ _

theorem spacings_pos : ∀ᵐ w ∂spacingLaw, ∀ i, 0 < w i := by
  let _ := isProbabilityMeasure_expMeasure (r := 1) one_pos
  apply ae_all_iff.mpr
  rw [spacingLaw]
  intro i
  exact TauCeti.Probability.ae_pos_of_hasLaw_expMeasure
    (measurePreserving_eval_infinitePi (fun _ : ℕ ↦ expMeasure 1) i).hasLaw

end Asymptotics.ThinEdge
end
