module

public import Asymptotics.Families.EdgeConfine
public import Asymptotics.Families.EdgePrefix
public import Asymptotics.Families.EdgeSpacings
import TauCeti.Probability.StrongLaw

set_option linter.style.header false

/-! # Rate and absolute continuity of the Poisson arrival windows

Partial sums of independent unit exponential spacings have unit rate
by the strong law. Each finite collection of consecutive arrivals from
the first point has a density by the invertible prefix change.

## Deviations

We use the exponential spacing construction, with the first arrival at
index zero. The conclusions refer to the law of the entire path.
-/

public section
open MeasureTheory ProbabilityTheory Filter Topology
namespace Asymptotics.ThinEdge

theorem clock_rate : ∀ᵐ w ∂spacingLaw, UnitRate (clock w) := by
  let _ := isProbabilityMeasure_expMeasure (r := 1) one_pos
  have hi : Integrable (fun x : ℝ ↦ x) (expMeasure 1) := by
    simpa using TauCeti.Probability.integrable_pow_expMeasure (r := 1) one_pos 1
  have h := TauCeti.Probability.strong_law_ae_infinitePi (expMeasure 1) hi
  rw [TauCeti.Probability.integral_id_expMeasure one_pos, inv_one] at h
  filter_upwards [h] with w hw
  simpa only [UnitRate, clock, smul_eq_mul, div_eq_inv_mul, Nat.cast_add,
    Nat.cast_one, Function.comp_def] using hw.comp (tendsto_add_atTop_nat 1)

theorem clock_arrivals : Arrivals spacingLaw clock where
  order := by
    filter_upwards [spacings_pos, clock_rate] with w hw hr
    refine ⟨monotone_nat_of_le_succ fun n ↦ ?_, hr.diverges⟩
    simp only [clock, Finset.sum_range_succ]
    exact le_add_of_nonneg_right (hw _).le
  density k := by
    obtain ⟨f, hf, he⟩ := prefix_change k
    rw [← funext he]
    exact hf.comp (spacings_ac _)

end Asymptotics.ThinEdge
