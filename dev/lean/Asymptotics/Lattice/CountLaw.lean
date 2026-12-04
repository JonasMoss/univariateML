module

public import Mathlib.Probability.ProbabilityMassFunction.Basic
public import Mathlib.MeasureTheory.Measure.ProbabilityMeasure
public import Mathlib.Topology.Algebra.InfiniteSum.ENNReal
import Mathlib.MeasureTheory.Measure.Real

set_option linter.style.header false

public section

open MeasureTheory
open scoped ENNReal

namespace Asymptotics.Lattice

variable {A : Type*} [MeasurableSpace A] [MeasurableSingletonClass A]

private noncomputable def countPMF (p : A → ℝ) (hp : ∀ k, 0 ≤ p k)
    (hs : HasSum p 1) : PMF A := by
  let f : A → ℝ≥0∞ := fun k ↦ ENNReal.ofReal (p k)
  have hf : ∑' k, f k = 1 := by
    rw [← ENNReal.ofReal_tsum_of_nonneg hp hs.summable, hs.tsum_eq, ENNReal.ofReal_one]
  exact ⟨f, hf ▸ CompleteLattice.summable.hasSum⟩

/-- Turn normalized nonnegative summable masses into a probability law. -/
noncomputable def countLaw (p : A → ℝ) (hp : ∀ k, 0 ≤ p k)
    (hs : HasSum p 1) : ProbabilityMeasure A :=
  ⟨(countPMF p hp hs).toMeasure, inferInstance⟩

theorem countLaw_mass (p : A → ℝ) (hp : ∀ k, 0 ≤ p k) (hs : HasSum p 1) (k : A) :
    (countLaw p hp hs : Measure A).real {k} = p k := by
  unfold countLaw
  simp only [ProbabilityMeasure.coe_mk, measureReal_def]
  rw [PMF.toMeasure_apply_singleton _ _ (measurableSet_singleton _)]
  change (ENNReal.ofReal (p k)).toReal = p k
  exact ENNReal.toReal_ofReal (hp k)

/-- Normalize positive summable weights. -/
noncomputable def weightLaw (w : A → ℝ) (hw : ∀ k, 0 ≤ w k)
    (hs : Summable w) (ht : 0 < ∑' k, w k) : ProbabilityMeasure A :=
  countLaw (fun k ↦ w k / ∑' j, w j) (fun k ↦ div_nonneg (hw k) ht.le)
    (by simpa only [div_self ht.ne'] using hs.hasSum.div_const (∑' j, w j))

theorem weightLaw_mass (w : A → ℝ) (hw : ∀ k, 0 ≤ w k)
    (hs : Summable w) (ht : 0 < ∑' k, w k) (k : A) :
    (weightLaw w hw hs ht : Measure A).real {k} = w k / ∑' j, w j :=
  countLaw_mass _ _ _ _

end Asymptotics.Lattice
end
