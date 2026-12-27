module

public import Asymptotics.Families.FKMLSlowOptimizer
import Asymptotics.Face.Halfspace
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Half the limiting mass at the lower FKML shape constraint

## Deviations
Issue #114. This is the atom of the limiting law when only the slow
shape is free. It makes no assertion about exact boundary hits by
finite-sample estimators.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory ProbabilityTheory
namespace Asymptotics.FKMLMixed

/-- At the lower shape constraint the projected Gaussian has an atom of
mass one half at zero. -/
theorem slow_boundary_atom {t : ℝ} (ht : t ∈ Ioo (1 / 2 : ℝ) 1) :
    ((gaussianReal 0 (info t (-1) 2 2).toNNReal).map (slowProjection t (-1))) {0} =
      1 / 2 := by
  have hr : (-1 : ℝ) ∈ Ico (-1 : ℝ) (1 / 2) := ⟨le_rfl, by norm_num⟩
  have hJ : 0 < info t (-1) 2 2 := (moments ht hr).posDef.diag_pos
  have hm : Measurable (slowProjection t (-1)) := by
    unfold slowProjection
    simp only [↓reduceIte]
    fun_prop
  have he : (slowProjection t (-1)) ⁻¹' {0} = Iic 0 := by
    ext x
    simp only [mem_preimage, mem_singleton_iff, slowProjection, ↓reduceIte, mem_Iic]
    rw [max_eq_left_iff, div_le_iff₀ hJ, zero_mul]
  rw [Measure.map_apply hm (measurableSet_singleton _), he]
  exact Face.gaussian_half_nonpositive _ (Real.toNNReal_pos.mpr hJ).ne'

end Asymptotics.FKMLMixed
