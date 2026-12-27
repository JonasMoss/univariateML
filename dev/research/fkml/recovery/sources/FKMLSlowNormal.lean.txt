module

public import Asymptotics.Families.FKMLSlowLimit
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Interior normal law for the mixed FKML slow shape

## Deviations
Issue #114. The slow shape is strictly above the lower constraint.
Location, scale and the fast shape are held at truth. At the constraint
the projected law in `slow_shape_limit` applies.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal
namespace Asymptotics.FKMLMixed

/-- Away from the lower face the projected score is Gaussian with
variance equal to the reciprocal of the slow shape information. -/
theorem slow_normal_law {t r : ℝ} (ht : t ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : r ∈ Ioo (-1 : ℝ) (1 / 2)) :
    (gaussianReal 0 (info t r 2 2).toNNReal).map (slowProjection t r) =
      gaussianReal 0 ((info t r 2 2)⁻¹).toNNReal := by
  have hJ : 0 < info t r 2 2 := (moments ht ⟨hr.1.le, hr.2⟩).posDef.diag_pos
  have he : slowProjection t r = (· / info t r 2 2) := by
    funext z
    simp [slowProjection, hr.1.ne']
  rw [he, gaussianReal_map_div_const, zero_div]
  congr 1
  apply NNReal.eq
  rw [NNReal.coe_div, Real.coe_toNNReal _ hJ.le, Real.coe_toNNReal _ (inv_nonneg.mpr hJ.le)]
  change info t r 2 2 / (info t r 2 2) ^ 2 = _
  field_simp

variable {q : Chart} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  {a b : Option ℝ} {Q : ℕ → Ω → Chart} [IsProbabilityMeasure P]

/-- In the interior, the slow-only estimator has asymptotic variance
equal to the reciprocal of the slow shape information. -/
theorem slow_shape_normal (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ioo (-1 : ℝ) (1 / 2))
    (hd : side d a b = some (orient d q).2.1) (hr' : side d b a = none)
    (hm : ∀ n, AEMeasurable (Q n) P)
    (hf : HeldFit s hq q.1.1 (some q.1.2) a b Q) :
    TendstoInDistribution (fun (n : ℕ) w ↦ √(n : ℝ) *
      ((orient d (Q n w)).2.2 - (orient d q).2.2)) atTop id (fun _ ↦ P)
      (gaussianReal 0 ((info (orient d q).2.1 (orient d q).2.2 2 2)⁻¹).toNNReal) := by
  have h := slow_shape_limit s d hq ht ⟨hr.1.le, hr.2⟩ hd hr' hm hf
  refine ⟨h.forall_aemeasurable, measurable_id.aemeasurable, ?_⟩
  have hl := h.tendsto
  rw! [slow_normal_law ht hr] at hl
  rw! [Measure.map_id]
  exact hl

end Asymptotics.FKMLMixed
