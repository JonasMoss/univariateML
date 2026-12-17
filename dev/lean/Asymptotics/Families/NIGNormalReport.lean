module

public import Asymptotics.Families.NIGNormalSelector
public import Asymptotics.Families.NIGNormalDecisionLaw
import Mathlib.Tactic

set_option linter.style.header false

/-! # Measurability of the normal NIG likelihood report

The Bessel integral is measurable in its argument. Consequently the
totalized log contrast and the branch indicators are measurable on
the entire ambient chart.

## Deviations

The formula outside the physical and supported boundary domains is
used only as a measurable extension.
-/

@[expose] public section
open Set Real MeasureTheory ProbabilityTheory
open UnivariateML.NIGBessel UnivariateML.NIGCollapse UnivariateML.NIGExponent
namespace Asymptotics.NIGNormalFit
open NIGBoundaryNormalInformation NIGNormalDecision NIGBoundaryNormalSeam

noncomputable def contrast {n : ℕ} (y : Fin n → ℝ) (u : V) :=
  (∑ i, closedLog u (y i)) - ∑ i, truth (y i)

private theorem measurable_scaled : Measurable UnivariateML.NIGBessel.scaled := by
  have hc : Continuous (fun p : ℝ × ℝ ↦ exp (-p.2) * sqrt (p.2 * (p.2 + 2*p.1))) := by
    fun_prop
  exact (hc.stronglyMeasurable.integral_prod_right' (ν := volume.restrict (Ioi 0))).measurable

private theorem measurable_actual : Measurable (fun p : ℝ × V ↦ actual p.2 p.1) := by
  have hs := measurable_scaled
  unfold actual density prefactor exponent q alpha beta delta y T
  fun_prop

private theorem measurable_closedLog : Measurable (fun p : ℝ × V ↦ closedLog p.2 p.1) := by
  unfold closedLog
  refine Measurable.ite (measurableSet_eq_fun (by fun_prop) measurable_const) ?_ measurable_actual
  unfold proxy smoothSecond smoothLog D
  fun_prop

theorem measurable_contrast (n : ℕ) :
    Measurable (fun p : (Fin n → ℝ) × V ↦ contrast p.1 p.2) := by
  unfold contrast
  refine Measurable.sub (Finset.measurable_fun_sum _ fun i _ ↦ ?_) ?_
  · exact measurable_closedLog.comp (f := fun p : (Fin n → ℝ) × V ↦ (p.1 i,p.2)) (by fun_prop)
  unfold truth
  fun_prop

theorem measurable_component : Measurable (fun u : V ↦ flags (component u)) := by
  simp only [component,apply_ite flags]
  exact Measurable.ite (measurableSet_lt measurable_const (by fun_prop)) measurable_const
    (Measurable.ite (measurableSet_lt measurable_const (by fun_prop)) measurable_const
      (Measurable.ite (measurableSet_lt (by fun_prop) measurable_const)
        measurable_const measurable_const))

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

theorem measurable_data (s : IIDSample P (gaussianReal 0 1)) (n : ℕ) :
    AEMeasurable (data s n) P :=
  AEMeasurable.of_eval (fun i ↦ (s.law i.val).aemeasurable)

end Asymptotics.NIGNormalFit
