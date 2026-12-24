module

public import Asymptotics.Edge.Poisson
import all Asymptotics.Edge.Poisson

set_option linter.style.header false

/-!
# Measurability of the fractional FKML Poisson optimum

A measurable shift can depend on the entire point configuration. In each
box separate the random count from the summands before taking the finite
sum. At the canonical score root the truncated log gains converge almost
surely to the optimized limiting log gain.

## Deviations
Measurability of the limiting gain is asserted only almost everywhere
under the Poisson law. The log criterion is used only at feasible shifts.
-/

public section

open Asymptotics.Endpoint MeasureTheory Filter Topology

namespace Asymptotics.FKMLFractional

/-- The finite-cutoff log criterion at a measurable data-dependent shift. -/
theorem cutoff_measurable (α : ℝ) (M : ℕ) {v : PoissonSpace → ℝ}
    (hv : Measurable v) :
    Measurable (fun w ↦ poissonLog α w M (v w)) := by
  unfold poissonLog
  apply Measurable.sub _ ((hv.const_mul α).mul_const _)
  apply Measurable.const_mul
  apply Finset.measurable_sum
  intro j _
  let f (p : ℕ × PoissonSpace) : ℝ :=
    ∑ i ∈ Finset.range p.1, Real.log (1 + v p.2 / location α p.2 j i)
  have hf : Measurable f := by
    apply measurable_from_prod_countable_right
    intro n
    dsimp [f]
    apply Finset.measurable_sum
    intro i _
    unfold location
    fun_prop
  exact hf.comp ((measurable_pi_apply j).fst.prodMk measurable_id)

/-- The maximizing shift and the maximized log likelihood are jointly
measurable up to completion, including the dependence between them. -/
theorem peak_measurable {α : ℝ} (hα : 1 < α) (h2 : α < 2) :
    AEMeasurable (fun w ↦ (poissonRoot α w, poissonLogLimit α w (poissonRoot α w)))
      (poissonLaw α) := by
  have hr := measurable_poissonRoot α
  refine hr.aemeasurable.prodMk ?_
  apply aemeasurable_of_tendsto_metrizable_ae atTop
    (fun q : ℕ ↦ (cutoff_measurable α (2^q) hr).aemeasurable)
  filter_upwards [poissonLog_argmax_ae hα h2] with w hw
  exact hw.1 _ hw.2.1

end Asymptotics.FKMLFractional
