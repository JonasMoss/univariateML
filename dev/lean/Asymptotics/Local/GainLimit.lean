module

public import Asymptotics.Basic.Limit

set_option linter.style.header false

/-! # Joint convergence of an estimator and its likelihood gain

A continuous function of a converging estimator gives a joint limit
when it approximates twice the gain in probability.

## Deviations

The approximation and the estimator limit are inputs. The argument
does not require differentiability of the gain function.
-/

@[expose] public section

open Filter MeasureTheory ProbabilityTheory

namespace Asymptotics

theorem joint_gain_limit {Ω Ω' E : Type*} [MeasurableSpace Ω] [MeasurableSpace Ω']
    [NormedAddCommGroup E] [NormedSpace ℝ E] [MeasurableSpace E] [BorelSpace E]
    [SecondCountableTopology E] {P : Measure Ω} {Q : Measure Ω'}
    [IsProbabilityMeasure P] [IsProbabilityMeasure Q]
    {x : ℕ → Ω → E} {X : Ω' → E} {L : ℕ → Ω → ℝ} {f : E → ℝ}
    (hx : TendstoInDistribution x atTop X (fun _ ↦ P) Q)
    (hf : Continuous f) (hm : ∀ n, AEMeasurable (L n) P)
    (he : TendstoInMeasure P (fun n ω ↦ 2 * L n ω - f (x n ω)) atTop (fun _ ↦ 0)) :
    TendstoInDistribution (fun n ω ↦ (x n ω, 2 * L n ω)) atTop (fun z ↦ (X z, f (X z)))
      (fun _ ↦ P) Q := by
  have hc : Continuous (fun y : E ↦ (y, f y)) := continuous_id.prodMk hf
  refine limit_of_sub_tendstoInMeasure (hx.continuous_comp hc) ?_ ?_
  · exact fun n ↦ (hx.forall_aemeasurable n).prodMk (aemeasurable_const.mul (hm n))
  rw [tendstoInMeasure_iff_norm] at he ⊢
  intro ε hε
  simpa [Prod.norm_def] using he ε hε

end Asymptotics
