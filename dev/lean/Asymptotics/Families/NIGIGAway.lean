module

public import Asymptotics.Basic.RelativeArgmax
import PaperLib.Probability.FunctionalLimit.ContinuousMapping
import Mathlib.Tactic

set_option linter.style.header false

/-! # Removing a fixed margin from a sign comparison

If a real statistic has a weak limit with no mass at zero, probability
bounds that hold away from zero for every fixed margin suffice. This
also permits nonmeasurable decision events through outer probability.

## Deviations

The limiting statistic must be nonzero almost surely. The statistics
at finite sample sizes may have positive mass at zero.
-/

public section
open Set Filter Topology MeasureTheory

namespace Asymptotics.Face

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem highProbability_of_away {Ξ : Type*} [MeasurableSpace Ξ] {Q : Measure Ξ}
    [IsProbabilityMeasure Q] {X : ℕ → Ω → ℝ} {Y : Ξ → ℝ}
    (ht : TendstoInDistribution X atTop Y (fun _ ↦ P) Q) (hy : ∀ᵐ z ∂Q, Y z ≠ 0)
    {D : ℕ × Ω → Prop}
    (h : ∀ a > (0 : ℝ), ∀ᶠ i in highProbability P, a ≤ |X i.1 i.2| → D i) :
    ∀ᶠ i in highProbability P, D i := by
  have hi : TendstoInDistribution (fun n ω ↦ (X n ω)⁻¹) atTop
      (fun z ↦ (Y z)⁻¹) (fun _ ↦ P) Q := by
    apply ht.comp_of_ae_continuousAt_eval (by fun_prop : Measurable fun x : ℝ ↦ x⁻¹)
    filter_upwards [hy] with z hz
    exact continuousAt_id.inv₀ hz
  have hn : ∀ᶠ i in highProbability P, X i.1 i.2 ≠ 0 := by
    have he : Q.map Y {0} = 0 := by
      rw [Measure.map_apply_of_aemeasurable ht.aemeasurable_limit (measurableSet_singleton _)]
      simpa only [preimage, mem_singleton_iff, ne_eq, not_not] using ae_iff.mp hy
    have hm : Q.map Y (frontier {0}) = 0 :=
      measure_mono_null (frontier_subset_closure.trans
        (closure_minimal (Subset.refl _) isClosed_singleton)) he
    have hp := ProbabilityMeasure.tendsto_measure_of_null_frontier_of_tendsto' ht.tendsto hm
    simp only [ProbabilityMeasure.coe_mk] at hp
    rw [he] at hp
    rw [highProbability_iff]
    refine hp.congr fun n ↦ ?_
    rw [Measure.map_apply_of_aemeasurable (ht.forall_aemeasurable n) (measurableSet_singleton _)]
    simp only [ne_eq, not_not, preimage, mem_singleton_iff]
  apply highProbability_of_bounded (boundedInProbability_of_limit hi)
  intro R hR
  filter_upwards [hn, h R⁻¹ (by positivity)] with i hx hd hu
  apply hd
  rw [Real.norm_eq_abs, abs_inv] at hu
  exact (inv_le_comm₀ hR (abs_pos.mpr hx)).mpr hu

end Asymptotics.Face
