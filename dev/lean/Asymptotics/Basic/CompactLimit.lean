module

public import Asymptotics.Basic.CompactTransfer
import PaperLib.Probability.FunctionalLimit.ContinuousMapping

set_option linter.style.header false

/-!
# A weak limit from convergence on compact subsets of the input space

The report can depend on the entire sample. We compare it in probability
to a fixed transformation of the input and then apply continuous mapping
and Slutsky's theorem.

## Deviations

The input space is proper. The transformation is measurable everywhere
and continuous on an open set containing almost all limiting inputs.
-/

public section
open Filter Topology MeasureTheory Set

namespace Asymptotics.Face

/-- Transfer a weak input limit to any measurable report that converges
on every refining ultrafilter with a limiting input in the open domain. -/
theorem compact_limit
    {Ω Ξ E W : Type*} [MeasurableSpace Ω] [MeasurableSpace Ξ]
    {P : Measure Ω} {Q : Measure Ξ} [IsProbabilityMeasure P] [IsProbabilityMeasure Q]
    [MetricSpace E] [ProperSpace E] [MeasurableSpace E] [BorelSpace E]
    [NormedAddCommGroup W] [MeasurableSpace W] [BorelSpace W] [SecondCountableTopology W]
    {X : ℕ → Ω → E} {Y : Ξ → E}
    (ht : TendstoInDistribution X atTop Y (fun _ ↦ P) Q) {D : Set E}
    (ho : IsOpen D) (hy : ∀ᵐ z ∂Q, Y z ∈ D) {g : E → W} (hg : Measurable g)
    (hc : ∀ x ∈ D, ContinuousAt g x) {A : ℕ → Ω → W} (ha : ∀ n, AEMeasurable (A n) P)
    (h : ∀ F : Ultrafilter (ℕ × Ω), (F : Filter (ℕ × Ω)) ≤ highProbability P →
      ∀ x ∈ D, Tendsto (fun i : ℕ × Ω ↦ X i.1 i.2) (F : Filter (ℕ × Ω)) (𝓝 x) →
      Tendsto (fun i : ℕ × Ω ↦ A i.1 i.2) (F : Filter (ℕ × Ω)) (𝓝 (g x))) :
    TendstoInDistribution A atTop (g ∘ Y) (fun _ ↦ P) Q := by
  have hmap := ht.comp_of_ae_continuousAt_eval hg (hy.mono fun _ hz ↦ hc _ hz)
  refine tendstoInDistribution_of_tendstoInMeasure_sub A _ hmap ?_ ha
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  have he : ∀ᶠ i in highProbability P, ‖A i.1 i.2 - g (X i.1 i.2)‖ < ε := by
    apply highProbability_of_compact ht ho hy
    intro F hF x hx ht'
    have hu := ((h F hF x hx ht').sub ((hc x hx).tendsto.comp ht')).norm
    rw [sub_self, norm_zero] at hu
    exact hu.eventually (gt_mem_nhds hε)
  simpa only [Pi.sub_apply, Pi.zero_apply, Function.comp_apply, sub_zero, not_lt]
    using highProbability_iff.mp he

end Asymptotics.Face
end
