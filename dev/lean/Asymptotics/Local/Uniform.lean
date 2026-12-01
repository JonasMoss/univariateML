module

public import Asymptotics.Basic.Model
public import Mathlib.Probability.StrongLaw
public import Mathlib.MeasureTheory.Constructions.BorelSpace.ContinuousMap
public import Mathlib.Topology.ContinuousMap.Compact
public import Mathlib.Topology.ContinuousMap.SecondCountableSpace

set_option linter.style.header false

/-! # Uniform strong law on a compact parameter set

A random continuous function on a compact set is a Banach-valued random
variable in the supremum norm. Measurability follows from point evaluations
and second countability. One application of the Banach strong law then
controls the entire parameter set.
-/

public section

open Filter Topology MeasureTheory ProbabilityTheory

namespace Asymptotics

variable {Ω X K F : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
  [TopologicalSpace K] [T2Space K] [CompactSpace K] [LocallyCompactSpace K]
  [SecondCountableTopology K] [Nonempty K]
  [NormedAddCommGroup F] [NormedSpace ℝ F] [CompleteSpace F] [SecondCountableTopology F]
  [MeasurableSpace F] [BorelSpace F] {P : Measure Ω} {ν : Measure X}

/-- Uniform convergence of empirical means for a continuous parameter family
with pointwise measurable sections and an integrable norm envelope. -/
theorem IIDSample.uniform_strong_law (sample : IIDSample P ν)
    {f : X → K → F} (hc : ∀ x, Continuous (f x))
    (hm : ∀ t, Measurable (fun x ↦ f x t))
    {envelope : X → ℝ} (hi : Integrable envelope ν)
    (hbound : ∀ x t, ‖f x t‖ ≤ envelope x) :
    ∀ᵐ ω ∂P, ∀ ε > (0 : ℝ), ∀ᶠ n : ℕ in atTop, ∀ t : K,
      ‖(n : ℝ)⁻¹ • (∑ i ∈ Finset.range n, f (sample.obs i ω) t) -
        (∫ x, f x t ∂ν)‖ < ε := by
  let v (x : X) : C(K, F) := ⟨f x, hc x⟩
  have hv : Measurable v := ContinuousMap.measurable_iff_eval.mpr hm
  have hvi : Integrable v ν := hi.mono' hv.aestronglyMeasurable (ae_of_all _ fun x ↦ by
    let t : K := Classical.choice inferInstance
    have hnonneg := (norm_nonneg _).trans (hbound x t)
    exact (ContinuousMap.norm_le (v x) hnonneg).mpr (hbound x))
  have h := strong_law_ae (fun i ω ↦ v (sample.obs i ω))
    ((sample.law 0).integrable_comp hvi)
    (fun _ _ hij ↦ (sample.independent.comp (fun _ ↦ v) (fun _ ↦ hv)).indepFun hij)
    (fun i ↦ (sample.identDistrib i 0).comp hv)
  have he : (∫ x, v (sample.obs 0 x) ∂P) = ∫ x, v x ∂ν :=
    (sample.law 0).integral_comp hvi.aestronglyMeasurable
  rw [he] at h
  filter_upwards [h] with ω hω
  intro ε hε
  filter_upwards [Metric.tendsto_nhds.mp hω ε hε] with n hn t
  let L : C(K, F) →L[ℝ] F := ContinuousMap.evalCLM ℝ t
  have hL (w : C(K, F)) : L w = w t := rfl
  have hev : L (∫ x, v x ∂ν) = ∫ x, f x t ∂ν := (L.integral_comp_comm hvi).symm
  have heval : L ((n : ℝ)⁻¹ • ∑ i ∈ Finset.range n, v (sample.obs i ω) -
      ∫ x, v x ∂ν) = (n : ℝ)⁻¹ • (∑ i ∈ Finset.range n, f (sample.obs i ω) t) -
      ∫ x, f x t ∂ν := by
    rw [map_sub, hev, map_smul, map_sum]
    rfl
  rw [← heval, hL]
  exact (ContinuousMap.norm_coe_le_norm _ t).trans_lt (by simpa [dist_eq_norm] using hn)

end Asymptotics

end
