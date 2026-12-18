module

public import Asymptotics.Basic.Empirical
import Mathlib.Topology.Bases

set_option linter.style.header false

/-!
# Probability of a uniform inequality

## Deviations

The parameter space need only be separable. The coordinate functions
may be measurable only up to null sets.
-/

public section
open Filter Topology MeasureTheory Set TopologicalSpace
namespace Asymptotics

/-- For random continuous functions, almost-sure eventual nonpositivity
everywhere implies vanishing probability of any positive value. -/
theorem tendsto_measure_uniform_failure {Ω K : Type*} [MeasurableSpace Ω]
    [TopologicalSpace K] [SeparableSpace K] [Nonempty K] {P : Measure Ω} [IsFiniteMeasure P]
    (F : ℕ → Ω → K → ℝ) (hm : ∀ n t, AEMeasurable (fun ω ↦ F n ω t) P)
    (hc : ∀ᵐ ω ∂P, ∀ n, Continuous (F n ω))
    (ha : ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ t, F n ω t ≤ 0) :
    Tendsto (fun n ↦ P {ω | ∀ t, F n ω t ≤ 0}ᶜ) atTop (𝓝 0) := by
  let a := denseSeq K
  let G (n : ℕ) := ⋂ i : ℕ, {ω | (hm n (a i)).mk _ ω ≤ 0}
  have hG (n) : MeasurableSet (G n) :=
    MeasurableSet.iInter fun i ↦ measurableSet_le (hm n (a i)).measurable_mk measurable_const
  have he : ∀ᵐ ω ∂P, ∀ n, ω ∈ G n ↔ ∀ t, F n ω t ≤ 0 := by
    filter_upwards [hc, ae_all_iff.mpr fun n ↦ ae_all_iff.mpr fun i ↦
      (hm n (a i)).ae_eq_mk] with ω hw he n
    simp only [G, mem_iInter, mem_ofPred_eq, ← he n]
    exact ⟨fun h t ↦ (denseRange_denseSeq K).induction_on (p := fun t ↦ F n ω t ≤ 0)
      t (isClosed_le (hw n) continuous_const) h, fun h i ↦ h (a i)⟩
  have hg : ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ω ∈ G n := by
    filter_upwards [he, ha] with ω hw hh using hh.mono fun n hn ↦ (hw n).mpr hn
  apply (tendsto_measure_compl_of_ae_eventually hG hg).congr
  intro n
  apply measure_congr
  filter_upwards [he] with ω hw using not_congr (hw n)

end Asymptotics
end
