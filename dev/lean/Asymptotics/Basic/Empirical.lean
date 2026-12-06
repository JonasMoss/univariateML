module

public import Asymptotics.Basic.Model
public import Mathlib.Probability.StrongLaw

set_option linter.style.header false

/-! # Empirical means and almost-sure events -/

public section

open Filter Topology MeasureTheory ProbabilityTheory Set
open scoped ENNReal

namespace Asymptotics

theorem IIDSample.empiricalMean_tendsto_ae {Ω X F : Type*} [MeasurableSpace Ω]
    [MeasurableSpace X] [NormedAddCommGroup F] [NormedSpace ℝ F] [CompleteSpace F]
    [MeasurableSpace F] [BorelSpace F] [SecondCountableTopology F]
    {P : Measure Ω} {ν : Measure X} (sample : IIDSample P ν)
    {f : X → F} (hm : Measurable f) (hi : Integrable f ν) :
    ∀ᵐ ω ∂P, Tendsto (fun n ↦ empiricalMean sample f n ω) atTop (𝓝 (∫ x, f x ∂ν)) := by
  have h := strong_law_ae (fun i ω ↦ f (sample.obs i ω))
    ((sample.law 0).integrable_comp hi)
    (fun _ _ hij ↦ (sample.independent.comp (fun _ ↦ f) (fun _ ↦ hm)).indepFun hij)
    (fun i ↦ (sample.identDistrib i 0).comp hm)
  have he : (∫ x, f (sample.obs 0 x) ∂P) = ∫ x, f x ∂ν :=
    (sample.law 0).integral_comp hi.aestronglyMeasurable
  rw [he] at h
  exact h

/-- Almost-sure eventual membership implies vanishing failure probability for
measurable events. -/
theorem tendsto_measure_compl_of_ae_eventually {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsFiniteMeasure P] {G : ℕ → Set Ω}
    (hm : ∀ n, MeasurableSet (G n)) (h : ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ω ∈ G n) :
    Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) := by
  let f (n : ℕ) : Ω → ℝ := (G n)ᶜ.indicator (fun _ ↦ 1)
  have hf : TendstoInMeasure P f atTop (fun _ ↦ 0) := by
    apply tendstoInMeasure_of_tendsto_ae (fun n ↦
      ((measurable_const (a := (1 : ℝ))).indicator (hm n).compl).aestronglyMeasurable)
    filter_upwards [h] with ω hω
    refine tendsto_const_nhds.congr' ?_
    filter_upwards [hω] with n hn
    simp [hn]
  have hh := (tendstoInMeasure_iff_dist.mp hf) 1 one_pos
  convert hh using 2 with n
  congr 1
  ext ω
  by_cases hw : ω ∈ G n <;> simp [f, hw]

end Asymptotics

end
