module

public import Asymptotics.Families.GB2EdgeAttainment
public import Asymptotics.Families.GB2EdgeTruth

set_option linter.style.header false

/-! # A global estimator law at the standardized GB2 edge

There exists a measurable sorted-sample report of a global chart
maximizer whenever one exists in the listed closure. Attainment has
probability tending to one. All such choices have the same joint law,
four model probabilities and likelihood ratio limit.

## Deviations

The sample consists of standardized exponential log distances. The
theorem allows arbitrary values on failure and does not assert finite
sample uniqueness, or positivity of the limiting interior probability.
-/

@[expose] public section
open Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.GB2Edge
noncomputable section

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P (expMeasure 1)) (f : Reports)

/-- Joint estimator and exact model decisions, and the separate null
likelihood ratio law. -/
structure EdgeLaw : Prop where
  joint : TendstoInDistribution (fun n ω ↦ (standardize n (f n (OrderedArrivals.ordered s n ω)),
      axisFlags (f n (OrderedArrivals.ordered s n ω)).2.1)) atTop
      (fun z : Path × ℝ ↦ ((z.1 0, winner z.1, z.2), axisFlags (winner z.1)))
      (fun _ ↦ P) (stdExpSpace.prod (gaussianReal 0 1))
  probability : ∀ a : ℝ × ℝ,
    Tendsto (fun n ↦ P {ω | axisFlags (f n (OrderedArrivals.ordered s n ω)).2.1 = a})
      atTop (𝓝 (stdExpSpace {x | axisFlags (winner x) = a}))
  truth : TendstoInDistribution (fun n ω ↦ truthLR (OrderedArrivals.ordered s n ω)
      (f n (OrderedArrivals.ordered s n ω))) atTop
      (fun z : Path × ℝ ↦ 2 * ((winner z.1).2.2.2.1 + z.1 0) + z.2^2)
      (fun _ ↦ P) (stdExpSpace.prod (gaussianReal 0 1))

/-- It suffices to give the global comparison on the measurable
attainment event. In particular, reverse ties can be resolved freely. -/
theorem law_when_attained (hm : ∀ n, Measurable (f n))
    (hf : ∀ᶠ n in atTop, ∀ hn : 0 < n, ∀ᵐ y ∂P.map (OrderedArrivals.ordered s n),
      y ∈ attainable n → GlobalReport hn y (f n y)) : EdgeLaw s f := by
  have hc := exact_ae_on s f attainable
    (arrival_ae.mono fun _ h ↦ attainable_eventually h) hf
  exact ⟨axis_joint s f hm hc,axis_probability s f hm hc,truth_law_of_exact s f hm hc⟩

theorem selected_law (hm : ∀ n, Measurable (f n)) (hf : Selected f) : EdgeLaw s f :=
  ⟨axis_joint s f hm hf.exact_ae,axis_probability s f hm hf.exact_ae,
    truth_law_of_exact s f hm hf.exact_ae⟩

/-- Existence, global attainment with probability tending to one, and
the estimator laws require only the standardized iid sample. -/
theorem exists_global_law :
    Tendsto (fun n ↦ P {ω | OrderedArrivals.ordered s n ω ∉ attainable n}) atTop (𝓝 0) ∧
    ∃ g : Reports, (∀ n, Measurable (g n)) ∧ Selected g ∧ EdgeLaw s g := by
  obtain ⟨g,hm,hg⟩ := exists_selected
  exact ⟨attainment_probability s,g,hm,hg,selected_law s g hm hg⟩

end
end Asymptotics.GB2Edge
end
