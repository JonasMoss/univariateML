module

public import Asymptotics.Families.GB2EdgeResult

set_option linter.style.header false

/-! # Joint iid laws for stable classifications of GB2 edge fits

A measurable classification that eventually agrees with the limiting
winner on the spacing coupling can be appended to the full report.
A binary classification then gives convergence of the corresponding
selection probability, even for a discontinuous decision.

## Deviations

Stability on the coupling must be supplied for each classification.
The coupled fit assumptions and sorted observations are as in joint_law.
-/

@[expose] public section
open Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.GB2Edge

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P (expMeasure 1)) (f : ∀ n : ℕ, (Fin n → ℝ) → Statistic)
    (hm : ∀ n, Measurable (f n)) (hc : ∀ᵐ x ∂stdExpSpace, CoupledFit (fun n ↦ f n ∘ row n) x)

include hm hc in
theorem joint_law_classify {A : Type*} [NormedAddCommGroup A] [SecondCountableTopology A]
    [CompleteSpace A] [MeasurableSpace A] [BorelSpace A]
    (c : Report → A) (hcm : Measurable c)
    (he : ∀ᵐ x ∂stdExpSpace, ∀ᶠ n in atTop, c (f n (row n x)).2.1 = c (winner x)) :
    TendstoInDistribution (fun n ω ↦ (standardize n (f n (OrderedArrivals.ordered s n ω)),
      c (f n (OrderedArrivals.ordered s n ω)).2.1)) atTop
      (fun z : Path × ℝ ↦ ((z.1 0, winner z.1, z.2), c (winner z.1)))
      (fun _ ↦ P) (stdExpSpace.prod (gaussianReal 0 1)) := by
  let φ (w : Report) := (w, c w)
  have hφ : Measurable φ := measurable_id.prodMk hcm
  obtain ⟨W,_,hw,ht⟩ := iid_observable s f hm hc hφ (by
    filter_upwards [arrival_ae,ae_unique,hc,he,winner_ae] with x hx hu hfit he' hwin q hq
    obtain ⟨ρ,p,hp,hf⟩ := hfit
    refine Tendsto.prodMk_nhds ?_ ?_
    · apply (hp.selection hx (fun t ht ↦ hu.unique ht hq)).1.congr'
      filter_upwards [hf] with n hn
      rw [Function.comp_apply] at hn
      rw [hn]
      rfl
    · apply tendsto_const_nhds.congr'
      filter_upwards [he'] with n hn
      rw [hn,hwin q hq])
  have heq : W =ᵐ[stdExpSpace] φ ∘ winner := by
    filter_upwards [arrival_ae,hw] with x hx he'
    obtain ⟨q,hq,hv⟩ := winner_spec x hx
    rw [Function.comp_apply,hv,he' q hq]
  let out (z : ℝ × (Report × A) × ℝ) := ((z.1, z.2.1.1, z.2.2), z.2.1.2)
  have ho : Continuous out := by unfold out; fun_prop
  apply (ht.continuous_comp ho).congr (fun _ ↦ EventuallyEq.rfl)
  have hp : MeasurePreserving Prod.fst (stdExpSpace.prod (gaussianReal 0 1)) stdExpSpace :=
    measurePreserving_fst
  filter_upwards [hp.quasiMeasurePreserving.ae heq] with z hz
  simp [out, hz, φ]

include hm hc in
theorem classify_probability (c : Report → ℝ) (hcm : Measurable c)
    (he : ∀ᵐ x ∂stdExpSpace, ∀ᶠ n in atTop, c (f n (row n x)).2.1 = c (winner x))
    (hb : ∀ w, c w = 0 ∨ c w = 1) :
    Tendsto (fun n ↦ P {ω | c (f n (OrderedArrivals.ordered s n ω)).2.1 = 1}) atTop
      (𝓝 (stdExpSpace {x | c (winner x) = 1})) := by
  have hp : MeasurePreserving Prod.fst (stdExpSpace.prod (gaussianReal 0 1)) stdExpSpace :=
    measurePreserving_fst
  have hm' : MeasurableSet {x | c (winner x) = 1} :=
    measurableSet_eq_fun (hcm.comp winner_measurable) measurable_const
  rw [← hp.measure_preimage hm'.nullMeasurableSet]
  apply BinaryDecision.indicator_tendsto
    (fun n ω ↦ c (f n (OrderedArrivals.ordered s n ω)).2.1 = 1)
    (fun z : Path × ℝ ↦ c (winner z.1) = 1)
  have ht := joint_law_classify s f hm hc c hcm he
  apply (ht.continuous_comp continuous_snd).congr
  · intro n
    filter_upwards with ω
    rcases hb (f n (OrderedArrivals.ordered s n ω)).2.1 with h|h <;> simp [h]
  · filter_upwards with z
    rcases hb (winner z.1) with h|h <;> simp [h]

end Asymptotics.GB2Edge
end
