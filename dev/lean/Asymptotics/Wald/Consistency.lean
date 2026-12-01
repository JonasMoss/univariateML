module

public import Asymptotics.Basic.Model
public import Mathlib.Probability.StrongLaw
public import Mathlib.MeasureTheory.Constructions.BorelSpace.Order
public import Mathlib.Topology.Instances.EReal.Lemmas

set_option linter.style.header false

/-! # Wald's finite-cover argument on a compactification -/

public section

open Filter Topology MeasureTheory ProbabilityTheory Set
open scoped ENNReal

namespace Asymptotics

/-- Sample mean of an observable, with the empty mean set to zero. -/
@[expose] noncomputable def empiricalMean {Ω X F : Type*} [MeasurableSpace Ω]
    [MeasurableSpace X] [AddCommMonoid F] [SMul ℝ F] {P : Measure Ω} {ν : Measure X}
    (sample : IIDSample P ν) (f : X → F) (n : ℕ) (ω : Ω) : F :=
  (n : ℝ)⁻¹ • ∑ i ∈ Finset.range n, f (sample.obs i ω)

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

/-- The extended-real supremum over a set of parameters is measurable.
Mathlib's lower-semicontinuous supremum lemma uses a countable dense
subset of the parameter subtype. -/
theorem measurable_logEnvelope {X Θ : Type*} [MeasurableSpace X]
    [TopologicalSpace Θ] [SecondCountableTopology Θ] (S : Set Θ)
    (ℓ : X → Θ → ℝ) (hm : ∀ θ ∈ S, Measurable (fun x ↦ ℓ x θ))
    (hc : ∀ x, ContinuousOn (ℓ x) S) :
    Measurable (fun x ↦ ⨆ θ : S, ((ℓ x θ : ℝ) : EReal)) := by
  have h := measurable_iSup_of_lowerSemicontinuous
    (f := fun (θ : S) x ↦ (ℓ x θ : EReal))
    (fun θ ↦ continuous_coe_real_ereal.measurable.comp (hm θ θ.prop))
    (fun x ↦ (continuous_coe_real_ereal.comp (hc x).domRestrict).lowerSemicontinuous)
  have he : (fun x ↦ ⨆ θ : S, ((ℓ x θ : ℝ) : EReal)) =
      ⨆ θ : S, fun x ↦ (ℓ x θ : EReal) := by
    funext x
    exact (iSup_apply (β := fun _ : X ↦ EReal)
      (f := fun (θ : S) x ↦ (ℓ x θ : EReal)) (a := x)).symm
  rwa [he]

/-- For every point away from the truth, a whole neighbourhood has a
measurable, integrable upper envelope whose expectation loses to the truth.
The parameter embedding is into a compact space. Upper bounds are required
only for parameters in the original model. -/
structure WaldCondition {X Θ K : Type*} [MeasurableSpace X] [TopologicalSpace K]
    (ν : Measure X) (embed : Θ → K) (truth : Θ) (logDensity : X → Θ → ℝ) : Prop where
  measurable_truth : Measurable (fun x ↦ logDensity x truth)
  integrable_truth : Integrable (fun x ↦ logDensity x truth) ν
  separates : ∀ z ≠ embed truth, ∃ (U : Set K) (g : X → ℝ),
    IsOpen U ∧ z ∈ U ∧ Measurable g ∧ Integrable g ν ∧
    (∀ θ, embed θ ∈ U → ∀ x, logDensity x θ ≤ g x) ∧
    (∫ x, g x ∂ν) < ∫ x, logDensity x truth ∂ν

/-- Wald consistency from approximate domination of the likelihood at the
truth. The slack converges to zero in probability, and domination is required
with probability tending to one. -/
theorem WaldCondition.consistent {Ω X Θ K : Type*} [MeasurableSpace Ω]
    [MeasurableSpace X] [NormedAddCommGroup Θ] [NormedSpace ℝ Θ]
    [MeasurableSpace Θ] [BorelSpace Θ] [TopologicalSpace K] [CompactSpace K]
    {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X}
    {embed : Θ → K} (he : IsEmbedding embed) {truth : Θ} {logDensity : X → Θ → ℝ}
    (H : WaldCondition ν embed truth logDensity) (sample : IIDSample P ν)
    (m : EstimatorSequence Ω Θ) {slack : ℕ → Ω → ℝ}
    (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hmax : Tendsto (fun n ↦ P {ω |
      ¬ (empiricalMean sample (fun x ↦ logDensity x truth) n ω ≤
        empiricalMean sample (fun x ↦ logDensity x (m.estimate n ω)) n ω + slack n ω)})
      atTop (𝓝 0)) : Consistent P m.estimate truth := by
  rw [Consistent, tendstoInMeasure_iff_dist]
  intro ε hε
  obtain ⟨V, hV, hv, hpre⟩ : ∃ V : Set K, IsOpen V ∧ embed truth ∈ V ∧
      embed ⁻¹' V = Metric.ball truth ε := by
    obtain ⟨V, hV, heq⟩ := he.isInducing.isOpen_iff.mp Metric.isOpen_ball
    exact ⟨V, hV, by change truth ∈ embed ⁻¹' V; rw [heq]; exact Metric.mem_ball_self hε, heq⟩
  let A := Vᶜ
  have hc : IsCompact A := hV.isClosed_compl.isCompact
  have hsep (z : A) := H.separates z (fun e ↦ z.prop (e ▸ hv))
  choose U g ho hz hm hi hbound hgap using hsep
  obtain ⟨T, hT⟩ := hc.elim_finite_subcover U ho (fun z hz' ↦ mem_iUnion.mpr ⟨⟨z, hz'⟩, hz _⟩)
  obtain ⟨δ, hδ, hδgap⟩ : ∃ δ > (0 : ℝ), ∀ i ∈ T,
      (∫ x, g i x ∂ν) + δ < ∫ x, logDensity x truth ∂ν := by
    classical
    clear hT
    induction T using Finset.induction_on with
    | empty => exact ⟨1, one_pos, by simp⟩
    | @insert i T _ ih =>
      obtain ⟨a, ha, hgap'⟩ := ih
      refine ⟨min a (((∫ x, logDensity x truth ∂ν) - ∫ x, g i x ∂ν) / 2),
        lt_min ha (by linarith [hgap i]), ?_⟩
      intro j hj
      rcases Finset.mem_insert.mp hj with rfl | hj
      · linarith [min_le_right a (((∫ x, logDensity x truth ∂ν) - ∫ x, g j x ∂ν) / 2),
          hgap j]
      · linarith [min_le_left a (((∫ x, logDensity x truth ∂ν) - ∫ x, g i x ∂ν) / 2),
          hgap' j hj]
  let truthMean := empiricalMean sample (fun x ↦ logDensity x truth)
  let G (n : ℕ) : Set Ω := {ω | ∀ i ∈ T, empiricalMean sample (g i) n ω + δ < truthMean n ω}
  have measMean {f : X → ℝ} (hf : Measurable f) (n : ℕ) :
      AEMeasurable (empiricalMean sample f n) P := by
    unfold empiricalMean
    exact (Finset.aemeasurable_fun_sum _ fun i _ ↦ hf.comp_aemeasurable
      (sample.law i).aemeasurable).const_smul (n : ℝ)⁻¹
  have hG : ∀ n, NullMeasurableSet (G n) P := by
    intro n
    classical
    have heq : G n = ⋂ i : T, {ω | empiricalMean sample (g i) n ω + δ < truthMean n ω} := by
      ext ω
      simp [G]
    rw [heq]
    exact NullMeasurableSet.iInter fun i ↦
      nullMeasurableSet_lt ((measMean (hm i) n).add_const _) (measMean H.measurable_truth n)
  have hev : ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ω ∈ G n := by
    have hall : ∀ᵐ ω ∂P, ∀ i : T, Tendsto (fun n ↦ empiricalMean sample (g i) n ω)
        atTop (𝓝 (∫ x, g i x ∂ν)) :=
      ae_all_iff.mpr fun i ↦ sample.empiricalMean_tendsto_ae (hm i) (hi i)
    filter_upwards [hall, sample.empiricalMean_tendsto_ae H.measurable_truth H.integrable_truth]
      with ω hω ht
    have heach (i : T) : ∀ᶠ n in atTop, empiricalMean sample (g i) n ω + δ < truthMean n ω :=
      (hω i).add_const δ |>.eventually_lt ht (hδgap i i.prop)
    simpa [G] using (eventually_all.mpr heach)
  have hb := tendsto_measure_compl_of_ae_eventually (P := P)
    (G := fun n ↦ toMeasurable P (G n)ᶜ |>.compl)
    (fun n ↦ (measurableSet_toMeasurable P (G n)ᶜ).compl) (by
      have hEq : ∀ᵐ ω ∂P, ∀ n, (ω ∈ toMeasurable P (G n)ᶜ) ↔ ω ∈ (G n)ᶜ :=
        ae_all_iff.mpr fun n ↦ (hG n).compl.toMeasurable_ae_eq
      filter_upwards [hev, hEq] with ω hh heq
      filter_upwards [hh] with n hn
      exact fun hbad ↦ (heq n).mp hbad hn)
  change Tendsto (fun n ↦ P (toMeasurable P (G n)ᶜ)ᶜᶜ) atTop (𝓝 0) at hb
  simp only [compl_compl, measure_toMeasurable] at hb
  have hs' := tendstoInMeasure_iff_dist.mp hs δ hδ
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa only [add_zero] using (hb.add hs').add hmax) (Eventually.of_forall fun _ ↦ bot_le) ?_
  refine Eventually.of_forall fun n ↦ ?_
  refine (measure_mono (t := ((G n)ᶜ ∪ {ω | δ ≤ dist (slack n ω) 0}) ∪
    {ω | ¬ (truthMean n ω ≤ empiricalMean sample (fun x ↦ logDensity x (m.estimate n ω))
      n ω + slack n ω)}) ?_).trans (measure_union_le _ _ |>.trans (add_le_add_left
        (measure_union_le _ _) _))
  intro ω hω
  by_contra hh
  simp only [mem_union, mem_compl_iff, mem_ofPred_eq, not_or, not_le, not_not] at hh
  obtain ⟨⟨hg, hsl⟩, hfit⟩ := hh
  have hout : embed (m.estimate n ω) ∈ A := by
    change m.estimate n ω ∉ embed ⁻¹' V
    rw [hpre]
    exact not_lt_of_ge (show ε ≤ dist (m.estimate n ω) truth from hω)
  obtain ⟨i, hmem⟩ := mem_iUnion.mp (hT hout)
  obtain ⟨hit, hiU⟩ := mem_iUnion.mp hmem
  have hmean : empiricalMean sample (fun x ↦ logDensity x (m.estimate n ω)) n ω ≤
      empiricalMean sample (g i) n ω :=
    mul_le_mul_of_nonneg_left (Finset.sum_le_sum fun _ _ ↦ hbound _ _ hiU _) (by positivity)
  have hsl' : slack n ω < δ := (le_abs_self _).trans_lt (by simpa [Real.dist_eq] using hsl)
  linarith [hg i hit]

end Asymptotics

end
