module

public import Asymptotics.Basic.Model
public import Mathlib.Topology.Maps.Proper.Basic

set_option linter.style.header false

/-! # Measurable real-valued argmax on a compact set -/

public section

open Set MeasureTheory Filter

namespace Asymptotics

/-- Select the smallest maximizing point of a jointly continuous criterion. -/
theorem exists_measurable_argmax_on_compact {D : Type*} [TopologicalSpace D]
    [MeasurableSpace D] [OpensMeasurableSpace D] {F : D → ℝ → ℝ}
    {I : Set ℝ} (hI : IsCompact I) (hnon : I.Nonempty)
    (hF : Continuous (fun z : D × ℝ ↦ F z.1 z.2)) :
    ∃ a : D → ℝ, Measurable a ∧ ∀ d, a d ∈ I ∧
      IsMaxOn (F d) (I) (a d) := by
  classical
  have hslice (d : D) : Continuous (F d) := hF.comp (continuous_const.prodMk continuous_id)
  let G (d : D) := {t ∈ I | IsMaxOn (F d) I t}
  have hg (d : D) : IsClosed (G d) := by
    have he : G d = I ∩ ⋂ t : I, {u | F d t ≤ F d u} := by
      ext t
      change (t ∈ I ∧ IsMaxOn (F d) I t) ↔ _
      simp only [mem_inter_iff, mem_iInter, mem_ofPred_eq, isMaxOn_iff]
      exact and_congr_right fun _ ↦ ⟨fun h u ↦ h u u.prop, fun h u hu ↦ h ⟨u, hu⟩⟩
    rw [he]
    exact hI.isClosed.inter (isClosed_iInter fun _ ↦ isClosed_le continuous_const (hslice d))
  have hgn (d : D) : (G d).Nonempty := by
    obtain ⟨t, ht, hm⟩ := hI.exists_isMaxOn hnon (hslice d).continuousOn
    exact ⟨t, ht, hm⟩
  have hm (d : D) : ∃ t ∈ G d, IsMinOn id (G d) t :=
    (hI.of_isClosed_subset (hg d) (fun _ ht ↦ ht.1)).exists_isMinOn
      (hgn d) continuous_id.continuousOn
  choose a ha hmin using hm
  refine ⟨a, measurable_of_Iic fun c ↦ ?_, ha⟩
  let : CompactSpace I := isCompact_iff_compactSpace.mp hI
  let S : Set (D × I) := {z | IsMaxOn (F z.1) I z.2 ∧ (z.2 : ℝ) ≤ c}
  have hS : IsClosed S := by
    have he : S = (⋂ t : I, {z : D × I | F z.1 t ≤ F z.1 z.2}) ∩
        {z : D × I | (z.2 : ℝ) ≤ c} := by
      ext z
      change (IsMaxOn (F z.1) I z.2 ∧ (z.2 : ℝ) ≤ c) ↔ _
      simp only [mem_inter_iff, mem_iInter, mem_ofPred_eq, isMaxOn_iff]
      exact and_congr_left fun _ ↦ ⟨fun h u ↦ h u u.prop, fun h u hu ↦ h ⟨u, hu⟩⟩
    rw [he]
    exact (isClosed_iInter fun t ↦ isClosed_le
      (hF.comp (continuous_fst.prodMk continuous_const))
      (hF.comp (continuous_fst.prodMk (continuous_subtype_val.comp continuous_snd)))).inter
      (isClosed_le (continuous_subtype_val.comp continuous_snd) continuous_const)
  have he : a ⁻¹' Iic c = Prod.fst '' S := by
    ext d
    constructor
    · intro hd
      exact ⟨(d, ⟨a d, (ha d).1⟩), ⟨(ha d).2, hd⟩, rfl⟩
    · rintro ⟨⟨e, t⟩, ht, rfl⟩
      have hle : a e ≤ (t : ℝ) := hmin e (show (t : ℝ) ∈ G e from ⟨t.prop, ht.1⟩)
      exact hle.trans ht.2
  rw [he]
  exact (isClosedMap_fst_of_compactSpace S hS).measurableSet

/-- Lift measurable finite-sample maximizers to an estimator sequence.
The sample observations can be almost-everywhere measurable. -/
theorem IIDSample.exists_measurable_mle_of_fin {Ω X Θ : Type*}
    [MeasurableSpace Ω] [MeasurableSpace X] [MeasurableSpace Θ]
    {P : Measure Ω} {ν : Measure X} (sample : IIDSample P ν)
    {logDensity : X → Θ → ℝ} {domain : Set Θ}
    (h : ∀ n, ∃ a : (Fin n → X) → Θ, Measurable a ∧ ∀ x,
      IsMaxOn (finLogLikelihood logDensity x) domain (a x)) :
    ∃ m : EstimatorSequence Ω Θ, ∀ n, ∀ᵐ ω ∂P,
      IsMaxOn (sampleLogLikelihood sample logDensity n ω) domain (m.estimate n ω) := by
  classical
  choose a ham ha using h
  let obs (i : ℕ) := (sample.law i).aemeasurable.mk (sample.obs i)
  have hm (i : ℕ) : Measurable (obs i) := (sample.law i).aemeasurable.measurable_mk
  refine ⟨⟨fun n ω ↦ a n (fun i ↦ obs i ω), fun n ↦ (ham n).comp
    (Measurable.of_eval fun i : Fin n ↦ hm i)⟩, ?_⟩
  intro n
  have he : ∀ᵐ ω ∂P, ∀ i, sample.obs i ω = obs i ω :=
    ae_all_iff.mpr fun i ↦ (sample.law i).aemeasurable.ae_eq_mk
  filter_upwards [he] with ω hω
  have hlik : sampleLogLikelihood sample logDensity n ω =
      finLogLikelihood logDensity (fun i : Fin n ↦ obs i ω) := by
    funext θ
    rw [sampleLogLikelihood_eq_fin]
    exact congrArg (fun data ↦ finLogLikelihood logDensity data θ) (funext fun i : Fin n ↦ hω i)
  rw [hlik]
  exact ha n (fun i ↦ obs i ω)

end Asymptotics

end
