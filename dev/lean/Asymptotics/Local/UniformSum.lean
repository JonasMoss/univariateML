module

public import Asymptotics.Local.Uniform
import Mathlib.MeasureTheory.Integral.DominatedConvergence

set_option linter.style.header false

/-! # Uniform sum approximation at an interior parameter

The compact uniform strong law and continuity of the population mean
give one almost-sure event for every shrinking neighborhood, including
choices made after observing the sample.

## Deviations

The envelope and continuity conditions apply on one compact neighborhood.
There is no requirement on the family outside it.
-/

public section

open Filter MeasureTheory Set Topology
namespace Asymptotics

/-- A single full-measure event supports deterministic radii for every
error tolerance. The starting sample size may depend on the sample path. -/
theorem IIDSample.local_sum_event {Ω X T : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
    [MetricSpace T] [SecondCountableTopology T] {P : Measure Ω} {ν : Measure X}
    (s : IIDSample P ν) {K : Set T} {t₀ : T} (hK : IsCompact K) (h0 : K ∈ 𝓝 t₀)
    {f : X → T → ℝ} (hc : ∀ x, ContinuousOn (f x) K)
    (hm : ∀ t ∈ K, Measurable (fun x ↦ f x t))
    {H : X → ℝ} (hi : Integrable H ν) (hb : ∀ x, ∀ t ∈ K, |f x t| ≤ H x)
    {m : ℝ} (he : (∫ x, f x t₀ ∂ν) = m) :
    ∃ G : Ω → Prop, (∀ᵐ ω ∂P, G ω) ∧ ∀ ε > (0 : ℝ), ∃ δ > 0,
      ∀ ω, G ω → ∀ᶠ n : ℕ in atTop, ∀ t, dist t t₀ < δ →
      |(∑ i : Fin n, f (s.obs i ω) t) - n * m| ≤ ε * n := by
  let _ : CompactSpace K := isCompact_iff_compactSpace.mp hK
  let _ : Nonempty K := ⟨⟨t₀, mem_of_mem_nhds h0⟩⟩
  have hmean : ContinuousOn (fun t ↦ ∫ x, f x t ∂ν) K :=
    continuousOn_of_dominated (F := fun t x ↦ f x t)
      (fun t ht ↦ (hm t ht).aestronglyMeasurable)
      (fun t ht ↦ ae_of_all _ fun x ↦ by simp only [Real.norm_eq_abs]; exact hb x t ht)
      hi (ae_of_all _ hc)
  have hs := s.uniform_strong_law (f := fun x (t : K) ↦ f x t)
    (fun x ↦ continuousOn_iff_continuous_domRestrict.mp (hc x))
    (fun t ↦ hm _ t.property) hi
    (fun x t ↦ by rw [Real.norm_eq_abs]; exact hb x _ t.property)
  refine ⟨_, hs, ?_⟩
  intro ε hε
  have hp := half_pos hε
  obtain ⟨δ, hd, hδ⟩ := Metric.eventually_nhds_iff.mp
    (Filter.Eventually.and (show ∀ᶠ t in 𝓝 t₀, t ∈ K from h0)
      (Metric.tendsto_nhds.mp (hmean.continuousAt h0) _ hp))
  refine ⟨δ, hd, ?_⟩
  intro ω hw
  filter_upwards [hw _ hp, eventually_gt_atTop 0] with n hn hn' t ht
  obtain ⟨htK, ht'⟩ := hδ ht
  have h := hn ⟨t, htK⟩
  change dist (∫ x, f x t ∂ν) (∫ x, f x t₀ ∂ν) < ε / 2 at ht'
  rw [he, Real.dist_eq] at ht'
  change ‖empiricalMean s (fun x ↦ f x t) n ω - ∫ x, f x t ∂ν‖ < ε / 2 at h
  rw [Real.norm_eq_abs] at h
  have ha := (abs_sub_le _ _ _).trans (add_le_add h.le ht'.le)
  rw [add_halves, empiricalMean, smul_eq_mul, ← Fin.sum_univ_eq_sum_range] at ha
  have hn0 : 0 < (n : ℝ) := by exact_mod_cast hn'
  have hmul := mul_le_mul_of_nonneg_left ha hn0.le
  rw [← abs_of_pos hn0, ← abs_mul, mul_sub, abs_of_pos hn0, mul_inv_cancel_left₀ hn0.ne',
    mul_comm (n : ℝ) ε] at hmul
  exact hmul

theorem IIDSample.local_sum {Ω X T : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
    [MetricSpace T] [SecondCountableTopology T] {P : Measure Ω} {ν : Measure X}
    (s : IIDSample P ν) {K : Set T} {t₀ : T} (hK : IsCompact K) (h0 : K ∈ 𝓝 t₀)
    {f : X → T → ℝ} (hc : ∀ x, ContinuousOn (f x) K)
    (hm : ∀ t ∈ K, Measurable (fun x ↦ f x t))
    {H : X → ℝ} (hi : Integrable H ν) (hb : ∀ x, ∀ t ∈ K, |f x t| ≤ H x)
    {m : ℝ} (he : (∫ x, f x t₀ ∂ν) = m) :
    ∀ᵐ ω ∂P, ∀ ε > (0 : ℝ), ∃ δ > 0, ∀ᶠ n : ℕ in atTop, ∀ t, dist t t₀ < δ →
      |(∑ i : Fin n, f (s.obs i ω) t) - n * m| ≤ ε * n := by
  obtain ⟨G, hg, h⟩ := s.local_sum_event hK h0 hc hm hi hb he
  filter_upwards [hg] with ω hw
  intro ε hε
  obtain ⟨δ, hd, hh⟩ := h ε hε
  exact ⟨δ, hd, hh ω hw⟩

end Asymptotics
