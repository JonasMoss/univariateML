module

public import Asymptotics.Families.NIGCauchyRecovery
import Mathlib.Tactic
import Mathlib.Topology.Sequences

set_option linter.style.header false

/-!
# Global localization at the Cauchy apex

The four-observation block exclusion theorem for the Cauchy reference
law applies away from the apex by rational trace recovery. Continuity
extends the result to all finite positive-scale boundary points.

## Deviations

The truth is standardized. Every competitor within one log-likelihood
unit of the truth is covered simultaneously.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open UnivariateML.NIG2Escape UnivariateML.NIGFaces

namespace Asymptotics.NIGCauchy
open NIGDistinctEscape hiding V law_eq
open NIGBoundaryConfinement Face
open NIGSide (log_continuousOn)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem bad_trace_separated {δ : ℝ} (hd : 0 < δ) {z : TraceSpace}
    (hz : z ∈ closure (traceEmbed '' {q ∈ feasible | δ ≤ dist q truth})) :
    ∃ r : ℚ, z.2 r ≠ (observationDensity truth r : EReal) := by
  by_contra! he
  obtain ⟨v, hv, hl⟩ := mem_closure_iff_seq_limit.mp hz
  choose u hu hu' using hv
  have htrace : Tendsto (traceEmbed ∘ u) atTop (𝓝 z) := by
    simpa only [Function.comp_def, hu'] using hl
  have hr (r : ℚ) : Tendsto (fun n ↦ observationDensity (u n) r) atTop
      (𝓝 (observationDensity truth r)) := by
    apply EReal.tendsto_coe.mp
    rw [← he r]
    exact ((continuous_apply r).comp continuous_snd).continuousAt.tendsto.comp htrace
  obtain ⟨φ, _, hlim⟩ := rational_recovery (fun n ↦ (hu n).1) hr
  obtain ⟨n, hn⟩ := (hlim.eventually (Metric.ball_mem_nhds _ hd)).exists
  exact (hu (φ n)).2.not_gt hn

omit [IsProbabilityMeasure P] in
theorem sample_continuousOn (s : IIDSample P (cauchyMeasure 0 1)) (n : ℕ) (ω : Ω) :
    ContinuousOn (sampleLogLikelihood s nigLog n ω) NIGSide.cone := by
  unfold sampleLogLikelihood
  exact continuousOn_finsetSum _ fun i _ ↦ log_continuousOn.comp
    (continuous_const.prodMk continuous_id).continuousOn (fun _ h ↦ ⟨trivial,h⟩)

private theorem localize_finite
    (s : IIDSample P (cauchyMeasure 0 1)) {δ : ℝ} (hd : 0 < δ) :
    ∀ᶠ i in highProbability P, ∀ q ∈ feasible,
      sampleLogLikelihood s nigLog i.1 i.2 truth ≤
        sampleLogLikelihood s nigLog i.1 i.2 q + 2 →
      dist q truth < δ := by
  have he : CauchyLocScale.law center = cauchyMeasure 0 1 := by
    change cauchyMeasure 0 (Real.toNNReal 1) = _
    simp
  revert s
  rw [← he]
  intro s
  let S := closure (traceEmbed '' {q ∈ feasible | δ ≤ dist q truth})
  have hS : IsCompact S := isClosed_closure.isCompact
  have heq (x : ℝ) : cauchyDensity (center 1) (x - center 0) = observationDensity truth x := by
    change cauchyDensity 1 (x - 0) = _
    rw [sub_zero, truth_density]
  obtain ⟨b, hb, G, hG, hE⟩ := cauchy_boundary_exclusion center_mem s hS
    (fun _ hz ↦ by simpa only [heq] using bad_trace_separated hd hz)
  have hg : ∀ᶠ z in highProbability P, z.2 ∈ G z.1 := hG
  have hi : Tendsto (fun n : ℕ ↦ (n : ℝ)⁻¹ * 2) atTop (𝓝 0) := by
    simpa using (tendsto_inv_atTop_zero.comp tendsto_natCast_atTop_atTop).mul_const (2 : ℝ)
  filter_upwards [hg, highProbability_atTop P (hi.eventually (gt_mem_nhds hb))]
    with i hiG hi q hq hf
  by_contra! hbad
  have hgap := hE i.1 i.2 hiG _ ⟨q,hq,rfl,subset_closure ⟨q,⟨hq,hbad⟩,rfl⟩⟩
  apply not_le_of_gt hgap
  unfold meanGap empiricalMean
  simp only [boundaryLog, smul_eq_mul, ← mul_sub, heq]
  exact (mul_le_mul_of_nonneg_left (sub_le_iff_le_add'.mpr hf)
    (inv_nonneg.mpr (Nat.cast_nonneg _))).trans hi.le

theorem localize
    (s : IIDSample P (cauchyMeasure 0 1)) {δ : ℝ} (hd : 0 < δ) :
    ∀ᶠ i in highProbability P, ∀ q : Param, 0 < q.2.2.1 → |q.2.1| ≤ q.1 →
      sampleLogLikelihood s nigLog i.1 i.2 truth ≤
        sampleLogLikelihood s nigLog i.1 i.2 q + 1 →
      dist q truth < δ := by
  filter_upwards [localize_finite s (half_pos hd)]
    with i hi q h₁ h₂ hf
  let v : ℝ → Param := fun t ↦ (q.1 + t,q.2)
  have hv : Tendsto v (𝓝[>] 0) (𝓝 q) := by
    have h : Continuous v := by unfold v; fun_prop
    simpa [v] using h.continuousWithinAt (s := Ioi (0 : ℝ)) (x := 0) |>.tendsto
  have hm : ∀ᶠ t in 𝓝[>] 0, v t ∈ feasible := by
    filter_upwards [self_mem_nhdsWithin] with t ht
    exact ⟨h₁, h₂.trans_lt (lt_add_of_pos_right _ ht)⟩
  have hv' : Tendsto v (𝓝[>] 0) (𝓝[NIGSide.cone] q) :=
    tendsto_nhdsWithin_iff.mpr ⟨hv,hm.mono (fun _ h ↦ ⟨h.1,h.2.le⟩)⟩
  have hl := ((sample_continuousOn s i.1 i.2 q ⟨h₁,h₂⟩).tendsto.comp hv').add_const 2
  refine lt_of_le_of_lt (le_of_tendsto (hv.dist tendsto_const_nhds) ?_) (half_lt_self hd)
  have hs : sampleLogLikelihood s nigLog i.1 i.2 truth <
      sampleLogLikelihood s nigLog i.1 i.2 q + 2 := by linarith
  filter_upwards [hm, hl.eventually (lt_mem_nhds hs)] with t ht h
  exact (hi (v t) ht h.le).le

end Asymptotics.NIGCauchy
