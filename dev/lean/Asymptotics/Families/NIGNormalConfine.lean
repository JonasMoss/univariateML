module

public import Asymptotics.Families.NIGNormalRecovery
public import Asymptotics.Face.BoundProbability
import Mathlib.Tactic
import Mathlib.Topology.Sequences

set_option linter.style.header false

/-! # Global localization at standard normal truth

Uniform exclusion on a compact set of rational density traces applies
outside any fixed ball in the moment chart. The excluded log likelihoods
fall short by a positive amount per observation.

## Deviations

Localization holds with probability tending to one. The comparison
allows one unit of total log likelihood slack for every feasible trial.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open UnivariateML.NIG2Escape

namespace Asymptotics.NIGNormalFit
open NIGDistinctEscape NIGContinuationNormalConfine NIGBoundaryConfinement Face

theorem bad_trace_separated {δ : ℝ} (hd : 0 < δ) {z : TraceSpace}
    (hz : z ∈ closure (traceEmbed '' {p ∈ feasible | δ ≤ ‖coords p‖})) :
    ∃ r : ℚ, z.2 r ≠ (d r : EReal) := by
  by_contra! he
  obtain ⟨v, hv, hl⟩ := mem_closure_iff_seq_limit.mp hz
  choose u hu hu' using hv
  have htrace : Tendsto (traceEmbed ∘ u) atTop (𝓝 z) := by
    simpa only [Function.comp_def, hu'] using hl
  have hr (r : ℚ) : Tendsto (fun n ↦ observationDensity (u n) r) atTop (𝓝 (d r)) := by
    apply EReal.tendsto_coe.mp
    rw [← he r]
    exact ((continuous_apply r).comp continuous_snd).continuousAt.tendsto.comp htrace
  obtain ⟨φ, _, hlim⟩ := rational_recovery (fun n ↦ (hu n).1) hr
  have ht := hlim.norm
  rw [norm_zero] at ht
  obtain ⟨n, hn⟩ := (ht.eventually (gt_mem_nhds hd)).exists
  exact (hu (φ n)).2.not_gt hn

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem localize (s : IIDSample P (gaussianReal 0 1)) {δ : ℝ} (hd : 0 < δ) :
    ∀ᶠ i in highProbability P, ∀ p ∈ feasible,
      (∑ j ∈ Finset.range i.1, truth (s.obs j i.2)) ≤ sampleLogLikelihood s nigLog i.1 i.2 p + 1 →
      ‖coords p‖ < δ := by
  revert s
  rw [← NIGContinuationNormalConfine.law_eq]
  intro s
  let S := closure (traceEmbed '' {p ∈ feasible | δ ≤ ‖coords p‖})
  have hS : IsCompact S := isClosed_closure.isCompact
  obtain ⟨b, hb, G, hG, hE⟩ := normal_boundary_exclusion s hS
    (fun _ hz ↦ bad_trace_separated hd hz)
  have hg : ∀ᶠ z in highProbability P, z.2 ∈ G z.1 := hG
  have hi : Tendsto (fun n : ℕ ↦ (n : ℝ)⁻¹) atTop (𝓝 0) :=
    tendsto_inv_atTop_zero.comp tendsto_natCast_atTop_atTop
  filter_upwards [hg, highProbability_atTop P (hi.eventually (gt_mem_nhds hb))]
    with i hiG hi p hp hf
  by_contra! hbad
  have hgap := hE i.1 i.2 hiG _ ⟨p,hp,rfl,subset_closure ⟨p,⟨hp,hbad⟩,rfl⟩⟩
  apply not_le_of_gt hgap
  unfold meanGap empiricalMean
  simp only [boundaryLog, smul_eq_mul, ← mul_sub, d_log]
  exact (mul_le_mul_of_nonneg_left (sub_le_iff_le_add'.mpr hf)
    (inv_nonneg.mpr (Nat.cast_nonneg _))).trans (by simpa using hi.le)

end Asymptotics.NIGNormalFit
