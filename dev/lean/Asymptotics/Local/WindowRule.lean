module

public import Asymptotics.Local.BoundAttainment

set_option linter.style.header false

/-!
# Selecting a measurable maximizer on a shrinking ball

A measurable null set of observations can absorb all failures of
continuity in the parameter on each ball. The compact selector
then works separately at each sample size. A vanishing radius forces
consistency of any sequence lying in those balls almost surely.

## Deviations

The center and radii are deterministic. The center may depend on the
fixed truth. A comparison with all competitors is needed to establish
global optimality.
-/

public section

open Set Filter Topology MeasureTheory

namespace Asymptotics

variable {Ω X : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
  {P : Measure Ω} {ν : Measure X} {d : ℕ}

local notation "V" => EuclideanSpace ℝ (Fin d)

/-- A compact maximizer when parameter continuity holds almost surely. -/
theorem LocalLikelihood.compact_rule_ae (s : IIDSample P ν) {L : X → V → ℝ}
    {K : Set V} (hk : IsCompact K) (hne : K.Nonempty)
    (hc : ∀ᵐ x ∂ν, ContinuousOn (L x) K) (hl : ∀ q ∈ K, Measurable (fun x ↦ L x q)) :
    ∃ m : EstimatorSequence Ω V, ∀ n, ∀ᵐ ω ∂P, m.estimate n ω ∈ K ∧
      IsMaxOn (sampleLogLikelihood s L n ω) K (m.estimate n ω) := by
  classical
  obtain ⟨N, hsub, hN, hzero⟩ := exists_measurable_superset_of_null (ae_iff.mp hc)
  let L' (x : X) (q : V) := if x ∈ N then (0 : ℝ) else L x q
  have hc' (x : X) : ContinuousOn (L' x) K := by
    by_cases hx : x ∈ N
    · simpa only [L', ite_eq_left hx] using (continuousOn_const (s := K) (c := (0 : ℝ)))
    · have h : ContinuousOn (L x) K := by_contra fun hbad ↦ hx (hsub hbad)
      simpa only [L', ite_eq_right hx] using h
  have hl' (q : V) (hq : q ∈ K) : Measurable (fun x ↦ L' x q) :=
    Measurable.ite hN measurable_const (hl q hq)
  obtain ⟨m, hm⟩ := LocalLikelihood.compact_rule s hk hne hc' hl'
  have hobs : ∀ᵐ ω ∂P, ∀ i, s.obs i ω ∉ N := by
    apply ae_all_iff.mpr
    intro i
    apply ae_of_ae_map (p := fun x ↦ x ∉ N) (s.law i).aemeasurable
    rw [(s.law i).map_eq]
    simpa [ae_iff] using hzero
  refine ⟨m, fun n ↦ ?_⟩
  filter_upwards [hm n, hobs] with ω hfit hw
  have he : sampleLogLikelihood s L' n ω = sampleLogLikelihood s L n ω := by
    funext q
    simp only [sampleLogLikelihood, L', ite_eq_right (hw _)]
  rwa [he] at hfit

/-- Select a maximizer on the prescribed ball for each sample size. -/
theorem window_rule (s : IIDSample P ν) {L : X → V → ℝ}
    (t : V) (r : ℕ → ℝ) (hr : ∀ n, 0 ≤ r n)
    (hc : ∀ n, ∀ᵐ x ∂ν, ContinuousOn (L x) (Metric.closedBall t (r n)))
    (hl : ∀ q, Measurable (fun x ↦ L x q)) :
    ∃ m : EstimatorSequence Ω V, ∀ n, ∀ᵐ ω ∂P, m.estimate n ω ∈ Metric.closedBall t (r n) ∧
      IsMaxOn (sampleLogLikelihood s L n ω) (Metric.closedBall t (r n)) (m.estimate n ω) := by
  choose m hm using fun n ↦ LocalLikelihood.compact_rule_ae s (isCompact_closedBall t (r n))
    ⟨t, Metric.mem_closedBall_self (hr n)⟩ (hc n) (fun q _ ↦ hl q)
  exact ⟨⟨fun n ↦ (m n).estimate n, fun n ↦ (m n).measurable_estimate n⟩, fun n ↦ hm n n⟩

/-- Consistency only needs membership of the shrinking comparison sets. -/
theorem consistent_of_window {estimate : ℕ → Ω → V} {t : V} {r : ℕ → ℝ}
    (hr : Tendsto r atTop (𝓝 0))
    (hm : ∀ n, ∀ᵐ ω ∂P, estimate n ω ∈ Metric.closedBall t (r n)) :
    Consistent P estimate t := by
  rw [Consistent, tendstoInMeasure_iff_dist]
  intro ε hε
  apply tendsto_const_nhds.congr'
  filter_upwards [hr.eventually (gt_mem_nhds hε)] with n hn
  symm
  apply measure_mono_null _ (ae_iff.mp (hm n))
  intro ω hω hball
  exact (lt_of_le_of_lt (Metric.mem_closedBall.mp hball) hn).not_ge hω

end Asymptotics

end
