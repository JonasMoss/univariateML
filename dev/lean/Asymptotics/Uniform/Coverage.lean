module

public import Mathlib.MeasureTheory.Function.ConvergenceInDistribution
public import Mathlib.Topology.UniformSpace.UniformConvergence
import Mathlib.Topology.Sequences

set_option linter.style.header false

/-! # Compact uniformity of coverage from limits along drifting parameters -/

public section

open Filter Set MeasureTheory Topology

namespace Asymptotics.Uniform

/-- Convergence along every convergent parameter sequence entails uniform convergence
on a compact parameter set. The proof fills the gaps of a bad subsequence with its
parameter limit so that the hypothesis applies to the full sequence of sample sizes. -/
theorem uniformOn_of_drifting {Θ : Type*} [TopologicalSpace Θ] [FirstCountableTopology Θ]
    {K : Set Θ} (hK : IsCompact K) {coverage : ℕ → Θ → ℝ} {c : ℝ}
    (h : ∀ (θ : ℕ → Θ) (p : Θ), (∀ n, θ n ∈ K) → p ∈ K →
      Tendsto θ atTop (𝓝 p) → Tendsto (fun n ↦ coverage n (θ n)) atTop (𝓝 c)) :
    TendstoUniformlyOn coverage (fun _ ↦ c) atTop K := by
  classical
  rw [Metric.tendstoUniformlyOn_iff]
  by_contra! bad
  obtain ⟨ε, hε, hbad⟩ := bad
  have hf : ∃ᶠ n in atTop, ∃ p ∈ K, ε ≤ dist (coverage n p) c := by
    simpa only [Filter.Frequently, not_exists, not_and, not_le, dist_comm] using hbad
  obtain ⟨k, hk, hkb⟩ := extraction_of_frequently_atTop hf
  choose θ hmem herr using hkb
  obtain ⟨p, hp, j, hj, hθ⟩ := hK.tendsto_subseq hmem
  let s := k ∘ j
  have hs : StrictMono s := hk.comp hj
  let θ' (n : ℕ) := if hn : n ∈ range s then θ (j (Classical.choose hn)) else p
  have hm (n : ℕ) : θ' n ∈ K := by
    unfold θ'
    split
    · exact hmem _
    · exact hp
  have he (i : ℕ) : θ' (s i) = θ (j i) := by
    unfold θ'
    rw [dite_eq_left (mem_range_self i)]
    rw [hs.injective (Classical.choose_spec (mem_range_self i))]
  have hl : Tendsto θ' atTop (𝓝 p) := by
    intro U hU
    change ∀ᶠ n in atTop, θ' n ∈ U
    obtain ⟨N, hN⟩ := eventually_atTop.mp (hθ.eventually hU)
    filter_upwards [eventually_ge_atTop (s N)] with n hn
    by_cases hr : n ∈ range s
    · obtain ⟨i, rfl⟩ := hr
      rw [he]
      exact hN i (hs.le_iff_le.mp hn)
    · unfold θ'
      rw [dite_eq_right hr]
      exact mem_of_mem_nhds hU
  have hh := (h θ' p hm hp hl).comp hs.tendsto_atTop
  obtain ⟨i, hi⟩ := ((Metric.tendsto_nhds.mp hh) ε hε).exists
  change dist (coverage (s i) (θ' (s i))) c < ε at hi
  rw [he] at hi
  exact (not_lt_of_ge (herr (j i))) hi

/-- A pivot's weak limit determines its coverage on any measurable continuity set. -/
theorem coverage_tendsto {Ω : ℕ → Type*} [∀ n, MeasurableSpace (Ω n)]
    {P : ∀ n, Measure (Ω n)} [∀ n, IsProbabilityMeasure (P n)]
    {Z : ∀ n, Ω n → ℝ} {Q : Measure ℝ} [IsProbabilityMeasure Q]
    (hZ : TendstoInDistribution Z atTop id P Q)
    {C : Set ℝ} (hC : MeasurableSet C) (hQ : Q (frontier C) = 0) :
    Tendsto (fun n ↦ (P n).real (Z n ⁻¹' C)) atTop (𝓝 (Q.real C)) := by
  have h := ProbabilityMeasure.tendsto_measure_of_null_frontier_of_tendsto' hZ.tendsto
    (E := C) (by simpa using hQ)
  simp only [ProbabilityMeasure.coe_mk, Measure.map_id] at h
  have h' := (ENNReal.continuousAt_toReal (measure_ne_top Q C)).tendsto.comp h
  refine (show Tendsto _ atTop (𝓝 (Q.real C)) from h').congr fun n ↦ ?_
  change ((P n).map (Z n) C).toReal = ((P n) (Z n ⁻¹' C)).toReal
  rw [Measure.map_apply_of_aemeasurable (hZ.forall_aemeasurable n) hC]

end Asymptotics.Uniform

end
