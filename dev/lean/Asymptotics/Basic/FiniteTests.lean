module

public import Asymptotics.Basic.ClosedGraphTransfer
import Mathlib.Topology.Algebra.Order.LiminfLimsup
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Weak limits of reports from finite lists of tests

A countable list of metric-valued statistics can be tested one finite prefix at a
time. On successful samples the report need only be sequentially determined
by the test limits, almost surely under the limit law. This is the cylinder
version of `limit_of_successful_sequences`.

## Deviations

The report is almost everywhere measurable. The success condition can use
outer probability. There is no assertion of convergence in a function
space of continuous sample paths.
-/

public section

open Set MeasureTheory Filter Topology ProbabilityTheory
open scoped ENNReal

namespace Asymptotics

theorem limit_of_finite_tests
    {Ω Ω' V : Type*} [MeasurableSpace Ω] [MeasurableSpace Ω']
    {P : Measure Ω} {Q : Measure Ω'} [IsProbabilityMeasure P] [IsProbabilityMeasure Q]
    [MetricSpace V] [MeasurableSpace V] [BorelSpace V]
    {T : Type*} [MetricSpace T] [MeasurableSpace T] [BorelSpace T] [SecondCountableTopology T]
    {X : ℕ → Ω → ℕ → T} {Z : Ω' → ℕ → T} {a : ℕ → Ω → V} {b : Ω' → V}
    {D : ℕ → Ω → Prop}
    (hX : ∀ m : ℕ, TendstoInDistribution (fun n ω (i : Fin m) ↦ X n ω i)
      atTop (fun z (i : Fin m) ↦ Z z i) (fun _ ↦ P) Q)
    (ha : ∀ n, AEMeasurable (a n) P) (hb : AEMeasurable b Q)
    (hd : Tendsto (fun n ↦ P {ω | ¬ D n ω}) atTop (𝓝 0))
    (hseq : ∀ᵐ z ∂Q, ∀ (u : ℕ → ℕ) (ω : ℕ → Ω), Tendsto u atTop atTop →
      (∀ j, D (u j) (ω j)) → (∀ i, Tendsto (fun j ↦ X (u j) (ω j) i) atTop (𝓝 (Z z i))) →
      Tendsto (fun j ↦ a (u j) (ω j)) atTop (𝓝 (b z))) :
    TendstoInDistribution a atTop b (fun _ ↦ P) Q := by
  apply winner_of_windows ha hb
  intro ε hε F hF
  let A (m : ℕ) := {x : Fin m → T | ∃ n ≥ m, ∃ ω, D n ω ∧ a n ω ∈ F ∧
    (fun i : Fin m ↦ X n ω i) = x}
  let B (m : ℕ) := {z | (fun i : Fin m ↦ Z z i) ∈ closure (A m)}
  have hm : Antitone B := by
    intro m k hmk z hz
    let cut : (Fin k → T) → Fin m → T := fun x i ↦ x (Fin.castLE hmk i)
    have hc : Continuous cut := continuous_pi fun i ↦ continuous_apply _
    suffices closure (A k) ⊆ cut ⁻¹' closure (A m) from this hz
    apply closure_minimal _ (isClosed_closure.preimage hc)
    rintro x ⟨n, hn, ω, h, hw, rfl⟩
    exact subset_closure (show cut (fun i : Fin k ↦ X n ω i) ∈ A m from
      ⟨n, hmk.trans hn, ω, h, hw, rfl⟩)
  have he : Q (⋂ m, B m) ≤ Q {z | b z ∈ F} := by
    apply measure_mono_ae
    filter_upwards [hseq] with z hz h
    obtain ⟨δ, _, hδ, hlim⟩ := exists_seq_strictAnti_tendsto (0 : ℝ)
    have hi (m : ℕ) : ∃ n ≥ m, ∃ ω, D n ω ∧ a n ω ∈ F ∧
        dist (fun i : Fin m ↦ Z z i) (fun i : Fin m ↦ X n ω i) < δ m := by
      have hmem : (fun i : Fin m ↦ Z z i) ∈ closure (A m) := mem_iInter.mp h m
      obtain ⟨_, ⟨n, hn, ω, ho, hf, rfl⟩, ht⟩ := Metric.mem_closure_iff.mp hmem _ (hδ m)
      exact ⟨n, hn, ω, ho, hf, ht⟩
    choose u hu ω ho hf ht using hi
    have hconv (i : ℕ) : Tendsto (fun j ↦ X (u j) (ω j) i) atTop (𝓝 (Z z i)) := by
      apply Metric.tendsto_nhds.mpr
      intro r hr
      filter_upwards [eventually_gt_atTop i, hlim.eventually (gt_mem_nhds hr)] with m hm' he'
      rw [dist_comm]
      exact lt_of_le_of_lt (dist_le_pi_dist (fun i : Fin m ↦ Z z i)
        (fun i : Fin m ↦ X (u m) (ω m) i) ⟨i,hm'⟩) ((ht m).trans he')
    exact hF.mem_of_tendsto (hz u ω (tendsto_atTop_mono hu tendsto_id) ho hconv) (.of_forall hf)
  have ht := tendsto_measure_iInter_atTop (μ := Q)
    (s := B) (by
      exact fun m ↦ (hX m).aemeasurable_limit.nullMeasurable isClosed_closure.measurableSet)
    hm ⟨0, measure_ne_top _ _⟩
  refine le_trans ?_ (add_le_add (le_trans he (self_le_add_right _ _)) le_rfl)
  apply ge_of_tendsto (ht.add_const ε)
  refine Eventually.of_forall fun m ↦ ?_
  let Xm (n : ℕ) (ω : Ω) (i : Fin m) := X n ω i
  have hs : ∀ᶠ n in atTop, P {ω | a n ω ∈ F} ≤ (P.map (Xm n)) (closure (A m)) + ε := by
    filter_upwards [eventually_ge_atTop m,hd.eventually (gt_mem_nhds hε)] with n hn hd'
    rw [Measure.map_apply_of_aemeasurable ((hX m).forall_aemeasurable n)
      isClosed_closure.measurableSet]
    refine le_trans ?_ (add_le_add le_rfl hd'.le)
    refine (measure_mono ?_).trans (measure_union_le _ _)
    intro ω hω
    by_cases ho : D n ω
    · exact Or.inl (subset_closure (show Xm n ω ∈ A m from ⟨n,hn,ω,ho,hω,rfl⟩))
    exact Or.inr ho
  have h := limsup_le_limsup hs
  rw [limsup_add_const _ _ _ (by isBoundedDefault) (by isBoundedDefault)] at h
  have hp := ProbabilityMeasure.limsup_measure_closed_le_of_tendsto
    (hX m).tendsto (isClosed_closure (s := A m))
  change _ ≤ (Q.map (fun z (i : Fin m) ↦ Z z i)) (closure (A m)) at hp
  rw [Measure.map_apply_of_aemeasurable (hX m).aemeasurable_limit
    isClosed_closure.measurableSet] at hp
  exact h.trans (add_le_add hp le_rfl)

end Asymptotics
