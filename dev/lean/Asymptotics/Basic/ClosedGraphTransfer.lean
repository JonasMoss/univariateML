module

public import Asymptotics.Basic.WindowWinner
import Mathlib.Topology.Algebra.Order.LiminfLimsup

set_option linter.style.header false

/-! # Weak limits from convergent sequences of successful samples

For each closed reporting event take the closed set of inputs that
can realize the event on successful samples at some later index.
Portmanteau and continuity from above reduce the limit to a deterministic
sequential implication. This allows reports based on information beyond
the input, including nonunique choices of maximizer.

## Deviations

The success events can be nonmeasurable and use outer probability.
Inputs and reports are almost everywhere measurable on metric spaces.
The sequential implication may fail on a null set of limiting outcomes.
-/

public section
open Set MeasureTheory Filter Topology
open scoped ENNReal
namespace Asymptotics

theorem limit_of_successful_sequences
    {Ω Ω' E V : Type*} [MeasurableSpace Ω] [MeasurableSpace Ω']
    {P : Measure Ω} {Q : Measure Ω'} [IsProbabilityMeasure P] [IsProbabilityMeasure Q]
    [MetricSpace E] [MeasurableSpace E] [BorelSpace E]
    [MetricSpace V] [MeasurableSpace V] [BorelSpace V]
    {X : ℕ → Ω → E} {Z : Ω' → E} {a : ℕ → Ω → V} {b : Ω' → V}
    {D : ℕ → Ω → Prop}
    (hX : TendstoInDistribution X atTop Z (fun _ ↦ P) Q)
    (ha : ∀ n, AEMeasurable (a n) P) (hb : AEMeasurable b Q)
    (hd : Tendsto (fun n ↦ P {ω | ¬ D n ω}) atTop (𝓝 0))
    (hseq : ∀ᵐ z ∂Q, ∀ (u : ℕ → ℕ) (ω : ℕ → Ω), Tendsto u atTop atTop →
      (∀ j, D (u j) (ω j)) → Tendsto (fun j ↦ X (u j) (ω j)) atTop (𝓝 (Z z)) →
      Tendsto (fun j ↦ a (u j) (ω j)) atTop (𝓝 (b z))) :
    TendstoInDistribution a atTop b (fun _ ↦ P) Q := by
  apply winner_of_windows ha hb
  intro ε hε F hF
  let A (m : ℕ) := {x | ∃ n ≥ m, ∃ ω, D n ω ∧ a n ω ∈ F ∧ X n ω = x}
  have hm : Antitone (fun m ↦ closure (A m)) := by
    intro m k hmk
    apply closure_mono
    rintro x ⟨n, hn, hx⟩
    exact ⟨n, hmk.trans hn, hx⟩
  have he : (Q.map Z) (⋂ m, closure (A m)) ≤ Q {z | b z ∈ F} := by
    rw [Measure.map_apply_of_aemeasurable hX.aemeasurable_limit
      (MeasurableSet.iInter fun _ ↦ isClosed_closure.measurableSet)]
    apply measure_mono_ae
    filter_upwards [hseq] with z hz h
    have hmem (m : ℕ) : Z z ∈ closure (A m) := mem_iInter.mp h m
    obtain ⟨δ, _, hδ, hlim⟩ := exists_seq_strictAnti_tendsto (0 : ℝ)
    have hi (m : ℕ) : ∃ n ≥ m, ∃ ω, D n ω ∧ a n ω ∈ F ∧ dist (Z z) (X n ω) < δ m := by
      obtain ⟨_, ⟨n, hn, ω, ho, hf, rfl⟩, ht⟩ := Metric.mem_closure_iff.mp (hmem m) _ (hδ m)
      exact ⟨n, hn, ω, ho, hf, ht⟩
    choose u hu ω ho hf ht using hi
    have hconv : Tendsto (fun j ↦ X (u j) (ω j)) atTop (𝓝 (Z z)) := by
      rw [tendsto_iff_dist_tendsto_zero]
      exact squeeze_zero (fun _ ↦ dist_nonneg) (fun j ↦ (dist_comm _ _).trans_le (ht j).le) hlim
    exact hF.mem_of_tendsto (hz u ω (tendsto_atTop_mono hu tendsto_id) ho hconv)
      (.of_forall hf)
  have ht := tendsto_measure_iInter_atTop (μ := Q.map Z)
    (fun m ↦ (isClosed_closure (s := A m)).measurableSet.nullMeasurableSet)
    hm ⟨0, measure_ne_top _ _⟩
  refine le_trans ?_ (add_le_add (le_trans he (self_le_add_right _ _)) le_rfl)
  apply ge_of_tendsto (ht.add_const ε)
  refine Eventually.of_forall fun m ↦ ?_
  have hs : ∀ᶠ n in atTop, P {ω | a n ω ∈ F} ≤ (P.map (X n)) (closure (A m)) + ε := by
    filter_upwards [eventually_ge_atTop m,hd.eventually (gt_mem_nhds hε)] with n hn hd'
    rw [Measure.map_apply_of_aemeasurable (hX.forall_aemeasurable n)
      isClosed_closure.measurableSet]
    refine le_trans ?_ (add_le_add le_rfl hd'.le)
    refine (measure_mono ?_).trans (measure_union_le _ _)
    intro ω hω
    by_cases ho : D n ω
    · exact Or.inl (subset_closure (show X n ω ∈ A m from ⟨n,hn,ω,ho,hω,rfl⟩))
    · exact Or.inr ho
  have hu := limsup_le_limsup hs
  rw [limsup_add_const _ _ _ (by isBoundedDefault) (by isBoundedDefault)] at hu
  exact hu.trans (add_le_add
    (ProbabilityMeasure.limsup_measure_closed_le_of_tendsto hX.tendsto isClosed_closure) le_rfl)

end Asymptotics
