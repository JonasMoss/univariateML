module

public import Asymptotics.Basic.BinaryDecision
public import Asymptotics.Families.Disc2BurrGlobalLimit

set_option linter.style.header false

/-! # Exact sharp selection in the free-scale Pareto IV limit

A smooth global maximizer pays a loss at the first observation. The
resulting width gap holds simultaneously for all exact maximizers on
events whose probabilities tend to one. A continuous function of the
scaled width therefore recovers the exact sharp decision on these
events and everywhere in the Poisson limit.

## Deviations

The sample is in exponential coordinates at a sharp Pareto truth.
The chosen fit must maximize the closed likelihood with probability
tending to one. The selection probability is expressed in terms of
the global Poisson optimizer.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.ParetoIVDecision
open Disc2BurrGlobalRate (admissible value fitEvent positive_near)
open Disc2BurrGlobalLimit (globalRel fullDomain mle_limit)
open Disc2BurrCompactJoint (jointLaw)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {a : ℝ}

/-- Width, endpoint, tail rate and the indicator of the sharp fit. -/
noncomputable def output (a : ℝ) (e : EstimatorSequence Ω Burr.Chart) (n : ℕ) (ω : Ω) :=
  ((((n : ℝ) * a * (e.estimate n ω).2.2, (n : ℝ) * a * (e.estimate n ω).2.1),
    rootNError (fun k w ↦ (e.estimate k w).1) a n ω),
    if (e.estimate n ω).2.2 = 0 then (1 : ℝ) else 0)

noncomputable def result (a : ℝ) (z : (ℕ → ℝ) × ℝ) :=
  ((((globalRel z.1).2, (globalRel z.1).1 + z.1 0), -a * z.2),
    if globalRel z.1 = 0 then (1 : ℝ) else 0)

private noncomputable def mark (v : (ℝ × ℝ) × ℝ) := (v, max 0 (1 - 2 * v.1.1))

private theorem mark_result (a : ℝ) (z : (ℕ → ℝ) × ℝ) :
    mark (result a z).1 = result a z := by
  have h : globalRel z.1 ∈ fullDomain := by
    unfold globalRel
    split
    · exact Exists.choose_spec ‹∃ _ ∈ fullDomain, _› |>.1
    · exact Or.inl (mem_singleton _)
  refine Prod.ext rfl ?_
  change max 0 (1 - 2 * (globalRel z.1).2) = if globalRel z.1 = 0 then 1 else 0
  rcases h with h | h
  · have he : globalRel z.1 = 0 := h
    simp [he]
  have hw : (1 : ℝ) / 2 ≤ (globalRel z.1).2 := h.2
  have hn : globalRel z.1 ≠ 0 := by
    intro he
    rw [he] at hw
    norm_num at hw
  rw [ite_eq_right hn, max_eq_left (by linarith)]

variable [IsProbabilityMeasure P]

/-- The same width separation applies to every choice of optimizer. -/
theorem gap (ha : 0 < a) (s : IIDSample P (expMeasure a)) :
    ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n ω, 0 < n → ω ∈ G n →
        let d := fun i : Fin n ↦ s.obs i ω
        ∀ p : Burr.Chart, admissible d p → IsMaxOn (value d) {q | admissible d q} p →
          p.2.2 = 0 ∨ 1 / 2 < (n : ℝ) * a * p.2.2 := by
  obtain ⟨G,hG,hnear⟩ := positive_near ha s ha
  refine ⟨G,hG,?_⟩
  intro n ω hn hω d p hp hfit
  rcases hp.2.1.eq_or_lt with hw | hw
  · exact Or.inl hw.symm
  right
  have hA := (abs_lt.mp (hnear n ω hn hω p hp hw hfit).1).2
  have h := mul_le_mul_of_nonneg_right
    (mul_le_mul_of_nonneg_left (show p.1 ≤ 2 * a by linarith) (Nat.cast_nonneg n)) hw.le
  linarith only [h, Disc2BurrBulk.width_gap hn d hp hw hfit]

theorem joint (ha : 0 < a) (s : IIDSample P (expMeasure a)) (e : EstimatorSequence Ω Burr.Chart)
    (hf : Tendsto (fun n ↦ P {ω | ¬ fitEvent s e n ω}) atTop (𝓝 0)) :
    TendstoInDistribution (output a e) atTop (result a) (fun _ ↦ P) jointLaw := by
  have h := mle_limit ha s e hf
  have hm : Continuous mark := by unfold mark; fun_prop
  have hmle : TendstoInDistribution (fun n ω ↦ mark (output a e n ω).1) atTop
      (result a) (fun _ ↦ P) jointLaw := by
    refine (h.continuous_comp hm).congr ?_ ?_
    · exact fun _ ↦ EventuallyEq.rfl
    · exact ae_of_all _ (mark_result a)
  refine limit_of_sub_tendstoInMeasure hmle ?_ ?_
  · intro n
    exact (h.forall_aemeasurable n).prodMk (Measurable.ite
      (measurableSet_eq_fun (e.measurable_estimate n).snd.snd measurable_const)
      measurable_const measurable_const).aemeasurable
  obtain ⟨G,hG,hgap⟩ := gap ha s
  have ht := hG.add hf
  rw [zero_add] at ht
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds ht
    (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards [eventually_gt_atTop 0] with n hn
  refine le_trans (measure_mono ?_) (measure_union_le _ _)
  intro ω hω
  by_cases hg : ω ∈ G n
  · right
    intro hw
    have he : output a e n ω = mark (output a e n ω).1 := by
      refine Prod.ext rfl ?_
      change (if (e.estimate n ω).2.2 = 0 then (1 : ℝ) else 0) =
        max 0 (1 - 2 * ((n : ℝ) * a * (e.estimate n ω).2.2))
      rcases hgap n ω hn hg _ hw.1 hw.2 with h0 | hpos
      · simp [h0]
      have hne : (e.estimate n ω).2.2 ≠ 0 := by
        intro h0
        rw [h0, mul_zero] at hpos
        norm_num at hpos
      rw [ite_eq_right hne, max_eq_left (by linarith)]
    change ε ≤ ‖output a e n ω - mark (output a e n ω).1 - 0‖ at hω
    rw [← he, sub_self, sub_zero, norm_zero] at hω
    exact hε.not_ge hω
  exact Or.inl hg

theorem selection (ha : 0 < a) (s : IIDSample P (expMeasure a)) (e : EstimatorSequence Ω Burr.Chart)
    (hf : Tendsto (fun n ↦ P {ω | ¬ fitEvent s e n ω}) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {ω | (e.estimate n ω).2.2 = 0}) atTop
      (𝓝 (stdExpSpace {x | globalRel x = 0})) := by
  have h := BinaryDecision.indicator_tendsto (fun n ω ↦ (e.estimate n ω).2.2 = 0)
    (fun z : (ℕ → ℝ) × ℝ ↦ globalRel z.1 = 0) ((joint ha s e hf).continuous_comp continuous_snd)
  have he : jointLaw {z | globalRel z.1 = 0} = stdExpSpace {x | globalRel x = 0} := by
    rw [show {z : (ℕ → ℝ) × ℝ | globalRel z.1 = 0} =
      {x | globalRel x = 0} ×ˢ (univ : Set ℝ) by ext; simp]
    rw [jointLaw, Measure.prod_prod, measure_univ, mul_one]
  rwa [he] at h

end Asymptotics.ParetoIVDecision
end
