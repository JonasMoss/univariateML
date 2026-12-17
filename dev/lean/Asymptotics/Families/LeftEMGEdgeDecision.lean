module

public import Asymptotics.Families.LeftEMGEdgeGlobal
public import Asymptotics.Families.LeftEMGEdgeSelector

set_option linter.style.header false

/-! # Exact translated exponential selection by a global EMG fit

The physical report carries a binary hard-branch coordinate. Testing
this coordinate at one half yields the limiting selection probability
even though the limiting width has an atom at zero.

## Deviations

The expression for the probability uses the infinite spacing experiment.
No numerical evaluation is required.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.LeftEMGEdgeGlobal
open LeftEMGEdgeSample LeftEMGEdgeLaw LeftEMGEdgeTransfer
open LeftEMGEdgeWinner LeftEMGEdgeFull Twopiece4GedPathLaw

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {e c : ℝ}

noncomputable def output (s : IIDSample P (translated e c)) (m : ℕ → Ω → Model)
    (n : ℕ) (ω : Ω) : Report :=
  if hn : 0 < n then physicalReport e c hn (data s n ω) (m n ω) else 0

def globalChoice (s : IIDSample P (translated e c)) (m : ℕ → Ω → Model) : Prop :=
  (∀ n, AEMeasurable (output s m n) P) ∧
  Tendsto (fun n ↦ P {ω | ¬ ∀ hn : 0 < n, wins hn (data s n ω) (m n ω)}) atTop (𝓝 0)

theorem globalChoice.law (hc : 0 < c) {s : IIDSample P (translated e c)}
    {m : ℕ → Ω → Model} (h : globalChoice s m) :
    TendstoInDistribution (output s m) atTop target (fun _ ↦ P)
      (stdExpSpace.prod (gaussianReal 0 1)) := by
  refine global_law hc s h.1 (tendsto_of_tendsto_of_tendsto_of_le_of_le
    tendsto_const_nhds h.2 (fun _ ↦ bot_le) fun n ↦ measure_mono ?_)
  intro ω hw hwin
  exact hw fun hn ↦ ⟨m n ω, hwin hn, dite_eq_left hn⟩

theorem globalChoice.selection (hc : 0 < c) {s : IIDSample P (translated e c)}
    {m : ℕ → Ω → Model} (h : globalChoice s m) :
    Tendsto (fun n ↦ P {ω | ∃ L a, m n ω = .hard L a}) atTop
      (𝓝 (stdExpSpace {x | winner x = 0})) := by
  let Q := stdExpSpace.prod (gaussianReal 0 1)
  let b (q : Path × ℝ) := if winner q.1 = 0 then (1 : ℝ) else 0
  have hh := (h.law hc).continuous_comp (continuous_snd.snd.fst)
  change TendstoInDistribution (fun n ω ↦ (output s m n ω).2.2.1) atTop b (fun _ ↦ P) Q at hh
  have hnull : Q.map b (frontier (Ioi (1/2 : ℝ))) = 0 := by
    rw [frontier_Ioi, Measure.map_apply_of_aemeasurable hh.aemeasurable_limit
      (measurableSet_singleton _)]
    rw [← measure_empty (μ := Q)]
    apply congrArg Q
    ext q
    simp only [mem_preimage, b, mem_singleton_iff, notMem_empty, iff_false]
    split <;> norm_num
  have hp := ProbabilityMeasure.tendsto_measure_of_null_frontier_of_tendsto' hh.tendsto hnull
  simp only [ProbabilityMeasure.coe_mk] at hp
  have he : Q.map b (Ioi (1/2 : ℝ)) = stdExpSpace {x | winner x = 0} := by
    rw [Measure.map_apply_of_aemeasurable hh.aemeasurable_limit measurableSet_Ioi]
    have eq : b ⁻¹' Ioi (1/2 : ℝ) = Prod.fst ⁻¹' {x | winner x = 0} := by
      ext q
      simp only [mem_preimage, mem_Ioi, b, mem_ofPred_eq]
      split <;> norm_num <;> assumption
    rw [eq, ← Measure.map_apply measurable_fst
      (measurableSet_eq_fun measurable_winner measurable_const)]
    simp [Q]
  rw [he] at hp
  refine hp.congr' ?_
  filter_upwards [eventually_gt_atTop 0] with n hn
  rw [Measure.map_apply_of_aemeasurable (hh.forall_aemeasurable n) measurableSet_Ioi]
  apply congrArg P
  ext ω
  change 1 / 2 < (output s m n ω).2.2.1 ↔ ∃ L a, m n ω = .hard L a
  rw [output, dite_eq_left hn]
  cases m n ω <;> norm_num [physicalReport, parameters]

/-- This estimator uses only the observations. At sample size zero it
returns an arbitrary fixed model. -/
noncomputable def selected (s : IIDSample P (translated e c)) (n : ℕ) (ω : Ω) : Model :=
  if hn : 0 < n then selector hn (data s n ω) else .hard 0 1

theorem selected_global (hc : 0 < c) (s : IIDSample P (translated e c)) :
    globalChoice s (selected s) := by
  constructor
  · intro n
    change AEMeasurable (fun ω ↦ output s (selected s) n ω) P
    by_cases hn : 0 < n
    · have hd : AEMeasurable (data s n) P :=
        AEMeasurable.of_eval fun i ↦ (s.law i.val).aemeasurable
      simp only [output, selected, dite_eq_left hn]
      exact (selector_report_measurable e c hn).comp_aemeasurable hd
    · simp only [output, dite_eq_right hn]
      exact aemeasurable_const
  · refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds
      (entry hc s) (fun _ ↦ bot_le) fun n ↦ measure_mono ?_
    intro ω hw h
    apply hw
    intro hn
    obtain ⟨he,hm,hf⟩ := h hn
    rw [selected, dite_eq_left hn]
    exact selector_global hc hn he hm hf

/-- Joint unrestricted estimator law and exact support selection probability. -/
theorem iid_global (hc : 0 < c) (s : IIDSample P (translated e c)) :
    TendstoInDistribution (output s (selected s)) atTop target (fun _ ↦ P)
      (stdExpSpace.prod (gaussianReal 0 1)) ∧
    Tendsto (fun n ↦ P {ω | ∃ L a, selected s n ω = .hard L a}) atTop
      (𝓝 (stdExpSpace {x | winner x = 0})) :=
  ⟨(selected_global hc s).law hc, (selected_global hc s).selection hc⟩

#print axioms globalChoice.selection
#print axioms iid_global

end Asymptotics.LeftEMGEdgeGlobal
