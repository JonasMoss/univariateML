module

public import Asymptotics.Families.GB2EdgeRecovery
public import Asymptotics.Basic.ConditionalMap

set_option linter.style.header false

/-! # Conditional physical GB2 limits at Pareto and power truths

Condition on selecting two nonzero widths. The limiting probability
is strictly positive. In original units the power grows linearly,
one shape shrinks inversely with sample size and the other remains
random at order one. Reflection switches the shapes and negates the
log scale error.

## Deviations

The input is the joint edge law for sorted standardized log distances.
Conditioning is expressed with bounded continuous test functions. No
positive mass is required on either open axis.
-/

@[expose] public section
open Real Filter Topology MeasureTheory ProbabilityTheory Set
namespace Asymptotics.GB2Edge
noncomputable section

def finiteBranch (w : Report) : Prop := axisFlags w = (0,0)

def finiteLimit (rev : Bool) (R : ℝ) (x : Path) := scaled rev R (x 0) (winner x) 1

private theorem finite_widths {x : Path} (h : Arrival (marks x)) (hf : finiteBranch (winner x)) :
    0 < (winner x).2.1 ∧ 0 < (winner x).2.2.1 := by
  obtain ⟨q,_,hq⟩ := winner_spec x h
  rw [hq] at hf ⊢
  cases q with
  | none => simp [finiteBranch,axisFlags,report] at hf
  | some p =>
    have hf : p.u ≠ 0 ∧ p.k ≠ 0 := by
      simpa [finiteBranch,axisFlags,report,p.pos.ne'] using hf
    simp only [report,div_one]
    exact ⟨mul_pos p.pos (lt_of_le_of_ne p.left (Ne.symm hf.1)),
      mul_pos p.pos (lt_of_le_of_ne p.right (Ne.symm hf.2))⟩

theorem scaled_limit (rev : Bool) (R : ℝ) {n : ℕ → ℕ} {v : ℕ → Statistic}
    {m z : ℝ} {w : Report} (hu : 0 < w.2.1) (hk : 0 < w.2.2.1)
    (hn : Tendsto n atTop atTop)
    (hv : Tendsto (fun i ↦ standardize (n i) (v i)) atTop (𝓝 (m, w, z))) :
    Tendsto (fun i ↦ scaled rev R (v i).1 (v i).2.1 (v i).2.2) atTop (𝓝 (scaled rev R m w 1)) := by
  have hr : Tendsto (fun i ↦ (v i).2.2) atTop (𝓝 1) := by
    have ht := hv.snd_nhds.snd_nhds.div_atTop
      (tendsto_sqrt_atTop.comp (tendsto_natCast_atTop_atTop.comp hn))
    have ha := ht.add_const 1
    rw [zero_add] at ha
    apply ha.congr'
    filter_upwards [hn.eventually (eventually_gt_atTop 0)] with i hi
    change √(n i : ℝ) * ((v i).2.2 - 1) / √(n i : ℝ) + 1 = (v i).2.2
    rw [mul_div_cancel_left₀ _ (by positivity),sub_add_cancel]
  have hs : ContinuousAt (fun u : Statistic ↦ scaled rev R u.1 u.2.1 u.2.2) (m,w,1) := by
    have hlog : 1 + w.2.1 / w.2.2.1 ≠ 0 := by positivity
    cases rev <;> simp only [scaled,orient,shiftLog,Bool.false_eq_true,ite_false,ite_true] <;>
      fun_prop (disch := first | exact hu.ne' | exact hk.ne' | exact hlog)
  exact hs.tendsto.comp
    (hv.fst_nhds.prodMk_nhds (hv.snd_nhds.fst_nhds.prodMk_nhds hr))

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {s : IIDSample P (expMeasure 1)} {f : Reports}

def estimate (s : IIDSample P (expMeasure 1)) (f : Reports) (n : ℕ) (ω : Ω) :=
  f n (OrderedArrivals.ordered s n ω)

def selectedFinite (s : IIDSample P (expMeasure 1)) (f : Reports) (n : ℕ) :=
  {ω | finiteBranch (estimate s f n ω).2.1}

def finiteEvent := {z : Path × ℝ | finiteBranch (winner z.1)}

abbrev edgeMeasure := stdExpSpace.prod (gaussianReal 0 1)

theorem finite_mass : edgeMeasure finiteEvent = interiorProbability := by
  have hp : MeasurePreserving Prod.fst edgeMeasure stdExpSpace := measurePreserving_fst
  exact hp.measure_preimage (measurableSet_eq_fun
    (axisFlags_measurable.comp winner_measurable)
    (measurable_const (a := ((0,0) : ℝ × ℝ)))).nullMeasurableSet

private def decision (v : Statistic × ℝ × ℝ) := (1-v.2.1)*(1-v.2.2)

private theorem decides {S : Type*} (w : S → Report) (v : Statistic) (x : S) :
    decision (v,axisFlags (w x)) =
      {y | finiteBranch (w y)}.indicator (fun _ ↦ 1) x := by
  by_cases hu : (w x).2.1 = 0 <;> by_cases hk : (w x).2.2.1 = 0 <;>
    simp [decision,axisFlags,finiteBranch,hu,hk,indicator]

theorem EdgeLaw.conditional (hf : EdgeLaw s f) (rev : Bool) (e : ℝ) {R : ℝ} (hR : 0 < R)
    (test : BoundedContinuousFunction Physical ℝ) :
    Tendsto (fun n ↦ (∫ ω in selectedFinite s f n,
      test (rescale rev e R n (physicalFit rev e R n (estimate s f n ω))) ∂P) /
        P.real (selectedFinite s f n)) atTop
      (𝓝 ((∫ z in finiteEvent, test (finiteLimit rev R z.1) ∂edgeMeasure) /
        edgeMeasure.real finiteEvent)) := by
  refine BinaryDecision.conditional_map hf.joint (selectedFinite s f) finiteEvent decision
    (by unfold decision; fun_prop)
    (fun n ω ↦ decides (fun u ↦ (estimate s f n u).2.1) _ ω)
    (fun z ↦ decides (fun u : Path × ℝ ↦ winner u.1) _ z)
    (finite_mass.symm ▸ interior_pos)
    (fun n ω ↦ rescale rev e R n (physicalFit rev e R n (estimate s f n ω)))
    (fun z ↦ finiteLimit rev R z.1) ?_ ?_ ?_ test
  · intro n
    have hm : AEMeasurable (estimate s f n) P := by
      have hm := (hf.joint.forall_aemeasurable n).fst
      by_cases hn : n = 0
      · subst n
        have he : estimate s f 0 = fun _ ↦ f 0 0 := by
          ext ω <;> unfold estimate <;> rw [Subsingleton.elim (OrderedArrivals.ordered s 0 ω) 0]
        rw [he]
        exact aemeasurable_const
      let undo (v : Statistic) : Statistic := (v.1,v.2.1,v.2.2/√(n : ℝ)+1)
      refine ((show Measurable undo by unfold undo; fun_prop).comp_aemeasurable hm).congr ?_
      filter_upwards with ω
      simp [undo,standardize,estimate,mul_div_cancel_left₀ _
        (show √(n : ℝ) ≠ 0 by positivity)]
    apply Measurable.comp_aemeasurable
      (g := fun v ↦ rescale rev e R n (physicalFit rev e R n v)) _ hm
    cases rev <;> simp only [rescale,physicalFit,signed,Bool.false_eq_true,ite_false,ite_true,
      shiftLog] <;> fun_prop
  · apply Measurable.aemeasurable
    have := winner_measurable
    cases rev <;> simp only [finiteLimit,scaled,orient,Bool.false_eq_true,ite_false,ite_true,
      shiftLog] <;> fun_prop
  · have hp : MeasurePreserving Prod.fst edgeMeasure stdExpSpace := measurePreserving_fst
    filter_upwards [hp.quasiMeasurePreserving.ae arrival_ae] with z hz hfin n ω hn _ hv
    obtain ⟨hu,hk⟩ := finite_widths hz hfin
    apply (scaled_limit rev R (v := fun i ↦ estimate s f (n i) (ω i)) hu hk hn hv.fst_nhds).congr'
    filter_upwards [hn.eventually (eventually_gt_atTop 0)] with i hi
    exact (rescale_recover rev e hR hi _).symm

end
end Asymptotics.GB2Edge
end
