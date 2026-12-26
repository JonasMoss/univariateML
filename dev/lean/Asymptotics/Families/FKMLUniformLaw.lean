module

public import Asymptotics.Families.FKMLUniformJoint
import all Asymptotics.Families.FKMLUniformChoice
import all Asymptotics.Families.FKMLUniformSelection
import all Asymptotics.Families.FKMLUniformSingle
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Joint pointwise limit for the centered uniform FKML fit

## Deviations
The center is held at truth. Scale and both shapes are free. The fit
must be measurable and almost surely eventually globally maximizing.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory ProbabilityTheory Filter Topology
open Asymptotics.FKMLFractional Asymptotics.Threshold
namespace Asymptotics.FKMLGlobal.Uniform
open TukeyLambdaRegular

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {m S : ℝ} (y : IIDSample P (Strong.law (param m S)))


omit [IsProbabilityMeasure P] in
private theorem joint_meas (q : ℕ → Ω → Chart) (hm : ∀ n, Measurable (q n)) (n : ℕ) :
    AEMeasurable (jointReport y q n) P := by
  have hl := report_meas y false q hm n
  have hr := report_meas y true q hm n
  unfold jointReport endpoints localScale shape
  refine AEMeasurable.prodMk (.prodMk ?_ (.prodMk hl.snd.fst hr.snd.fst))
    (.prodMk ?_ hl.snd.snd.snd)
  all_goals try simp only [Bool.false_eq_true, ite_false, ite_true]
  all_goals fun_prop

/-- Joint law for any measurable sequence of eventual global maximizers. -/
theorem joint_law (hs : 0 < S) (q : ℕ → Ω → Chart) (hm : ∀ n, Measurable (q n))
    (hf : ∀ᵐ w ∂P, ∀ᶠ n in atTop, maxFit y m (q n w) n w) :
    let := source_prob hs
    TendstoInDistribution (jointReport y q) atTop (jointTarget S) (fun _ ↦ P) (source S) := by
  let := source_prob hs
  have hx := inputs_limit y hs
  have hc : Continuous (jointTarget S) := by unfold jointTarget; fun_prop
  have hy := joint_meas y q hm
  refine limit_of_sub_tendstoInMeasure (hx.continuous_comp hc) hy ?_
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  simp only [sub_zero, Function.comp_apply]
  let D := fun n w ↦ ‖jointReport y q n w - jointTarget S (inputs y n w)‖
  have hd (n) : AEMeasurable (D n) P :=
    ((hy n).sub (hc.measurable.comp_aemeasurable (hx.forall_aemeasurable n))).norm
  let A := fun n ↦ {w | ε ≤ (hd n).mk (D n) w}
  have ha (n) : MeasurableSet (A n) := measurableSet_le measurable_const (hd n).measurable_mk
  let g := fun z : Data ↦ -max 0 (min (min z.1.1 z.1.2) |z.2|)
  have hg (z) : g z ≠ 0 ↔ 0 < z.1.1 ∧ 0 < z.1.2 ∧ z.2 ≠ 0 := by
    simp [g, and_assoc]
  have hnull : ∀ᵐ z ∂source S, g z ≠ 0 := by
    filter_upwards [good_limit hs] with z hz
    exact (hg z).mpr ⟨hz.1, hz.2.1, hz.2.2.2⟩
  have hneg (z) : ¬ 0 < g z := not_lt.mpr (neg_nonpos.mpr (le_max_left _ _))
  have ht : Tendsto (fun n ↦ P (A n)) atTop (𝓝 (source S {z | 0 < g z})) := by
    refine transfer y hs A ha g (by unfold g; fun_prop) hnull ?_
    filter_upwards [joint_path y hs q hf, ae_all_iff.mpr (fun n ↦ (hd n).ae_eq_mk)]
      with w hw hmk N hn z hz h0
    obtain ⟨hl, hr, hz'⟩ := (hg z).mp h0
    have hD : Tendsto (fun j ↦ D (N j) w) atTop (𝓝 0) := by
      simpa only [sub_self, norm_zero] using!
        ((hw N hn z hz hl hr hz').sub ((hc.tendsto _).comp hz)).norm
    filter_upwards [hD.eventually (gt_mem_nhds hε)] with j hj
    exact iff_of_false (not_le.mpr (show (hd (N j)).mk _ w < ε by rw [← hmk];exact hj)) (hneg z)
  simp only [hneg, ofPred_false, measure_empty] at ht
  refine ht.congr fun n ↦ measure_congr ?_
  filter_upwards [(hd n).ae_eq_mk] with w hw
  exact (show ε ≤ (hd n).mk _ w ↔ ε ≤ D n w by rw [hw])

theorem exists_joint_mle (hs : 0 < S) :
    let := source_prob hs
    ∃ q : EstimatorSequence Ω Chart,
      (∀ᵐ w ∂P, (∀ n ≥ 3, maxFit y m (q.estimate n w) n w) ∧
        Tendsto (fun n ↦ q.estimate n w) atTop (𝓝 (param m S))) ∧
      TendstoInDistribution (jointReport y q.estimate) atTop (jointTarget S)
        (fun _ ↦ P) (source S) := by
  obtain ⟨q, hq, _⟩ := exists_centered_mle y hs (fun _ ↦ true)
  refine ⟨q, hq, joint_law y hs q.estimate q.measurable_estimate ?_⟩
  filter_upwards [hq] with w hw
  exact (eventually_ge_atTop 3).mono fun n hn ↦ hw.1 n hn

end Asymptotics.FKMLGlobal.Uniform
