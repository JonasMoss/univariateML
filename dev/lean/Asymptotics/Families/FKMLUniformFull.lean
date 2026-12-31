module

public import Asymptotics.Families.FKMLUniformPhysical
public import Asymptotics.Families.FKMLUniformGradientSample
public import Asymptotics.Families.FKMLUniformPoleFit
import all Asymptotics.Families.FKMLUniformTransfer
import all Asymptotics.Families.FKMLUniformSingle
import Asymptotics.Basic.ClosedGraphTransfer
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Full uniform-truth FKML MLE law with location and scale free

## Deviations
Pointwise at uniform truth with arbitrary shape holds at truth. All distances
use physical units. No uniqueness assumption or prescribed tie rule.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory ProbabilityTheory Filter Topology
open Asymptotics.Threshold Asymptotics.FKMLFractional
namespace Asymptotics.FKMLGlobal.Uniform.Cone

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {m S : ℝ} (y : IIDSample P (Strong.law (param m S))) (f : Bool → Bool) (q : ℕ → Ω → Chart)

def clearance (n : ℕ) (w : Ω) : Pair :=
  fun j ↦ √(n : ℝ) * (n : ℝ) * Pole.slack y j n w (q n w)

omit [IsProbabilityMeasure P] in
private theorem clearance_meas (hm : ∀ n, Measurable (q n)) (n : ℕ) :
    AEMeasurable (clearance y q n) P := by
  have hmax : AEMeasurable (sampleMax y n) P :=
    (aemeasurable_sampleMin (reflectedSample y) n).neg
  have hmin := aemeasurable_sampleMin y n
  apply aemeasurable_pi_iff.mpr
  intro b
  cases b <;> simp only [clearance, Pole.slack, reach, shape, Uniform.radius,
    Bool.false_eq_true, ite_false, ite_true] <;> fun_prop

def statistics (n : ℕ) (w : Ω) :=
  (inputs y n w, fitReport y q n w, errors m S n (q n w), truthGain y q n w, clearance y q n w)

def target (S : ℝ) (f : Bool → Bool) (z : Data) :=
  let v := solution f (pair z.2)
  (z, project f z, errorTarget S v, truthLimit S f z, S • v)

private theorem target_cont : Continuous (target S f) := by
  have hp := project_continuous f
  have hv := continuous_solution f
  have hx := pair_continuous
  unfold target errorTarget truthLimit
  fun_prop

private theorem stat_meas (hs : 0 < S) (hm : ∀ n, Measurable (q n)) (n : ℕ) :
    AEMeasurable (statistics y q n) P := by
  let := source_prob hs
  have h := (report_meas y false q hm n).snd.snd.snd
  exact ((inputs_limit y hs).forall_aemeasurable n).prodMk
    ((fit_meas y q hm n).prodMk ((errors_meas q hm n).aemeasurable.prodMk
      (h.prodMk (clearance_meas y q hm n))))

private theorem joint (hs : 0 < S) (hm : ∀ n, Measurable (q n)) (hf : GlobalFit y f q) :
    let := source_prob hs
    TendstoInDistribution
      (fun n w ↦ (statistics y q n w, signed f (inputs y n w) (fitReport y q n w) n))
      atTop (fun z ↦ (target S f z, margin f z)) (fun _ ↦ P) (source S) := by
  let := source_prob hs
  refine transfer y hs ((target_cont f).prodMk (margin_continuous f)) ?_ ?_
  · intro n
    exact (stat_meas y q hs hm n).prodMk ((signed_meas f n).comp_aemeasurable
      (((inputs_limit y hs).forall_aemeasurable n).prodMk (fit_meas y q hm n)))
  have h := fit_sandwich y hs f q hf
  filter_upwards [report_paths y f _ hs h, original_path y f q hs hf, truth_path y f q hs hf,
    Pole.clearance_path y hs f q hf,
    signed_path y f _ hs h (Secant.derivative_bound y hs f q hf)]
    with w hw ho ht hc hd N hn z hz
  have he : Tendsto (fun j ↦ clearance y q (N j) w) atTop
      (𝓝 (S • solution f (pair z.2))) := tendsto_pi_nhds.mpr (hc N hn z hz)
  exact (hz.prodMk_nhds ((hw N hn z hz).1.prodMk_nhds ((ho N hn z hz).prodMk_nhds
    ((ht N hn z hz).prodMk_nhds he)))).prodMk_nhds (hd N hn z hz)

def flags (p : Chart) : Pair := fun j ↦ if shape j p = 1 then 1 else 0

def flagsLimit (f : Bool → Bool) (z : Data) : Pair :=
  fun j ↦ if solution f (pair z.2) j = 0 then 1 else 0

omit [IsProbabilityMeasure P] in
private theorem flag_path {z : Data} {n : ℕ → ℕ} {w : ℕ → Ω}
    (hn : Tendsto n atTop atTop) (hz : ∀ j, margin f z j ≠ 0)
    (h : Tendsto (fun k ↦ signed f (inputs y (n k) (w k))
      (fitReport y q (n k) (w k)) (n k)) atTop (𝓝 (margin f z))) :
    Tendsto (fun k ↦ flags (q (n k) (w k))) atTop (𝓝 (flagsLimit f z)) := by
  apply tendsto_pi_nhds.mpr
  intro j
  have ht := tendsto_pi_nhds.mp h j
  refine tendsto_const_nhds.congr' ?_
  rcases lt_or_gt_of_ne (hz j) with h0|h0
  · filter_upwards [hn.eventually (eventually_gt_atTop 0), ht.eventually (gt_mem_nhds h0)]
      with k hk ht'
    have he : shape j (q (n k) (w k)) = 1 := by
      rw [← fit_shape_zero y hk]
      by_contra hne
      rw [signed, ite_eq_right hne] at ht'
      exact ht'.not_ge (by positivity)
    simp [flags, flagsLimit, he, (margin_spec f z j).mpr h0.le]
  filter_upwards [hn.eventually (eventually_gt_atTop 0), ht.eventually (lt_mem_nhds h0)]
    with k hk ht'
  have he : shape j (q (n k) (w k)) ≠ 1 := by
    intro he
    rw [signed, ite_eq_left ((fit_shape_zero y hk q (w k) j).mpr he)] at ht'
    exact ht'.not_ge (neg_nonpos.mpr (by positivity))
  simp [flags, flagsLimit, he, mt (margin_spec f z j).mp h0.not_ge]

/-- Joint law for every measurable choice of eventual global maximizers.
In order, the coordinates are the input spacings and scores, the fitted
endpoint movements, reciprocal deficits and twice the gain over the span,
the original parameter errors, twice the gain over truth, the fine
clearances and the two indicators of exact shape one. -/
theorem full_limit (hs : 0 < S) (hm : ∀ n, Measurable (q n)) (hf : GlobalFit y f q) :
    let := source_prob hs
    TendstoInDistribution (fun n w ↦ (statistics y q n w, flags (q n w))) atTop
      (fun z ↦ (target S f z, flagsLimit f z)) (fun _ ↦ P) (source S) := by
  let := source_prob hs
  refine limit_of_successful_sequences (D := fun _ _ ↦ True) (joint y f q hs hm hf) ?_ ?_ ?_ ?_
  · intro n
    refine (stat_meas y q hs hm n).prodMk (Measurable.aemeasurable ?_)
    apply measurable_pi_iff.mpr
    intro b
    apply Measurable.ite _ measurable_const measurable_const
    apply measurableSet_eq_fun _ measurable_const
    cases b <;> simp only [shape, Bool.false_eq_true, ite_false, ite_true] <;> fun_prop
  · refine (target_cont f).measurable.aemeasurable.prodMk (Measurable.aemeasurable ?_)
    apply measurable_pi_iff.mpr
    intro b
    have := continuous_solution f
    have := pair_continuous
    apply Measurable.ite _ measurable_const measurable_const
    exact measurableSet_eq_fun (by fun_prop) measurable_const
  · simp
  filter_upwards [margin_null f hs] with z hz n w hn _ h
  exact h.fst_nhds.prodMk_nhds (flag_path y f q (w := w) hn hz h.snd_nhds)

/-- Nonvacuity with a single measurable, consistent selection for all sample sizes. -/
theorem exists_full_limit (hs : 0 < S) :
    let := source_prob hs
    ∃ Q : EstimatorSequence Ω Chart, (∀ᵐ w ∂P,
      (∀ n ≥ 3, Q.estimate n w ∈ freeDomain f ∧
        IsMaxOn (extendedTotal y logE n w) (freeDomain f) (Q.estimate n w)) ∧
      Tendsto (fun n ↦ Q.estimate n w) atTop (𝓝 (param m S))) ∧
      TendstoInDistribution (fun n w ↦ (statistics y Q.estimate n w, flags (Q.estimate n w)))
        atTop (fun z ↦ (target S f z, flagsLimit f z)) (fun _ ↦ P) (source S) := by
  obtain ⟨Q, hq, _⟩ := exists_fit_limit y hs f
  refine ⟨Q, hq, full_limit y f _ hs Q.measurable_estimate ?_⟩
  filter_upwards [hq] with w hw
  exact (eventually_ge_atTop 3).mono fun n hn ↦ hw.1 n hn

end Asymptotics.FKMLGlobal.Uniform.Cone
