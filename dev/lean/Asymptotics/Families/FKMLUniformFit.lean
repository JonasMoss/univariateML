module

public import Asymptotics.Families.FKMLUniformExpansion
public import Asymptotics.Families.FKMLUniformMoveFit
public import Asymptotics.Families.FKMLUniformTransfer
import all Asymptotics.Families.FKMLUniformSingle
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Joint global FKML MLE limit at uniform truth with location and scale free

## Deviations
The shape mask may fix either or both shapes at one. The endpoint movements
are inward and measured in physical units. The likelihood reference is the
uniform on the sample span. Exact face events require separate arguments.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory ProbabilityTheory Filter Topology
open Asymptotics.Threshold Asymptotics.FKMLFractional
namespace Asymptotics.FKMLGlobal.Uniform.Cone

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {m S : ℝ} (y : IIDSample P (Strong.law (param m S)))

def fitReport (q : ℕ → Ω → Chart) (n : ℕ) (w : Ω) : Report :=
  let p := q n w
  (((n : ℝ) * (Move.lo p - (m - S)), (n : ℝ) * (m + S - Move.hi p)), scaled n (deficit p),
    2 * relative y n w (safe p))

theorem fit_sandwich (hs : 0 < S) (f : Bool → Bool) (q : ℕ → Ω → Chart)
    (hf : ∀ᵐ w ∂P, ∀ᶠ n in atTop, q n w ∈ freeDomain f ∧
      IsMaxOn (extendedTotal y logE n w) (freeDomain f) (q n w)) :
    Sandwich y f (fitReport y q) := by
  have ht : param m S ∈ freeDomain f := by
    refine ⟨Uniform.mem m hs, ⟨trivial, trivial⟩, ?_, ?_⟩ <;>
      unfold mask <;> split <;> simp [allowed, param]
  filter_upwards [hf, Strong.consistent ht.1 y, regular_sample y false hs,
    Move.edge_moments y hs, fixed_trial y hs, path_error y hs] with
    w hw hcons hx hm htrial herror N hN z hz
  have hn := hN.tendsto_atTop
  let Q := fun j ↦ q (N j) w
  have hq : Tendsto Q atTop (𝓝 (param m S)) := (hcons (fun n ↦ q n w) (fun _ ↦ 0)
    tendsto_const_nhds (by
      filter_upwards [hw] with n h
      exact ⟨h.1.1, by simpa using isMaxOn_iff.mp h.2 _ ht⟩)).comp hn
  have hl : Tendsto (fun j ↦ (Q j).2.1) atTop (𝓝 1) := hq.snd_nhds.fst_nhds
  have hr : Tendsto (fun j ↦ (Q j).2.2) atTop (𝓝 1) := hq.snd_nhds.snd_nhds
  have hfit := hn.eventually hw
  have hd : ∀ᶠ j in atTop, deficit (Q j) ∈ feasible f := by
    filter_upwards [hfit, hl.eventually (lt_mem_nhds zero_lt_one),
      hr.eventually (lt_mem_nhds zero_lt_one)] with j hj h1 h2
    exact (recover hj.1 h1 h2).1
  have hd0 : Tendsto (fun j ↦ deficit (Q j) false + deficit (Q j) true) atTop (𝓝 0) := by
    simpa only [inv_one, sub_self, add_zero] using!
      ((hl.inv₀ one_ne_zero).sub_const 1).add ((hr.inv₀ one_ne_zero).sub_const 1)
  obtain ⟨M, hm⟩ := hm
  obtain ⟨C, hc, hv, hg⟩ := htrial N hn z hz f _ (mem f (pair z.2))
  obtain ⟨B, hb, hb'⟩ := Move.lower_path y hs hn hz.fst_nhds hx.1 (hm.comp hn) hc hv hg hfit
  obtain ⟨a, ha, ha'⟩ := herror N hn f (fun j ↦ deficit (Q j)) hd hd0
  obtain ⟨A, hA, hA'⟩ := Move.upper_path y hs hn hz.fst_nhds (pair_limit hz.snd_nhds)
    hx.1 (hm.comp hn) hq hfit hb hb' ha ha'
  refine ⟨A, B, hA, hb, ?_⟩
  filter_upwards [hA', hb', hfit] with j hj hk hu
  simp only [fitReport, safe, ite_eq_left hu.1.1,
    mul_div_cancel_left₀ _ (by norm_num : (2 : ℝ) ≠ 0)]
  exact ⟨hj.1, hj.2.1, hj.2.2.1, hk, hj.2.2.2⟩

omit [IsProbabilityMeasure P] in
theorem fit_meas (q : ℕ → Ω → Chart) (hm : ∀ n, Measurable (q n)) (n : ℕ) :
    AEMeasurable (fitReport y q n) P := by
  have hg := (report_meas y false q hm n).snd.snd.snd
  have hw : AEMeasurable (fun w ↦ widthGain S n (spanWidth y n w)) P := by
    have hmax : AEMeasurable (sampleMax y n) P :=
      (aemeasurable_sampleMin (reflectedSample y) n).neg
    exact (aemeasurable_const.sub (hmax.sub (aemeasurable_sampleMin y n)).log).const_mul _
  refine AEMeasurable.prodMk ?_ (.prodMk ?_ ?_)
  · simp only [Move.lo, Move.hi, reach, shape, Bool.false_eq_true, ite_false, ite_true]
    fun_prop
  · apply aemeasurable_pi_iff.mpr
    intro b
    cases b <;> simp only [scaled, deficit, shape, Pi.smul_apply, smul_eq_mul,
      Bool.false_eq_true, ite_false, ite_true] <;> fun_prop
  · exact (hg.sub (hw.const_mul 2)).congr (ae_of_all _ fun w ↦ by
      simp only [report, relative, mul_sub, Pi.sub_apply])

/-- Every measurable sequence of eventual global maximizers has the same joint limit. -/
theorem fit_limit (hs : 0 < S) (f : Bool → Bool) (q : ℕ → Ω → Chart)
    (hm : ∀ n, Measurable (q n))
    (hf : ∀ᵐ w ∂P, ∀ᶠ n in atTop, q n w ∈ freeDomain f ∧
      IsMaxOn (extendedTotal y logE n w) (freeDomain f) (q n w)) :
    let := source_prob hs
    TendstoInDistribution (fitReport y q) atTop (project f) (fun _ ↦ P) (source S) :=
  report_limit y f _ hs (fit_meas y q hm) (fit_sandwich y hs f q hf)

theorem exists_fit_limit (hs : 0 < S) (f : Bool → Bool) :
    let := source_prob hs
    ∃ q : EstimatorSequence Ω Chart, (∀ᵐ w ∂P,
      (∀ n ≥ 3, q.estimate n w ∈ freeDomain f ∧
        IsMaxOn (extendedTotal y logE n w) (freeDomain f) (q.estimate n w)) ∧
      Tendsto (fun n ↦ q.estimate n w) atTop (𝓝 (param m S))) ∧
      TendstoInDistribution (fitReport y q.estimate) atTop (project f) (fun _ ↦ P) (source S) := by
  obtain ⟨q, hq⟩ := exists_fit hs y f
  refine ⟨q, hq.mono fun _ hw ↦ ⟨hw.1, hw.2.1⟩,
    fit_limit y hs f _ q.measurable_estimate ?_⟩
  filter_upwards [hq] with w hw
  exact (eventually_ge_atTop 3).mono fun n hn ↦ hw.1 n hn

end Asymptotics.FKMLGlobal.Uniform.Cone
