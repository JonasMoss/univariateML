module

public import Asymptotics.Families.NIGIGHeldDecision
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Joint law at positive-rate IG truth with location held

The sample report retains the score, the estimator error in the
shape, rate and noise coordinates, twice the likelihood gain over
the refitted inverse Gaussian, and the exact finite-fit indicator.

## Deviations

The observations are positively oriented distances. The estimator
may be any almost everywhere measurable selection that wins with
probability tending to one. Neither uniqueness nor measurability
of the winning event is needed.
-/

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory
open UnivariateML.NIG2Escape
namespace Asymptotics.NIGIGHeld
open NIGContinuationIGLaw NIGContinuationIGScoreMoments
open NIGIGSelect (data data_measurable)
open NIGLevySelect (Finite measurable_finite)
open Face (highProbability highProbability_iff)

variable {h t : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

open Classical in
noncomputable def report (s : IIDSample P (law h t)) (f : ℕ → Ω → Param)
    (n : ℕ) (ω : Ω) :=
  (Z s n ω, error h t n (f n ω),
    2 * (gain h t (data s n ω) (f n ω) - gain h t (data s n ω) (refit (data s n ω))),
    if Finite true 0 (data s n ω) then (1 : ℝ) else 0)

theorem refit_measurable (n : ℕ) : Measurable (refit (n := n)) := by
  have hm := restrictedFit_measurable n
  exact hm.fst.prodMk (hm.snd.prodMk (measurable_const.prodMk measurable_const))

theorem error_continuous (h t : ℝ) (n : ℕ) : Continuous (error h t n) :=
  lower_continuous.comp ((NIGIGApprox.shift_continuous h t).const_smul (Real.sqrt n))

theorem report_aemeasurable [IsProbabilityMeasure P] (hh : 0 < h) (ht : 0 < t)
    (s : IIDSample P (law h t))
    {f : ℕ → Ω → Param} (hf : ∀ n, AEMeasurable (f n) P) (n : ℕ) :
    AEMeasurable (report s f n) P := by
  classical
  have hs : AEMeasurable (Z s n) P :=
    ((held_scoreMoments hh ht).clt s).forall_aemeasurable n
  have he := (error_continuous h t n).measurable.comp_aemeasurable (hf n)
  have hu := gain_aemeasurable h t s hf n
  have hr := gain_aemeasurable h t s (f := fun k ω ↦ refit (data s k ω))
    (fun k ↦ (refit_measurable k).comp_aemeasurable (data_measurable s k)) n
  have hm : Measurable (fun y : Fin n → ℝ ↦ if Finite true 0 y then (1 : ℝ) else 0) :=
    Measurable.ite (measurable_finite true 0 n) measurable_const measurable_const
  exact hs.prodMk (he.prodMk (((hu.sub hr).const_mul 2).prodMk
    (hm.comp_aemeasurable (data_measurable s n))))

private theorem Exact.report_close (hh : 0 < h) (ht : 0 < t) {s : IIDSample P (law h t)}
    {n : ℕ} {ω : Ω} {ε : ℝ} (he : 0 < ε) (hx : Exact s n ω (ε / 4))
    {f : ℕ → Ω → Param} (hw : Win (data s n ω) (f n ω)) :
    ‖report s f n ω - NIGNoiseDecision.report (heldInformation h t) 2 (Z s n ω)‖ < ε := by
  classical
  obtain ⟨hfin, _, _, hwinner, hbase⟩ := hx
  obtain ⟨hu, hg⟩ := hwinner _ hw
  have hgain := (NIGNoiseDecision.solution (held_scoreMoments hh ht).posDef 2
    (Z s n ω)).2.2.2.2.2
  change 2 * (loss3 h t (Z s n ω) (opt h t true (Z s n ω)) -
    loss3 h t (Z s n ω) (opt h t false (Z s n ω))) = _ at hgain
  simp only [report, NIGNoiseDecision.report, Prod.norm_def, Prod.fst_sub, Prod.snd_sub,
    sub_self, norm_zero, max_lt_iff]
  refine ⟨he, hu.trans (by linarith), ?_, ?_⟩
  · rw [Real.norm_eq_abs, abs_lt]
    constructor <;> linarith only [hgain, (abs_lt.mp hg).1, (abs_lt.mp hg).2,
      (abs_lt.mp hbase.2).1, (abs_lt.mp hbase.2).2]
  · unfold signal at hfin
    rw [if_congr hfin rfl rfl, sub_self, norm_zero]
    exact he

variable [IsProbabilityMeasure P]

theorem joint (hh : 0 < h) (ht : 0 < t) (s : IIDSample P (law h t))
    {f : ℕ → Ω → Param} (hf : ∀ n, AEMeasurable (f n) P)
    (hw : ∀ᶠ i in highProbability P, Win (data s i.1 i.2) (f i.1 i.2)) :
    TendstoInDistribution (report s f) atTop (NIGNoiseDecision.report (heldInformation h t) 2)
      (fun _ ↦ P) (multivariateGaussian 0 (heldInformation h t)) := by
  let B (n : ℕ) (ω : Ω) := NIGNoiseDecision.report (heldInformation h t) 2 (Z s n ω)
  have hB : TendstoInDistribution B atTop (NIGNoiseDecision.report (heldInformation h t) 2)
      (fun _ ↦ P) (multivariateGaussian 0 (heldInformation h t)) :=
    (NIGNoiseDecision.ig_held hh ht s).1
  have hm := report_aemeasurable hh ht s hf
  refine limit_of_sub_tendstoInMeasure hB hm ?_
  rw [tendstoInMeasure_iff_norm]
  intro ε he
  let bad (n : ℕ) := toMeasurable P {ω | ¬ Win (data s n ω) (f n ω)}
  have hbad : ∀ᶠ i in highProbability P, i.2 ∉ bad i.1 := by
    rw [highProbability_iff]
    simpa only [bad,not_not,ofPred_mem_eq,measure_toMeasurable]
      using highProbability_iff.mp hw
  let D (i : ℕ × Ω) := i.2 ∈ bad i.1 ∨ ‖report s f i.1 i.2 - B i.1 i.2‖ < ε
  have hd (n : ℕ) : NullMeasurableSet {ω | D (n, ω)} P :=
    (show MeasurableSet (bad n) from measurableSet_toMeasurable P _).nullMeasurableSet.union
      (nullMeasurableSet_lt ((hm n).sub (hB.forall_aemeasurable n)).norm
        (aemeasurable_const (b := ε)))
  have hD : ∀ᶠ i in highProbability P, D i := by
    apply of_exact hh ht s (ε := ε / 4) (by positivity) hd
    intro n ω hx
    by_cases hwin : Win (data s n ω) (f n ω)
    · exact Or.inr (hx.report_close hh ht he hwin)
    · exact Or.inl (subset_toMeasurable P _ hwin)
  have hclose : ∀ᶠ i in highProbability P, ‖report s f i.1 i.2 - B i.1 i.2‖ < ε := by
    filter_upwards [hD,hbad] with i hi hb
    exact hi.resolve_left hb
  simpa only [sub_zero, not_lt] using highProbability_iff.mp hclose

end Asymptotics.NIGIGHeld
