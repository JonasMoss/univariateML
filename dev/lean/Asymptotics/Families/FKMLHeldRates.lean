module

public import Asymptotics.Families.FKMLHeldWilks
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Faster shape rates when both physical coordinates are known

## Deviations
Both shapes must be strictly fractional.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLJoint Asymptotics.Face
open Asymptotics.FKMLGlobal Asymptotics.Endpoint
open Asymptotics.FKMLProfile
namespace Asymptotics.FKMLHeld

variable {t r : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {Q : ℕ → Ω → Chart}

theorem joint_rates (s : IIDSample P unitLaw) (ht : t ∈ Frac) (hr : r ∈ Frac)
    (hm : ∀ n, AEMeasurable (Q n) P) (h : Held s t r (both t) Q) :
    TendstoInDistribution (fun (n : ℕ) w ↦ ((n:ℝ)^t * ((Q n w).2.1-t), (n:ℝ)^r * ((Q n w).2.2-r)))
      atTop (fun z : Experiment ↦
        (-t * poissonRoot (1/t) z.1, -r * poissonRoot (1/r) z.2.1))
      (fun _ ↦ P) (experimentLaw t r) := by
  have hc : Continuous (fun x : Pair × V ↦ (-t * x.1.1, -r * x.1.2)) := by fun_prop
  have hl := (restricted_joint (k := .joint) s ht hr hm h).continuous_comp hc
  refine limit_of_sub_tendstoInMeasure hl (fun n ↦
    (((hm n).snd.fst.sub_const t).const_mul _).prodMk
      (((hm n).snd.snd.sub_const r).const_mul _)) ?_
  have ht0 : 0 < t := by linarith [ht.1]
  have hr0 : 0 < r := by linarith [hr.1]
  have hlim := chart_limit s ht hr (both_mem t r) h
  obtain ⟨hf,hg⟩ := comparisons s ht hr (both_mem t r) h (Hold.joint.stable t)
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  simp only [sub_zero]
  suffices hh : ∀ᶠ i in highProbability P,
      ‖((i.1:ℝ)^t * ((Q i.1 i.2).2.1-t), (i.1:ℝ)^r * ((Q i.1 i.2).2.2-r)) -
        (-t * (report t r Q i.1 i.2).1, -r * (report t r Q i.1 i.2).2)‖ < ε by
    simpa only [Function.comp_apply,not_lt] using highProbability_iff.mp hh
  apply highProbability_of_bounded (report_tight s ht hr hm hf hg)
  intro R hR
  filter_upwards [h,hlim.eventually (localSet_mem ht hr),
    hlim.snd_nhds.eventually (Metric.ball_mem_nhds _ (div_pos hε hR))] with i hi hq hd hb
  let q := Q i.1 i.2
  have ha : 0 < q.2.1 := hq.1.1
  have hb' : 0 < q.2.2 := hq.2.1.1
  have hμ : q.1.1 = 1 := hi.1.2.1
  have hσ : q.1.2 = t := hi.1.2.2
  have hsmall : ‖q.2 - (t,r)‖ < ε / R := by
    rw [dist_eq_norm] at hd
    exact hd
  rw [Prod.norm_def,max_lt_iff] at hsmall ⊢
  rw [Prod.norm_def,max_le_iff] at hb
  have step {a b : ℝ} (hd : ‖a‖ < ε / R) (hw : ‖b‖ ≤ R) : ‖-(a*b)‖ < ε := by
    rw [norm_neg,norm_mul]
    exact (mul_le_mul_of_nonneg_left hw (norm_nonneg _)).trans_lt ((lt_div_iff₀ hR).mp hd)
  constructor
  · convert step hsmall.1 hb.1 using 2
    simp only [report,scaledReport,toChart,Prod.fst_sub,← show q = Q i.1 i.2 from rfl,hμ,hσ]
    field_simp
    ring
  · convert step hsmall.2 hb.2 using 2
    simp only [report,scaledReport,toChart,Prod.snd_sub,← show q = Q i.1 i.2 from rfl,hμ,hσ]
    field_simp
    ring

end Asymptotics.FKMLHeld
