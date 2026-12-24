module

public import Asymptotics.Families.FKMLLinkedFast
public import Asymptotics.Families.FKMLCrossFit
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Fractional FKML with only location or scale free

Report both endpoint shifts at the faster rate. Their limiting
coordinates are proportional to the same Poisson root.

## Deviations
The two shapes are held at distinct fractional values.
-/

@[expose] public section
noncomputable section
open Set MeasureTheory ProbabilityTheory Filter Topology
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.Face
open Asymptotics.Edge Asymptotics.Endpoint Asymptotics.FKMLJoint
open Asymptotics.FKMLHeld Asymptotics.FKMLCross
namespace Asymptotics.FKMLLinked

variable {t r : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {Q : ℕ → Ω → Chart} {loc : Bool}

def common (t r : ℝ) (Q : ℕ → Ω → Chart) (n : ℕ) (w : Ω) : Pair :=
  (n:ℝ) ^ max t r • (toChart t r (Q n w)).1

def coupled (c : ℝ) (left : Bool) (x : Pair) : Pair :=
  if left then (x.1,c*x.1) else (c⁻¹*x.2,x.2)

theorem endpoints (s : IIDSample P unitLaw) (ht : t ∈ Frac) (hr : r ∈ Frac) (hne : t ≠ r)
    (hm : ∀ n, AEMeasurable (Q n) P) (h : Held s t r (restricted loc t r) Q) :
    TendstoInDistribution (common t r Q) atTop
      (fun z : Experiment ↦ coupled (ratio loc t r) (decide (r < t))
        (poissonRoot (1/t) z.1,poissonRoot (1/r) z.2.1))
      (fun _ ↦ P) (experimentLaw t r) := by
  let c := ratio loc t r
  let a := decide (r < t)
  let Y := fun n w ↦ (keep a (report t r Q n w).1,keep (!a) (report t r Q n w).2)
  have hf : SideFit a t r (orientedLeft s) (fun n w ↦ (Y n w).1) ∧
      SideFit (!a) r t (orientedRight s) (fun n w ↦ (Y n w).2) := by
    rcases lt_or_gt_of_ne hne with hl | hl
    · simp only [a,Y,keep,decide_eq_false hl.not_gt,Bool.not_false,Bool.false_eq_true,
        ite_false,ite_true,SideFit]
      exact ⟨Eventually.of_forall fun _ ↦ trivial,fast_right s ht hr hl h⟩
    · simp only [a,Y,keep,decide_eq_true hl,Bool.not_true,Bool.false_eq_true,
        ite_false,ite_true,SideFit]
      exact ⟨fast_left s ht hr hl h,Eventually.of_forall fun _ ↦ trivial⟩
  have hp := optimized_joint s ht hr (finite_law s ht hr)
  have hc : Continuous (fun x : Pair × Pair × V ↦
      (keep a x.1.1,keep (!a) x.2.1.1)) := by
    unfold keep
    split_ifs <;> fun_prop
  have hy (n : ℕ) : AEMeasurable (Y n) P := by
    have hq := (measurable_toChart t r).comp_aemeasurable (hm n)
    unfold Y keep report scaledReport
    split_ifs <;> apply AEMeasurable.prodMk <;>
      first | exact aemeasurable_const | exact hq.fst.fst.const_mul _ | exact hq.fst.snd.const_mul _
  have hl := limit_of_sub_tendstoInMeasure (hp.continuous_comp hc) hy
    (partial_close s ht hr (Y := Y) hf)
  have hcouple : Continuous (coupled c a) := by unfold coupled; split_ifs <;> fun_prop
  have hd := hl.continuous_comp hcouple
  have ht0 : 0 < t := by linarith [ht.1]
  have hr0 : 0 < r := by linarith [hr.1]
  have hd' : TendstoInDistribution (fun n w ↦ coupled c a (Y n w)) atTop
      (fun z : Experiment ↦ coupled c a (poissonRoot (1/t) z.1,poissonRoot (1/r) z.2.1))
      (fun _ ↦ P) (experimentLaw t r) := by
    refine hd.congr (fun _ ↦ ae_of_all _ fun _ ↦ rfl) (ae_of_all _ fun z ↦ ?_)
    cases a <;> simp [Function.comp_def, keep, coupled, peak]
  refine limit_of_sub_tendstoInMeasure hd' (fun n ↦
    ((measurable_toChart t r).comp_aemeasurable (hm n)).fst.const_smul ((n:ℝ)^max t r)) ?_
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  suffices he : ∀ᶠ i in highProbability P,
      ‖common t r Q i.1 i.2 - coupled c a (Y i.1 i.2)‖ < ε by
    simpa only [not_lt,sub_zero] using highProbability_iff.mp he
  filter_upwards [h] with i hi
  have hs := shift_eq ht0 hr0 hi.1.2
  have hn := ratio_ne ht hr loc
  suffices hh : common t r Q i.1 i.2 = coupled c a (Y i.1 i.2) by
    rwa [hh,sub_self,norm_zero]
  rcases lt_or_gt_of_ne hne with hl' | hl'
  · ext <;> simp [common,coupled,c,a,Y,keep,hl'.not_gt,report,scaledReport,
      max_eq_right hl'.le,hs]; field_simp
  · ext <;> simp [common,coupled,c,a,Y,keep,hl',report,scaledReport,
      max_eq_left hl'.le,hs]; ring

end Asymptotics.FKMLLinked
