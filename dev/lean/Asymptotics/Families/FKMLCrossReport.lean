module

public import Asymptotics.Families.FKMLCrossDef
import all Asymptotics.Families.FKMLJointReportGain
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Endpoint reports when some endpoints are fixed

Fill inactive coordinates with their exact sample roots to apply the
two-dimensional quadrant comparison. Subtracting the corresponding
root cancels each filled coordinate in the approximation error.

## Deviations
The moving endpoints require the aggregate score comparisons.
Each inactive endpoint has to be zero with probability tending to one.
-/

@[expose] public section
noncomputable section
open Set MeasureTheory ProbabilityTheory Filter Topology Asymptotics.Face
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLJoint
open Asymptotics.FKMLHeld Asymptotics.Edge Asymptotics.Endpoint
namespace Asymptotics.FKMLCross

variable {t r : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {Q : ℕ → Ω → Chart} {a b : Bool}

private def fill (a : Bool) (x y : ℝ) := if a then x else y

private theorem fill_accurate (ht : t ∈ Frac) (hr : r ∈ Frac)
    (s : IIDSample P unitLaw) (y : IIDSample P (gapLaw t r))
    (hy : ∀ j w, y.obs j w = gap t r (s.obs j w))
    {Y : ℕ → Ω → ℝ} (hf : SideFit a t r s Y) {ε : ℝ} (hε : 0 < ε) :
    ∀ᶠ i in highProbability P, Accurate y i.1 i.2 (fill a (Y i.1 i.2)
      (poleFit ⟨by linarith [ht.1], ht.2⟩ ⟨by linarith [hr.1], hr.2.le⟩ y i.1 i.2)) ε := by
  cases a
  · filter_upwards [highProbability_atTop P (eventually_gt_atTop 0)] with i hi
    obtain ⟨h₁,h₂⟩ := poleFit_spec ⟨by linarith [ht.1], ht.2⟩
      ⟨by linarith [hr.1], hr.2.le⟩ y hi i.2
    exact ⟨h₁, (congrArg abs h₂).trans_lt (by rwa [abs_zero])⟩
  · exact FKMLHeld.residual ht hr s y hy hf hε

omit [IsProbabilityMeasure P] in
private theorem fill_error {s : IIDSample P unitLaw} {Y : ℕ → Ω → ℝ}
    (hf : SideFit a t r s Y) (Z : ℕ → Ω → ℝ) :
    ∀ᶠ i in highProbability P, fill a (Y i.1 i.2) (Z i.1 i.2) - Z i.1 i.2 =
      Y i.1 i.2 - keep a (Z i.1 i.2) := by
  cases a
  · have hz : ∀ᶠ i in highProbability P, Y i.1 i.2 = 0 := hf
    filter_upwards [hz] with i hi
    simp [fill,keep,hi]
  · exact Eventually.of_forall fun _ ↦ rfl

theorem partial_close (s : IIDSample P unitLaw) (ht : t ∈ Frac) (hr : r ∈ Frac)
    {Y : ℕ → Ω → Pair} {a b : Bool}
    (hf : SideFit a t r (orientedLeft s) (fun n w ↦ (Y n w).1) ∧
      SideFit b r t (orientedRight s) (fun n w ↦ (Y n w).2)) :
    TendstoInMeasure P (fun n w ↦ Y n w -
      (keep a (roots s ht hr n w).1, keep b (roots s ht hr n w).2)) atTop (fun _ ↦ 0) := by
  let X := fun n w ↦ (fill a (Y n w).1 (roots s ht hr n w).1,
    fill b (Y n w).2 (roots s ht hr n w).2)
  suffices h : TendstoInMeasure P (fun n w ↦ X n w - roots s ht hr n w) atTop (fun _ ↦ 0) by
    rw [tendstoInMeasure_iff_norm] at h ⊢
    intro ε hε
    have he : ∀ᶠ i in highProbability P, ‖X i.1 i.2 - roots s ht hr i.1 i.2‖ < ε := by
      simpa only [highProbability_iff,not_lt,sub_zero] using h ε hε
    suffices hh : ∀ᶠ i in highProbability P,
        ‖Y i.1 i.2 -
          (keep a (roots s ht hr i.1 i.2).1, keep b (roots s ht hr i.1 i.2).2)‖ < ε by
      simpa only [not_lt,sub_zero] using highProbability_iff.mp hh
    filter_upwards [he, fill_error hf.1 (fun n w ↦ (roots s ht hr n w).1),
      fill_error hf.2 (fun n w ↦ (roots s ht hr n w).2)] with i hi hl hu
    exact (show X i.1 i.2 - roots s ht hr i.1 i.2 = Y i.1 i.2 -
      (keep a (roots s ht hr i.1 i.2).1, keep b (roots s ht hr i.1 i.2).2)
      from Prod.ext hl hu) ▸ hi
  apply close_of_tests (roots_bound s ht hr)
  intro u v
  have hd := pair_disagreement s ht hr X (by
    intro ε hε
    have l := fill_accurate ht hr (orientedLeft s) (leftGaps s t r) (fun _ _ ↦ rfl) hf.1 hε
    have a := fill_accurate hr ht (orientedRight s) (rightGaps s t r) (fun _ _ ↦ rfl) hf.2 hε
    simpa only [X,roots,Measure.real,Function.comp_def,ENNReal.toReal_zero] using
      (ENNReal.tendsto_toReal ENNReal.zero_ne_top).comp (highProbability_iff.mp (l.and a))) u v
  have he := (ENNReal.tendsto_ofReal hd)
  simp only [Measure.real, ENNReal.ofReal_toReal (measure_ne_top _ _), ENNReal.ofReal_zero] at he
  rw [highProbability_iff]
  refine he.congr' ?_
  filter_upwards [eventually_gt_atTop 0] with n hn
  rw [← poleFit_tail ⟨by linarith [ht.1],ht.2⟩ ⟨by linarith [hr.1],hr.2.le⟩ _ hn,
    ← poleFit_tail ⟨by linarith [hr.1],hr.2⟩ ⟨by linarith [ht.1],ht.2.le⟩ _ hn]
  congr 1
  ext w
  simp only [mem_union,Set.mem_sdiff,mem_inter_iff,mem_preimage,mem_prod,mem_Ioi,mem_ofPred,roots]
  tauto

theorem report_close (s : IIDSample P unitLaw) (ht : t ∈ Frac) (hr : r ∈ Frac)
    {Q : ℕ → Ω → Chart} {a b : Bool} (hf : Fits s t r Q a b) :
    TendstoInMeasure P (fun n w ↦ report t r Q n w -
      (keep a (roots s ht hr n w).1, keep b (roots s ht hr n w).2)) atTop (fun _ ↦ 0) :=
  partial_close s ht hr (Y := report t r Q) hf

theorem report_tight (s : IIDSample P unitLaw) (ht : t ∈ Frac) (hr : r ∈ Frac)
    {Q : ℕ → Ω → Chart} {a b : Bool} (hm : ∀ n, AEMeasurable (Q n) P)
    (hf : Fits s t r Q a b) : BoundedInProbability P (report t r Q) := by
  have hp := optimized_joint s ht hr (finite_law s ht hr)
  have hc : Continuous (fun x : Pair × Pair × V ↦ (keep a x.1.1,keep b x.2.1.1)) := by
    cases a <;> cases b <;> simp only [keep, Bool.false_eq_true, ite_false, ite_true] <;> fun_prop
  have hm' (n : ℕ) : AEMeasurable (report t r Q n) P := by
    have hz := (measurable_toChart t r).comp_aemeasurable (hm n)
    exact (aemeasurable_const.mul hz.fst.fst).prodMk (aemeasurable_const.mul hz.fst.snd)
  exact boundedInProbability_of_limit (limit_of_sub_tendstoInMeasure
    (hp.continuous_comp hc) hm' (report_close s ht hr hf))

end Asymptotics.FKMLCross
