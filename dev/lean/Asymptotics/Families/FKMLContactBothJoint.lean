module

public import Asymptotics.Families.FKMLContactHeldShape
public import Asymptotics.Families.FKMLContactGapBothRight
public import Asymptotics.Families.FKMLContactFreeFullClose
public import Asymptotics.Families.FKMLContactLeftBothCritical
import Mathlib.Tactic

set_option linter.style.header false

/-! # Joint endpoint and projected shape limits at a single FKML contact, issue #142 -/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.Threshold
open Asymptotics.FKMLJoint (Pair score)
namespace Asymptotics.FKMLContact

def shapeProjection (f : Free) (t : ℝ) : Pair → Pair :=
  if f.loc && f.scale then Both.projectShape t else heldProjection f.loc t

theorem shapeProjection_cont (f : Free) (t : ℝ) : Continuous (shapeProjection f t) := by
  unfold shapeProjection
  split
  · exact Both.projectShape_continuous t
  exact heldProjection_cont _ _

def bothProjection (f : Free) (t : ℝ) (z : ℝ × ℝ × Pair) :=
  (z.1,z.2.1,shapeProjection f t z.2.2)

variable {Ω Ω' : Type*} [MeasurableSpace Ω] [MeasurableSpace Ω']
  {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure Ω'} [IsProbabilityMeasure ν]
  (s : IIDSample P unitLaw) {t : ℝ} {Q : ℕ → Ω → Chart} {F : Ω' → ℝ × ℝ × Pair} {f : Free}

def ShapesApprox (t : ℝ) (f : Free) (Q : ℕ → Ω → Chart) :=
  Tendsto (fun i ↦ (√(i.1:ℝ)*(spanShape s t Q i.1 i.2-1),√(i.1:ℝ)*((Q i.1 i.2).2.2-t)) -
    shapeProjection f t (normalizedScore s (score 1 t) i.1 i.2)) (highProbability P) (𝓝 0)

theorem both_shapes_tight (ht : t ∈ Ico (1/2:ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (ha : ShapesApprox s t f Q) :
    BoundedInProbability P (fun n w ↦ (√(n:ℝ)*(spanShape s t Q n w-1),√(n:ℝ)*((Q n w).2.2-t))) := by
  have hc := (both_clt s ht).continuous_comp (show Continuous
    (fun v : FKMLJoint.V ↦ shapeProjection f t (v 0,v 1)) from
      (shapeProjection_cont _ _).comp (by fun_prop :
        Continuous (fun v : FKMLJoint.V ↦ (v 0,v 1))))
  refine boundedInProbability_of_limit (limit_of_sub_tendstoInMeasure hc (fun n ↦ ?_) ?_)
  · have hq := hm n
    have hmin := aemeasurable_sampleMin (leftGaps s 1 t) n
    unfold spanShape slice trial
    simp only
    fun_prop
  rw [tendstoInMeasure_iff_dist]
  intro ε hε
  unfold ShapesApprox at ha
  simp_rw [both_raw_eq] at ha
  simpa only [Function.comp_apply,not_lt] using!
    highProbability_iff.mp (Metric.tendsto_nhds.mp ha ε hε)

theorem both_joint (ht : t ∈ Ico (1/2:ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t f Q) (hfast : f.fast = true) (hslow : f.slow = true)
    (hfree : f.loc = true ∨ f.scale = true) {Z : ℕ → Ω → ℝ}
    (hj : TendstoInDistribution (fun n w ↦ (spacing s t n w,Z n w,normalizedScore s (score 1 t) n w))
      atTop F (fun _ ↦ P) ν)
    (hshift : Tendsto (fun i ↦ profileRate t i.1*bothShift t (Q i.1 i.2)-Z i.1 i.2)
      (highProbability P) (𝓝 0))
    (ha : ShapesApprox s t f Q) :
    TendstoInDistribution (bothStat t Q) atTop (bothReport t ∘ bothProjection f t ∘ F)
      (fun _ ↦ P) ν := by
  apply both_transfer s ht hm h hfast hslow hfree
  have hc := hj.continuous_comp (show Continuous (bothProjection f t) by
    unfold bothProjection
    have := shapeProjection_cont f t
    fun_prop)
  refine limit_of_sub_tendstoInMeasure hc (fun n ↦ ?_) ?_
  · have hq := hm n
    have hmin := aemeasurable_sampleMin (leftGaps s 1 t) n
    unfold spacing spanShape bothShift slice trial
    simp only
    fun_prop
  unfold ShapesApprox at ha
  have h0 := (tendsto_const_nhds (x:=(0:ℝ))).prodMk_nhds (hshift.prodMk_nhds ha)
  rw [tendstoInMeasure_iff_dist]
  intro ε hε
  simpa only [Function.comp_apply,bothProjection,Prod.mk_sub_mk,sub_self,not_lt] using!
    highProbability_iff.mp (Metric.tendsto_nhds.mp h0 ε hε)

end Asymptotics.FKMLContact
