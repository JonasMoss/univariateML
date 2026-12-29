module

public import Asymptotics.Families.FKMLContactGapSpanTransfer
public import Asymptotics.Families.FKMLContactFreeSpanJoint
import Mathlib.Tactic

set_option linter.style.header false

/-! # Projecting the FKML contact shape in the joint span limit, issue #142 -/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.Threshold
namespace Asymptotics.FKMLContact

def spanProjection (t : ℝ) (z : ℝ × ℝ × ℝ) :=
  (z.1,z.2.1,min 0 (z.2.2/spanInfo t))

variable {Ω Ω' : Type*} [MeasurableSpace Ω] [MeasurableSpace Ω']
  {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure Ω'} [IsProbabilityMeasure ν]
  (s : IIDSample P unitLaw) {t : ℝ} {Q : ℕ → Ω → Chart} {F : Ω' → ℝ × ℝ × ℝ}

theorem span_joint (ht : t ∈ Ico (1/2:ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t spanMask Q) {Z : ℕ → Ω → ℝ}
    (hj : TendstoInDistribution (fun n w ↦ (spacing s t n w,Z n w,normalizedScore s (J t) n w))
      atTop F (fun _ ↦ P) ν)
    (hshift : Tendsto (fun i ↦ profileRate t i.1*shift t (Q i.1 i.2)-Z i.1 i.2)
      (highProbability P) (𝓝 0))
    (ha : Tendsto (fun i ↦ √(i.1:ℝ)*(spanShape s t Q i.1 i.2-1)-
      min 0 (normalizedScore s (J t) i.1 i.2/spanInfo t)) (highProbability P) (𝓝 0)) :
    TendstoInDistribution (spanStat t Q) atTop (spanReport t ∘ spanProjection t ∘ F)
      (fun _ ↦ P) ν := by
  apply span_transfer s ht hm h
  have hc := hj.continuous_comp (show Continuous (spanProjection t) by
    unfold spanProjection
    fun_prop)
  refine limit_of_sub_tendstoInMeasure hc (fun n ↦ ?_) ?_
  · have hq := hm n
    have hmin := aemeasurable_sampleMin (leftGaps s 1 t) n
    unfold spacing spanShape shift slice trial
    simp only
    fun_prop
  have h0 := (tendsto_const_nhds (x:=(0:ℝ))).prodMk_nhds (hshift.prodMk_nhds ha)
  rw [tendstoInMeasure_iff_dist]
  intro ε hε
  simpa only [Function.comp_apply,spanProjection,Prod.mk_sub_mk,sub_self,not_lt] using!
    highProbability_iff.mp (Metric.tendsto_nhds.mp h0 ε hε)

end Asymptotics.FKMLContact
