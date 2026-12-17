module

public import Asymptotics.Families.NIGLevyFit
public import Asymptotics.Families.NIGLevyNear
public import Asymptotics.Families.NIGLevyTrial
import Mathlib.Tactic

set_option linter.style.header false

/-! # Consistency and approximate profiling at Lévy truth

The same finite trial comparison gives global consistency and control
of the rate contrast. It works with or without a fixed threshold.

## Deviations

This is the oriented chart. The fitted parameters must be within 1/n
of the finite supremum in total log likelihood with probability tending
to one. No consistency or exact profiling assumptions are used.
-/

@[expose] public section
open Filter Topology Real MeasureTheory ProbabilityTheory
open UnivariateML.NIG2Escape
namespace Asymptotics.NIGLevyFit
open NIGDistinctEscape NIGContinuationIGLaw Face NIGSecondIGTrace NIGLevyProfile
open NIGLevyNear

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {h : ℝ} {held : Bool} {s : IIDSample P (law h 0)} {m : EstimatorSequence Ω Param}
  (hh : 0 < h) (hm : Near held 0 s m)

include hh hm

theorem localization {δ : ℝ} (hd : 0 < δ) : ∀ᶠ i in highProbability P,
    0 ≤ (m.estimate i.1 i.2).2.1 ∧ dist (chart (m.estimate i.1 i.2)) (h,0,0,0) < δ := by
  have hpos : ∀ᵐ ω ∂P, ∀ i, 0 < s.obs i ω := ae_all_iff.mpr fun i ↦
    ((s.law i).ae_iff (show Measurable (fun x : ℝ ↦ 0 < x) by fun_prop)).mpr
      (NIGLevyLaw.positive_side h)
  have hx : ∀ᶠ j in highProbability P, ∀ i, 0 < s.obs i j.2 :=
    tendsto_const_nhds.congr fun _ ↦ (ae_iff.mp hpos).symm
  filter_upwards [hx,hm,localize hh s hd] with i hp hf hl
  apply hl _ hf.1.1
  exact dominates (x := fun j ↦ s.obs j i.2) hh (fun j _ ↦ hp j)
    (fun p hq hu ↦ hf.2 p ⟨hq,fun _ ↦ hu⟩)

theorem consistent : TendstoInMeasure P (fittedBase m) atTop (fun _ ↦ (h,0,0)) := by
  have hc : Tendsto (fun i ↦ chart (m.estimate i.1 i.2)) (highProbability P) (𝓝 (h,0,0,0)) :=
    Metric.tendsto_nhds.mpr fun _ hδ ↦ (localization hh hm hδ).mono fun _ hi ↦ hi.2
  have hb : Tendsto (fun i ↦ fittedBase m i.1 i.2) (highProbability P) (𝓝 (h,0,0)) :=
    hc.fst_nhds.prodMk_nhds hc.snd_nhds.snd_nhds
  rw [tendstoInMeasure_iff_dist]
  intro δ hδ
  simpa only [not_lt] using highProbability_iff.mp (Metric.tendsto_nhds.mp hb δ hδ)

theorem profiled : ∀ᶠ i in highProbability P,
    nearly (data s i.1 i.2) (fittedBase m i.1 i.2) (fittedRate m i.1 i.2) := by
  filter_upwards [hm, localization hh hm one_pos,highProbability_atTop P
    (eventually_gt_atTop 0)] with i hf hl hn
  apply near_trial hn _ hf.1.1 hl.1
  intro q hq hu
  have hb := hf.2 q ⟨hq,fun hh ↦ hu.trans (hf.1.2 hh)⟩
  simp only [sampleLogLikelihood_eq_fin] at hb
  exact hb

end Asymptotics.NIGLevyFit
