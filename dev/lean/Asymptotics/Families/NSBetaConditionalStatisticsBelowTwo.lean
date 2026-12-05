module

public import Asymptotics.Families.NSBetaConditionalStatistics
public import Asymptotics.Families.SupportConditionalLogBelowTwo
public import Asymptotics.Families.SupportConditionalLog
public import Asymptotics.Families.NSBetaConditionalFit
import all Asymptotics.Families.Beta

set_option linter.style.header false

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal

namespace Asymptotics.NSBetaConditionalStatisticsBelowTwo

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

open NSBetaConditionalStatistics
theorem leftShift_negligible {a b : ℝ} (ha : 0<a) (hb : 0<b) (ha1 : a<2)
    (s : IIDSample P (betaMeasure a b)) :
    TendstoInMeasure P (fun (n : ℕ) w ↦ (sqrt (n:ℝ))⁻¹*
      ((∑ i : Fin n,log (s.obs i w-Threshold.sampleMin s n w))-
        (∑ i : Fin n,log (s.obs i w))+log (Threshold.sampleMin s n w))) atTop (fun _ ↦ 0) := by
  let := isProbabilityMeasureBeta ha hb
  have he := NSBetaEdge.edge ha hb
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  have H := SupportConditionalLogBelowTwo.deleted_change_negligible he.1 he.2 ha1 s (no_ties s) ε hε
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds H (Eventually.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  apply measure_mono_ae
  filter_upwards [NSBetaConditionalFit.beta_sample_good s hn] with w hw
  intro herr
  obtain ⟨j,hj,_,_⟩ := hw
  refine ⟨j,hj,?_⟩
  have hsum := Finset.sum_erase_add (s:=Finset.univ) (f:=fun i : Fin n ↦ log (s.obs i w-Threshold.sampleMin s n w)) (Finset.mem_univ j)
  rw [hj,sub_self,log_zero,add_zero] at hsum
  have hsum' := Finset.sum_erase_add (s:=Finset.univ) (f:=fun i : Fin n ↦ log (s.obs i w)) (Finset.mem_univ j)
  rw [hj] at hsum'
  rw [Finset.sum_sub_distrib,hsum]
  change ε≤‖(sqrt (n:ℝ))⁻¹*((∑ i : Fin n,log (s.obs i w-Threshold.sampleMin s n w))-
    (∑ i : Fin n,log (s.obs i w))+log (Threshold.sampleMin s n w))-0‖ at herr
  rw [sub_zero,Real.norm_eq_abs,← hsum'] at herr
  convert herr using 2 <;> ring


end Asymptotics.NSBetaConditionalStatisticsBelowTwo
