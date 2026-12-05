module

public import Asymptotics.Families.NSBetaMixedContrast
public import Asymptotics.Families.SupportExtremePlugIn
import all Asymptotics.Families.Beta

set_option linter.style.header false
@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal
namespace Asymptotics.NSBetaConditionalScore

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

noncomputable def statistic (x : ℝ) := log (1-x)
noncomputable def mean (a b : ℝ) := ∫ x,statistic x ∂betaMeasure a b
noncomputable def info (a b : ℝ) := Var[statistic; betaMeasure a b]

theorem statistic_memLp {a b : ℝ} (ha : 0<a) (hb : 0<b) :
    MemLp statistic 2 (betaMeasure a b) := by
  have H := (Beta.directional_partition_moments (p:=(a,b)) ⟨ha,hb⟩ (0,1)).1
  have he : Beta.directionStatistic (0,1)=statistic := by funext x; simp [Beta.directionStatistic,statistic]
  rwa [he] at H

theorem info_pos {a b : ℝ} (ha : 0<a) (hb : 0<b) : 0 < info a b := by
  have H := Beta.directional_variance_pos (p:=(a,b)) (h:=(0,1)) ⟨ha,hb⟩ (by simp)
  have he : Beta.directionStatistic (0,1)=statistic := by funext x; simp [Beta.directionStatistic,statistic]
  rwa [he] at H

noncomputable def ordinaryScore {a b : ℝ} (s : IIDSample P (betaMeasure a b)) (n : ℕ) (w : Ω) :=
  (sqrt (n:ℝ))⁻¹*((∑ i ∈ Finset.range n, statistic (s.obs i w))-(n:ℝ)*mean a b)

theorem ordinary_limit {a b : ℝ} (ha : 0<a) (hb : 0<b) (s : IIDSample P (betaMeasure a b)) :
    TendstoInDistribution (ordinaryScore s) atTop id (fun _ ↦ P)
      (gaussianReal 0 (info a b).toNNReal) := by
  let X (n : ℕ) (w : Ω) := statistic (s.obs n w)
  have hm : Measurable statistic := by unfold statistic; fun_prop
  have hvar : Var[X 0;P]=info a b := by
    change Var[statistic ∘ s.obs 0;P]=Var[statistic;betaMeasure a b]
    rw [← variance_map hm.aemeasurable (s.law 0).aemeasurable,(s.law 0).map_eq]
  have hmean : (∫ w,X 0 w ∂P)=mean a b :=
    (s.law 0).integral_comp (statistic_memLp ha hb).aestronglyMeasurable
  have hY : HasLaw (id : ℝ→ℝ) (gaussianReal 0 Var[X 0;P].toNNReal) (gaussianReal 0 (info a b).toNNReal) := by
    rw [hvar]
    exact ⟨aemeasurable_id,Measure.map_id⟩
  have H := tendstoInDistribution_inv_sqrt_mul_sum_sub hY
    ((s.law 0).memLp_comp (statistic_memLp ha hb))
    (s.independent.comp (fun _ ↦ statistic) (fun _ ↦ hm))
    (fun n ↦ (s.identDistrib n 0).comp hm)
  change TendstoInDistribution (fun (n : ℕ) w ↦ (sqrt (n:ℝ))⁻¹*((∑ i ∈ Finset.range n, statistic (s.obs i w))-(n:ℝ)*mean a b)) atTop id (fun _ ↦ P) (gaussianReal 0 (info a b).toNNReal)
  simpa [X,hmean] using H

/-- Sum of remaining opposite-edge sufficient statistics after removing
the minimum and rescaling to the new unit interval. -/
noncomputable def conditionalSum {a b : ℝ} (s : IIDSample P (betaMeasure a b)) (n : ℕ) (w : Ω) :=
  (∑ i ∈ Finset.range n,statistic (s.obs i w))-(n:ℝ)*log (1-Threshold.sampleMin s n w)

noncomputable def conditionalMean {a b : ℝ} (s : IIDSample P (betaMeasure a b)) (n : ℕ) (w : Ω) :=
  conditionalSum s n w/((n:ℝ)-1)

theorem conditionalSum_eq {n : ℕ} (d : Fin n → ℝ) (j : Fin n) {m : ℝ}
    (hm : m<1) (hj : d j=m) (hd : ∀ i,d i<1) :
    (∑ i ∈ Finset.univ.erase j, statistic ((d i-m)/(1-m))) =
      (∑ i,statistic (d i))-(n:ℝ)*log (1-m) := by
  have hw : 0<1-m := sub_pos.mpr hm
  have he (i : Fin n) : 1-(d i-m)/(1-m)=(1-d i)/(1-m) := by field_simp [hw.ne']; ring
  simp_rw [statistic,he,log_div (sub_pos.mpr (hd _)).ne' hw.ne',Finset.sum_sub_distrib,
    Finset.sum_const,Finset.card_erase_of_mem (Finset.mem_univ j),Finset.card_univ,
    Fintype.card_fin,nsmul_eq_mul]
  have hs := Finset.sum_erase_add (s:=Finset.univ) (f:=fun i : Fin n ↦ log (1-d i))
    (Finset.mem_univ j)
  rw [← hs,hj,Nat.cast_sub (Nat.succ_le_of_lt (Nat.zero_lt_of_lt j.isLt))]
  push_cast
  ring

theorem widthLog_negligible {a b : ℝ} (ha : 0<a) (hb : 0<b) (ha2 : a<2)
    (s : IIDSample P (betaMeasure a b)) :
    TendstoInMeasure P (fun (n : ℕ) w ↦ sqrt (n:ℝ)*log (1-Threshold.sampleMin s n w))
      atTop (fun _ ↦ 0) := by
  let := isProbabilityMeasureBeta ha hb
  have H := SupportExtremePlugIn.minimum_rootN_negligible (NSBetaEdge.edge ha hb).1 ha2 s
  rw [tendstoInMeasure_iff_norm] at H ⊢
  intro ε hε
  have H' := H (min (ε/2) 1) (lt_min (by positivity) one_pos)
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds H'
    (Eventually.of_forall fun _ ↦ bot_le) ?_
  have hs : Tendsto (fun n : ℕ ↦ sqrt (n:ℝ)) atTop atTop := tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  filter_upwards [hs.eventually (eventually_gt_atTop 2)] with n hn
  apply measure_mono
  intro w hw
  change ε≤‖sqrt (n:ℝ)*log (1-Threshold.sampleMin s n w)-0‖ at hw
  change min (ε/2) 1≤‖sqrt (n:ℝ)*Threshold.sampleMin s n w-0‖
  by_contra! h
  rw [sub_zero,Real.norm_eq_abs,abs_mul,abs_of_nonneg (sqrt_nonneg _)] at h hw
  have hm : |-(Threshold.sampleMin s n w)|≤1/2 := by
    rw [abs_neg]
    by_contra! hh
    have H := mul_lt_mul_of_pos_left hh (show 0<sqrt (n:ℝ) by linarith)
    linarith [min_le_right (ε/2) (1:ℝ)]
  have H := NSBetaMixedContrast.log_shift_bound (x:=1) one_pos hm
  rw [log_one,sub_zero,div_one,abs_neg] at H
  have hh := mul_le_mul_of_nonneg_left H (sqrt_nonneg (n:ℝ))
  rw [← sub_eq_add_neg] at hh
  nlinarith [min_le_left (ε/2) (1:ℝ)]

theorem conditionalMean_measurable {a b : ℝ} (s : IIDSample P (betaMeasure a b)) (n : ℕ) :
    AEMeasurable (conditionalMean s n) P := by
  have hsum : AEMeasurable (fun w ↦ ∑ i ∈ Finset.range n,statistic (s.obs i w)) P :=
    Finset.aemeasurable_fun_sum _ fun i _ ↦ (show Measurable statistic from by unfold statistic; fun_prop).comp_aemeasurable (s.law i).aemeasurable
  have hm := (Threshold.aemeasurable_sampleMin s n).const_sub 1
  exact (hsum.sub (hm.log.const_mul (n:ℝ))).div_const _

/-- Conditional sufficient statistic has the regular Gaussian limit even
when the moving edge has infinite inverse first moment. The singular
log-gap statistic cancels because its shape is held. -/
theorem conditional_mean_limit {a b : ℝ} (ha : 0<a) (hb : 0<b) (ha2 : a<2)
    (s : IIDSample P (betaMeasure a b)) :
    TendstoInDistribution (fun (n : ℕ) w ↦ sqrt (n:ℝ)*(conditionalMean s n w-mean a b))
      atTop id (fun _ ↦ P) (gaussianReal 0 (info a b).toNNReal) := by
  have H := ordinary_limit ha hb s
  have hlog := widthLog_negligible ha hb ha2 s
  apply limit_of_sub_tendstoInMeasure H
    (fun n ↦ ((conditionalMean_measurable s n).sub_const _).const_mul _)
  rw [tendstoInMeasure_iff_norm] at hlog ⊢
  intro ε hε
  rw [tendsto_order]
  refine ⟨fun η hη ↦ Eventually.of_forall fun _ ↦ hη.trans_le bot_le,?_⟩
  intro η hη
  have hη2 : 0<η/2 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  obtain ⟨R,hR,hT⟩ := boundedInProbability_of_limit H (η/2) hη2
  have hsc : Tendsto (fun n : ℕ ↦ sqrt (n:ℝ)) atTop atTop := tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  have hD : Tendsto (fun n : ℕ ↦ R/((n:ℝ)-1)+2*|mean a b|/sqrt (n:ℝ)) atTop (𝓝 0) := by
    have hN : Tendsto (fun n : ℕ ↦ (n:ℝ)-1) atTop atTop :=
      by simpa [sub_eq_add_neg] using tendsto_atTop_add_const_right _ (-1:ℝ) tendsto_natCast_atTop_atTop
    simpa [div_eq_mul_inv] using ((hN.inv_tendsto_atTop.const_mul R).add
      (hsc.inv_tendsto_atTop.const_mul (2*|mean a b|)))
  filter_upwards [hT,(hlog (ε/4) (by positivity)).eventually (Iio_mem_nhds hη2),
    hD.eventually (Iio_mem_nhds (show 0<ε/2 by positivity)),eventually_ge_atTop (2:ℕ)] with n hT hL hD hn
  let A := {w | R<‖ordinaryScore s n w‖}
  let B := {w | ε/4≤‖sqrt (n:ℝ)*log (1-Threshold.sampleMin s n w)-0‖}
  have hsub : {w | ε≤‖sqrt (n:ℝ)*(conditionalMean s n w-mean a b)-ordinaryScore s n w-0‖} ⊆ A∪B := by
    intro w hw
    by_contra! hbad
    have hA : |ordinaryScore s n w|≤R := by
      have hh : w∉A := fun h ↦ hbad (Or.inl h)
      exact le_of_not_gt (by simpa [A,Real.norm_eq_abs] using hh)
    have hB : |sqrt (n:ℝ)*log (1-Threshold.sampleMin s n w)|<ε/4 := by
      have hh : w∉B := fun h ↦ hbad (Or.inr h)
      exact lt_of_not_ge (by simpa [B,Real.norm_eq_abs] using hh)
    have hn' : (2:ℝ)≤n := by exact_mod_cast hn
    have hN : 0<(n:ℝ)-1 := by linarith
    have hs : 0<sqrt (n:ℝ) := sqrt_pos.mpr (by linarith)
    have hfac : (n:ℝ)/((n:ℝ)-1)≤2 := (div_le_iff₀ hN).mpr (by linarith)
    have he : sqrt (n:ℝ)*(conditionalMean s n w-mean a b)-ordinaryScore s n w-0 =
      ordinaryScore s n w/((n:ℝ)-1) +
      ((n:ℝ)/((n:ℝ)-1))*(mean a b/sqrt (n:ℝ) -
        sqrt (n:ℝ)*log (1-Threshold.sampleMin s n w)) := by
      unfold conditionalMean conditionalSum ordinaryScore
      field_simp [hs.ne',hN.ne']
      ring_nf
      rw [sq_sqrt (show 0≤(n:ℝ) by linarith)]
      ring
    change ε≤‖sqrt (n:ℝ)*(conditionalMean s n w-mean a b)-ordinaryScore s n w-0‖ at hw
    rw [Real.norm_eq_abs,he] at hw
    have hbound := (abs_add_le (ordinaryScore s n w/((n:ℝ)-1))
      ((n:ℝ)/((n:ℝ)-1)*(mean a b/sqrt (n:ℝ)-sqrt (n:ℝ)*log (1-Threshold.sampleMin s n w))))
    rw [abs_div,abs_of_pos hN,abs_mul,abs_of_nonneg (div_nonneg (by linarith) hN.le)] at hbound
    have hdiff := abs_sub (mean a b/sqrt (n:ℝ)) (sqrt (n:ℝ)*log (1-Threshold.sampleMin s n w))
    rw [abs_div,abs_of_pos hs] at hdiff
    have ht := mul_le_mul (hfac) hdiff (abs_nonneg _) (by norm_num : (0:ℝ)≤2)
    have hA' := div_le_div_of_nonneg_right hA hN.le
    have hle := hw.trans (hbound.trans (add_le_add hA' ht))
    rw [show 2*(|mean a b|/sqrt (n:ℝ)+|sqrt (n:ℝ)*log (1-Threshold.sampleMin s n w)|)=2*|mean a b|/sqrt (n:ℝ)+2*|sqrt (n:ℝ)*log (1-Threshold.sampleMin s n w)| by ring] at hle
    linarith
  have hS : P (A∪B)≤P A+P B := measure_union_le _ _
  have hhalf : η/2+η/2=η := by rw [← two_mul, mul_comm, ENNReal.div_mul_cancel (by norm_num) (by simp)]
  exact (measure_mono hsub).trans_lt (hS.trans_lt (hhalf ▸ ENNReal.add_lt_add hT hL))

end Asymptotics.NSBetaConditionalScore
